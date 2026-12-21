(in-package :data-ui)

;;
;; BEGIN Caller time zones
;;
;; Every :type :timestamp value is stored, read and written as a
;; zone-less UTC wall-clock string in the wire shape
;; (YYYY-MM-DDTHH:MM:SS). The backend keeps that contract everywhere;
;; only the REST edge interprets the string in the caller's named
;; zone — on input (lisp/rest.lisp's inbound-* helpers) and on output
;; (its wire-* helpers). This file is the conversion core those
;; helpers and the :time-zone validation share.
;;
;; The wire shape carries no zone and no offset, so two instants of a
;; fall-back fold spell the same and a spring-forward gap spells a
;; time that never happened. Convention (backlog item "Time zone",
;; Donnie's decision of 2026-12-20): a gap is rejected, and of two
;; instants the later is stored — the instant PostgreSQL itself picks.
;;

(defparameter *zoneinfo-directory* "/usr/share/zoneinfo/"
  ":private: The system tzdata directory, passed explicitly to
local-time:reread-timezone-repository. local-time's own default is the
zoneinfo/ copy bundled with the library, which can be older than the
system's.")

(defparameter *utc-zone-name* "UTC"
  ":private: The name of the zone every caller falls back to: a nil
user, no settings row, a NULL or blank setting, and a name the
repository does not hold.")

(defvar *time-zone-repository-mutex*
  (sb-thread:make-mutex :name "data-ui-time-zone-repository")
  ":private: Serializes the repository read. A defvar, like
*request-serialization-mutex* in rest.lisp, so a reload cannot replace
a lock a load still holds.")

(defvar *time-zone-repository-loaded* nil
  ":private: T once one repository load has succeeded in this process.
A failed load leaves it NIL, so the next set-model tries again; either
way the UTC zone stays available.")

(defvar *unknown-time-zones*
  (make-hash-table :test 'equal #+sbcl :synchronized #+sbcl t)
  ":private: The unknown zone names already warned about, so each name
logs once per process.")

(defun reread-time-zone-repository (directory)
  ":private: local-time's repository read on DIRECTORY. One seam, so the
explicit directory is observable."
  (lt:reread-timezone-repository :timezone-repository directory))

(defun load-time-zone-repository ()
  ":public: Read the system zone repository once per process, under
*time-zone-repository-mutex*. set-model warms it before the web server
listens. A missing or unreadable directory is logged and is not fatal:
only UTC remains available, and the next call tries again. Returns T
when a repository stands loaded (this call's or an earlier one), NIL
when this call failed."
  (sb-thread:with-mutex (*time-zone-repository-mutex*)
    (or *time-zone-repository-loaded*
      (handler-case
        (progn
          (reread-time-zone-repository *zoneinfo-directory*)
          (setf *time-zone-repository-loaded* t)
          (pl:pinfo :in "load-time-zone-repository"
            :state "time zone repository loaded"
            :directory *zoneinfo-directory*)
          t)
        (error (e)
          (pl:perror :in "load-time-zone-repository"
            :state "time zone repository not loaded; only UTC is available"
            :directory *zoneinfo-directory*
            :error e)
          nil)))))

(defun time-zone (name)
  ":public: The local-time zone named NAME (a string), or NIL when no
zone can be answered. \"UTC\" resolves without a repository. Every other
name goes through local-time:find-timezone-by-location-name, which
answers NIL for a name the loaded repository does not hold but signals a
plain error — not NIL — while no repository is loaded (reread-timezone-repository
swaps in an empty name table before it reads a file, and signals on a
missing directory before that); that signal is caught here, so no
caller sees it."
  (cond
    ((not (and (stringp name) (plusp (length name)))) nil)
    ((string= name *utc-zone-name*) lt:+utc-zone+)
    (t
      (handler-case
          (lt:find-timezone-by-location-name name)
        (error () nil)))))

(defun time-zone-name-p (name)
  ":private: T when NAME names a zone the core resolver can answer."
  (and (time-zone name) t))

(defun utc-zone-name-p (zone)
  ":private: T when ZONE, a zone name, is the UTC fallback: the wire
helpers' default caller."
  (string= zone *utc-zone-name*))

(defun blank-time-zone-p (value)
  ":private: T when VALUE, a :time-zone setting, means UTC by being
absent: nil, :null, or a whitespace-only string."
  (or (null value)
    (equal value :null)
    (and (stringp value)
      (zerop (length (u:trim value))))))

(defun stored-time-zone (user)
  ":private: The :time-zone setting stored on USER's settings row — a
string or :null — or NIL when USER is nil, no model is compiled, no row
stands, or the read fails (logged). One indexed read: settings joined to
users by the user's row id, with table and column names taken from
*compiled-model* (the usage-recent-p rule, so a :force-sql-name rename
cannot desync the SQL)."
  (when (and user (stringp user) *compiled-model*)
    (let* ((m *compiled-model*)
           (zone-col (u:tree-get m :settings :fields :time-zone :name-sql))
           (user-col (u:tree-get m :settings :fields :user :name-sql))
           (sql (and zone-col user-col
                   (format nil
                     "select s.~a from ~a s ~
                      join ~a u on u.~a = s.~a ~
                      where u.~a = $1 limit 1"
                     zone-col
                     (u:tree-get m :settings :table-name)
                     (u:tree-get m :users :table-name)
                     (u:tree-get m :users :fields :id :name-sql)
                     user-col
                     (u:tree-get m :users :fields :name :name-sql)))))
      (when sql
        (handler-case
            (a:with-rbac (*rbac*)
              (a:rbac-query (list sql user) :single))
          (error (e)
            (pl:pwarn :in "stored-time-zone"
              :user user
              :status "settings read failed; using UTC"
              :error e)
            nil))))))

(defun warn-unknown-time-zone (name)
  ":private: Warn once per process that the stored zone NAME resolves to
nothing, so every request of that user does not log the same line."
  (unless (gethash name *unknown-time-zones*)
    (setf (gethash name *unknown-time-zones*) t)
    (pl:pwarn :in "user-time-zone"
      :state "unknown stored time zone; using UTC"
      :zone name)))

(defun user-time-zone (user)
  ":public: The zone name every timestamp of USER's request is read and
written in: the name stored on USER's settings row, else *utc-zone-name*.
NIL users, a missing row, NULL, blank, a name the core resolver cannot
answer (unknown, or any name while no repository is loaded — warned once
per name) and a failed read all mean UTC. Nothing is cached across
requests, so a settings change applies to the next one."
  (let ((name (stored-time-zone user)))
    (cond
      ((blank-time-zone-p name) *utc-zone-name*)
      ((time-zone-name-p name) name)
      (t
        (warn-unknown-time-zone name)
        *utc-zone-name*))))

;;
;; Outbound: a stored UTC wire string, rendered in the caller's zone
;;

(defun time-string-fields (string)
  ":private: STRING's wire-shape fields — (sec minute hour day month
year) as integers, the order encode-universal-time takes — or NIL when
STRING is not a string, does not match *timestamp-regex*, or one of its
six groups is not a number (the loose regex's hour class admits one
non-digit). The regex stays the shape gate: its groups are read by their
fixed positions, so this function accepts exactly what it accepts."
  (when (and (stringp string) (re:scan *timestamp-regex* string))
    (let ((numbers
            (mapcar
              (lambda (bounds)
                (multiple-value-bind (number end)
                    (parse-integer string
                      :start (first bounds)
                      :end (second bounds)
                      :junk-allowed t)
                  (when (and number (= end (second bounds))) number)))
              '((0 4) (5 7) (8 10) (11 13) (14 16) (17 19)))))
      (when (every #'identity numbers)
        (nreverse numbers)))))

(defun valid-timestamp-fields-p (fields)
  ":private: T when FIELDS — (sec minute hour day month year) — name a
real calendar time. *timestamp-regex* is a shape gate only: it admits
24:00, 2026-13-01 and 2026-02-30. local-time's encode-timestamp knows the
calendar (days-in-month); its rejection is local-time::invalid-time-specification,
a plain error the library does not export, so it is caught as one."
  (destructuring-bind (sec minute hour day month year) fields
    (handler-case
        (progn
          ;; nsec sec minute hour day month year, then the zone
          ;; explicitly: the keyword defaults to local-time's
          ;; *default-timezone*, the host's, not to UTC.
          (lt:encode-timestamp 0 sec minute hour day month year
            :timezone lt:+utc-zone+)
          t)
      (error () nil))))

(defun fields-universal-time (fields)
  ":private: FIELDS — (sec minute hour day month year) — read as a UTC
wall clock."
  (destructuring-bind (sec minute hour day month year) fields
    (encode-universal-time sec minute hour day month year 0)))

(defun time-string-universal-time (string)
  ":private: STRING's wire-shape wall clock as universal time, or NIL
when it has no fields — a non-string, a string that does not match
*timestamp-regex*, or one whose hour group is not a number. The fields
are read as they stand: encode-universal-time normalizes fields that
name no real day rather than rejecting them, so callers that need a
real wall clock go through real-time-string-fields."
  (let ((fields (time-string-fields string)))
    (when fields
      (fields-universal-time fields))))

(defun real-time-string-fields (string)
  ":private: STRING's wire-shape fields when they name a real calendar
time — the only wall clocks a zone can render — else NIL."
  (let ((fields (time-string-fields string)))
    (and fields
      (valid-timestamp-fields-p fields)
      fields)))

(defun time-string-in-zone (string zone)
  ":public: The UTC wire string STRING at the same instant in ZONE (a
zone name), in the wire shape. STRING is returned unchanged — the same
object — when it is not a string, is already in UTC (the default caller:
byte-identical output), names no zone, does not match *timestamp-regex*,
or has no fields that name a real calendar time (a leftover of a text
column, such as 2026-02-30 or the hour class's one admitted non-digit):
nothing can be rendered of it, and the UTC caller reads it as it stands
too."
  (if (or (not (stringp string))
          (utc-zone-name-p zone))
    string
    (let* ((tz (time-zone zone))
           (fields (and tz (real-time-string-fields string))))
      (if (not fields)
        string
        (multiple-value-bind (sec minute hour day month year)
            (lt:decode-universal-time-with-tz
              (fields-universal-time fields)
              :timezone tz)
          (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d"
            year month day hour minute sec))))))

(defun zone-value-out (value zone)
  ":private: One timestamp-column cell VALUE as the caller sees it: a
universal-time integer (the driver's shape for a column the wire did not
format) is formatted to the UTC wire string first, then rendered in ZONE;
a wire string is rendered; nil, :null and anything else pass through."
  (time-string-in-zone
    (if (integerp value) (dt:timestamp-string :universal-time value) value)
    zone))

;;
;; Inbound: a wall clock typed in the caller's zone, stored in UTC
;;

(defun zone-offsets (universal tz)
  ":private: The distinct seconds-east offsets TZ is on within one day
on either side of UNIVERSAL — local-time:timestamp-subtimezone at
UNIVERSAL - 1 day and UNIVERSAL + 1 day, and nowhere else (the ninth
value of decode-universal-time-with-tz is hours west, and its seventh
is a day-of-week index; neither is an offset). A wall clock inside a
transition sits under two of them; every real zone switches at most
once inside such a window."
  (let ((day lt:+seconds-per-day+))
    (u:distinct-values
      (list
        (lt:timestamp-subtimezone (lt:universal-to-timestamp (- universal day)) tz)
        (lt:timestamp-subtimezone (lt:universal-to-timestamp (+ universal day)) tz)))))

(defun zone-wall-clock (universal tz)
  ":private: The wall clock of UNIVERSAL in TZ, as (sec minute hour day
month year) — the shape time-string-fields returns, so the two compare
with equal."
  (multiple-value-bind (sec minute hour day month year)
      (lt:decode-universal-time-with-tz universal :timezone tz)
    (list sec minute hour day month year)))

(defun wall-clock-universal-time (fields tz)
  ":private: The instant of FIELDS — (sec minute hour day month year), a
wall clock read in TZ — as two values: the universal time and NIL, or
NIL and the keyword saying why no instant can be stored. :invalid-calendar:
the fields name no real day. :gap: the wall clock falls in a
spring-forward gap, which exists in no offset. Otherwise every candidate
instant — wall-clock-as-UTC minus each offset TZ is on nearby — whose
own wall clock in TZ reproduces FIELDS is real, and of two (a fall-back
fold) the numerically later is returned: the convention REST and
PostgreSQL's own zone conversion share."
  (if (not (valid-timestamp-fields-p fields))
    (values nil :invalid-calendar)
    (let* ((nominal (fields-universal-time fields))
           (candidates
             (loop for offset in (zone-offsets nominal tz)
               for instant = (- nominal offset)
               when (equal (zone-wall-clock instant tz) fields)
               collect instant)))
      (cond
        ((null candidates) (values nil :gap))
        (t (values (apply #'max candidates) nil))))))

(defun time-string-from-zone (string zone &key type-key field-key)
  ":public: STRING, a wire-shape wall clock typed in ZONE (a zone name),
as the UTC wire string naming the same instant. *timestamp-regex* stays
the shape gate: a non-string or a nonmatching string is returned as it
is, for the validators that already reject it and their unchanged
messages. A matching string that is no real calendar time, or that falls
in a spring-forward gap of ZONE, signals validation-error naming the
type, field, value and zone. TYPE-KEY and FIELD-KEY are that message's
context and may be NIL."
  (let ((fields (time-string-fields string)))
    (if (not fields)
      string
      (let ((tz (or (time-zone zone) lt:+utc-zone+)))
        (multiple-value-bind (instant reason)
            (wall-clock-universal-time fields tz)
          (if instant
            (dt:timestamp-string :universal-time instant)
            (let ((prefix (if type-key
                            (format nil "~s ~s: " type-key field-key)
                            ""))
                  (text (ecase reason
                          (:invalid-calendar "no such calendar time.")
                          (:gap "it falls in a daylight-saving gap."))))
              (report-ve "time-string-from-zone"
                "~avalue ~a is not a valid time in zone ~a: ~a"
                ~prefix ~string ~zone ~text
                reason type-key field-key))))))))

(defun zone-value-in (value zone &key type-key field-key)
  ":private: One timestamp-column cell VALUE as it is stored: a string
in the caller's ZONE becomes its UTC wire string; anything else — nil,
:null, a UUID, a keyword — passes through."
  (time-string-from-zone value zone
    :type-key type-key
    :field-key field-key))

;;
;; END Caller time zones
;;
