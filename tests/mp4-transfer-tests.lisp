(in-package :data-ui)

(def-suite mp4-transfer-suite
  :description "MP4 readers must not block unrelated requests.")

(in-suite mp4-transfer-suite)

(defun mp4-paused-reader (url range-p)
  "Read one byte, leave the download open and fetch a real page on a
second connection. The bounded client join is from the gate suite."
  (let ((state (rsq-with-state nil)))
    (with-rsq-hook state
      (multiple-value-bind (stream code)
          (dr:http-request (make-url url)
            :want-stream t :force-binary t :preserve-uri t
            :additional-headers (when range-p '(("Range" . "bytes=1-"))))
        (with-open-stream (in stream)
          (is (eql (if range-p 206 200) code))
          (is (eql (char-code (if range-p #\b #\a)) (read-byte in nil)))
          (is (= 1 (rsq-count state :hook-entries))
            "The video request must enter the gate.")
          (is (zerop (rsq-entered))
            "The gate must be free by the first byte.")
          (let ((page (rsq-fetch state (lambda () (pp-http "/p/")))))
            (is (eql 200 (rsq-code page))
              "Navigation must finish before the reader resumes."))
          (is (eql (char-code (if range-p #\c #\b)) (read-byte in nil))))))))

(defun mp4-check-download (path private-p)
  (let ((id (pp-media path :data "abc" :roles (unless private-p '("public")))))
    (unwind-protect
        (progn
          ;; A sparse file larger than the socket buffers keeps the
          ;; writer busy without allocating a movie or timing a sleep.
          (with-open-file (out (fs-path :images path) :direction :output
                                :element-type '(unsigned-byte 8)
                                :if-exists :overwrite)
            (file-position out (* 64 1024 1024))
            (write-byte 0 out))
          (if private-p
            (mp4-paused-reader
              (format nil "/api/file?type=images&path=~a&token=~a"
                path (login-and-get-token "admin" *admin-password*))
              t)
            (mp4-paused-reader (format nil "/p/files/images~a" path) nil)))
      (be-delete :images id "admin"))))

(test public-mp4-download-allows-navigation
  (mp4-check-download "/gate-public.mp4" nil))

(test private-mp4-seek-allows-navigation
  (mp4-check-download "/gate-private.MP4" t))

(test private-mp4-conditional-get-checks-permissions-first
  (let ((id (pp-media "/gate-cache.mp4" :roles nil))
        (url "/api/file?type=images&path=/gate-cache.mp4"))
    (unwind-protect
        (let* ((admin (login-and-get-token "admin" *admin-password*))
               (guest (login-and-get-token "guest" ""))
               (mine (format nil "~a&token=~a" url admin))
               (theirs (format nil "~a&token=~a" url guest))
               (r (pp-http mine))
               (date (pp-http-header r "Last-Modified"))
               (headers `(("If-Modified-Since" . ,date))))
          (is (eql 200 (getf r :code)))
          (is (stringp date))
          (is (null (pp-http-header r "Cache-Control")))
          (is (eql 304 (getf (pp-http mine :headers headers) :code)))
          (is (eql 403 (getf (pp-http theirs :headers headers) :code)))
          (is (eql 404 (getf (pp-http "/p/files/images/gate-cache.mp4")
                         :code))))
      (be-delete :images id "admin"))))
