(asdf:defsystem :data-ui
  :description "Data Apps in 1 Hour"
  :author "Donnie Cameron <macnod@gmail.com>"
  :licence "MIT License"
  :depends-on (:3bmd
                :3bmd-ext-code-blocks
                :3bmd-ext-tables
                :babel
                :cl-base64
                :cl-ppcre
                :dc-ds
                :dc-eclectic
                :dc-time
                :drakma
                :fiveam
                :hunchentoot
                :ironclad
                :jose
                :local-time
                :p-log
                :postmodern
                :rbac
                :sanitize-html
                :swank
                :yason)
  :serial t
  :components ((:module "lisp"
                 :components ((:file "data-ui-package")
                               (:file "database")
                               (:file "data-ui")
                               (:file "aux")
                               (:file "predicates")
                               (:file "plist-json")
                               (:file "time-zone")
                               (:file "model")
                               (:file "backend")
                               (:static-file "public-code.js")
                               (:file "public-pages")
                               (:file "rest")
                               (:file "eval-safely")
                               (:file "startup")))
                (:module "tests"
                  :components ((:file "helpers")
                                (:file "predicate-tests")
                                (:file "backend-tests")
                                (:file "rest-tests")
                                (:file "hook-registry-tests")
                                (:file "scoping-tests")
                                (:file "action-tests")
                                (:file "secrets-tests")
                                (:file "widget-tests")
                                (:file "m2m-tests")
                                (:file "bi-m2m-tests")
                                (:file "generator-tests")
                                (:file "nullable-fk-tests")
                                (:file "forward-ref-tests")
                                (:file "static-options-tests")
                                (:file "form-fields-tests")
                                (:file "compose-tests")
                                (:file "compose-sugar-tests")
                                (:file "sortable-tests")
                                (:file "searchable-tests")
                                (:file "rollup-tests")
                                (:file "measure-rollup-tests")
                                (:file "sort-measures-tests")
                                (:file "default-sort-tests")
                                (:file "filtered-rollup-tests")
                                (:file "agg-distinct-tests")
                                (:file "update-permission-tests")
                                (:file "row-write-tests")
                                (:file "spawn-tests")
                                (:file "enabled-when-tests")
                                (:file "new-roles-tests")
                                (:file "guest-tests")
                                (:file "api-roles-tests")
                                (:file "type-roles-override-tests")
                                (:file "allowed-values-tests")
                                (:file "domain-stg-tests")
                                (:file "change-password-tests")
                                (:file "timestamp-null-update-tests")
                                (:file "new-directory-tests")
                                (:file "directory-update-tests")
                                (:file "file-path-tests")
                                (:file "markdown-tests")
                                (:file "page-description-tests")
                                (:file "page-type-tests")
                                (:file "field-help-tests")
                                (:file "view-form-tests")
                                (:file "hide-list-tests")
                                (:file "reference-chip-tests")
                                (:file "timestamp-override-tests")
                                (:file "record-permalink-tests")
                                (:file "public-pages-tests")
                                (:file "markdown-blocks-tests")
                                (:file "markdown-icons-tests")
                                (:file "public-metadata-tests")
                                (:file "fk-eq-tests")
                                (:file "children-tests")
                                (:file "action-log-tests")
                                (:file "api-type-roles-access-tests")
                                (:file "chip-navigation-tests")
                                (:file "model-text-tests")
                                (:file "styling-tests")
                                (:file "deploy-incoming-tests")
                                (:file "target-sort-tests")
                                (:file "fk-dedup-tests")
                                (:file "wire-null-tests")
                                (:file "render-cost-tests")
                                (:file "reset-tables-tests")
                                (:file "request-serialization-tests")
                                (:file "saved-views-tests")
                                (:file "id-array-tests")
                                (:file "caption-tests")
                                (:file "insert-unknown-key-tests")
                                (:file "identity-wire-tests")
                                (:file "backlog-files-tests")
                                (:file "date-time-tests")
                                (:file "schema-evolution-tests")
                                (:file "app-shell-tests")
                                (:file "index-heal-tests")
                                (:file "hidden-by-default-tests")
                                (:file "articles-tests")
                                (:file "check-model-tests")
                                (:file "time-zone-tests")
                                (:file "model-fault-tests")
                                (:file "settings-row-tests")
                                (:file "log-severity-tests")
                                (:file "hydration-fanout-tests")
                                (:file "markdown-video-tests")
                                (:file "mp4-transfer-tests")
                                (:file "people-registry-tests")
                                (:file "modelbank-notes-tests")
                                (:file "visible-only-to-tests")
                                (:file "type-roles-reconcile-tests")
                                (:file "scoped-hide-label-tests")
                                (:file "filter-reach-tests")
                                (:file "modelbank-canonical-tests")
                                (:file "cascade-delete-tests")))))
