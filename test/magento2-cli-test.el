;;; magento2-cli-test.el --- Tests for Magento 2 command-line interface -*- lexical-binding: t; -*-

;; Copyright (C) 2023 Codemanufacture SLRS development

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; ERT tests for magento2-cli.el.  Run them with `make test'.  The
;; fixture in fixtures/ is the output of `bin/magento list --format=json'.

;;; Code:
(require 'magento2-cli)
(require 'cl-lib)
(require 'ert)

(defvar magento2-cli-test--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory containing the `magento2-cli' test files.")

(defun magento2-cli-test--load-file-to-string (path)
  "Return the contents of the file at PATH as a string."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(defun magento2-cli-test--fixture-string ()
  "Return the `bin/magento list --format=json' fixture as a string."
  (magento2-cli-test--load-file-to-string
   (expand-file-name "fixtures/magento2-cli-output.json"
                     magento2-cli-test--dir)))

(ert-deftest magento2-cli-test--parse-json-string ()
  "Test JSON parsing."
  (let ((output (magento2-cli--parse-json-string
                 (magento2-cli-test--fixture-string))))
    (should-not (equal nil (assoc 'commands output)))))

(ert-deftest magento2-cli-test--parse-json-string-with-warnings ()
  "Test JSON parsing when output contains warnings before JSON."
  (let* ((json (magento2-cli-test--fixture-string))
         (noisy-output (concat "PHP Warning: some warning in /var/www/html/vendor/foo.php on line 42\n"
                               "Deprecation Notice: something deprecated\n"
                               json))
         (output (magento2-cli--parse-json-string noisy-output)))
    (should-not (equal nil (assoc 'commands output)))))

(ert-deftest magento2-cli-test--get-namespace ()
  "Test namespace extraction from command names."
  (should (equal "cache" (magento2-cli--get-namespace "cache:clean")))
  (should (equal "admin" (magento2-cli--get-namespace "admin:user:create")))
  (should (equal "_global" (magento2-cli--get-namespace "help")))
  (should (equal "setup" (magento2-cli--get-namespace "setup:upgrade"))))

(ert-deftest magento2-cli-test--namespace-extension-p ()
  "Test extension namespace detection."
  (should-not (magento2-cli--namespace-extension-p "cache"))
  (should-not (magento2-cli--namespace-extension-p "admin"))
  (should-not (magento2-cli--namespace-extension-p "setup"))
  (should (magento2-cli--namespace-extension-p "xtento"))
  (should (magento2-cli--namespace-extension-p "amasty"))
  (should (magento2-cli--namespace-extension-p "custom"))
  ;; Commands without a namespace, such as "help", are core.
  (should-not (magento2-cli--namespace-extension-p
               (magento2-cli--get-namespace "help"))))

(ert-deftest magento2-cli-test--completion-annotations ()
  "Command completion annotates candidates with their description."
  (let (annotate collection)
    (cl-letf (((symbol-function 'magento2-cli--get-commands-full)
               (lambda () [((name . "cache:clean") (description . "Clean"))
                           ((name . "cache:flush") (description . :null))]))
              ((symbol-function 'completing-read)
               (lambda (_prompt coll &rest _)
                 (setq collection coll
                       annotate (plist-get completion-extra-properties
                                           :annotation-function))
                 "cache:clean")))
      (should (equal "cache:clean" (magento2-cli--completion-read-command)))
      (should (equal '("cache:clean" "cache:flush") (mapcar #'car collection)))
      (should (string-suffix-p "Clean" (funcall annotate "cache:clean")))
      (should-not (funcall annotate "cache:flush")))))

(ert-deftest magento2-cli-test--defcustoms ()
  "User options are customizable and safe only for the built-in backends."
  (dolist (var '(magento2-cli-executable-bin magento2-cli-docker-container
                 magento2-cli-run-function magento2-cli-run-async-function
                 magento2-cli-core-namespaces))
    (should (custom-variable-p var)))
  (should (safe-local-variable-p 'magento2-cli-docker-container "web"))
  (should-not (safe-local-variable-p 'magento2-cli-executable-bin "/bin/sh")))

(ert-deftest magento2-cli-test--extract-namespaces ()
  "Test command grouping by namespace."
  (let* ((commands `[((name . "cache:clean") (description . "Clean cache"))
                     ((name . "cache:flush") (description . "Flush cache"))
                     ((name . "admin:user:create") (description . "Create admin"))])
         (namespaces (magento2-cli--extract-namespaces commands)))
    (should (= 2 (length namespaces)))
    (should (assoc "admin" namespaces))
    (should (assoc "cache" namespaces))
    (should (= 2 (length (cdr (assoc "cache" namespaces)))))
    (should (= 1 (length (cdr (assoc "admin" namespaces)))))))

(ert-deftest magento2-cli-test--generate-key ()
  "Test unique key generation."
  (let* ((result1 (magento2-cli--generate-key "cache" '()))
         (result2 (magento2-cli--generate-key "config" (cdr result1)))
         (result3 (magento2-cli--generate-key "cron" (cdr result2))))
    (should (equal "c" (car result1)))
    (should (equal "o" (car result2)))  ; 'c' taken, try 'o' from config
    (should (equal "r" (car result3))))) ; 'c' and 'o' taken, try 'r' from cron

(ert-deftest magento2-cli-test--filter-global-options ()
  "Test filtering of global options."
  ;; Test with symbol keys (legacy json-read)
  (let* ((options '((help . ((name . "--help")))
                    (quiet . ((name . "--quiet")))
                    (admin-user . ((name . "--admin-user")))
                    (output . ((name . "--output")))))
         (filtered (magento2-cli--filter-global-options options)))
    (should (= 2 (length filtered)))
    (should (assoc 'admin-user filtered))
    (should (assoc 'output filtered))
    (should-not (assoc 'help filtered))
    (should-not (assoc 'quiet filtered)))
  ;; Test with string keys (json-parse-buffer)
  (let* ((options '(("help" . (("name" . "--help")))
                    ("quiet" . (("name" . "--quiet")))
                    ("admin-user" . (("name" . "--admin-user")))
                    ("output" . (("name" . "--output")))))
         (filtered (magento2-cli--filter-global-options options)))
    (should (= 2 (length filtered)))
    (should (assoc "admin-user" filtered))
    (should (assoc "output" filtered))
    (should-not (assoc "help" filtered))
    (should-not (assoc "quiet" filtered))))

(ert-deftest magento2-cli-test--project-directory ()
  "Test project directory detection."
  ;; When in a magento project, returns the root
  (let ((default-directory "/tmp/"))
    (cl-letf (((symbol-function 'magento2-cli--find-magento-root)
               (lambda (_dir) "/tmp/magento/")))
      (should (equal "/tmp/magento/" (magento2-cli--project-directory)))))
  ;; When not in a magento project, returns default-directory
  (let ((default-directory "/tmp/other/"))
    (cl-letf (((symbol-function 'magento2-cli--find-magento-root)
               (lambda (_dir) nil)))
      (should (equal "/tmp/other/" (magento2-cli--project-directory))))))

(ert-deftest magento2-cli-test--shell-command ()
  "Test shell command string building."
  (let ((cmd (magento2-cli--shell-command "bin/magento" '("cache:clean" "--no-interaction"))))
    (should (stringp cmd))
    (should (string-match-p "bin/magento" cmd))
    ;; shell-quote-argument escapes the colon, so check unquoted parts
    (should (string-match-p "cache" cmd))
    (should (string-match-p "no-interaction" cmd))
    ;; Should have 3 space-separated tokens
    (should (= 3 (length (split-string cmd " "))))))

(ert-deftest magento2-cli-test--direnv-wrap-no-envrc ()
  "Test direnv-wrap without .envrc returns passthrough."
  (cl-letf (((symbol-function 'magento2-cli--find-envrc-dir)
             (lambda () nil)))
    (let ((result (magento2-cli--direnv-wrap "bin/magento" '("list"))))
      (should (equal "bin/magento" (car result)))
      (should (equal '("list") (cdr result))))))

(ert-deftest magento2-cli-test--direnv-wrap-with-envrc ()
  "Test direnv-wrap with .envrc and direnv available wraps the command."
  (cl-letf (((symbol-function 'magento2-cli--find-envrc-dir)
             (lambda () "/tmp/project/"))
            ((symbol-function 'executable-find)
             (lambda (cmd) (when (equal cmd "direnv") "/usr/bin/direnv")))
            ((symbol-function 'local-variable-p)
             (lambda (_var &optional _buf) nil)))
    (let ((result (magento2-cli--direnv-wrap "bin/magento" '("list"))))
      (should (equal "direnv" (car result)))
      (should (equal "exec" (nth 0 (cdr result))))
      (should (string-match-p "project" (nth 1 (cdr result))))
      ;; `direnv exec DIR COMMAND...' has no `--' separator.
      (should (equal "bin/magento" (nth 2 (cdr result))))
      (should (equal "list" (nth 3 (cdr result)))))))

(ert-deftest magento2-cli-test--direnv-wrap-with-envrc-active ()
  "Test direnv-wrap when envrc.el makes `process-environment' buffer-local."
  (cl-letf (((symbol-function 'magento2-cli--find-envrc-dir)
             (lambda () "/tmp/project/"))
            ((symbol-function 'executable-find)
             (lambda (cmd) (when (equal cmd "direnv") "/usr/bin/direnv")))
            ((symbol-function 'local-variable-p)
             (lambda (var &optional _buf) (eq var 'process-environment))))
    (let ((result (magento2-cli--direnv-wrap "bin/magento" '("list"))))
      (should (equal "bin/magento" (car result)))
      (should (equal '("list") (cdr result))))))

(ert-deftest magento2-cli-test--envrc-extra-env ()
  "Test envrc extra environment computation."
  ;; When process-environment is not buffer-local, returns nil
  (should (null (magento2-cli--envrc-extra-env))))

(ert-deftest magento2-cli-test--command-execute-dispatches ()
  "Test that `magento2-cli--command-execute' uses `magento2-cli-run-function'."
  (let* ((called-with nil)
         (magento2-cli-run-function
          (lambda (command &rest args)
            (setq called-with (cons command args))
            "output")))
    (should (equal "output" (magento2-cli--command-execute "cache:clean" "--all")))
    (should (equal '("cache:clean" "--all") called-with))))

(ert-deftest magento2-cli-test--run-docker-requires-container ()
  "Test that docker backend errors without container name."
  (let ((magento2-cli-docker-container nil))
    (should-error (magento2-cli-run-docker "cache:clean")
                  :type 'user-error)))

;;; Helpers

(defun magento2-cli-test--fixture-commands ()
  "Return the public commands of the fixture, as the package sees them."
  (seq-remove (lambda (cmd)
                (string-prefix-p "_" (alist-get 'name cmd)))
              (alist-get
               'commands
               (magento2-cli--parse-json-string
                (magento2-cli-test--fixture-string)))))

(defun magento2-cli-test--find-command (name)
  "Return the fixture definition of command NAME."
  (seq-find (lambda (cmd) (equal name (alist-get 'name cmd)))
            (magento2-cli-test--fixture-commands)))

(defun magento2-cli-test--group-keys (groups)
  "Return the key of every suffix in transient GROUPS."
  (seq-mapcat (lambda (item)
                (cond ((vectorp item)
                       (magento2-cli-test--group-keys (append item nil)))
                      ((and (consp item) (stringp (car item)))
                       (list (car item)))))
              groups))

(defun magento2-cli-test--duplicates (keys)
  "Return the elements of KEYS that occur more than once."
  (seq-uniq (seq-filter (lambda (k) (> (seq-count (lambda (x) (equal x k)) keys) 1))
                        keys)))

(defun magento2-cli-test--group-spec-by-name (groups argument)
  "Return the suffix spec in transient GROUPS whose third element is ARGUMENT."
  (let (found)
    (cl-labels ((walk (items)
                  (dolist (item items)
                    (cond ((vectorp item) (walk (append item nil)))
                          ((and (consp item) (stringp (car item))
                                (equal argument (nth 2 item)))
                           (setq found item))))))
      (walk groups))
    found))

;;; Cache (C1, C6)

(ert-deftest magento2-cli-test--cache-round-trip ()
  "Fetching saves the cache; the disk cache equals the memory cache."
  (let* ((cache-dir (make-temp-file
                     (expand-file-name "test-cache-" magento2-cli-test--dir) t))
         (project-root (file-name-as-directory cache-dir))
         (magento2-cli-cache-directory (expand-file-name "cache/" cache-dir))
         (magento2-cli--command-cache (make-hash-table :test 'equal))
         (output (concat "PHP Notice: zażółć gęślą jaźń\n"
                         (magento2-cli-test--fixture-string)))
         (magento2-cli-run-function (lambda (&rest _) output)))
    (unwind-protect
        (let ((fetched (magento2-cli--fetch-and-cache-commands project-root)))
          (should (vectorp fetched))
          (should (equal fetched (gethash project-root magento2-cli--command-cache)))
          (should (file-exists-p (magento2-cli--cache-file project-root)))
          ;; A fresh session reads the same value from disk.
          (clrhash magento2-cli--command-cache)
          (let ((magento2-cli-run-function
                 (lambda (&rest _) (error "Should use the disk cache"))))
            (cl-letf (((symbol-function 'magento2-cli--find-magento-root)
                       (lambda (_dir) project-root)))
              (should (equal fetched (magento2-cli--get-commands-full))))))
      (delete-directory cache-dir t))))

(ert-deftest magento2-cli-test--cache-non-ascii ()
  "The cache keeps non-ASCII text intact."
  (let* ((cache-dir (make-temp-file
                     (expand-file-name "test-cache-" magento2-cli-test--dir) t))
         (magento2-cli-cache-directory cache-dir)
         (commands [((name . "foo:bar") (description . "Zażółć gęślą jaźń"))]))
    (unwind-protect
        (progn
          (magento2-cli--save-cache "/project/" (append commands nil))
          (should (equal commands (magento2-cli--load-cache "/project/"))))
      (delete-directory cache-dir t))))

(ert-deftest magento2-cli-test--load-cache-corrupt ()
  "A corrupt cache file reads as no cache."
  (let* ((cache-dir (make-temp-file
                     (expand-file-name "test-cache-" magento2-cli-test--dir) t))
         (magento2-cli-cache-directory cache-dir))
    (unwind-protect
        (progn
          (with-temp-file (magento2-cli--cache-file "/project/")
            (insert "[{\"name\": "))
          (should-not (magento2-cli--load-cache "/project/")))
      (delete-directory cache-dir t))))

(ert-deftest magento2-cli-test--get-commands-outside-project ()
  "Outside a Magento project, the command list is a `user-error'."
  (let ((magento2-cli--command-cache (make-hash-table :test 'equal))
        (magento2-cli-run-function (lambda (&rest _) (error "Should not run"))))
    (cl-letf (((symbol-function 'magento2-cli--find-magento-root)
               (lambda (_dir) nil)))
      (should-error (magento2-cli--get-commands-full) :type 'user-error)
      (should (zerop (hash-table-count magento2-cli--command-cache))))))

;;; Directory local variables (C2)

(ert-deftest magento2-cli-test--safe-local-backends ()
  "Only the built-in backends are safe as directory local values."
  (should (safe-local-variable-p 'magento2-cli-run-function
                                 'magento2-cli-run-local))
  (should (safe-local-variable-p 'magento2-cli-run-function
                                 'magento2-cli-run-docker))
  (should-not (safe-local-variable-p 'magento2-cli-run-function 'load))
  (should-not (safe-local-variable-p 'magento2-cli-run-function 'shell-command))
  (should (safe-local-variable-p 'magento2-cli-run-async-function
                                 'magento2-cli-run-local-async))
  (should (safe-local-variable-p 'magento2-cli-run-async-function
                                 'magento2-cli-run-docker-async))
  (should-not (safe-local-variable-p 'magento2-cli-run-async-function
                                     'delete-file)))

;;; M-x magento2-cli (C3, C4)

(ert-deftest magento2-cli-test--command-splits-arguments ()
  "The argument string is split like a shell command line."
  (let (called)
    (cl-letf (((symbol-function 'magento2-cli--async-command-execute)
               (lambda (&rest args) (setq called args))))
      (magento2-cli "cache:clean" "config \"full page\"")
      (should (equal '("cache:clean" "config" "full page") called))
      (magento2-cli "cache:flush" "")
      (should (equal '("cache:flush") called))
      (magento2-cli "cache:flush")
      (should (equal '("cache:flush") called)))))

(ert-deftest magento2-cli-test--command-interactive-spec ()
  "Called interactively, `magento2-cli' reads the command and its arguments."
  (let (called)
    (cl-letf (((symbol-function 'magento2-cli--completion-read-command)
               (lambda () "cache:clean"))
              ((symbol-function 'read-string)
               (lambda (&rest _) "config full_page"))
              ((symbol-function 'magento2-cli--async-command-execute)
               (lambda (&rest args) (setq called args))))
      (call-interactively #'magento2-cli)
      (should (equal '("cache:clean" "config" "full_page") called)))))

(ert-deftest magento2-cli-test--list-commands-uses-cache ()
  "Completion candidates come from the command cache."
  (let ((magento2-cli-run-function (lambda (&rest _) (error "Should not run"))))
    (cl-letf (((symbol-function 'magento2-cli--get-commands-full)
               (lambda () [((name . "cache:clean") (description . "Clean"))])))
      (should (equal '(("cache:clean" :description "Clean"))
                     (magento2-cli--list-commands))))))

(ert-deftest magento2-cli-test--interactive-command-uses-docker ()
  "Interactive commands run in the container with the docker backend."
  (let ((magento2-cli-run-async-function #'magento2-cli-run-docker-async)
        (magento2-cli-docker-container "web")
        called)
    (cl-letf (((symbol-function 'compilation-start)
               (lambda (&rest args)
                 (setq called args)
                 (get-buffer-create " *magento2-cli-test*"))))
      (magento2-cli "admin:user:create" "--admin-user=foo")
      (should (string-prefix-p "docker exec -i -t web " (car called)))
      (should (string-match-p "admin" (car called)))
      (should-not (string-match-p "no-interaction" (car called)))
      (should (eq t (nth 1 called))))))

;;; Output buffer (C5)

(ert-deftest magento2-cli-test--async-keeps-compile-command ()
  "Running a command leaves `compile-command' alone."
  (let ((compile-command "make -k ")
        (magento2-cli-docker-container "web")
        called)
    (cl-letf (((symbol-function 'compilation-start)
               (lambda (&rest args)
                 (setq called args)
                 (get-buffer-create " *magento2-cli-test*")))
              ((symbol-function 'magento2-cli--direnv-wrap)
               (lambda (program args) (cons program args))))
      (with-current-buffer (magento2-cli-run-local-async "cache:clean")
        (should (memq #'ansi-color-compilation-filter
                      (buffer-local-value 'compilation-filter-hook
                                          (current-buffer)))))
      (should (equal "make -k " compile-command))
      (should (string-match-p "bin/magento" (car called)))
      (should (equal "*magento2-cli*" (funcall (nth 2 called) 'compilation-mode)))
      (magento2-cli-run-docker-async "cache:clean")
      (should (equal "make -k " compile-command))
      (magento2-cli-run-local-interactive "admin:user:create")
      (should (equal "make -k " compile-command))
      (should (eq t (nth 1 called))))))

;;; Transient keys (C7)

(ert-deftest magento2-cli-test--generate-key-never-repeats ()
  "Keys stay unique even when the name's own letters are taken."
  (let ((used '())
        (keys '()))
    (dotimes (_ 40)
      (let ((result (magento2-cli--generate-key "ab" used)))
        (push (car result) keys)
        (setq used (cdr result))))
    (should-not (magento2-cli-test--duplicates keys)))
  ;; With prefixes, more keys than letters and digits are available.
  (let ((used '())
        (keys '()))
    (dotimes (_ 100)
      (let ((result (magento2-cli--generate-key
                     "format" used magento2-cli--infix-key-prefixes)))
        (push (car result) keys)
        (setq used (cdr result))))
    (should (equal "-f" (car (last keys))))
    (should (member "=f" keys))
    (should-not (magento2-cli-test--duplicates keys))))

(ert-deftest magento2-cli-test--command-transient-keys-unique ()
  "Every command transient of the fixture has unique keys."
  (let ((commands (magento2-cli-test--fixture-commands)))
    (should (> (length commands) 100))
    (seq-doseq (cmd commands)
      (let ((keys (magento2-cli-test--group-keys
                   (magento2-cli--command-transient-groups cmd))))
        (should (equal (list (alist-get 'name cmd) nil)
                       (list (alist-get 'name cmd)
                             (magento2-cli-test--duplicates keys))))))))

(ert-deftest magento2-cli-test--namespace-transient-keys-unique ()
  "The namespace menu has unique keys."
  (cl-letf (((symbol-function 'magento2-cli--get-commands-full)
             (lambda () (vconcat (magento2-cli-test--fixture-commands)))))
    (let ((keys (append '("r" "q")
                        (mapcar #'car (magento2-cli--build-namespace-suffixes)))))
      (should-not (magento2-cli-test--duplicates keys)))))

;;; Defaults (C8)

(ert-deftest magento2-cli-test--defaults-shown-not-set ()
  "Defaults appear in descriptions and are never pre-set."
  (let* ((groups (magento2-cli--command-transient-groups
                  (magento2-cli-test--find-command "setup:static-content:deploy")))
         (theme (magento2-cli-test--group-spec-by-name groups "--theme")))
    (should theme)
    (should-not (plist-member (nthcdr 3 theme) :init-value))
    (should (string-match-p "(default: all)" (nth 1 theme))))
  (dolist (cmd (magento2-cli-test--fixture-commands))
    (let ((groups (magento2-cli--command-transient-groups cmd)))
      (should-not (string-search ":init-value" (format "%S" groups))))))

(ert-deftest magento2-cli-test--false-flags ()
  "JSON false in `accept_value' and `is_required' counts as false."
  (let* ((groups (magento2-cli--command-transient-groups
                  (magento2-cli-test--find-command "cache:clean")))
         (types (magento2-cli-test--group-spec-by-name groups "<types...>")))
    (should types)
    (should-not (string-prefix-p "[required]" (nth 1 types))))
  (let* ((groups (magento2-cli--command-transient-groups
                  (magento2-cli-test--find-command "help")))
         (raw (magento2-cli-test--group-spec-by-name groups "--raw"))
         (fmt (magento2-cli-test--group-spec-by-name groups "--format")))
    (should (eq 'transient-switch (plist-get (nthcdr 3 raw) :class)))
    (should (eq 'transient-option (plist-get (nthcdr 3 fmt) :class)))
    (should (string-match-p "(default: txt)" (nth 1 fmt)))))

(ert-deftest magento2-cli-test--array-arguments-split ()
  "Array arguments pass each space-separated value separately."
  (let* ((groups (magento2-cli--command-transient-groups
                  (magento2-cli-test--find-command "module:status")))
         (spec (magento2-cli-test--group-spec-by-name groups "<module-names...>")))
    (should spec)
    (should (equal "<module-names...>=" (plist-get (nthcdr 3 spec) :argument)))
    (should (string-match-p "space-separated" (nth 1 spec))))
  (should (equal '("Magento_Store" "Magento_Cms")
                 (magento2-cli--infix-arguments
                  "<module-names...>=" "Magento_Store Magento_Cms")))
  (should (equal '("a b")
                 (magento2-cli--infix-arguments "<value>=" "a b")))
  (should (equal '("--theme=Magento/luma")
                 (magento2-cli--infix-arguments "--theme=" "Magento/luma")))
  (should (equal '("--force")
                 (magento2-cli--infix-arguments "--force" t t)))
  (should-not (magento2-cli--infix-arguments "<value>=" "")))

(ert-deftest magento2-cli-test--interactive-p ()
  "Prompting commands, and commands given an interactive option, are interactive."
  (dolist (cmd '("admin:user:create" "admin:adobe-ims:enable"
                 "module:uninstall" "setup:uninstall" "setup:rollback"))
    (should (magento2-cli--interactive-p cmd nil)))
  (should-not (magento2-cli--interactive-p "varnish:vcl:generate" nil))
  (should-not (magento2-cli--interactive-p "setup:install" '("--cleanup-database")))
  (should (magento2-cli--interactive-p "setup:install" '("--interactive")))
  (should (magento2-cli--interactive-p "config:sensitive:set" '("-i")))
  (should-not (magento2-cli--interactive-p "cache:clean" '("-i"))))

(ert-deftest magento2-cli-test--interactive-option-dispatch ()
  "`magento2-cli' and the transient run interactive options in comint."
  (let (called)
    (cl-letf (((symbol-function 'magento2-cli--interactive-command-execute)
               (lambda (&rest args) (setq called (cons 'interactive args))))
              ((symbol-function 'magento2-cli--async-command-execute)
               (lambda (&rest args) (setq called (cons 'async args))))
              ((symbol-function 'magento2-cli--build-command-args)
               (lambda () '("--interactive"))))
      (magento2-cli "setup:install" "--interactive")
      (should (equal '(interactive "setup:install" "--interactive") called))
      (magento2-cli "setup:install" "--cleanup-database")
      (should (eq 'async (car called)))
      (magento2-cli--transient-execute "config:sensitive:set")
      (should (equal '(interactive "config:sensitive:set" "--interactive") called)))))

(ert-deftest magento2-cli-test--process-output ()
  "Standard error stays out of the output, and failures report it."
  (should (equal "{\"a\":1}\n"
                 (magento2-cli--process-output
                  "list" "sh" '("-c" "echo banner >&2; echo '{\"a\":1}'"))))
  (let ((err (should-error (magento2-cli--process-output
                            "no:such" "sh"
                            '("-c" "echo noise; echo 'Command not found' >&2; exit 1")))))
    (should (string-match-p "no:such. failed (1): Command not found"
                            (cadr err))))
  ;; With nothing on standard error, show the end of standard output.
  (let ((err (should-error (magento2-cli--process-output
                            "list" "sh" '("-c" "echo 'Error from stdout'; exit 2")))))
    (should (string-match-p "failed (2): Error from stdout" (cadr err)))))

(ert-deftest magento2-cli-test--docker-run-uses-process-output ()
  "The synchronous docker backend runs `docker exec' through the helper."
  (let ((magento2-cli-docker-container "web")
        called)
    (cl-letf (((symbol-function 'magento2-cli--process-output)
               (lambda (&rest args) (setq called args) "out")))
      (should (equal "out" (magento2-cli-run-docker "list" "--format=json")))
      (should (equal '("list" "docker"
                       ("exec" "web" "bin/magento" "list" "--no-interaction"
                        "--format=json"))
                     called)))))

;;; magento2-cli-test.el ends here
