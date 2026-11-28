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

;;; Code:
(require 'magento2-cli)
(require 'ert)

(defvar magento2-cli--test-dir (if load-file-name
                           (file-name-directory load-file-name)
                         default-directory)
  "Directory containing the `magento2-cli' test files.")

(defun magento2-cli-test--load-file-to-string (path)
  "Load the content of a file into a string."
  (with-temp-buffer
    (insert-file-contents path)
    (buffer-string)))

(ert-deftest magento2-cli-test--parse-json-string()
  "Test JSON parsing."
  (let ((output (magento2-cli--parse-json-string
                 (magento2-cli-test--load-file-to-string "tests/fixtures/magento2-cli-output.json"))))
    (should-not (equal nil (assoc 'commands output)))))

(ert-deftest magento2-cli-test--parse-json-string-with-warnings ()
  "Test JSON parsing when output contains warnings before JSON."
  (let* ((json (magento2-cli-test--load-file-to-string "tests/fixtures/magento2-cli-output.json"))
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
  (should (magento2-cli--namespace-extension-p "custom")))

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
      (should (equal "--" (nth 2 (cdr result))))
      (should (equal "bin/magento" (nth 3 (cdr result))))
      (should (equal "list" (nth 4 (cdr result)))))))

(ert-deftest magento2-cli-test--direnv-wrap-with-envrc-active ()
  "Test direnv-wrap when envrc.el is active (buffer-local process-environment)."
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
  "Test that command-execute dispatches through run-function."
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

;;; magento2-cli-test.el ends here
