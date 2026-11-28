;;; magento2-cli.el --- Magento 2 command-line interface -*- lexical-binding: t; -*-

;; Copyright (C) 2023 Codemanufacture SLRS development

;; Author: Piotr Kwiecinski <piotr.kwiecinski@codemanufacture.com>
;; Version: 0.0.1
;; Package-Requires: ((emacs "28.1") (transient "0.4.0"))
;; Homepage: https://github.com/codemanufacture/magento2-cli.el
;; Keywords: tools magento
;; License: GPL-3.0-or-later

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

;; `magento2-cli.el` is Magento 2 command-line interface for Emacs.
;;
;; ## Commands
;;
;; - M-x magento2-cli - Run Magento CLI command (with completing read)
;; - M-x magento2-cli-transient - Transient menu for all Magento commands
;; - M-x magento2-cli-refresh-commands - Refresh cached command list

;;; Code:
(require 'compile)
(require 'json)
(require 'seq)
(require 'transient)
(require 'consult nil t)

(eval-when-compile
  (declare-function
   consult--read "ext:consult"
   (candidates &rest options &key
               prompt predicate require-match history default
               keymap category initial narrow add-history annotate
               state preview-key sort lookup group inherit-input-method)))

;;; Variables
(defvar magento2-cli-executable-bin "bin/magento"
  "Path to `bin/magento' exec file.")

(defvar magento2-cli-docker-container nil
  "Docker container name for remote execution.
Set per-project via `.dir-locals.el'.")

(defvar magento2-cli--command-cache (make-hash-table :test 'equal)
  "Hash table mapping project roots to cached command definitions.")

(defconst magento2-cli-core-namespaces
  '("admin" "app" "cache" "catalog" "cms" "config" "cron"
    "customer" "deploy" "dev" "downloadable" "encryption"
    "i18n" "indexer" "info" "inventory" "maintenance"
    "media-content" "media-gallery" "module" "newrelic"
    "queue" "remote-storage" "sampledata" "security"
    "setup" "store" "theme" "varnish")
  "Core Magento CLI namespaces. Others are marked as extensions.")

;;; Customize
(defgroup magento2-cli nil
  "Interface to Magento 2 command-line."
  :group 'external
  :group 'tools
  :tag "Magento 2 CLI"
  :prefix "magento2-cli")

(defcustom magento2-cli-use-ansi-color nil
  "Use ansi color code on `bin/magento' command execution."
  :type 'boolean)

(defcustom magento2-cli-interactive-commands
  '("admin:user:create"
    "varnish:vcl:generate")
  "List of interactive commands."
  :type '(repeat string))

(defcustom magento2-cli-cache-directory
  (locate-user-emacs-file "magento2-cli/cache/")
  "Directory for storing per-project command caches."
  :type 'directory)

(defun magento2-cli--find-magento-root (directory)
  "Return path which includes `composer.json' DIRECTORY."
  (locate-dominating-file directory "app/etc/config.php"))

;;; Cache Management

(defun magento2-cli--cache-file (project-root)
  "Return cache file path for PROJECT-ROOT."
  (let ((hash (md5 (expand-file-name project-root))))
    (expand-file-name (concat hash ".json") magento2-cli-cache-directory)))

(defun magento2-cli--load-cache (project-root)
  "Load cached commands for PROJECT-ROOT from disk."
  (let ((cache-file (magento2-cli--cache-file project-root)))
    (when (file-exists-p cache-file)
      (with-temp-buffer
        (insert-file-contents cache-file)
        (goto-char (point-min))
        (json-parse-buffer :object-type 'alist :array-type 'array)))))

(defun magento2-cli--save-cache (project-root commands)
  "Save COMMANDS to cache file for PROJECT-ROOT."
  (let ((cache-file (magento2-cli--cache-file project-root)))
    (make-directory (file-name-directory cache-file) t)
    (with-temp-file cache-file
      (insert (json-serialize commands)))))

(defun magento2-cli--get-commands-full ()
  "Get full command definitions for current project, using cache if available."
  (let* ((project-root (magento2-cli--find-magento-root default-directory))
         (cached (gethash project-root magento2-cli--command-cache)))
    (or cached
        (let ((disk-cache (magento2-cli--load-cache project-root)))
          (when disk-cache
            (puthash project-root disk-cache magento2-cli--command-cache))
          disk-cache)
        (magento2-cli--fetch-and-cache-commands project-root))))

(defun magento2-cli--fetch-and-cache-commands (project-root)
  "Fetch commands from magento CLI and cache them for PROJECT-ROOT."
  (let* ((default-directory project-root)
         (output (magento2-cli--command-execute "list" "--format=json"))
         (parsed (magento2-cli--parse-json-string output))
         (commands (magento2-cli--aget 'commands parsed)))
    (let ((filtered (seq-filter
                     (lambda (cmd)
                       (let ((name (magento2-cli--aget 'name cmd)))
                         (and name (not (string-prefix-p "_" name)))))
                     commands)))
      (puthash project-root filtered magento2-cli--command-cache)
      (magento2-cli--save-cache project-root filtered)
      filtered)))

;;;###autoload
(defun magento2-cli-refresh-commands ()
  "Refresh command cache for current project."
  (interactive)
  (let ((project-root (magento2-cli--find-magento-root default-directory)))
    (unless project-root
      (user-error "Not in a Magento project"))
    (remhash project-root magento2-cli--command-cache)
    (let ((cache-file (magento2-cli--cache-file project-root)))
      (when (file-exists-p cache-file)
        (delete-file cache-file)))
    (message "Refreshing Magento commands...")
    (magento2-cli--fetch-and-cache-commands project-root)
    (message "Magento commands refreshed")))

;;; JSON Parsing

(defun magento2-cli--aget (key alist)
  "Get value for KEY from ALIST, supporting both symbol and string keys."
  (cdr (or (assq key alist)
           (assoc (symbol-name key) alist))))

(defun magento2-cli--parse-json-string (json)
  "Parse from JSON string.
Skips any non-JSON output (warnings, notices) before the JSON object."
  (with-temp-buffer
    (insert json)
    (goto-char (point-min))
    (unless (re-search-forward "^[[:space:]]*{" nil t)
      (error "No JSON object found in output"))
    (goto-char (match-beginning 0))
    (skip-chars-forward "[:space:]")
    (if (eval-when-compile (and (fboundp 'json-serialize)
                                (fboundp 'json-parse-buffer)))
        (with-no-warnings
          (json-parse-buffer :object-type 'alist :array-type 'array))
      (let ((json-object-type 'alist) (json-array-type 'vector))
        (json-read-object)))))

;;; Process Dispatch

(defun magento2-cli--project-directory ()
  "Return the Magento project root or `default-directory'."
  (or (magento2-cli--find-magento-root default-directory)
      default-directory))

(defun magento2-cli--find-envrc-dir ()
  "Find directory containing .envrc at or above the Magento root."
  (when-let ((root (magento2-cli--project-directory)))
    (locate-dominating-file root ".envrc")))

(defun magento2-cli--envrc-extra-env ()
  "Compute extra environment variables set by envrc/direnv.
Returns a list suitable for `compilation-environment'."
  (when (local-variable-p 'process-environment)
    (let ((local-env process-environment)
          (global-env (default-value 'process-environment))
          (extras '()))
      (dolist (entry local-env)
        (unless (member entry global-env)
          (push entry extras)))
      (nreverse extras))))

(defun magento2-cli--direnv-wrap (program args)
  "Wrap PROGRAM and ARGS with direnv exec if appropriate.
When `process-environment' is not buffer-local (no envrc.el) but
a .envrc file exists and direnv is available, prepend direnv exec.
Returns a cons of (program . args)."
  (let ((envrc-dir (and (not (local-variable-p 'process-environment))
                        (executable-find "direnv")
                        (magento2-cli--find-envrc-dir))))
    (if envrc-dir
        (cons "direnv"
              (append (list "exec" (expand-file-name envrc-dir) "--" program)
                      args))
      (cons program args))))

(defun magento2-cli--shell-command (program args)
  "Build a shell command string from PROGRAM and ARGS list."
  (mapconcat #'shell-quote-argument (cons program args) " "))

(defvar magento2-cli-run-function #'magento2-cli-run-local
  "Function to execute a magento command synchronously.
Called with (COMMAND &rest ARGS).  COMMAND is e.g. \"cache:clean\".
ARGS is a list of strings.  Must return the command's stdout as a string.
Can be set per-project via `.dir-locals.el'.")

(defvar magento2-cli-run-async-function #'magento2-cli-run-local-async
  "Function to execute a magento command asynchronously.
Called with (COMMAND &rest ARGS).  Should display output to the user
\(e.g. via `compile' or `async-shell-command').
Can be set per-project via `.dir-locals.el'.")

(defun magento2-cli-run-local (command &rest args)
  "Run magento COMMAND with ARGS locally via `process-file'.
Respects buffer-local `process-environment' set by envrc.el.
Falls back to direnv CLI when envrc is not active but .envrc exists."
  (let* ((default-directory (magento2-cli--project-directory))
         (executable (expand-file-name magento2-cli-executable-bin))
         (full-args (append (list command "--no-interaction") args))
         (wrapped (magento2-cli--direnv-wrap executable full-args))
         (buf (generate-new-buffer " *magento2-cli*")))
    (unwind-protect
        (progn
          (apply #'process-file (car wrapped) nil buf nil (cdr wrapped))
          (with-current-buffer buf (buffer-string)))
      (kill-buffer buf))))

(defun magento2-cli-run-local-async (command &rest args)
  "Run magento COMMAND with ARGS locally via `compile'.
Propagates envrc environment via `compilation-environment'."
  (let* ((default-directory (magento2-cli--project-directory))
         (compilation-environment (magento2-cli--envrc-extra-env))
         (full-args (append (list command "--no-interaction") args))
         (wrapped (magento2-cli--direnv-wrap
                   magento2-cli-executable-bin full-args)))
    (compile (magento2-cli--shell-command (car wrapped) (cdr wrapped)))))

(defun magento2-cli-run-docker (command &rest args)
  "Run magento COMMAND with ARGS inside `magento2-cli-docker-container'."
  (unless magento2-cli-docker-container
    (user-error "`magento2-cli-docker-container' is not set"))
  (let ((buf (generate-new-buffer " *magento2-cli*")))
    (unwind-protect
        (progn
          (apply #'process-file "docker" nil buf nil
                 "exec" magento2-cli-docker-container
                 magento2-cli-executable-bin
                 command "--no-interaction" args)
          (with-current-buffer buf (buffer-string)))
      (kill-buffer buf))))

(defun magento2-cli-run-docker-async (command &rest args)
  "Run magento COMMAND with ARGS inside docker container asynchronously."
  (unless magento2-cli-docker-container
    (user-error "`magento2-cli-docker-container' is not set"))
  (compile (magento2-cli--shell-command
            "docker"
            (append (list "exec" magento2-cli-docker-container
                          magento2-cli-executable-bin
                          command "--no-interaction")
                    args))))

(defun magento2-cli--command-execute (command &rest args)
  "Execute magento COMMAND with ARGS synchronously via `magento2-cli-run-function'."
  (apply magento2-cli-run-function command args))

(defun magento2-cli--async-command-execute (command &rest args)
  "Execute magento COMMAND with ARGS asynchronously via `magento2-cli-run-async-function'."
  (apply magento2-cli-run-async-function command args))

;; Safe local variable declarations for .dir-locals.el usage
(put 'magento2-cli-run-function 'safe-local-variable #'symbolp)
(put 'magento2-cli-run-async-function 'safe-local-variable #'symbolp)
(put 'magento2-cli-docker-container 'safe-local-variable #'string-or-null-p)

(defun magento2-cli--list-commands ()
  "List `bin/magento' commands."
  (let ((output (magento2-cli--command-execute "list" "--format=json")))
    (delq nil
          (seq-map (lambda (command)
                     (let ((name (magento2-cli--aget 'name command)))
                       (when (and name (not (string-prefix-p "_" name)))
                         (list name :description (magento2-cli--aget 'description command)))))
                   (magento2-cli--aget 'commands (magento2-cli--parse-json-string output))))))

(defun magento2-cli--completion-read-command ()
  "Completing read `bin/magento' command."
  (let* ((commands (magento2-cli--list-commands))
         (prompt "Magento 2 command: "))
    (if (fboundp 'consult--read)
        (let* ((max (seq-max (seq-map (lambda (cand) (length (car cand))) commands)))
               (align (propertize " " 'display `(space :align-to (+ left ,max 4))))
               (annotator (lambda (cand)
                            (when-let (description (plist-get (cdr-safe (assoc-string cand commands)) :description))
                              (concat align description)))))
          (consult--read commands
                         :prompt prompt
                         :annotate annotator))
      (completing-read prompt commands))))

;;; Namespace Utilities

(defun magento2-cli--get-namespace (command-name)
  "Extract namespace from COMMAND-NAME (e.g., \"cache\" from \"cache:clean\")."
  (if (string-match "^\\([^:]+\\):" command-name)
      (match-string 1 command-name)
    "_global"))

(defun magento2-cli--namespace-extension-p (namespace)
  "Return t if NAMESPACE is not a core Magento namespace."
  (not (member namespace magento2-cli-core-namespaces)))

(defun magento2-cli--extract-namespaces (commands)
  "Group COMMANDS by namespace prefix.
Returns alist of (namespace . commands-list)."
  (let ((ns-map (make-hash-table :test 'equal)))
    (seq-do (lambda (cmd)
              (let* ((name (magento2-cli--aget 'name cmd))
                     (ns (magento2-cli--get-namespace name)))
                (puthash ns (cons cmd (gethash ns ns-map)) ns-map)))
            commands)
    (let (result)
      (maphash (lambda (ns cmds)
                 (push (cons ns (nreverse cmds)) result))
               ns-map)
      (sort result (lambda (a b) (string< (car a) (car b)))))))

;;; Transient Key Generation

(defun magento2-cli--generate-key (name used-keys)
  "Generate a unique key for NAME avoiding USED-KEYS.
Returns a cons of (key . updated-used-keys)."
  (let ((key nil)
        (name-lower (downcase name)))
    ;; Try first letter
    (unless key
      (let ((first (substring name-lower 0 1)))
        (unless (member first used-keys)
          (setq key first))))
    ;; Try other letters in name
    (unless key
      (let ((i 1))
        (while (and (not key) (< i (length name-lower)))
          (let ((char (substring name-lower i (1+ i))))
            (unless (or (string= char ":")
                        (string= char "-")
                        (member char used-keys))
              (setq key char)))
          (setq i (1+ i)))))
    ;; Fallback to numbers
    (unless key
      (let ((n 0))
        (while (and (not key) (< n 10))
          (let ((num-key (number-to-string n)))
            (unless (member num-key used-keys)
              (setq key num-key)))
          (setq n (1+ n)))))
    (cons (or key "?") (cons (or key "?") used-keys))))

;;; Transient Infix Creation

(defun magento2-cli--make-option-infix (_opt-key opt-def used-keys)
  "Create transient infix spec for option OPT-DEF.
USED-KEYS tracks already assigned keys."
  (let* ((name (magento2-cli--aget 'name opt-def))
         (shortcut (magento2-cli--aget 'shortcut opt-def))
         (description (or (magento2-cli--aget 'description opt-def) name))
         (accept-value (magento2-cli--aget 'accept_value opt-def))
         (default (magento2-cli--aget 'default opt-def))
         (key-result (magento2-cli--generate-key
                      (or (and shortcut (not (string-empty-p shortcut))
                               (replace-regexp-in-string "^-+" "" shortcut))
                          (replace-regexp-in-string "^--" "" name))
                      used-keys))
         (key (car key-result))
         (default-str (when (and default (not (eq default :false)) (not (eq default :null)))
                        (format "%s" default))))
    (if accept-value
        ;; Option with value - use transient-option format
        `(,key ,description ,name
               :class transient-option
               :argument ,(concat name "=")
               :init-value (lambda (obj) (oset obj value ,default-str)))
      ;; Boolean switch
      `(,key ,description ,name :class transient-switch :argument ,name))))

(defun magento2-cli--make-argument-infix (_arg-key arg-def used-keys)
  "Create transient infix spec for argument ARG-DEF.
USED-KEYS tracks already assigned keys."
  (let* ((name (magento2-cli--aget 'name arg-def))
         (description (magento2-cli--aget 'description arg-def))
         (is-required (magento2-cli--aget 'is_required arg-def))
         (default (magento2-cli--aget 'default arg-def))
         (key-result (magento2-cli--generate-key name used-keys))
         (key (car key-result))
         (desc (concat (if is-required "[required] " "") (or description name)))
         (default-str (when (and default (not (eq default :false)) (not (eq default :null)))
                        (format "%s" default))))
    `(,key ,desc ,(concat "<" name ">")
           :class transient-option
           :argument ,(concat "<" name ">=")
           :init-value (lambda (obj) (oset obj value ,default-str)))))

;;; Transient Command Execution

(defun magento2-cli--build-command-args ()
  "Build command arguments from current transient values."
  (let ((args '()))
    (dolist (obj (transient-suffixes transient-current-command))
      ;; Only process infix objects (options/arguments), not suffix buttons
      (when (cl-typep obj 'transient-infix)
        (let ((value (and (slot-boundp obj 'value) (oref obj value)))
              (argument (and (slot-boundp obj 'argument) (oref obj argument))))
          (when (and value argument)
            (cond
             ;; Switch (boolean flag) - argument doesn't end with =
             ((and (cl-typep obj 'transient-switch)
                   (not (string-suffix-p "=" argument)))
              (push argument args))
             ;; Value provided
             ((and (stringp value) (not (string-empty-p value)))
              (cond
               ;; Positional argument: <name>= -> just use value
               ((string-prefix-p "<" argument)
                (push value args))
               ;; Option: --name= -> --name=value
               ((string-suffix-p "=" argument)
                (push (concat (string-remove-suffix "=" argument) "=" value) args))
               ;; Other: just use value
               (t (push value args)))))))))
    (nreverse args)))

(defun magento2-cli--transient-execute (command-name)
  "Execute COMMAND-NAME with arguments from transient state."
  (let ((args (magento2-cli--build-command-args)))
    (if (member command-name magento2-cli-interactive-commands)
        (magento2-cli--transient-execute-interactive command-name)
      (apply #'magento2-cli--async-command-execute command-name args))))

(defun magento2-cli--transient-execute-interactive (command-name)
  "Execute COMMAND-NAME in interactive (comint) mode."
  (let* ((args (magento2-cli--build-command-args))
         (default-directory (magento2-cli--project-directory))
         (compilation-environment (magento2-cli--envrc-extra-env))
         (wrapped (magento2-cli--direnv-wrap
                   magento2-cli-executable-bin
                   (cons command-name args))))
    (compile (magento2-cli--shell-command (car wrapped) (cdr wrapped)) t)))

;;; Dynamic Transient Definition

(defun magento2-cli--filter-global-options (options)
  "Filter out global OPTIONS that are always available."
  (let ((global '("help" "quiet" "verbose" "version" "ansi" "no-ansi" "no-interaction")))
    (seq-filter (lambda (opt)
                  (let ((key (car opt)))
                    (not (member (if (symbolp key) (symbol-name key) key) global))))
                options)))

(defun magento2-cli--define-command-transient (cmd-def)
  "Define and invoke a transient for command CMD-DEF."
  (let* ((name (magento2-cli--aget 'name cmd-def))
         (description (magento2-cli--aget 'description cmd-def))
         (definition (magento2-cli--aget 'definition cmd-def))
         (arguments (magento2-cli--aget 'arguments definition))
         (options (magento2-cli--filter-global-options
                   (magento2-cli--aget 'options definition)))
         (used-keys '("q" "!" "RET"))
         (arg-infixes '())
         (opt-infixes '()))
    ;; Build argument infixes
    (when (and arguments (not (and (vectorp arguments) (zerop (length arguments)))))
      (if (vectorp arguments)
          (seq-do (lambda (arg)
                    (let* ((arg-alist (if (listp arg) arg
                                        (list (cons 'name (symbol-name arg)))))
                           (arg-name (magento2-cli--aget 'name arg-alist))
                           (infix (magento2-cli--make-argument-infix
                                   arg-name arg-alist used-keys)))
                      (when arg-name
                        (push (car (cdr (magento2-cli--generate-key arg-name used-keys)))
                              used-keys)
                        (push infix arg-infixes))))
                  arguments)
        ;; Handle alist format (keys might be symbols or strings)
        (dolist (arg-pair arguments)
          (let* ((arg-key (car arg-pair))
                 (arg-def (cdr arg-pair))
                 (arg-name (or (magento2-cli--aget 'name arg-def)
                               (if (symbolp arg-key) (symbol-name arg-key) arg-key)))
                 (infix (magento2-cli--make-argument-infix arg-key arg-def used-keys)))
            (when arg-name
              (push (car (cdr (magento2-cli--generate-key arg-name used-keys)))
                    used-keys)
              (push infix arg-infixes))))))
    ;; Build option infixes
    (dolist (opt-pair options)
      (let* ((opt-key (car opt-pair))
             (opt-def (cdr opt-pair))
             (opt-name (or (magento2-cli--aget 'name opt-def)
                           (if (symbolp opt-key) (symbol-name opt-key) opt-key)))
             (infix (magento2-cli--make-option-infix opt-key opt-def used-keys)))
        (when opt-name
          (push (car (cdr (magento2-cli--generate-key
                           (replace-regexp-in-string "^--" "" opt-name) used-keys)))
                used-keys)
          (push infix opt-infixes))))
    ;; Create transient dynamically
    (let ((prefix-sym (intern (concat "magento2-cli-cmd--" (replace-regexp-in-string ":" "-" name)))))
      (eval
       `(transient-define-prefix ,prefix-sym ()
          ,(format "%s\n\n%s" name description)
          ,@(when arg-infixes
              `([,(format "Arguments")
                 ,@(nreverse arg-infixes)]))
          ,@(when opt-infixes
              `([,(format "Options")
                 ,@(nreverse opt-infixes)]))
          [["Execute"
            ("RET" "Run" (lambda () (interactive)
                           (magento2-cli--transient-execute ,name)))
            ("!" "Run (interactive)" (lambda () (interactive)
                                       (magento2-cli--transient-execute-interactive ,name)))
            ("q" "Quit" transient-quit-one)]]))
      (funcall prefix-sym))))

;;; Namespace Transient

(defun magento2-cli--define-namespace-transient (namespace commands)
  "Define and invoke a transient for NAMESPACE with COMMANDS."
  (let ((used-keys '("q"))
        (cmd-infixes '()))
    ;; Build command infixes
    (dolist (cmd commands)
      (let* ((cmd-name (magento2-cli--aget 'name cmd))
             (cmd-desc (magento2-cli--aget 'description cmd))
             ;; Get the part after the namespace:
             (short-name (if (and cmd-name (string-match "^[^:]+:\\(.+\\)$" cmd-name))
                             (match-string 1 cmd-name)
                           (or cmd-name "unknown")))
             (key-result (magento2-cli--generate-key short-name used-keys))
             (key (car key-result)))
        (setq used-keys (cdr key-result))
        (push (list key
                    (format "%s - %s" cmd-name (or cmd-desc ""))
                    `(lambda () (interactive)
                       (magento2-cli--define-command-transient ',cmd)))
              cmd-infixes)))
    ;; Create transient dynamically
    (let ((prefix-sym (intern (concat "magento2-cli-ns--" namespace))))
      (eval
       `(transient-define-prefix ,prefix-sym ()
          ,(format "%s commands" namespace)
          [["Commands"
            ,@(nreverse cmd-infixes)]
           ["Actions"
            ("q" "Back" transient-quit-one)]]))
      (funcall prefix-sym))))

;;; Main Transient

(defun magento2-cli--transient-title ()
  "Return title for main transient."
  (let ((root (magento2-cli--find-magento-root default-directory)))
    (if root
        (format "Magento 2 CLI [%s]" (file-name-nondirectory (directory-file-name root)))
      "Magento 2 CLI")))

(defun magento2-cli--build-namespace-suffixes ()
  "Build suffix specs for all namespaces."
  (let* ((commands (magento2-cli--get-commands-full))
         (namespaces (magento2-cli--extract-namespaces commands))
         (used-keys '("r" "q"))
         (suffixes '()))
    (dolist (ns-pair namespaces)
      (let* ((ns (car ns-pair))
             (ns-commands (cdr ns-pair))
             (is-ext (magento2-cli--namespace-extension-p ns))
             (display-name (if is-ext (format "[ext] %s" ns) ns))
             (key-result (magento2-cli--generate-key ns used-keys))
             (key (car key-result)))
        (setq used-keys (cdr key-result))
        (push (list key
                    (format "%s (%d)" display-name (length ns-commands))
                    `(lambda () (interactive)
                       (magento2-cli--define-namespace-transient ,ns ',ns-commands)))
              suffixes)))
    (nreverse suffixes)))

;;;###autoload
(defun magento2-cli-transient ()
  "Magento 2 CLI transient interface."
  (interactive)
  (let* ((ns-suffixes (magento2-cli--build-namespace-suffixes))
         (prefix-sym (intern "magento2-cli-transient--dynamic")))
    (eval
     `(transient-define-prefix ,prefix-sym ()
        ,(magento2-cli--transient-title)
        ["Namespaces"
         ,@ns-suffixes]
        [["Actions"
          ("r" "Refresh commands" magento2-cli-refresh-commands)
          ("q" "Quit" transient-quit-one)]]))
    (funcall prefix-sym)))

;;; API

;;;###autoload
(defun magento2-cli (&optional command option)
  "Execute `bin/magento' COMMAND with OPTION arguments."
  (interactive "p")
  (when (called-interactively-p 'interactive)
    (setq command (magento2-cli--completion-read-command))
    (setq option (read-string (format "Input `magento2 %s' argument: " command))))
  (unless command
    (error "An argument COMMAND is required"))
  (let ((args (if (and option (not (string-empty-p option)))
                  (list option)
                nil)))
    (if (member command magento2-cli-interactive-commands)
        (let* ((default-directory (magento2-cli--project-directory))
               (compilation-environment (magento2-cli--envrc-extra-env))
               (wrapped (magento2-cli--direnv-wrap
                         magento2-cli-executable-bin
                         (cons command args))))
          (compile (magento2-cli--shell-command (car wrapped) (cdr wrapped)) t))
      (apply #'magento2-cli--async-command-execute command args))))

(provide 'magento2-cli)
;;; magento2-cli.el ends here
