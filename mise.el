;;; mise.el --- Per-buffer environments from mise  -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Eki Zhang, Sören Nikolaus

;; Author: Eki Zhang <liuyinz95@gmail.com>
;; Maintainer: Sören Nikolaus <soeren@code17.io>
;; Version: 0.4.0
;; Package-Requires: ((emacs "29.1") (inheritenv "0.2"))
;; Keywords: tools, processes
;; URL: https://github.com/srnnkls/mise.el

;; This file is not part of GNU Emacs.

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

;; `mise-mode' gives a buffer the environment mise
;; (https://mise.jdx.dev/) exports for its directory, so processes
;; started from the buffer see the project's tools and variables.
;; Enable it everywhere with `global-mise-mode'.
;;
;; Environments stay current on their own.  A directory is resolved
;; again when one of the files `mise hook-env' watches changes: the
;; loaded configs, the trusted configs, and the data directory mise
;; touches after every install.  File notifications, focus changes and
;; buffer display trigger the check; `mise-refresh' forces it.

;;; Code:

(require 'cl-lib)
(require 'filenotify)
(require 'inheritenv)
(require 'mise-cli)
(require 'mise-environment)

(declare-function eshell-set-path "esh-util" (path))

(defgroup mise nil
  "Apply per-buffer environment variables using the mise tool."
  :group 'processes)

(defcustom mise-executable "mise"
  "The mise executable."
  :type 'string)

(defcustom mise-update-on-eshell-directory-change t
  "Whether eshell buffers follow mise environments across directory changes."
  :type 'boolean)

(defcustom mise-exclude-predicate #'mise-default-exclude
  "Predicate deciding which buffers `global-mise-mode' leaves alone.
It is called without arguments in the buffer and returns non-nil to
exclude it."
  :type '(choice (const :tag "Default" mise-default-exclude) function))

(defcustom mise-auto-propagate-commands
  '(shell-command-to-string async-shell-command org-babel-eval)
  "Commands that run with the buffer's mise environment in temp buffers."
  :type '(repeat function))

(defcustom mise-lighter '(:eval (mise--lighter))
  "The mode line lighter for `mise-mode'; nil disables it."
  :type 'sexp)
(put 'mise-lighter 'risky-local-variable t)

(defcustom mise-check-delay 0.3
  "Seconds to wait after a change before checking environments."
  :type 'number)

(defcustom mise-resolve-timeout 5
  "Seconds `mise-mode' waits for the first environment of a directory.
Enabling `mise-mode' in a directory not resolved yet blocks until mise
answers, so processes the buffer starts right away see its tools.
After the timeout the environment arrives asynchronously."
  :type 'number)

(defcustom mise-ask-to-trust t
  "Whether to offer trusting an untrusted config.
The question comes once per directory and session, when a buffer of
the directory is selected and Emacs is idle, focused and not reading
input.  Without it, `mise-trust' trusts the config."
  :type 'boolean)

(defcustom mise-environment-changed-hook nil
  "Hook run in a buffer after a refresh changed its mise environment."
  :type 'hook)

(defvar mise-exclude-regexps
  '("\\`\\s-\\*.*" "\\`\\*\\(Messages\\|Completions\\)\\*\\'")
  "Regexps matching names of buffers `global-mise-mode' leaves alone.")

(defvar mise-exclude-modes nil
  "Major modes `global-mise-mode' leaves alone.")


;;; Runtime state

(cl-defstruct (mise--session
               (:constructor mise--session-create)
               (:copier nil))
  "Runtime state shared by all `mise-mode' buffers."
  (directories nil :read-only t :documentation "The `mise-directories'.")
  (environments (make-hash-table :test #'equal)
                :documentation "Directory to its `mise-environment'.")
  (resolving (make-hash-table :test #'equal)
             :documentation "Directory to the processes resolving it.")
  (watches (make-hash-table :test #'equal)
           :documentation "Watched file to its notification descriptor.")
  (timer nil :documentation "Pending check timer.")
  (trust-asked (make-hash-table :test #'equal)
               :documentation "Directories whose trust was already offered.")
  (trust-timer nil :documentation "Idle timer offering trust."))

(defvar mise-mode)

(defvar mise--session nil
  "The `mise--session' of the running `mise-mode' buffers, or nil.")

(defvar-local mise--directory nil
  "Directory whose mise environment the buffer has.")

(defvar-local mise--base nil
  "The (PROCESS-ENVIRONMENT . EXEC-PATH) of the buffer before `mise-mode'.")

(defvar-local mise--status nil
  "How the buffer's environment is configured.
One of `resolving', `none', `global', `local', `untrusted' or `error'.")


;;; Mode line

(defun mise--lighter ()
  "Return the mode line construct for `mise--status'."
  (let ((face (pcase mise--status
                ((or 'error 'untrusted) 'error)
                ('local 'warning)
                ('global 'success)
                (_ 'default))))
    `(" mise[" (:propertize ,(symbol-name (or mise--status 'none)) face ,face) "]")))


;;; Session lifecycle

(defun mise--session-start ()
  "Return the running session, starting one when there is none."
  (or mise--session
      (prog1 (setq mise--session
                   (mise--session-create
                    :directories (mise-environment-directories
                                  (default-value 'process-environment)
                                  (expand-file-name "~"))))
        (add-function :after after-focus-change-function #'mise--schedule-check)
        (add-hook 'window-buffer-change-functions #'mise--schedule-check)
        (dolist (command mise-auto-propagate-commands)
          (advice-add command :around #'mise-propagate-env)))))

(defun mise--session-stop (session)
  "Release everything SESSION owns and forget it."
  (when (eq session mise--session)
    (setq mise--session nil))
  (remove-function after-focus-change-function #'mise--schedule-check)
  (remove-hook 'window-buffer-change-functions #'mise--schedule-check)
  (dolist (command mise-auto-propagate-commands)
    (advice-remove command #'mise-propagate-env))
  (dolist (timer (list (mise--session-timer session) (mise--session-trust-timer session)))
    (when (timerp timer)
      (cancel-timer timer)))
  (maphash (lambda (_directory processes) (mapc #'delete-process processes))
           (mise--session-resolving session))
  (maphash (lambda (_file descriptor) (file-notify-rm-watch descriptor))
           (mise--session-watches session))
  (clrhash (mise--session-watches session)))

(defun mise--managed-buffers ()
  "Return the live buffers with `mise-mode' enabled."
  (seq-filter (lambda (buffer) (buffer-local-value 'mise-mode buffer))
              (buffer-list)))

(defun mise--buffers-in (directory)
  "Return the `mise-mode' buffers that have DIRECTORY's environment."
  (seq-filter (lambda (buffer)
                (equal (buffer-local-value 'mise--directory buffer) directory))
              (mise--managed-buffers)))

(defun mise--buffer-directory (buffer)
  "Return the directory whose environment BUFFER should have, or nil."
  (let ((directory (buffer-local-value 'default-directory buffer)))
    (when (and directory
               (not (file-remote-p directory))
               (file-directory-p directory))
      (directory-file-name (expand-file-name directory)))))


;;; Filesystem observation

(defun mise--stamp (files)
  "Return the modification times of FILES, nil for missing ones."
  (mapcar (lambda (file)
            (when-let* ((attributes (file-attributes (file-truename file))))
              (file-attribute-modification-time attributes)))
          files))

(defun mise--sync-watches (session)
  "Watch exactly the files SESSION's environments depend on."
  (let ((wanted (make-hash-table :test #'equal))
        (watches (mise--session-watches session)))
    (maphash (lambda (_directory environment)
               (dolist (file (mise-environment-watched environment))
                 (puthash file t wanted)))
             (mise--session-environments session))
    (maphash (lambda (file descriptor)
               (unless (gethash file wanted)
                 (file-notify-rm-watch descriptor)
                 (remhash file watches)))
             watches)
    (maphash (lambda (file _)
               (unless (or (gethash file watches) (not (file-exists-p file)))
                 (puthash file
                          (file-notify-add-watch
                           file '(change attribute-change)
                           (lambda (event) (mise--file-changed session file event)))
                          watches)))
             wanted)))

(defun mise--file-changed (session file event)
  "Schedule a check of SESSION after EVENT on watched FILE."
  (when (eq (nth 1 event) 'stopped)
    (remhash file (mise--session-watches session)))
  (mise--schedule-check))


;;; Resolution

(defun mise--join (count callback)
  "Return a function collecting COUNT calls with KEY and RESULT.
Once all arrived, CALLBACK receives the alist of KEY to RESULT."
  (let ((results nil))
    (lambda (key result)
      (push (cons key result) results)
      (when (= (length results) count)
        (funcall callback results)))))

(defun mise--resolve (session directory)
  "Start resolving DIRECTORY's environment for SESSION.
Return the processes doing it."
  (let* ((started (current-time))
         (join (mise--join 2 (lambda (results)
                               (mise--resolved session directory started results))))
         (processes
          (list (mise-cli-start mise-executable directory '("env" "--json")
                                #'mise-environment-parse-variables
                                (apply-partially join 'variables))
                (mise-cli-start mise-executable directory '("config" "ls" "--json")
                                #'mise-environment-parse-configs
                                (apply-partially join 'configs)))))
    (puthash directory processes (mise--session-resolving session))
    processes))

(defun mise--resolved (session directory started results)
  "Install RESULTS of resolving DIRECTORY for SESSION, begun at STARTED."
  (when (eq session mise--session)
    (remhash directory (mise--session-resolving session))
    (let* ((environments (mise--session-environments session))
           (previous (gethash directory environments))
           (configs (pcase (alist-get 'configs results)
                      (`(ok . ,configs) configs)
                      (_ (and previous (mise-environment-configs previous)))))
           (watched (mise-environment-watched-files configs (mise--session-directories session)))
           (stamp (mise--stamp watched))
           (environment
            (pcase (alist-get 'variables results)
              (`(ok . ,variables)
               (mise-environment-create directory variables configs watched stamp))
              (`(error . ,condition)
               (mise-environment-fail
                (or previous (mise-environment-create directory nil configs nil nil))
                condition watched stamp)))))
      (puthash directory environment environments)
      (mise--sync-watches session)
      (mise--report-failure previous environment)
      (dolist (buffer (mise--buffers-in directory))
        (mise--apply session buffer environment))
      (mise--consider-trust-offer session)
      (when (mise-environment-modified-since-p stamp started)
        (mise--refresh session directory)))))

(defun mise--report-failure (previous environment)
  "Warn when ENVIRONMENT failed and PREVIOUS did not fail the same way."
  (when-let* ((failure (mise-environment-failure environment))
              ((not (and mise-ask-to-trust (eq (car failure) 'mise-untrusted))))
              ((not (equal failure (and previous (mise-environment-failure previous))))))
    (display-warning
     'mise
     (format "%s: %s" (mise-environment-directory environment)
             (if (eq (car failure) 'mise-untrusted)
                 "config not trusted, run `mise-trust'"
               (error-message-string failure))))))

(defun mise--refresh (session directory)
  "Re-resolve DIRECTORY for SESSION unless already under way.
Return the processes resolving it."
  (or (gethash directory (mise--session-resolving session))
      (mise--resolve session directory)))


;;; Buffers

(defun mise--set-eshell-path ()
  "Point eshell's path at the current buffer's variable `exec-path'."
  (when (derived-mode-p 'eshell-mode)
    (eshell-set-path (string-join (butlast exec-path) path-separator))))

(defun mise--apply (session buffer environment)
  "Give BUFFER the variables of ENVIRONMENT resolved in SESSION."
  (with-current-buffer buffer
    (let* ((variables (mise-environment-process-environment
                       environment (car mise--base)))
           (changed (and (not (eq mise--status 'resolving))
                         (not (equal variables process-environment)))))
      (setq-local process-environment variables)
      (setq-local exec-path (mise-environment-exec-path variables exec-directory))
      (setq-local mise--status
                  (mise-environment-scope environment (mise--session-directories session)))
      (mise--set-eshell-path)
      (when changed
        (run-hooks 'mise-environment-changed-hook)))))

(defun mise--attach (session buffer directory)
  "Give BUFFER the environment of DIRECTORY in SESSION."
  (with-current-buffer buffer
    (setq-local mise--directory directory))
  (if-let* ((environment (gethash directory (mise--session-environments session))))
      (mise--apply session buffer environment)
    (with-current-buffer buffer
      (setq-local mise--status 'resolving))
    (mise-cli-wait (mise--refresh session directory) mise-resolve-timeout)))

(defun mise--restore (buffer)
  "Give BUFFER back the environment it had before `mise-mode'."
  (with-current-buffer buffer
    (when mise--base
      (setq-local process-environment (car mise--base))
      (setq-local exec-path (cdr mise--base))
      (mise--set-eshell-path))
    (kill-local-variable 'mise--base)
    (kill-local-variable 'mise--directory)
    (kill-local-variable 'mise--status)))


;;; Checking

(defun mise--schedule-check (&rest _)
  "Check environments once changes settle for `mise-check-delay'."
  (when-let* ((session mise--session))
    (when (timerp (mise--session-timer session))
      (cancel-timer (mise--session-timer session)))
    (setf (mise--session-timer session)
          (run-with-timer mise-check-delay nil #'mise--check session))))

(defun mise--check (session)
  "Bring every `mise-mode' buffer of SESSION up to date."
  (setf (mise--session-timer session) nil)
  (when (eq session mise--session)
    (let ((environments (mise--session-environments session))
          (in-use (make-hash-table :test #'equal)))
      (dolist (buffer (mise--managed-buffers))
        (when-let* ((directory (mise--buffer-directory buffer)))
          (puthash directory t in-use)
          (unless (equal directory (buffer-local-value 'mise--directory buffer))
            (with-current-buffer buffer
              (setq-local mise--directory directory))
            (when-let* ((environment (gethash directory environments)))
              (mise--apply session buffer environment)))))
      (if (zerop (hash-table-count in-use))
          (mise--session-stop session)
        (maphash (lambda (directory _)
                   (unless (gethash directory in-use)
                     (remhash directory environments)))
                 environments)
        (mise--sync-watches session)
        (maphash (lambda (directory _)
                   (let ((environment (gethash directory environments)))
                     (when (or (null environment)
                               (mise-environment-stale-p
                                environment
                                (mise--stamp (mise-environment-watched environment))))
                       (mise--refresh session directory))))
                 in-use)
        (mise--consider-trust-offer session)))))


;;; Offering trust

(defun mise--trust-candidate (session)
  "Return the directory of the selected buffer when trust should be offered.
That is when SESSION resolved it as untrusted and has not offered it."
  (when-let* ((directory (buffer-local-value 'mise--directory
                                             (window-buffer (selected-window))))
              (environment (gethash directory (mise--session-environments session)))
              ((eq (car (mise-environment-failure environment)) 'mise-untrusted))
              ((not (gethash directory (mise--session-trust-asked session)))))
    directory))

(defun mise--may-ask-p ()
  "Return non-nil when a question would not interrupt the user."
  (not (or noninteractive
           executing-kbd-macro
           (input-pending-p)
           (active-minibuffer-window)
           (not (frame-focus-state)))))

(defun mise--consider-trust-offer (session)
  "Arm an idle offer of trust when the selected buffer of SESSION needs one."
  (when (and mise-ask-to-trust
             (not (timerp (mise--session-trust-timer session)))
             (mise--trust-candidate session))
    (setf (mise--session-trust-timer session)
          (run-with-idle-timer 0.5 nil #'mise--offer-trust session))))

(defun mise--offer-trust (session)
  "Ask whether to trust the selected buffer's directory in SESSION.
When asking would interrupt, try again once Emacs is next idle."
  (setf (mise--session-trust-timer session) nil)
  (when-let* (((eq session mise--session))
              (directory (mise--trust-candidate session)))
    (if (not (mise--may-ask-p))
        (mise--consider-trust-offer session)
      (puthash directory t (mise--session-trust-asked session))
      (when (with-local-quit
              (y-or-n-p (format "Mise: trust the config of %s? "
                                (abbreviate-file-name directory))))
        (mise-trust directory)))))


;;; Commands

(defun mise-refresh ()
  "Re-resolve the mise environment of every `mise-mode' buffer."
  (interactive)
  (when-let* ((session mise--session))
    (dolist (directory (delete-dups
                        (delq nil (mapcar (lambda (buffer)
                                            (buffer-local-value 'mise--directory buffer))
                                          (mise--managed-buffers)))))
      (mise--refresh session directory))))

(defun mise-trust (directory)
  "Trust the mise config of DIRECTORY and refresh its buffers."
  (interactive (list (or mise--directory default-directory)))
  (condition-case condition
      (mise-cli-trust mise-executable (expand-file-name directory))
    (mise-command-error
     (user-error "Mise could not trust %s: %s" directory
                 (string-trim (nth 3 condition)))))
  (mise-refresh))


;;; Propagation to temp buffers

(defun mise-propagate-env (orig &rest args)
  "Call ORIG with ARGS so temp buffers inherit the buffer's mise environment."
  (if mise-mode
      (inheritenv (apply orig args))
    (apply orig args)))


;;; Modes

(defun mise-default-exclude ()
  "Return non-nil when `global-mise-mode' should leave the buffer alone."
  (or (memq major-mode mise-exclude-modes)
      (seq-some (lambda (regexp) (string-match-p regexp (buffer-name)))
                mise-exclude-regexps)))

(defun mise--enable ()
  "Enable `mise-mode' behavior in the current buffer."
  (let ((buffer (current-buffer)))
    (if-let* ((directory (mise--buffer-directory buffer)))
        (progn
          (setq-local mise--base (cons process-environment exec-path))
          (when (and mise-update-on-eshell-directory-change
                     (derived-mode-p 'eshell-mode))
            (add-hook 'eshell-directory-change-hook #'mise--schedule-check nil t))
          (mise--attach (mise--session-start) buffer directory))
      (setq mise-mode nil))))

(defun mise--disable ()
  "Disable `mise-mode' behavior in the current buffer."
  (remove-hook 'eshell-directory-change-hook #'mise--schedule-check t)
  (mise--restore (current-buffer))
  (mise--schedule-check))

;;;###autoload
(define-minor-mode mise-mode
  "Give the buffer the environment mise exports for its directory."
  :lighter mise-lighter
  (if mise-mode
      (mise--enable)
    (mise--disable)))

(defun mise--turn-on ()
  "Enable `mise-mode' unless the buffer is excluded."
  (unless (or (minibufferp)
              (funcall mise-exclude-predicate)
              (not (executable-find mise-executable)))
    (mise-mode)))

;;;###autoload
(define-globalized-minor-mode global-mise-mode mise-mode mise--turn-on
  :group 'mise)

(provide 'mise)

;;; mise.el ends here
