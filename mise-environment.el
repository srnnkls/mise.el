;;; mise-environment.el --- Resolved mise environments  -*- lexical-binding: t; -*-

;; Copyright (C) 2024-2026 Eki Zhang, Sören Nikolaus

;; Author: Eki Zhang <liuyinz95@gmail.com>
;; Maintainer: Sören Nikolaus <soeren@code17.io>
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

;; What mise exports for a directory, the parsers that build it from
;; mise's JSON output, and the decisions taken on it.  Nothing here
;; reads the filesystem or the editor: stamps arrive as arguments.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(define-error 'mise-error "Mise error")
(define-error 'mise-parse-error "Unexpected mise output" 'mise-error)
(define-error 'mise-command-error "Mise command failed" 'mise-error)
(define-error 'mise-untrusted "Mise config is not trusted" 'mise-command-error)

(cl-defstruct (mise-directories
               (:constructor mise-directories--create)
               (:copier nil))
  "Directories mise keeps its configuration and state in."
  (config nil :read-only t :documentation "Global config directory.")
  (data nil :read-only t :documentation "Data directory; mise touches it after installs.")
  (state nil :read-only t :documentation "State directory; holds the trusted configs."))

(cl-defstruct (mise-environment
               (:constructor mise-environment--create)
               (:copier nil))
  "What mise exports for one directory, and the files that decide it."
  (directory nil :read-only t :documentation "Directory mise resolved.")
  (variables nil :read-only t :documentation "Alist of (NAME . VALUE) strings.")
  (configs nil :read-only t :documentation "Config files mise loaded, nearest first.")
  (watched nil :read-only t :documentation "Files whose change invalidates VARIABLES.")
  (stamp nil :read-only t :documentation "Modification times of WATCHED, in order.")
  (failure nil :read-only t :documentation "Condition of the last failed resolution."))

(defun mise-environment-create (directory variables configs watched stamp &optional failure)
  "Return the environment of DIRECTORY.
VARIABLES is an alist of (NAME . VALUE) strings, CONFIGS the config files
mise loaded, WATCHED the files deciding VARIABLES and STAMP their
modification times.  FAILURE is the condition of a failed resolution
whose VARIABLES are the last ones known."
  (unless (and (stringp directory) (file-name-absolute-p directory))
    (signal 'wrong-type-argument (list 'file-name-absolute-p directory)))
  (unless (= (length watched) (length stamp))
    (signal 'args-out-of-range (list watched stamp)))
  (mise-environment--create
   :directory directory :variables variables :configs configs
   :watched watched :stamp stamp :failure failure))

(defun mise-environment-fail (environment failure watched stamp)
  "Return ENVIRONMENT keeping its variables after FAILURE.
WATCHED and STAMP replace the files whose change warrants another try."
  (mise-environment-create
   (mise-environment-directory environment)
   (mise-environment-variables environment)
   (mise-environment-configs environment)
   watched stamp failure))


;;; Parsing mise output

(defun mise-environment--parse-json (command json)
  "Return JSON, the output of mise COMMAND, as Lisp data.
Objects become alists and arrays vectors."
  (condition-case nil
      (json-parse-string json :object-type 'alist :array-type 'array
                         :null-object nil :false-object nil)
    (json-error (signal 'mise-parse-error (list command json)))))

(defun mise-environment-parse-variables (json)
  "Return the (NAME . VALUE) alist in JSON, the output of `mise env --json'."
  (let ((object (mise-environment--parse-json "env --json" json)))
    (unless (and (proper-list-p object)
                 (seq-every-p (lambda (entry)
                                (and (consp entry)
                                     (symbolp (car entry))
                                     (stringp (cdr entry))))
                              object))
      (signal 'mise-parse-error (list "env --json" json)))
    (mapcar (pcase-lambda (`(,name . ,value)) (cons (symbol-name name) value))
            object)))

(defun mise-environment-parse-configs (json)
  "Return the config files in JSON, the output of `mise config ls --json'."
  (let ((entries (mise-environment--parse-json "config ls --json" json)))
    (unless (vectorp entries)
      (signal 'mise-parse-error (list "config ls --json" json)))
    (mapcar (lambda (entry)
              (let ((path (and (proper-list-p entry) (alist-get 'path entry))))
                (unless (stringp path)
                  (signal 'mise-parse-error (list "config ls --json" json)))
                (expand-file-name path)))
            entries)))

(defun mise-environment--lookup (name entries)
  "Return the value of variable NAME in ENTRIES, a `process-environment'.
Return nil when NAME is unset or set to the empty string."
  (let ((prefix (concat name "=")))
    (when-let* ((entry (seq-find (lambda (entry) (string-prefix-p prefix entry))
                                 entries))
                (value (substring entry (length prefix)))
                ((not (string-empty-p value))))
      value)))

(defun mise-environment-directories (entries home)
  "Return the `mise-directories' for ENTRIES, a `process-environment'.
Follow mise's resolution: the MISE_*_DIR variable, else the XDG base
directory, else its default under HOME."
  (cl-flet ((resolve (variable xdg-variable default)
              (expand-file-name
               (if-let* ((explicit (mise-environment--lookup variable entries)))
                   explicit
                 (file-name-concat (or (mise-environment--lookup xdg-variable entries)
                                       (file-name-concat home default))
                                   "mise")))))
    (mise-directories--create
     :config (resolve "MISE_CONFIG_DIR" "XDG_CONFIG_HOME" ".config")
     :data (resolve "MISE_DATA_DIR" "XDG_DATA_HOME" ".local/share")
     :state (resolve "MISE_STATE_DIR" "XDG_STATE_HOME" ".local/state"))))

(defun mise-environment-classify-failure (command exit-code stderr)
  "Return the condition for mise COMMAND exiting with EXIT-CODE and STDERR."
  (if (string-match-p "are not trusted" stderr)
      (list 'mise-untrusted command stderr)
    (list 'mise-command-error command exit-code stderr)))


;;; Decisions

(defun mise-environment-watched-files (configs directories)
  "Return the files whose change invalidates an environment loading CONFIGS.
These are the files `mise hook-env' watches: the configs, the data
directory of DIRECTORIES, and the trusted configs in their state
directory."
  (seq-uniq
   (append configs
           (list (mise-directories-data directories)
                 (file-name-concat (mise-directories-state directories)
                                   "trusted-configs")))))

(defun mise-environment-stale-p (environment stamp)
  "Return non-nil when STAMP differs from ENVIRONMENT's.
STAMP holds the current modification times of ENVIRONMENT's watched files."
  (not (equal stamp (mise-environment-stamp environment))))

(defun mise-environment-modified-since-p (stamp time)
  "Return non-nil when a modification time in STAMP is not before TIME."
  (seq-some (lambda (mtime) (and mtime (not (time-less-p mtime time))))
            stamp))

(defun mise-environment-same-variables-p (environment other)
  "Return non-nil when ENVIRONMENT and OTHER export the same variables."
  (equal (mise-environment-variables environment)
         (mise-environment-variables other)))

(defun mise-environment-scope (environment directories)
  "Return how ENVIRONMENT is configured.
`untrusted' or `error' after a failed resolution, `local' when a config
lies outside the global config directory of DIRECTORIES, `global' when
all do, `none' without configs."
  (let ((failure (mise-environment-failure environment))
        (configs (mise-environment-configs environment)))
    (cond
     (failure (if (eq (car failure) 'mise-untrusted) 'untrusted 'error))
     ((null configs) 'none)
     ((seq-every-p (lambda (config)
                     (string-prefix-p
                      (file-name-as-directory (mise-directories-config directories))
                      config))
                   configs)
      'global)
     (t 'local))))

(defun mise-environment-process-environment (environment base)
  "Return BASE, a `process-environment', with ENVIRONMENT's variables first."
  (append (mapcar (pcase-lambda (`(,name . ,value)) (concat name "=" value))
                  (mise-environment-variables environment))
          base))

(defun mise-environment-exec-path (entries emacs-exec-directory)
  "Return the variable `exec-path' for ENTRIES, a `process-environment'.
That is the directories of its PATH followed by EMACS-EXEC-DIRECTORY."
  (append (mapcar #'directory-file-name
                  (split-string (or (mise-environment--lookup "PATH" entries) "")
                                path-separator t))
          (list emacs-exec-directory)))

(provide 'mise-environment)

;;; mise-environment.el ends here
