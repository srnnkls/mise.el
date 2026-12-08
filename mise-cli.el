;;; mise-cli.el --- Run the mise executable  -*- lexical-binding: t; -*-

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

;; Asynchronous mise invocations in the global environment, delivering
;; parsed output or a condition to a callback.

;;; Code:

(require 'mise-environment)

(defun mise-cli-start (executable directory arguments parse callback)
  "Run mise EXECUTABLE for DIRECTORY with ARGUMENTS without blocking.
CALLBACK receives (ok . VALUE), VALUE being PARSE applied to standard
output, or (error . CONDITION).  Return the process."
  (let* ((default-directory (file-name-as-directory directory))
         (process-environment (default-value 'process-environment))
         (exec-path (default-value 'exec-path))
         (command (append (list executable "--cd" directory) arguments))
         (stdout (generate-new-buffer " *mise-stdout*" t))
         (stderr (generate-new-buffer " *mise-stderr*" t))
         (process
          (make-process
           :name "mise"
           :buffer stdout
           :stderr stderr
           :command command
           :connection-type 'pipe
           :noquery t
           :sentinel
           (lambda (process _event)
             (when (memq (process-status process) '(exit signal))
               (mise-cli--finish process stderr arguments parse callback))))))
    (set-process-query-on-exit-flag (get-buffer-process stderr) nil)
    process))

(defun mise-cli--finish (process stderr arguments parse callback)
  "Deliver the outcome of mise PROCESS run with ARGUMENTS to CALLBACK.
STDERR is the buffer of its error output, PARSE turns standard output
into the delivered value."
  (let ((stdout (process-buffer process))
        (exit-code (process-exit-status process)))
    (unwind-protect
        (funcall
         callback
         (if (and (eq (process-status process) 'exit) (zerop exit-code))
             (condition-case condition
                 (cons 'ok (funcall parse (mise-cli--text stdout)))
               (mise-parse-error (cons 'error condition)))
           (cons 'error (mise-environment-classify-failure
                         (string-join arguments " ") exit-code
                         (mise-cli--drain stderr)))))
      (process-put process 'mise-cli-delivered t)
      (mise-cli--kill stdout)
      (mise-cli--kill stderr))))

(defun mise-cli--text (buffer)
  "Return the text of BUFFER."
  (with-current-buffer buffer
    (buffer-substring-no-properties (point-min) (point-max))))

(defun mise-cli--drain (buffer)
  "Return the text of BUFFER once its stderr pipe delivered all output."
  (when-let* ((pipe (get-buffer-process buffer)))
    (while (and (process-live-p pipe)
                (accept-process-output pipe 0.05 nil t))))
  (mise-cli--text buffer))

(defun mise-cli--kill (buffer)
  "Kill BUFFER and any pipe feeding it."
  (when (buffer-live-p buffer)
    (let ((kill-buffer-query-functions nil))
      (kill-buffer buffer))))

(defun mise-cli-wait (processes timeout)
  "Wait up to TIMEOUT seconds until PROCESSES delivered their outcome.
Return non-nil when all did."
  (let ((deadline (time-add nil timeout)))
    (while (and (not (mise-cli--delivered-p processes))
                (time-less-p nil deadline))
      (accept-process-output nil 0.01))
    (mise-cli--delivered-p processes)))

(defun mise-cli--delivered-p (processes)
  "Return non-nil when every one of PROCESSES delivered its outcome."
  (seq-every-p (lambda (process) (process-get process 'mise-cli-delivered))
               processes))

(defun mise-cli-trust (executable directory)
  "Have mise EXECUTABLE trust the config of DIRECTORY.
Signal `mise-command-error' when mise refuses."
  (let ((default-directory (file-name-as-directory directory))
        (process-environment (default-value 'process-environment))
        (exec-path (default-value 'exec-path)))
    (with-temp-buffer
      (let ((exit-code (call-process executable nil t nil
                                     "--cd" directory "trust" "--quiet")))
        (unless (eq exit-code 0)
          (signal 'mise-command-error
                  (list "trust" exit-code (buffer-string))))))))

(provide 'mise-cli)

;;; mise-cli.el ends here
