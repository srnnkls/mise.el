;;; mise-test.el --- Tests for mise-mode against a fake mise  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'mise)

(defconst mise-test--fake-mise
  "#!/bin/sh
dir=$2
shift 2
case \"$1\" in
  env)
    if [ -e \"$dir/untrusted\" ]; then
      echo \"mise ERROR Config files in $dir/mise.toml are not trusted.\" >&2
      exit 1
    fi
    cat \"$dir/env.json\" ;;
  config) printf '[{\"path\":\"%s/mise.toml\"}]' \"$dir\" ;;
  trust) rm -f \"$dir/untrusted\"; touch \"$MISE_TEST_ROOT/state/trusted-configs\" ;;
  *) exit 2 ;;
esac
"
  "A mise that answers from files in the directory it is pointed at.")

(defun mise-test--write (file text)
  "Write TEXT to FILE."
  (with-temp-file file (insert text)))

(defun mise-test--wait-until (predicate)
  "Pump events until PREDICATE returns non-nil, failing after five seconds."
  (let ((deadline (time-add nil 5)))
    (while (and (not (funcall predicate)) (time-less-p nil deadline))
      (read-event nil nil 0.02))
    (should (funcall predicate))))

(defmacro mise-test--with-project (bindings &rest body)
  "Run BODY with a fake mise and a project directory.
BINDINGS names the project directory and the fake mise root."
  (declare (indent 1))
  (let ((project (nth 0 bindings)) (root (nth 1 bindings)))
    `(let* ((,root (file-name-as-directory (make-temp-file "mise-test" t)))
            (,project (directory-file-name (file-name-concat ,root "ledger")))
            (mise-executable (file-name-concat ,root "mise"))
            (mise-check-delay 0.05)
            (mise-environment-changed-hook nil)
            (process-environment
             (append (list (concat "MISE_TEST_ROOT=" ,root)
                           (concat "MISE_CONFIG_DIR=" ,root "config")
                           (concat "MISE_DATA_DIR=" ,root "data")
                           (concat "MISE_STATE_DIR=" ,root "state"))
                     process-environment))
            (warning-minimum-log-level :emergency)
            (inhibit-message t))
       (setq-default process-environment process-environment)
       (dolist (directory '("config" "data" "state/trusted-configs" "ledger"))
         (make-directory (file-name-concat ,root directory) t))
       (mise-test--write mise-executable mise-test--fake-mise)
       (set-file-modes mise-executable #o755)
       (mise-test--write (file-name-concat ,project "mise.toml") "")
       (mise-test--write (file-name-concat ,project "env.json")
                         "{\"LEDGER_ENV\":\"dev\",\"PATH\":\"/opt/zig/bin:/usr/bin\"}")
       (unwind-protect
           (progn ,@body)
         (dolist (buffer (buffer-list))
           (when (buffer-local-value 'mise-mode buffer)
             (with-current-buffer buffer (mise-mode -1))))
         (when mise--session (mise--session-stop mise--session))
         (delete-directory ,root t)))))

(defun mise-test--buffer-in (directory)
  "Return a new buffer whose default directory is DIRECTORY."
  (let ((buffer (generate-new-buffer "ledger.zig")))
    (with-current-buffer buffer
      (setq default-directory (file-name-as-directory directory)))
    buffer))

(ert-deftest mise-mode-applies-environment-on-enable ()
  (mise-test--with-project (project _root)
    (with-current-buffer (mise-test--buffer-in project)
      (mise-mode)
      (should (equal (getenv "LEDGER_ENV") "dev"))
      (should (equal (car exec-path) "/opt/zig/bin"))
      (should (eq mise--status 'local))
      (mise-mode -1)
      (should-not (getenv "LEDGER_ENV")))))

(ert-deftest mise-mode-follows-config-changes ()
  (mise-test--with-project (project _root)
    (with-current-buffer (mise-test--buffer-in project)
      (let ((changes 0))
        (mise-mode)
        (add-hook 'mise-environment-changed-hook (lambda () (cl-incf changes)) nil t)
        (mise-test--write (file-name-concat project "env.json")
                          "{\"LEDGER_ENV\":\"prod\"}")
        (mise-test--write (file-name-concat project "mise.toml") "[env]\n")
        (mise-test--wait-until (lambda () (equal (getenv "LEDGER_ENV") "prod")))
        (should (= changes 1))))))

(ert-deftest mise-mode-follows-installs ()
  (mise-test--with-project (project root)
    (with-current-buffer (mise-test--buffer-in project)
      (mise-mode)
      (mise-test--write (file-name-concat project "env.json")
                        "{\"PATH\":\"/opt/zig-0.16/bin:/usr/bin\"}")
      (set-file-times (file-name-concat root "data") (time-add nil 2))
      (mise-test--wait-until (lambda () (equal (car exec-path) "/opt/zig-0.16/bin"))))))

(ert-deftest mise-mode-reports-untrusted-until-trusted ()
  (mise-test--with-project (project _root)
    (mise-test--write (file-name-concat project "untrusted") "")
    (with-current-buffer (mise-test--buffer-in project)
      (mise-mode)
      (should (eq mise--status 'untrusted))
      (should-not (getenv "LEDGER_ENV"))
      (mise-trust project)
      (mise-test--wait-until (lambda () (eq mise--status 'local)))
      (should (equal (getenv "LEDGER_ENV") "dev")))))

(defun mise-test--untrusted-selected-buffer (project)
  "Return a `mise-mode' buffer of untrusted PROJECT shown in the selected window."
  (mise-test--write (file-name-concat project "untrusted") "")
  (let ((buffer (mise-test--buffer-in project)))
    (set-window-buffer (selected-window) buffer)
    (with-current-buffer buffer (mise-mode))
    buffer))

(ert-deftest mise-offer-trust-trusts-on-yes-and-asks-once ()
  (mise-test--with-project (project _root)
    (let ((buffer (mise-test--untrusted-selected-buffer project))
          (questions 0))
      (cl-letf (((symbol-function 'mise--may-ask-p) #'always)
                ((symbol-function 'y-or-n-p) (lambda (_) (cl-incf questions) t)))
        (mise--offer-trust mise--session)
        (mise-test--wait-until
         (lambda () (eq (buffer-local-value 'mise--status buffer) 'local)))
        (mise--offer-trust mise--session))
      (should (= questions 1)))))

(ert-deftest mise-offer-trust-respects-no ()
  (mise-test--with-project (project _root)
    (let ((buffer (mise-test--untrusted-selected-buffer project))
          (questions 0))
      (cl-letf (((symbol-function 'mise--may-ask-p) #'always)
                ((symbol-function 'y-or-n-p) (lambda (_) (cl-incf questions) nil)))
        (mise--offer-trust mise--session)
        (mise--offer-trust mise--session))
      (should (= questions 1))
      (should (eq (buffer-local-value 'mise--status buffer) 'untrusted)))))

(ert-deftest mise-offer-trust-waits-while-asking-would-interrupt ()
  (mise-test--with-project (project _root)
    (mise-test--untrusted-selected-buffer project)
    (let ((questions 0))
      (cl-letf (((symbol-function 'mise--may-ask-p) #'ignore)
                ((symbol-function 'y-or-n-p) (lambda (_) (cl-incf questions) t)))
        (mise--offer-trust mise--session))
      (should (= questions 0))
      (should (timerp (mise--session-trust-timer mise--session))))))

(ert-deftest mise-mode-shares-one-resolution-per-directory ()
  (mise-test--with-project (project _root)
    (let ((first (mise-test--buffer-in project))
          (second (mise-test--buffer-in project)))
      (with-current-buffer first (mise-mode))
      (with-current-buffer second (mise-mode))
      (should (= (hash-table-count (mise--session-environments mise--session)) 1))
      (should (equal (buffer-local-value 'process-environment first)
                     (buffer-local-value 'process-environment second))))))

(ert-deftest mise-mode-releases-session-with-last-buffer ()
  (mise-test--with-project (project _root)
    (with-current-buffer (mise-test--buffer-in project)
      (mise-mode)
      (let ((session mise--session))
        (should (> (hash-table-count (mise--session-watches session)) 0))
        (mise-mode -1)
        (mise-test--wait-until (lambda () (null mise--session)))
        (should (zerop (hash-table-count (mise--session-watches session))))
        (should-not (memq #'mise--schedule-check window-buffer-change-functions))
        (should-not (advice-member-p #'mise-propagate-env 'shell-command-to-string))))))

(provide 'mise-test)

;;; mise-test.el ends here
