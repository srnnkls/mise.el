;;; mise-environment-test.el --- Tests for mise-environment  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'mise-environment)

(defconst mise-environment-test--directories
  (mise-directories--create :config "/home/ada/.config/mise"
                            :data "/home/ada/.local/share/mise"
                            :state "/home/ada/.local/state/mise"))

(defun mise-environment-test--environment (&rest slots)
  "Return an environment of /srv/ledger with SLOTS overriding defaults."
  (mise-environment-create
   "/srv/ledger"
   (plist-get slots :variables)
   (plist-get slots :configs)
   (plist-get slots :watched)
   (plist-get slots :stamp)
   (plist-get slots :failure)))

(ert-deftest mise-environment-parse-variables-reads-string-pairs ()
  (should (equal (mise-environment-parse-variables
                  "{\"PATH\":\"/opt/zig/bin:/usr/bin\",\"LEDGER_ENV\":\"dev\"}")
                 '(("PATH" . "/opt/zig/bin:/usr/bin") ("LEDGER_ENV" . "dev"))))
  (should (equal (mise-environment-parse-variables "{}") nil)))

(ert-deftest mise-environment-parse-variables-rejects-malformed-output ()
  (dolist (json '("not json" "[1,2]" "{\"PORT\":8080}" "{\"A\":null}"))
    (should-error (mise-environment-parse-variables json)
                  :type 'mise-parse-error)))

(ert-deftest mise-environment-parse-configs-reads-paths ()
  (should (equal (mise-environment-parse-configs
                  "[{\"path\":\"/srv/ledger/mise.toml\",\"tools\":[\"zig\"]},
                    {\"path\":\"/home/ada/.config/mise/config.toml\",\"tools\":[]}]")
                 '("/srv/ledger/mise.toml" "/home/ada/.config/mise/config.toml")))
  (should (equal (mise-environment-parse-configs "[]") nil)))

(ert-deftest mise-environment-parse-configs-rejects-entries-without-path ()
  (should-error (mise-environment-parse-configs "[{\"tools\":[]}]")
                :type 'mise-parse-error)
  (should-error (mise-environment-parse-configs "{\"path\":\"/x\"}")
                :type 'mise-parse-error))

(ert-deftest mise-environment-directories-follows-mise-resolution ()
  (pcase-dolist (`(,entries ,data ,state ,config)
                 '((nil "/home/ada/.local/share/mise" "/home/ada/.local/state/mise"
                        "/home/ada/.config/mise")
                   (("XDG_DATA_HOME=/xdg/data" "XDG_STATE_HOME=" "XDG_CONFIG_HOME=/xdg/config")
                    "/xdg/data/mise" "/home/ada/.local/state/mise" "/xdg/config/mise")
                   (("MISE_DATA_DIR=/m/data" "XDG_DATA_HOME=/xdg/data"
                     "MISE_STATE_DIR=/m/state" "MISE_CONFIG_DIR=/m/config")
                    "/m/data" "/m/state" "/m/config")))
    (let ((directories (mise-environment-directories entries "/home/ada")))
      (should (equal (mise-directories-data directories) data))
      (should (equal (mise-directories-state directories) state))
      (should (equal (mise-directories-config directories) config)))))

(ert-deftest mise-environment-classify-failure-detects-untrust ()
  (should (eq (car (mise-environment-classify-failure
                    "env --json" 1
                    "mise ERROR Config files in /srv/ledger/mise.toml are not trusted.\n"))
              'mise-untrusted))
  (should (equal (mise-environment-classify-failure "env --json" 2 "boom")
                 '(mise-command-error "env --json" 2 "boom"))))

(ert-deftest mise-environment-watched-files-follows-hook-env ()
  (should (equal (mise-environment-watched-files
                  '("/srv/ledger/mise.toml" "/srv/ledger/mise.toml")
                  mise-environment-test--directories)
                 '("/srv/ledger/mise.toml"
                   "/home/ada/.local/share/mise"
                   "/home/ada/.local/state/mise/trusted-configs"))))

(ert-deftest mise-environment-stale-p-compares-stamps ()
  (let ((environment (mise-environment-test--environment
                      :watched '("/srv/ledger/mise.toml") :stamp '((26900 100)))))
    (should-not (mise-environment-stale-p environment '((26900 100))))
    (should (mise-environment-stale-p environment '((26900 101))))
    (should (mise-environment-stale-p environment '(nil)))))

(ert-deftest mise-environment-modified-since-p-ignores-missing-files ()
  (should (mise-environment-modified-since-p '(nil (26900 200)) '(26900 200)))
  (should-not (mise-environment-modified-since-p '(nil (26900 199)) '(26900 200)))
  (should-not (mise-environment-modified-since-p nil '(26900 200))))

(ert-deftest mise-environment-scope-distinguishes-configs-and-failures ()
  (let ((global "/home/ada/.config/mise/config.toml")
        (local "/srv/ledger/mise.toml"))
    (pcase-dolist (`(,slots ,scope)
                   `((nil none)
                     ((:configs (,global)) global)
                     ((:configs (,local ,global)) local)
                     ((:failure (mise-untrusted "env --json" "")) untrusted)
                     ((:failure (mise-command-error "env --json" 1 "")) error)))
      (should (eq (mise-environment-scope
                   (apply #'mise-environment-test--environment slots)
                   mise-environment-test--directories)
                  scope)))))

(ert-deftest mise-environment-process-environment-shadows-base ()
  (let ((environment (mise-environment-test--environment
                      :variables '(("PATH" . "/opt/zig/bin:/usr/bin")))))
    (should (equal (mise-environment-process-environment
                    environment '("PATH=/usr/bin" "HOME=/home/ada"))
                   '("PATH=/opt/zig/bin:/usr/bin" "PATH=/usr/bin" "HOME=/home/ada")))))

(ert-deftest mise-environment-exec-path-ends-with-exec-directory ()
  (should (equal (mise-environment-exec-path
                  '("PATH=/opt/zig/bin/:/usr/bin" "PATH=/stale") "/emacs/libexec/")
                 '("/opt/zig/bin" "/usr/bin" "/emacs/libexec/"))))

(ert-deftest mise-environment-fail-keeps-variables ()
  (let* ((environment (mise-environment-test--environment
                       :variables '(("LEDGER_ENV" . "dev"))
                       :configs '("/srv/ledger/mise.toml")))
         (failed (mise-environment-fail environment '(mise-command-error "env" 1 "")
                                        '("/srv/ledger/mise.toml") '((26900 5)))))
    (should (equal (mise-environment-variables failed) '(("LEDGER_ENV" . "dev"))))
    (should (equal (mise-environment-stamp failed) '((26900 5))))
    (should (mise-environment-failure failed))))

(ert-deftest mise-environment-create-enforces-invariants ()
  (should-error (mise-environment-create "relative/dir" nil nil nil nil)
                :type 'wrong-type-argument)
  (should-error (mise-environment-create "/srv/ledger" nil nil '("/a") nil)
                :type 'args-out-of-range))

(provide 'mise-environment-test)

;;; mise-environment-test.el ends here
