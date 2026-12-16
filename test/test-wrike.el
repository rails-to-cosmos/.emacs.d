;;; test-wrike.el --- Tests for Wrike commands -*- lexical-binding: t; -*-

(require 'ert)
(require 'wrike)

(ert-deftest wrike-connect-uses-configured-region-or-prompts ()
  (let ((process-environment (copy-sequence process-environment))
        (prompt-count 0))
    (cl-letf (((symbol-function 'mijn-cisco-vpn--read-host)
               (lambda () (cl-incf prompt-count) "prompted-host")))
      (setenv "WRIKE_WG_REGION" "EU")
      (should (equal "EU" (wrike-connect--read-host)))
      (should (= 0 prompt-count))
      (setenv "WRIKE_WG_REGION" "")
      (should (equal "prompted-host" (wrike-connect--read-host)))
      (setenv "WRIKE_WG_REGION" nil)
      (should (equal "prompted-host" (wrike-connect--read-host)))
      (should (= 2 prompt-count)))))

(ert-deftest wrike-connect-vpn-uses-environment-and-answers-okta-prompt ()
  (let ((process-environment (copy-sequence process-environment))
        sent)
    (setenv "WRIKE_WG_LOGIN" "env-user")
    (setenv "WRIKE_WG_PASSWORD" "env-password")
    (with-temp-buffer
      (comint-mode)
      (wrike-connect--setup-vpn-prompts)
      (should-not (memq #'comint-watch-for-password-prompt
                        comint-output-filter-functions))
      (should-not (memq t comint-output-filter-functions))
      (should (equal comint-output-filter-functions
                     (delete-dups (copy-sequence comint-output-filter-functions))))
      (cl-letf (((symbol-function 'get-buffer-process) (lambda (&optional _) 'vpn))
                ((symbol-function 'process-send-string)
                 (lambda (_process input) (push input sent)))
                ((symbol-function 'read-string) (lambda (&rest _) (error "Unexpected login prompt")))
                ((symbol-function 'read-passwd) (lambda (&rest _) (error "Unexpected password prompt"))))
        (wrike-connect--vpn-prompt-filter "User")
        (wrike-connect--vpn-prompt-filter "name: [default]\r")
        (wrike-connect--vpn-prompt-filter "Password:")
        (wrike-connect--vpn-prompt-filter
         "Enter a passcode to continue. To verify with something else enter: '1' for Okta Verify Push.\nAn")
        (wrike-connect--vpn-prompt-filter "swer: ")))
    (should (equal (nreverse sent) '("env-user\n" "env-password\n" "1\n")))))

(ert-deftest wrike-connect-vpn-prompts-for-empty-environment-values ()
  (let ((process-environment (copy-sequence process-environment))
        sent)
    (setenv "WRIKE_WG_LOGIN" "")
    (setenv "WRIKE_WG_PASSWORD" "")
    (with-temp-buffer
      (comint-mode)
      (wrike-connect--setup-vpn-prompts)
      (cl-letf (((symbol-function 'get-buffer-process) (lambda (&optional _) 'vpn))
                ((symbol-function 'process-send-string)
                 (lambda (_process input) (push input sent)))
                ((symbol-function 'read-string) (lambda (&rest _) "typed-user"))
                ((symbol-function 'read-passwd) (lambda (&rest _) "typed-password")))
        (wrike-connect--vpn-prompt-filter "Username: [default]")
        (wrike-connect--vpn-prompt-filter "Password:")
        (wrike-connect--vpn-prompt-filter "Answer:")))
    (should (equal (nreverse sent) '("typed-user\n" "typed-password\n" "1\n")))))

(ert-deftest wrike-connect-vpn-answers-live-comint-prompts ()
  (let* ((dir (make-temp-file "wrike-vpn-test-" t))
         (mijn-cisco-vpn-program (expand-file-name "fake-vpn" dir))
         (output-file (expand-file-name "answers" dir))
         (process-environment (copy-sequence process-environment))
         buffer)
    (unwind-protect
        (progn
          (with-temp-file mijn-cisco-vpn-program
            (insert "#!/bin/sh\n"
                    "printf 'Username: [default]'\n"
                    "IFS= read -r login\n"
                    "stty -echo\n"
                    "printf 'Password:'\n"
                    "IFS= read -r password\n"
                    "stty echo\n"
                    "printf '\\nAnswer:'\n"
                    "IFS= read -r answer\n"
                    "printf '%s\\n%s\\n%s\\n' \"$login\" \"$password\" \"$answer\" > \"$WRIKE_VPN_TEST_OUTPUT\"\n"))
          (set-file-modes mijn-cisco-vpn-program #o700)
          (setenv "WRIKE_WG_LOGIN" "env-user")
          (setenv "WRIKE_WG_PASSWORD" "env-password")
          (setenv "WRIKE_VPN_TEST_OUTPUT" output-file)
          (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
            (setq buffer (mijn-cisco-vpn-connect "EU" #'wrike-connect--setup-vpn-prompts)))
          (let ((process (get-buffer-process buffer))
                (deadline (+ (float-time) 5)))
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output process 0.1)))
          (should (file-exists-p output-file))
          (should (equal (with-temp-buffer
                           (insert-file-contents output-file)
                           (buffer-string))
                         "env-user\nenv-password\n1\n"))
          (with-current-buffer buffer
            (should-not (string-match-p "env-password" (buffer-string))))
          (with-temp-file mijn-cisco-vpn-program
            (insert "#!/bin/sh\nprintf 'done\\n'\n"))
          (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
            (setq buffer (mijn-cisco-vpn-connect "EU")))
          (with-current-buffer buffer
            (should-not (memq #'wrike-connect--vpn-prompt-filter
                              comint-output-filter-functions))))
      (when (buffer-live-p buffer)
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil)
          (when (process-live-p process)
            (delete-process process)))
        (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest wrike-token-refresh-env-preserves-other-lines ()
  (let* ((dir (make-temp-file "wrike-token-test-" t))
         (file (expand-file-name ".env" dir))
         (updates (make-hash-table :test 'equal))
         (value (concat "one'" "$` two")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "# Keep this comment\nOTHER=untouched\nWRIKE_PAT=old\n"))
          (puthash "WRIKE_PAT" (wrike-token-refresh--quote value) updates)
          (puthash "ANTHROPIC_AUTH_TOKEN" "${AI_PROXY_ACCESS_TOKEN}" updates)
          (wrike-token-refresh--update-env file updates)
          (let ((contents (with-temp-buffer
                            (insert-file-contents file) (buffer-string))))
            (should (string-match-p "# Keep this comment\nOTHER=untouched" contents))
            (should (= 1 (with-temp-buffer
                           (insert contents)
                           (how-many "^WRIKE_PAT=" (point-min) (point-max)))))
            (should (string-match-p
                     (regexp-quote "ANTHROPIC_AUTH_TOKEN=${AI_PROXY_ACCESS_TOKEN}")
                     contents)))
          (should (equal value (gethash "WRIKE_PAT" (wrike-token-refresh--read-env file))))
          (when (executable-find "zsh")
            (with-temp-buffer
              (should (= 0 (call-process "zsh" nil t nil "-c"
                                         (concat "source " (shell-quote-argument file)
                                                 "; print -r -- $WRIKE_PAT"))))
              (should (equal (concat value "\n") (buffer-string)))))
          (should (= #o600 (file-modes file))))
      (delete-directory dir t))))

(ert-deftest wrike-token-refresh-jwt-expiry ()
  (let* ((payload (base64-encode-string "{\"iat\":100,\"exp\":200}" t))
         (token (concat "header." payload ".signature"))
         (state (make-hash-table :test 'equal)))
    (should (equal '(100 . 200) (wrike-token-refresh--jwt-claims token)))
    (wrike-token-refresh--record state "ai-proxy" token)
    (should (= 200 (gethash "expiresAt"
                            (gethash "ai-proxy" (gethash "tokens" state)))))))

;; (ert-deftest wrike-token-refresh-status-with-no-state ()
;;   (should (equal "no record"
;;                  (wrike-token-refresh--status (car wrike-token-refresh--tokens)
;;                                               (make-hash-table :test 'equal)))))

(ert-deftest wrike-token-refresh-json-roundtrip ()
  (let* ((dir (make-temp-file "wrike-token-test-" t))
         (file (expand-file-name "config.json" dir))
         (config (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (puthash "profile" "both" config)
          (wrike-token-refresh--save-json file config)
          (should (equal "both" (gethash "profile" (wrike-token-refresh--json-file file))))
          (should (= #o600 (file-modes file))))
      (delete-directory dir t))))

(ert-deftest wrike-token-refresh-interactive-flow ()
  (let* ((dir (make-temp-file "wrike-token-test-" t))
         (wrike-token-refresh-config-file (expand-file-name "config.json" dir))
         (wrike-token-refresh-state-file (expand-file-name "state.json" dir))
         (wrike-token-refresh-default-env-file (expand-file-name ".env" dir))
         (config (make-hash-table :test 'equal))
         (answers '("proxy-example" "wrike-example\n" "glpat-example"))
         (emacs-values nil))
    (unwind-protect
        (progn
          (puthash "profile" "gui" config)
          (wrike-token-refresh--save-json wrike-token-refresh-config-file config)
          (cl-letf (((symbol-function 'wrike-token-refresh--show-token) #'ignore)
                    ((symbol-function 'wrike-token-refresh--gui-env) #'ignore)
                    ((symbol-function 'wrike-token-refresh--offer-restart) #'ignore)
                    ((symbol-function 'y-or-n-p)
                     (lambda (prompt) (string-prefix-p "Write " prompt)))
                    ((symbol-function 'read-passwd)
                     (lambda (&rest _) (prog1 (car answers) (setq answers (cdr answers)))))
                    ((symbol-function 'setenv)
                     (lambda (key value &rest _) (push (cons key value) emacs-values))))
            (wrike-token-refresh))
          (let ((env (wrike-token-refresh--read-env wrike-token-refresh-default-env-file))
                (state (wrike-token-refresh--json-file wrike-token-refresh-state-file)))
            (should (equal "proxy-example" (gethash "AI_PROXY_ACCESS_TOKEN" env)))
            (should (equal "wrike-example" (gethash "WRIKE_PAT" env)))
            (should (equal "glpat-example" (gethash "GITLAB_PERSONAL_ACCESS_TOKEN" env)))
            (should (equal "proxy-example" (cdr (assoc "ANTHROPIC_AUTH_TOKEN" emacs-values))))
            (should (equal "wrike-example" (cdr (assoc "WRIKE_PAT" emacs-values))))
            (should (gethash "ai-proxy" (gethash "tokens" state)))))
      (delete-directory dir t))))

(provide 'test-wrike)
;;; test-wrike.el ends here
