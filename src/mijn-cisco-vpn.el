;;; mijn-cisco-vpn.el --- Cisco Secure Client commands -*- lexical-binding: t; -*-

(require 'comint)
(require 'subr-x)

(defcustom mijn-cisco-vpn-program "/opt/cisco/secureclient/bin/vpn"
  "Path to the Cisco Secure Client VPN command."
  :type 'file
  :group 'external)

(defun mijn-cisco-vpn--hosts ()
  "Return the host names saved in Cisco Secure Client."
  (with-temp-buffer
    (when (zerop (call-process mijn-cisco-vpn-program nil t nil "hosts"))
      (goto-char (point-min))
      (let (hosts)
        (while (re-search-forward "^[[:space:]]*>[[:space:]]*\\(.+\\)$" nil t)
          (push (string-trim (match-string 1)) hosts))
        (nreverse hosts)))))

(defun mijn-cisco-vpn--state ()
  "Return the Cisco Secure Client connection state, or nil when unknown."
  (with-temp-buffer
    (when (zerop (call-process mijn-cisco-vpn-program nil t nil "state"))
      (goto-char (point-min))
      (let (state)
        (while (re-search-forward "^[[:space:]]*>>[[:space:]]*state:[[:space:]]*\\(.+\\)$" nil t)
          (setq state (string-trim (match-string 1))))
        state))))

(defun mijn-cisco-vpn-connected-p ()
  "Return non-nil when Cisco Secure Client reports an established tunnel."
  (equal "Connected" (mijn-cisco-vpn--state)))

(defun mijn-cisco-vpn--ensure-program ()
  (unless (file-executable-p mijn-cisco-vpn-program)
    (user-error "Cisco Secure Client CLI not found: %s" mijn-cisco-vpn-program)))

(defun mijn-cisco-vpn-disconnect ()
  "Disconnect Cisco Secure Client and verify that the tunnel is down."
  (interactive)
  (mijn-cisco-vpn--ensure-program)
  (let* ((default-directory (expand-file-name "~/"))
         (status (call-process mijn-cisco-vpn-program nil nil nil "disconnect"))
         (state (mijn-cisco-vpn--state))
         (retries 5))
    (while (and (> retries 0) (equal state "Disconnecting"))
      (sleep-for 0.2)
      (setq retries (1- retries)
            state (mijn-cisco-vpn--state)))
    (unless (equal state "Disconnected")
      (user-error "Cisco VPN disconnect returned %s, state is %s"
                  status (or state "unknown")))))

(defun mijn-cisco-vpn--read-host ()
  "Prompt for one of the hosts saved in Cisco Secure Client."
  (mijn-cisco-vpn--ensure-program)
  (completing-read "Cisco VPN host: " (mijn-cisco-vpn--hosts) nil t))

(defun mijn-cisco-vpn-connect (host &optional setup)
  "Connect to Cisco VPN HOST in a Comint buffer.
By default, Comint prompts for the password when Cisco requests it.
When SETUP is non-nil, call it in the Comint buffer before starting the process.
Return the process buffer."
  (interactive (list (mijn-cisco-vpn--read-host)))
  (mijn-cisco-vpn--ensure-program)
  (when (string-empty-p host)
    (user-error "Cisco VPN host is required"))
  (let ((buffer (get-buffer-create "*Cisco VPN*")))
    (when (process-live-p (get-buffer-process buffer))
      (user-error "A Cisco VPN command is already running"))
    (with-current-buffer buffer
      (comint-mode)
      (kill-local-variable 'comint-output-filter-functions)
      (when setup
        (funcall setup)))
    (let ((default-directory (expand-file-name "~/")))
      (make-comint-in-buffer "Cisco VPN" buffer mijn-cisco-vpn-program nil
                             "connect" host))
    (pop-to-buffer buffer)
    buffer))

(provide 'mijn-cisco-vpn)
;;; mijn-cisco-vpn.el ends here
