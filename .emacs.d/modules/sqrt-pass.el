;;; -*- lexical-binding: t -*-
(use-package pass
  :straight t
  :commands (pass)
  :init
  (my-leader-def "ak" #'pass)
  :config
  (setq pass-show-keybindings nil))

(defun my/password-store-get (entry)
  (if-let ((res (password-store-get entry)))
      res
    (my/password-store-get entry)))

(defun my/password-store-get-field (entry field)
  (if-let* ((value (password-store-get-field entry field)))
      value
    (my/password-store-get-field entry field)))

(defun my/ssh-unlock ()
  "Unlock my SSH key using password-store."
  (interactive)
  (let ((key (expand-file-name "~/.ssh/id_ed25519"))
        (process-environment (copy-sequence process-environment)))
    (setenv "SSH_AUTH_SOCK"
            (concat (getenv "XDG_RUNTIME_DIR") "/ssh-agent.socket"))
    (setenv "SSH_ASKPASS_REQUIRE" "never")
    (if (zerop (call-process "ssh-add" nil nil nil
                             "-T" (concat key ".pub")))
        (message "SSH key is already unlocked")
      (let ((password (my/password-store-get "Software/ssh-ed25519"))
            (proc nil))
        (unwind-protect
            (progn
              (setq proc
                    (make-process
                     :name "ssh-unlock"
                     :command (list "setsid" "--wait" "ssh-add" key)
                     :connection-type 'pipe
                     :noquery t
                     :sentinel #'ignore))
              (process-send-string proc (concat password "\n"))
              (process-send-eof proc)
              (while (process-live-p proc)
                (accept-process-output proc 0.1))
              (if (zerop (process-exit-status proc))
                  (message "SSH key unlocked successfully")
                (user-error "Failed to unlock SSH key")))
          (when (and proc (process-live-p proc))
            (delete-process proc)))))))

(add-hook 'exwm-init-hook
          (lambda ()
            (run-with-idle-timer 5 nil #'my/ssh-unlock)))

(provide 'sqrt-pass)
