;;; -*- lexical-binding: t -*-
(let ((mail-file (expand-file-name "mail.el" user-emacs-directory)))
  (if (file-exists-p mail-file)
      (load-file mail-file)
    (message "Can't load mail.el")))

(use-package ebdb
  :straight t
  :init
  (my-leader-def
    "aC" (my/command-in-persp "EBDB" "EBDB" 0 (ebdb-display-all-records)))
  (my/persp-add-rule
    ebdb-mode 0 "EBDB")
  :commands (ebdb-open)
  :config
  (require 'ebdb-notmuch)
  (require 'ebdb-message)

  (remove-hook 'notmuch-mua-send-hook #'ebdb-message-auto-update)

  (setq ebdb-sources
        (list (expand-file-name "ebdb/contacts.ebbb" org-directory)))
  (setq ebdb-permanent-ignores-file
        (expand-file-name "ebdb/ignored-mails" org-directory))
  (setq ebdb-record-self "42fdc92c-decf-4da6-8e3b-2c2ff907a849")
  (setq ebdb-save-on-exit t)

  ;; Completion
  (setq ebdb-complete-mail 'capf)

  (add-to-list 'completion-category-overrides
               '(ebdb-contact (styles orderless substring basic)))
  (remove-hook 'notmuch-message-mode-hook #'ebdb-insinuate-notmuch-message))

(with-eval-after-load 'ebdb
  (general-define-key
   :states '(normal)
   :keymaps '(ebdb-mode-map)

   ;; Records
   "c" #'ebdb-create-record
   "C" #'ebdb-create-record-extended
   "i" #'ebdb-insert-field
   "e" #'ebdb-edit-field
   "E" #'ebdb-edit-field-customize
   "t" #'ebdb-toggle-records-format
   "T" #'ebdb-toggle-all-records-format
   ";" #'ebdb-edit-foo
   "dd" #'ebdb-delete-field-or-record
   "RET" #'ebdb-record-action
   "m" #'ebdb-toggle-record-mark
   "U" #'ebdb-unmark-all-records

   ;; Nav
   "J" #'ebdb-next-record
   "K" #'ebdb-prev-record

   ;; Database
   "gr" #'ebdb-reload-database
   "gs" #'ebdb-save-ebdb
   "gd" #'ebdb-disable-database

   ;; Search
   "//" #'ebdb
   "/n" #'ebdb-search-name
   "/a" #'ebdb-search-address
   "/m" #'ebdb-search-mail
   "/t" #'ebdb-search-tags
   "/x" #'ebdb-search-user-fields

   ;; Misc
   "q" #'quit-window)

  (with-eval-after-load 'notmuch-show
    (general-define-key
     :states '(normal)
     :keymaps '(notmuch-show-mode-map)
     ";:" #'ebdb-mua-update-records
     ";;" #'ebdb-mua-display-records
     ";\"" #'ebdb-mua-in-ebdb-buffer)))

(defun my/ebdb-clean-given-names (db)
  "Remove text properties from primary given names in EBDB file DB.
Confirm the number of affected contacts and back up the file before
saving.  Keep the original name characters, UUIDs and record timestamps."
  (interactive (list (ebdb-prompt-for-db nil t)))
  (unless (object-of-class-p db 'ebdb-db-file)
    (user-error "Select a file-backed EBDB database"))
  (let ((file (slot-value db 'file))
        changes)
    (dolist (record (slot-value db 'records))
      (when-let* ((name (ebdb-record-field record 'name))
                  ((object-of-class-p name 'ebdb-field-name-complex))
                  (given (slot-value name 'given-names))
                  (plain (mapcar #'substring-no-properties given)))
        (unless (equal-including-properties given plain)
          (push (cons name plain) changes))))
    (cond
     ((null changes)
      (message "All given names are already plain strings"))
     ((ebdb-db-dirty db)
      (user-error "Save pending edits with M-x ebdb-save-ebdb first"))
     ((yes-or-no-p
       (format "Back up %s and clean given names for %d contact%s? "
               file (length changes) (if (cdr changes) "s" "")))
      (ebdb-db-editable db)
      (let ((backup (make-temp-file (concat file ".before-cleanup-") nil ".bak")))
        (copy-file file backup t)
        (set-file-modes backup #o600)
        ;; Edit only the stored strings.  Re-parsing the full name could
        ;; change its components and mark the contact as recently edited.
        (dolist (change changes)
          (setf (slot-value (car change) 'given-names) (cdr change)))
        (setf (slot-value db 'dirty) t)
        (ebdb-db-save db)
        (message "Cleaned %d contact%s.  Backup saved to %s"
                 (length changes) (if (cdr changes) "s" "") backup))))))

(setq ebdb-message-auto-update-p 'query)

(setq ebdb-create-update-roles nil)

(setq ebdb-message-all-addresses t)

(provide 'sqrt-mail)
