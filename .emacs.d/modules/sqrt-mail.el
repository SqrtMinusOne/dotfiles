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

(defun my/ebdb-merge-marked-records ()
  "Merge two marked person records, keeping the record at point."
  (interactive)
  (let* ((records (ebdb-do-records))
         (keep (ebdb-current-record))
         (drop (car (remq keep records))))
    (unless (and (= (length records) 2) (memq keep records))
      (user-error "Mark two records and put point on the one to keep"))
    (unless (and (ebdb-record-person-p keep)
                 (ebdb-record-person-p drop))
      (user-error "Only person records are supported"))
    (when (or (slot-value drop 'organizations)
              (slot-value drop 'relations)
              (gethash (ebdb-record-uuid drop) ebdb-relation-hashtable)
              (equal (ebdb-record-uuid drop) ebdb-record-self))
      (user-error "Source has roles, relations or is your self record"))
    (dolist (db (append (ebdb-record-databases keep)
                        (ebdb-record-databases drop)))
      (ebdb-db-editable db))
    ;; Build the merge plan before touching either record.
    (let ((fields (ebdb-record-current-fields keep))
          (mails (ebdb-record-mail keep nil nil t))
          (ebdb-create-update-roles nil)
          plan)
      (cl-labels
          ((add (slot field &optional old)
             (push (list slot field old) plan)
             (push (cons slot field) fields)))
        (dolist (entry (ebdb-record-current-fields drop))
          (let* ((slot (car entry))
                 (field (cdr entry))
                 (same-slot (mapcar #'cdr
                                    (seq-filter
                                     (lambda (e) (eq (car e) slot))
                                     fields))))
            (when field
              (cond
               ((memq slot '(name aka))
                (unless (or (equal field (slot-value keep 'name))
                            (member (cons 'aka field) fields))
                  (add 'aka (clone field))))
               ((eq slot 'mail)
                (unless (seq-some
                         (lambda (m)
                           (string-equal (downcase (slot-value m 'mail))
                                         (downcase (slot-value field 'mail))))
                         mails)
                  (let ((new (clone field)))
                    (when (and (eq (slot-value new 'priority) 'primary)
                               (object-assoc 'primary 'priority mails))
                      (setf (slot-value new 'priority) 'normal))
                    (add slot new)
                    (push new mails))))
               ((member field same-slot))
               ((and (eq slot 'notes) (car same-slot))
                (let ((old (car same-slot)))
                  (add slot
                       (clone old :notes
                              (concat (ebdb-string old) "\n\n"
                                      (ebdb-string field)))
                       old)))
               ((and (object-of-class-p field 'ebdb-field-tags)
                     (seq-find (lambda (f)
                                 (object-of-class-p f 'ebdb-field-tags))
                               same-slot))
                (let ((old (seq-find
                            (lambda (f)
                              (object-of-class-p f 'ebdb-field-tags))
                            same-slot)))
                  (add slot
                       (clone old :tags
                              (seq-uniq
                               (append (slot-value old 'tags)
                                       (slot-value field 'tags))))
                       old)))
               ((and same-slot
                     (or (not (listp (slot-value keep slot)))
                         (and (object-of-class-p field 'ebdb-field-singleton)
                              (seq-some
                               (lambda (f)
                                 (object-of-class-p f (eieio-object-class field)))
                               same-slot))))
                (user-error "Conflicting field: %s" (ebdb-string field)))
               (t (add slot (clone field))))))))
      (when (yes-or-no-p (format "Merge %s INTO %s and delete source? "
                                 (ebdb-string drop) (ebdb-string keep)))
        (ebdb-with-record-edits keep
                                (dolist (edit (nreverse plan))
                                  (pcase-let ((`(,slot ,field ,old) edit))
                                    (when old
                                      (ebdb-record-delete-field keep old slot))
                                    (unless (equal field (ebdb-record-insert-field keep field slot))
                                      (error "Could not insert %s; source not deleted"
                                             (ebdb-string field)))))
                                (ebdb-delete-record drop)
                                (ebdb-redisplay-records drop 'remove t)
                                ;; Deleting the source may remove shared completion strings.
                                (dolist (mail (ebdb-record-mail keep nil nil t))
                                  (ebdb-init-field mail keep))
                                (ebdb-redisplay-records keep 'unmark t)
                                (ebdb-redisplay-records keep 'reformat t)
                                (message "Merged records; save with s"))))))

(provide 'sqrt-mail)
