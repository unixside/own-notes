;;; own-notes.el --- System for write notes -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(require 'org)
(require 'org-id)

(defgroup own-notes nil
  "My own system for writing notes."
  :group 'convenience
  :package-version '(own-notes . "0.0.1")
  :tag "Own Notes")

(defconst own-notes--history-file "~/.emacs.d/own-notes-history"
  "File path where completion history is persisted.")
(defconst own-notes-extension "org" "Extension for notes.")

(defcustom own-notes-directory
  (expand-file-name "~/.emacs.d/own-notes/")
  "Default directory path for own-notes."
  :type 'path
  :initialize #'custom-initialize-default
  :set (lambda (symbol value)
         (set-default-toplevel-value symbol (expand-file-name value)))
  :group 'own-notes)

(defvar own-notes--title-completions '())
(defvar own-notes--tags-completions '())
(defvar own-notes--files-completions '())

(defun own-notes--non-hidden-dir-p (dir)
  "Return non-nil if DIR is not a hidden directory."
  (not (string-prefix-p "." (file-name-nondirectory (directory-file-name dir)))))

(defun own-notes--get-all-notes ()
  "Return all Org note files under `own-notes-directory'."
  (directory-files-recursively
   own-notes-directory "\\.org$" nil #'own-notes--non-hidden-dir-p))

(defun own-notes--get-subdirectories ()
  "Return subdirectories under `own-notes-directory' as relative paths."
  (let ((entries (directory-files-recursively
                  own-notes-directory "" t #'own-notes--non-hidden-dir-p)))
    (sort
     (delq nil
           (mapcar (lambda (entry)
                     (when (and (file-directory-p entry)
                                (own-notes--non-hidden-dir-p entry))
                       (file-name-as-directory
                        (file-relative-name entry own-notes-directory))))
                   entries))
     #'string<)))

(defun own-notes--get-properties-from-note (filename properties)
  "Return an alist of PROPERTIES collected from Org note FILENAME."
  (with-current-buffer (find-file-noselect filename)
    (mapcar (lambda (entry)
              (cons (car entry)
                    (when (cadr entry)
                      (substring-no-properties (cadr entry)))))
            (org-collect-keywords (mapcar #'upcase properties)))))

(defun own-notes--update-list-completion (completions value)
  "Save non-nil VALUE into list symbol COMPLETIONS."
  (when value
    (add-to-list completions value t 'equal)))

(defun own-notes--update-tags-completions (tags)
  "Insert colon-separated TAGS into `own-notes--tags-completions'."
  (dolist (tag (string-split tags ":" t))
    (own-notes--update-list-completion 'own-notes--tags-completions tag)))

(defun own-notes-search-and-load-completions ()
  "Scan `own-notes-directory' and populate empty completion lists."
  (interactive)
  (let* ((need-files (seq-empty-p own-notes--files-completions))
         (need-titles (seq-empty-p own-notes--title-completions))
         (need-tags (seq-empty-p own-notes--tags-completions))
         (props (delq nil (list (when need-titles "TITLE")
                                (when need-tags "FILETAGS")))))
    (when (or need-files props)
      (dolist (file (own-notes--get-all-notes))
        (when need-files
          (own-notes--update-list-completion
           'own-notes--files-completions file))
        (when props
          (let ((collected (own-notes--get-properties-from-note file props)))
            (when-let* ((title (cdr (assoc "TITLE" collected))))
              (own-notes--update-list-completion
               'own-notes--title-completions title))
            (when-let* ((tags (cdr (assoc "FILETAGS" collected))))
              (own-notes--update-tags-completions tags))))))))

(defun own-notes--write-list-completions (completions)
  "Insert a `setq' form serializing list symbol COMPLETIONS."
  (let ((value (symbol-value completions)))
    (insert (format "\n(setq %S '(" completions))
    (dolist (e value)
      (insert (format "\n        %S" e)))
    (insert "\n        ))")))

(defun own-notes--save-history-completions ()
  "Persist completion lists to `own-notes--history-file'."
  (condition-case err
      (with-temp-buffer
        (insert ";; own-notes --- Summary -*- lexical-binding: t -*-")
        (dolist (var '(own-notes--files-completions
                       own-notes--title-completions
                       own-notes--tags-completions))
          (own-notes--write-list-completions var))
        (write-region (point-min) (point-max)
                      own-notes--history-file
                      nil 'silent nil nil))
    (error
     (warn "Save completions: %s" (error-message-string err)))))

(defun own-notes--load-history-completions ()
  "Load saved completion lists from `own-notes--history-file'."
  (when (file-exists-p own-notes--history-file)
    (load own-notes--history-file 'noerror 'nomessage)))

(defun own-notes--get-title (&optional prompt)
  "Prompt for a title with PROMPT and record it in completions."
  (let ((title (completing-read (or prompt "title: ")
                                own-notes--title-completions nil nil)))
    (own-notes--update-list-completion 'own-notes--title-completions title)
    title))

(defun own-notes--get-tags ()
  "Prompt for tags and record them in `own-notes--tags-completions'."
  (let ((tags (completing-read-multiple
               "tags: " own-notes--tags-completions nil nil)))
    (dolist (tag tags)
      (own-notes--update-list-completion 'own-notes--tags-completions tag))
    tags))

(defun own-notes--processing-tags (tags)
  "Format TAGS list as an Org FILETAGS string."
  (if tags
      (format ":%s:" (string-join (mapcar #'string-trim tags) ":"))
    ""))

(defun own-notes--format-new-note (filename title tags)
  "Create FILENAME populated with header for TITLE and TAGS."
  (let ((date (format-time-string "[%Y-%m-%d %A %H:%M]"))
        (uuid (org-id-new "note")))
    (with-current-buffer (find-file-noselect filename)
      (insert (format "#+title: %s\n#+filetags: %s\n#+date: %s\n#+idendifier: %s\n"
                      title tags date uuid))
      (save-buffer))))

(defun own-notes-create-new (filename)
  "Prompt for metadata and create a new note at FILENAME."
  (let ((title (own-notes--get-title))
        (tags (own-notes--processing-tags (own-notes--get-tags))))
    (own-notes--format-new-note filename title tags)))

(defun own-notes--format-filename (filename)
  "Expand FILENAME and append `own-notes-extension' if missing."
  (let ((filename (expand-file-name filename)))
    (if (file-name-extension filename)
        filename
      (concat filename "." own-notes-extension))))

(defun own-notes--path-candidates ()
  "Return relative note and subdirectory completion candidates."
  (let* ((dirs (own-notes--get-subdirectories))
         (files (mapcar (lambda (file)
                          (file-relative-name file own-notes-directory))
                        (or own-notes--files-completions
                            (own-notes--get-all-notes)))))
    (delete-dups (append dirs (sort files #'string<)))))

(defun own-notes--get-filename (&optional initial)
  "Prompt for a note path with optional INITIAL input."
  (let* ((default-directory own-notes-directory)
         (candidates (own-notes--path-candidates))
         (raw (string-trim
               (completing-read "note: " candidates nil nil initial))))
    (cond
     ((string-empty-p raw)
      (own-notes--get-filename))
     ((or (directory-name-p raw)
          (file-directory-p (expand-file-name raw own-notes-directory)))
      (own-notes--get-filename (file-name-as-directory raw)))
     (t
      (let ((filename (own-notes--format-filename raw)))
        (own-notes--update-list-completion
         'own-notes--files-completions filename)
        filename)))))

(defun own-notes--ensure-note (filename)
  "Create FILENAME and its parent directory if it does not exist."
  (unless (file-exists-p filename)
    (make-directory (file-name-directory filename) t)
    (own-notes-create-new filename)))

(defun own-notes-add-link ()
  "Insert an Org link to a note, creating the note if needed."
  (interactive)
  (let ((filename (own-notes--get-filename))
        (linkname (own-notes--get-title "Description: ")))
    (own-notes--ensure-note filename)
    (org-insert-link "file:" filename linkname)))

(defun own-notes--check-exists-files/dirs ()
  "Ensure `own-notes-directory' and `own-notes--history-file' exist."
  (let ((dir (directory-file-name (expand-file-name own-notes-directory))))
    (when (file-regular-p dir)
      (if (or (not (file-exists-p own-notes--history-file))
              (zerop (file-attribute-size
                      (file-attributes own-notes--history-file))))
          (rename-file dir own-notes--history-file t)
        (error "Cannot create directory %s: regular file already exists"
               dir))))
  (make-directory own-notes-directory t)
  (unless (file-exists-p own-notes--history-file)
    (make-empty-file own-notes--history-file t)))

;;;###autoload
(defun own-notes-open-or-create ()
  "Open or create a note in `own-notes-directory'."
  (interactive)
  (let ((filename (own-notes--get-filename)))
    (own-notes--ensure-note filename)
    (find-file filename)))

(defalias 'own-notes 'own-notes-open-or-create
  "Alias for `own-notes-open-or-create'.")

(own-notes--check-exists-files/dirs)

(add-hook 'after-init-hook #'own-notes--load-history-completions)
(add-hook 'kill-emacs-hook #'own-notes--save-history-completions)

(provide 'own-notes)
;;; own-notes.el ends here
