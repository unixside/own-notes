;;; own-notes.el --- System for write notes -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(require 'org)
(require 'org-id)

(defgroup own-notes nil
  "My own system for writter notes."
  :group 'convenience
  :package-version '(own-notes . "0.0.1")
  :tag "Own Notes")

(defvar own-notes--default-directory "~/.emacs.d/own-notes/")
(defconst own-notes--history-file "~/.emacs.d/own-notes")
(defconst own-notes-extension "org" "Extension for notes.")

(defcustom own-notes-directory
  (expand-file-name own-notes--default-directory)
  "Default directory path for own-notes."
  :type 'path
  :initialize #'custom-initialize-default
  :set (lambda (symbol value)
         (set-default-toplevel-value symbol (expand-file-name value)))
  :group 'own-notes)

(defun own-notes--get-property-from-note (filename property)
  "Get property of a note from file name.
The `FILENAME' should be a exists org file on `own-notes-directory'.
If `PROPERTY' not exist return nil."
  (let ((value) (property (upcase property)))
    (with-current-buffer (find-file-noselect filename)
      (setq value
            (cadr (assoc property (org-collect-keywords `(,property))))))
    (when value (substring-no-properties value))))

(defun own-notes--get-all-notes ()
  "TODO: Dcostring."
  (directory-files-recursively own-notes-directory "\\.org$"))

(defun own-notes--get-property-from-all-notes (property)
  "TODO: Dcostring, PROPERTY."
  (let ((properties '())
        (notes (own-notes--get-all-notes))
        (value nil))
    (dolist (note notes)
      (setq value (own-notes--get-property-from-note note property))
      (push value properties))
    properties))

(defvar own-notes--title-completions '())
(defvar own-notes--tags-completions '())
(defvar own-notes--files-completions '())

(defun own-notes-search-and-load-completions ()
  "TODO: Docstring."
  (interactive)
  (when (seq-empty-p own-notes--files-completions)
    (dolist (file (own-notes--get-all-notes))
      (own-notes--update-list-completion 'own-notes--files-completions file)))
  (when (seq-empty-p own-notes--title-completions)
    (dolist (title (own-notes--get-property-from-all-notes "TITLE"))
      (own-notes--update-list-completion 'own-notes--title-completions title)))
  (when (seq-empty-p own-notes--tags-completions)
    (let ((tags-list (own-notes--get-property-from-all-notes "FILETAGS")))
      (dolist (tags tags-list)
        (own-notes--update-tags-completions tags)))))

(defun own-notes--update-list-completion (completions value)
  "Save VALUE into list of COMPLETIONS."
  (add-to-list completions value t 'equal))

(defun own-notes--separate-tags (tags)
  "Separate TAGS from string to list."
  (seq-filter #'(lambda (tag)
                  (not (string-empty-p tag)))
              (string-split tags ":")))

(defun own-notes--update-tags-completions (tags)
  "Insert TAGS to `own-notes--tags-completions' list if not is present."
  (let ((tags (own-notes--separate-tags tags)))
   (dolist (tag tags)
    (add-to-list 'own-notes--tags-completions tag t 'equal))))

(defun own-notes--write-list-completions (completions)
  "TODO: Docstring, `COMPLETIONS'."
  (let ((value (symbol-value completions)))
    (insert (format "\n(setq %S '(" completions))
    (dolist (e value)
      (insert (format "\n        %S" e)))
    (insert "\n        ))")))

(defun own-notes--save-history-completions ()
  "TODO: Docstring."
  (condition-case error
      (let ((temp-buffer (generate-new-buffer " *own-notes-history-buffer*")))
	    (with-current-buffer
            temp-buffer
		  (erase-buffer)
          (insert ";; own-notes --- Summary -*- lexical-binding: t -*-")
		  (own-notes--write-list-completions 'own-notes--files-completions)
		  (own-notes--write-list-completions 'own-notes--title-completions)
		  (own-notes--write-list-completions 'own-notes--tags-completions)
		  (write-region (point-min) (point-max)
					    own-notes--history-file
					    nil 'silent nil nil))
	    (kill-buffer temp-buffer))
	(error
	 (warn "save completions: %s" (error-message-string error)))))

(defun own-notes--load-history-completions ()
  "TODO: Docstring."
  (when (file-exists-p own-notes--history-file)
    (load own-notes--history-file 'noerror 'nomessage)))

(defun own-notes--get-title ()
  "TODO: Dcostring."
  (interactive)
  (let ((title (completing-read "title: " own-notes--title-completions nil nil)))
    (add-to-list 'own-notes--title-completions title t 'equal)
    title))

(defun own-notes--get-tags ()
  "TODO: Docstring."
  (interactive)
  (let ((tags
         (completing-read-multiple "tags: " own-notes--tags-completions nil nil)))
    (dolist (tag tags)
      (own-notes--update-list-completion
       'own-notes--tags-completions tag))
    tags))

(defun own-notes--processing-tags (tags)
  "TODO: Docstring, `TAGS'."
  (if tags (format ":%s:"
                   (string-join (mapcar #'string-trim tags) ":")) ""))

(defun own-notes--create-new-uuid ()
  "TODO: Docstring."
  (org-id-new "note"))

(defun own-notes-create-new (filename)
  "TODO: Docstring, `FILENAME'."
  (let*  ((title (call-interactively #'own-notes--get-title))
          (tags  (call-interactively #'own-notes--get-tags))
          (tags  (own-notes--processing-tags tags)))
    (make-empty-file filename)
    (own-notes--format-new-note :filename filename
                                :title title
                                :tags tags)))

(defun own-notes--format-new-note (&rest args)
  "TODO: Docstring, `ARGS'."
  (let ((filename (plist-get args :filename))
        (title    (plist-get args :title))
        (tags     (plist-get args :tags))
        (date     (format-time-string "[%Y-%m-%d %A %H:%M]"))
        (uuid     (own-notes--create-new-uuid))
        (note-format   nil))
    (setq note-format (concat (format "#+title: %s\n" title)
                              (format "#+filetags: %s\n" tags)
                              (format "#+date: %s\n" date)
                              (format "#+idendifier: %s\n" uuid)))
    (with-current-buffer (find-file-noselect filename)
      (insert note-format)
      (save-buffer))))

(defun own-notes--format-filename (filename)
  "TODO: Docstring, `FILENAME'."
  (let ((filename  (expand-file-name filename))
        (extension (file-name-extension filename)))
    (unless extension
      (setq filename (concat filename "." own-notes-extension)))
    filename))

(defun own-notes--create-subdirectory (filename)
  "TODO: Docstring, `FILENAME'."
  (make-directory (file-name-directory filename) t))

(defun own-notes--get-filename ()
  "TODO: Docstring."
  (interactive)
  (let ((filename)
        (prompt "note: "))
    (if own-notes--files-completions
        (progn
          (setq filename
                (own-notes--format-filename
                 (completing-read prompt own-notes--files-completions)))
          (own-notes--update-list-completion
           'own-notes--files-completions filename)
          filename)
      (own-notes--format-filename (read-file-name prompt own-notes-directory)))))

(defun own-notes-subdirectory ()
  "Open or create note in a subdirectory."
  (interactive)
  (let* ((default-directory own-notes-directory)
         (filename (call-interactively #'own-notes--get-filename))
         (subdirectory (file-name-directory filename)))
    (if (file-exists-p filename)
        (find-file filename)
      (unless (directory-name-p subdirectory)
        (own-notes--create-subdirectory filename))
      (own-notes-create-new filename)
      (find-file filename))))

(defun own-notes-add-link ()
  "TODO: Docstring."
  (interactive)
  (let* ((default-directory own-notes-directory)
         (filename (call-interactively #'own-notes--get-filename))
         (linkname
          (completing-read "Description: " own-notes--title-completions)))
    (own-notes--update-list-completion
     'own-notes--title-completions linkname)
    (unless (file-exists-p filename)
      (unless (directory-name-p (file-name-directory filename))
        (own-notes--create-subdirectory filename))
      (own-notes-create-new filename))
    (org-insert-link "file:" filename linkname)))

(defun own-notes--check-exists-files/dirs ()
  "TODO: Dcostring."
  (unless (directory-name-p own-notes-directory)
    (make-directory own-notes-directory t))
  (unless (file-exists-p own-notes--history-file)
    (make-empty-file own-notes--history-file)))

;;;###autoload
(defun own-notes-open-or-create ()
  "Open or create note.
If not exist create a new in `own-notes-direcotory'."
  (interactive)
  (let* ((default-directory own-notes-directory)
         (filename (call-interactively #'own-notes--get-filename))
         (exists   (file-exists-p filename)))
    (unless exists (own-notes-create-new filename))
    (find-file filename)))

(defalias 'own-notes 'own-notes-open-or-create
  "Alias for `own-notes-or-create'")

(eval-after-load 'own-notes
  (own-notes--check-exists-files/dirs))

(add-hook 'after-init-hook #'own-notes--load-history-completions)
(add-hook 'kill-emacs-hook #'own-notes--save-history-completions)

(provide 'own-notes)
;;; own-notes.el ends here
