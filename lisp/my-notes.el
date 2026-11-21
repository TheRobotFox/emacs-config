;;; my-notes.el --- Personal note snapshots and live context -*- lexical-binding: t; -*-
(require 'org-note-graph-browse)
(require 'my-tasks)
(require 'my-popup)

(defvar my/note-files nil)
(defvar my/parsed-notes (make-hash-table :test #'equal))
(defvar my/document-snapshot nil)
(defvar my/term-snapshot nil)

(defun my/notes-invalidate-all (&rest _)
  (setq my/document-snapshot nil my/term-snapshot nil))

(defun my/indexed-note-p ()
  (and buffer-file-name (derived-mode-p 'org-mode)
       (not (file-remote-p buffer-file-name))
       (or (string-prefix-p (file-name-as-directory my/notes-directory) buffer-file-name)
           (member buffer-file-name my/note-files))))

(defun my/notes-invalidate (&rest _)
  (when (my/indexed-note-p) (my/notes-invalidate-all)))

(defun my/notes-watch-buffer ()
  (when buffer-file-name
    (dolist (hook '(after-change-functions after-save-hook after-revert-hook kill-buffer-hook))
      (add-hook hook #'my/notes-invalidate nil t))))

(defun my/parsed-note (file)
  (let* ((buffer (find-buffer-visiting file))
         (modified (and buffer (buffer-modified-p buffer)))
         (stamp (if modified (cons buffer (buffer-chars-modified-tick buffer))
                  (let ((a (file-attributes file)))
                    (list (file-attribute-modification-time a) (file-attribute-size a)))))
         (cached (gethash file my/parsed-notes)))
    (unless (equal (car cached) stamp)
      (let ((text (if modified
                      (with-current-buffer buffer
                        (org-with-wide-buffer (buffer-substring-no-properties (point-min) (point-max))))
                    (with-temp-buffer (insert-file-contents file) (buffer-string)))))
        (setq cached (puthash file (cons stamp (org-note-graph-org-build file text)) my/parsed-notes))))
    (cdr cached)))

(defun my/org-graph ()
  "Return the document snapshot shared by agenda, reading and note commands."
  (or my/document-snapshot
      (let* ((files (delete-dups
                     (mapcar #'file-truename
                             (append (directory-files-recursively my/notes-directory "\\.org\\'")
                                     (my/project-notes)
                                     (cl-loop for b in (buffer-list)
                                              when (with-current-buffer b
                                                     (and (buffer-modified-p) (my/indexed-note-p)
                                                          (string-suffix-p ".org" buffer-file-name)))
                                              collect (buffer-file-name b))))))
             (documents (mapcar #'my/parsed-note files))
             (graph (org-note-graph-create
                     (cl-loop for doc in documents append
                              (mapcar (lambda (v) (cons v (org-note-graph-label doc v)))
                                      (org-note-graph-vertices doc)))
                     (cl-mapcan #'org-note-graph-edges documents))))
        (dolist (old (seq-difference my/note-files files #'equal)) (remhash old my/parsed-notes))
        (setq my/note-files files org-id-extra-files files
              my/document-snapshot (org-note-graph-org-named graph)))))

(defun my/note-graph ()
  (or my/term-snapshot (setq my/term-snapshot (org-note-graph-notes-build (my/org-graph)))))

(defun my/notes-refresh ()
  "Reread the collection, including unsaved edits."
  (interactive)
  (clrhash my/parsed-notes)
  (my/notes-invalidate-all)
  (my/note-graph)
  (message "Refreshed %d note files" (length my/note-files)))

(defvar my/notes-capture-title nil)

(defun my/notes-new-file (title)
  "Return a fresh note filename for TITLE."
  (let* ((title (string-trim title))
         (slug (string-trim (replace-regexp-in-string "[^[:alnum:]]+" "-" (downcase title)) "-" "-"))
         (file (expand-file-name (concat slug "-" (truncate-string-to-width (org-id-new) 8) ".org") my/notes-directory)))
    (when (or (string-empty-p title) (string-match-p "[\n\r]" title)) (user-error "Enter a single-line title"))
    (when (or (file-exists-p file) (get-file-buffer file)) (user-error "Note already exists: %s" file))
    file))

(defun my/notes-capture-file ()
  (let ((title (string-trim (or my/notes-capture-title (read-string "Note title: ")))))
    (prog1 (my/notes-new-file title) (org-capture-put :note-title title))))

(defun my/notes-extract ()
  (interactive)
  (org-with-wide-buffer
   (org-back-to-heading t)
   (org-note-graph-extract (my/notes-new-file (org-link-display-format (org-get-heading t))))))

(defun my/notes-capture (title)
  "Start an ordinary note capture with TITLE supplied by the finder."
  (select-window (my/popup-source-window))
  (let ((my/notes-capture-title title)) (org-capture nil "n")))

(defvar my/notes-last-point nil)
(defvar my/notes-last-context nil)

(defun my/notes-follow-context ()
  "Update a visible pane on idle. New input interrupts snapshot work."
  (when (and (not (active-minibuffer-window)) (get-buffer-window "*Note context*")
             (my/indexed-note-p))
    (let ((where (cons (current-buffer) (point))))
      (unless (and my/term-snapshot (eq my/term-snapshot (car my/notes-last-context))
                   (equal where my/notes-last-point))
        (let ((result (while-no-input
                        (let ((g (my/note-graph)))
                          (cons g (org-note-graph-query-here g buffer-file-name (point)))))))
          (when (consp result)
            (unless (and (eq (car result) (car my/notes-last-context))
                         (equal (cdr result) (cdr my/notes-last-context)))
              (when (cadr result) (org-note-graph-context (car result) (cdr result))))
            (setq my/notes-last-context result my/notes-last-point where)))))))

(provide 'my-notes)
