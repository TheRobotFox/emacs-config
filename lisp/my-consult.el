;;; my-consult.el --- Additional Consult readers -*- lexical-binding: t; -*-

;;; Commentary:
;; Consult readers for notes, TODO markers and project files.

;;; Code:
(require 'consult)
(require 'hl-todo)
(require 'project)
(cl-eval-when (compile) (require 'note-tools))

(defvar my/consult-todo-history nil)

(defun my/consult--todo-candidates ()
  "Collect highlighted marker lines in the accessible buffer."
  (save-excursion
    (goto-char (point-min))
    (let (candidates)
      (while (hl-todo--search nil (point-max))
        (let ((line (line-number-at-pos (point) consult-line-numbers-widen)))
          (push (consult--location-candidate
                 (buffer-substring-no-properties
                  (line-beginning-position) (line-end-position))
                 (cons (current-buffer) (match-beginning 2)) line line)
                candidates))
        (forward-line 1))
      (nreverse candidates))))

(defun my/consult-todos ()
  "Browse buffer TODO markers with source previews, respecting narrowing."
  (interactive)
  (consult--forbid-minibuffer)
  (let ((candidates (my/consult--todo-candidates)))
    (unless candidates (user-error "No TODO markers in the accessible buffer"))
    (consult--read candidates
                   :prompt "TODO: "
                   :category 'consult-location
                   :sort nil
                   :require-match t
                   :history '(:input my/consult-todo-history)
                   :lookup #'consult--lookup-location
                   :state (consult--location-state candidates))))

(defun my/consult-project-todos ()
  "Search project TODO markers on disk with ripgrep and source previews.
This textual search also matches markers outside comments and strings."
  (interactive)
  (consult-ripgrep (project-root (project-current t))
                   ;; Consult reads the input as an Emacs regexp.
                   "#\\b\\(TODO\\|FIXME\\|NOTE\\|HACK\\|XXX\\)\\b#"))

(defun my/consult-project-file (prompt files &optional predicate history defaults)
  "Read from project FILES with Consult previews.
PROMPT, PREDICATE, HISTORY and DEFAULTS follow project.el's file reader."
  (expand-file-name
   (consult--read (mapcar #'file-relative-name files)
                  :prompt (concat prompt ": ")
                  :predicate predicate
                  :require-match t
                  :category 'file
                  :history history
                  :add-history (mapcar #'file-relative-name (ensure-list defaults))
                  :state (consult--file-preview))))

(defun my/consult--note-preview (graph choices)
  "Preview the first source of a finder choice in the selected editor."
  (let ((open (consult--temporary-files))
        (jump (consult--jump-preview))
        (origin (current-buffer)))
    (lambda (action text)
      (pcase action
        ('preview
         (let* ((vertex (cdr (assoc text choices)))
                (source (and vertex (car (note-tools-destinations graph vertex))))
                (buffer (and source (funcall open (car source)))))
           (switch-to-buffer (or buffer origin) 'norecord)
           (funcall jump action (and buffer (nth 2 source)))))
        ('return (funcall open))))))

(defun my/consult-note ()
  "Find a note with source previews, or capture a new title."
  (interactive)
  (require 'note-tools)
  (let ((graph (note-tools-graph)))
    (note-tools-find
     graph note-tools-create-function
     (lambda (prompt choices predicate require-match)
       (save-window-excursion
         (when-let* ((editor (and (window-dedicated-p) (get-mru-window))))
           (select-window editor 'norecord))
         (let ((origin (plist-get completion-extra-properties :annotation-function)))
           (consult--read choices :prompt prompt :category 'org-note-graph
                          :predicate predicate :require-match require-match
                          :annotate (lambda (name)
                                      (consult--annotate-align name (string-trim-left (funcall origin name))))
                          :state (my/consult--note-preview graph choices))))))))

(provide 'my-consult)
;;; my-consult.el ends here
