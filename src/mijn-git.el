;; -*- lexical-binding: t; -*-
(require 'cl-lib)

(up magit
  :bind ("C-x g" . magit-status)
  :ensure t)

(declare-function magit-toplevel "magit-git" (&optional directory))
(declare-function magit-list-worktrees "magit-git" ())

(defun mijn-dired-git-worktree ()
  "Open an existing worktree of the current Git repository in Dired."
  (interactive)
  (require 'magit)
  (unless (magit-toplevel)
    (user-error "Current directory is outside a Git repository"))
  (let ((roots
         (cl-loop for (root _commit _branch bare _detached _locked prunable)
                  in (magit-list-worktrees)
                  unless (or bare prunable)
                  when (file-exists-p (expand-file-name ".git" root))
                  collect root)))
    (unless roots
      (user-error "No existing Git worktrees"))
    (dired (completing-read "Git worktree: " roots nil t nil nil (car roots)))))

(global-set-key (kbd "C-c C-w") #'mijn-dired-git-worktree)

(provide 'mijn-git)
