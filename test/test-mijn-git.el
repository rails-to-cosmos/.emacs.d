;;; test-mijn-git.el --- Git worktree command tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'mijn-packages)
(require 'mijn-git)

(ert-deftest mijn-dired-git-worktree-opens-selected-root ()
  (skip-unless (executable-find "git"))
  (let* ((directory (file-truename (make-temp-file "mijn-worktree-" t)))
         (main (expand-file-name "main" directory))
         (linked (expand-file-name "linked worktree" directory))
         (origin (expand-file-name "origin" directory))
         (missing (expand-file-name "missing worktree" directory))
         (stale (expand-file-name "stale worktree" directory))
         dired-buffer)
    (unwind-protect
        (progn
          (make-directory main)
          (let ((default-directory (file-name-as-directory main)))
            (should (zerop (call-process "git" nil nil nil "init" "--quiet")))
            (should (zerop (call-process "git" nil nil nil
                                         "-c" "user.name=Test"
                                         "-c" "user.email=test@example.com"
                                         "-c" "commit.gpgSign=false"
                                         "commit" "--quiet" "--allow-empty"
                                         "-m" "Initialize test repository")))
            (dolist (worktree (list linked origin missing stale))
              (should (zerop (call-process "git" nil nil nil
                                           "worktree" "add" "--quiet"
                                           "--detach" worktree))))
            (should (zerop (call-process "git" nil nil nil
                                         "worktree" "lock" stale))))
          (delete-directory missing t)
          (delete-directory stale t)
          (make-directory stale)
          (let ((default-directory (file-name-as-directory
                                    (expand-file-name "nested" origin)))
                (binding (global-key-binding (kbd "C-c C-w"))))
            (make-directory default-directory)
            (should (eq binding #'mijn-dired-git-worktree))
            (save-window-excursion
              (cl-letf (((symbol-function 'completing-read)
                         (lambda (_prompt candidates predicate require-match
                                  _initial-input _history default)
                           (should (eq require-match t))
                           (should (member default candidates))
                           (should (equal (mapcar #'directory-file-name
                                                  (all-completions "" candidates predicate))
                                          (list main linked origin)))
                           (cadr candidates))))
                (setq dired-buffer (call-interactively binding)))
              (with-current-buffer dired-buffer
                (should (derived-mode-p 'dired-mode))
                (should (equal default-directory (file-name-as-directory linked)))))))
      (when (buffer-live-p dired-buffer)
        (kill-buffer dired-buffer))
      (delete-directory directory t))))

(ert-deftest mijn-dired-git-worktree-requires-repository ()
  (skip-unless (executable-find "git"))
  (let ((directory (make-temp-file "mijn-worktree-" t)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (should-error (mijn-dired-git-worktree) :type 'user-error))
      (delete-directory directory t))))
