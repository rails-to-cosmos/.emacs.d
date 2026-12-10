;;; test-mijn-git.el --- Tests for Git browser links -*- lexical-binding: t; -*-

(require 'ert)

(unless (fboundp 'up)
  (eval '(defmacro up (&rest _args) nil)))
(require 'mijn-git)

(defun test-mijn-git--run (&rest args)
  (unless (eq 0 (apply #'process-file "git" nil nil nil args))
    (error "git command failed: %S" args)))

(ert-deftest mijn-git-browse-line-is-bound-to-c-c-g ()
  (should (eq (key-binding (kbd "C-c g")) #'mijn-git-browse-line)))

(ert-deftest mijn-git-browse-line-uses-branch-remote-file-and-line ()
  (let* ((root (make-temp-file "mijn-git-test-" t))
         (default-directory (file-name-as-directory root))
         (file (expand-file-name "dir with space/a#b.el" root))
         opened)
    (unwind-protect
        (progn
          (make-directory (file-name-directory file) t)
          (with-temp-file file (insert "first\nsecond\n"))
          (test-mijn-git--run "init" "-q")
          (test-mijn-git--run "add" "--" "dir with space/a#b.el")
          (test-mijn-git--run "-c" "user.name=Test" "-c" "user.email=test@example.com"
                              "commit" "-q" "-m" "Initial")
          (test-mijn-git--run "checkout" "-q" "-b" "feature/line-links")
          (test-mijn-git--run "remote" "add" "origin" "git@github.com:team/origin.git")
          (test-mijn-git--run "remote" "add" "fork" "git@github.com:team/repo.git")
          (test-mijn-git--run "config" "branch.feature/line-links.remote" "fork")
          (with-current-buffer (find-file-noselect file)
            (unwind-protect
                (progn
                  (goto-char (point-min))
                  (forward-line 1)
                  (cl-letf (((symbol-function 'browse-url)
                             (lambda (url &rest _) (setq opened url))))
                    (mijn-git-browse-line)
                    (should (equal opened
                                   "https://github.com/team/repo/blob/feature/line-links/dir%20with%20space/a%23b.el#L2"))
                    (test-mijn-git--run "remote" "set-url" "fork"
                                        "ssh://git@git.wrke.in:2222/group/repo.git")
                    (mijn-git-browse-line)
                    (should (equal opened
                                   "https://git.wrke.in/group/repo/-/blob/feature/line-links/dir%20with%20space/a%23b.el#L2"))))
              (kill-buffer (current-buffer)))))
      (delete-directory root t))))

(ert-deftest mijn-git-web-repository-supports-https-and-rejects-unknown-hosts ()
  (should (equal '(gitlab . "https://gitlab.com/group/repo")
                 (mijn-git--web-repository "https://gitlab.com/group/repo.git")))
  (should-error (mijn-git--web-repository "git@example.com:group/repo.git")
                :type 'user-error))

(provide 'test-mijn-git)
;;; test-mijn-git.el ends here
