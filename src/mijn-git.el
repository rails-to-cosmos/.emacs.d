;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(require 'subr-x)
(require 'url-parse)
(require 'url-util)
(require 'vc)

(defcustom mijn-git-web-hosts
  '(("github.com" . github)
    ("gitlab.com" . gitlab)
    ("git.wrke.in" . gitlab))
  "Git hosts whose source URLs can be opened in a browser."
  :type '(alist :key-type string
                :value-type (choice (const github) (const gitlab)))
  :group 'vc)

(defun mijn-git--output (&rest args)
  "Return trimmed output from git ARGS, or nil if git fails."
  (let ((directory default-directory))
    (with-temp-buffer
      (setq default-directory directory)
      (when (eq 0 (apply #'process-file "git" nil t nil args))
        (string-trim (buffer-string))))))

(defun mijn-git--remote (branch)
  "Choose the Git remote associated with BRANCH."
  (let* ((remotes (split-string (or (mijn-git--output "remote") "") "\n" t))
         (configured (mijn-git--output "config" "--get"
                                       (format "branch.%s.remote" branch))))
    (cond ((member configured remotes) configured)
          ((member "origin" remotes) "origin")
          ((null remotes) (user-error "This Git repository has no remote"))
          ((= (length remotes) 1) (car remotes))
          (t (completing-read "Git remote: " remotes nil t)))))

(defun mijn-git--web-repository (remote-url)
  "Return (PROVIDER . WEB-URL) for REMOTE-URL."
  (let (host path scheme port)
    (if (string-match "\\`[^@/:]+@\\([^:/]+\\):\\(.+\\)\\'" remote-url)
        (setq host (match-string 1 remote-url)
              path (match-string 2 remote-url)
              scheme "https")
      (let ((parsed (url-generic-parse-url remote-url)))
        (setq host (url-host parsed)
              path (url-filename parsed)
              scheme (url-type parsed)
              port (url-port parsed))))
    (unless (and host path (member scheme '("http" "https" "ssh" "git")))
      (user-error "Unsupported Git remote URL: %s" remote-url))
    (let* ((provider (cdr (assoc-string host mijn-git-web-hosts t)))
           (web-scheme (if (member scheme '("http" "https")) scheme "https"))
           (web-port (and (member scheme '("http" "https"))
                          port
                          (not (= port (if (string= scheme "https") 443 80)))
                          (format ":%s" port)))
           (repository (string-remove-suffix
                        ".git" (string-remove-suffix "/" (string-remove-prefix "/" path)))))
      (unless provider
        (user-error "Unsupported Git host: %s" host))
      (cons provider (format "%s://%s%s/%s" web-scheme host (or web-port "") repository)))))

(defun mijn-git--url-path (path)
  "Encode PATH for a URL while preserving its directory separators."
  (string-join (mapcar #'url-hexify-string (split-string path "/")) "/"))

(defun mijn-git-browse-line ()
  "Open the current file and line on its GitHub or GitLab branch."
  (interactive)
  (unless buffer-file-name
    (user-error "Current buffer is not visiting a file"))
  (let ((backend (vc-backend buffer-file-name)))
    (unless (eq backend 'Git)
      (user-error "Only Git files are supported (current VCS: %s)"
                  (or backend "none"))))
  (let* ((root (mijn-git--output "rev-parse" "--show-toplevel"))
         (branch (mijn-git--output "symbolic-ref" "--quiet" "--short" "HEAD"))
         (line (line-number-at-pos (point) t)))
    (unless root
      (user-error "Cannot find the Git repository root"))
    (unless branch
      (user-error "Cannot browse a branch from detached HEAD"))
    (let* ((default-directory (file-name-as-directory root))
           (path (file-relative-name
                  (expand-file-name (file-name-nondirectory buffer-file-name)
                                    (file-truename (file-name-directory buffer-file-name)))
                  root))
           (remote (mijn-git--remote branch))
           (remote-url (mijn-git--output "remote" "get-url" remote)))
      (unless (eq 0 (process-file "git" nil nil nil
                                  "ls-files" "--error-unmatch" "--" path))
        (user-error "File is not tracked by Git: %s" path))
      (unless remote-url
        (user-error "Cannot read URL for Git remote %s" remote))
      (pcase-let* ((`(,provider . ,repository)
                    (mijn-git--web-repository remote-url))
                   (url (format "%s/%s/%s/%s#L%d"
                                repository
                                (if (eq provider 'gitlab) "-/blob" "blob")
                                (mijn-git--url-path branch)
                                (mijn-git--url-path path)
                                line)))
        (browse-url url)))))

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
(global-set-key (kbd "C-c g") #'mijn-git-browse-line)

(provide 'mijn-git)
