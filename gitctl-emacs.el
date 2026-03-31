;;; gitctl-emacs.el --- Git forge management UI for Emacs -*- lexical-binding: t; -*-
;;
;; SPDX-License-Identifier: AGPL-3.0-or-later
;; Copyright (C) 2026 Zach Podbielniak
;;
;; A port of gitctl-nvim to Emacs Lisp for Doom Emacs / Evil mode.
;; Manage GitHub, GitLab, Forgejo, and Gitea repos, PRs, issues, releases,
;; CI pipelines, webhooks, SSH keys, and more via the gitctl CLI.
;;
;; Requirements: Emacs 29+, evil, gitctl CLI binary
;;
;;; Code:

;; ============================================================================
;; Configuration
;; ============================================================================

(defvar gitctl-cmd "gitctl"
  "Path or name of the gitctl CLI binary.")

(defvar gitctl-config nil
  "Path to gitctl config file.  nil uses the default location.")

(defvar gitctl-forge nil
  "Force a specific forge type: \"github\", \"gitlab\", \"forgejo\", or \"gitea\".
nil auto-detects from git remote.")

(defvar gitctl-remote nil
  "Git remote name to use.  nil uses the default (usually \"origin\").")

(defvar gitctl-repo nil
  "Override repository as \"owner/repo\".  nil infers from git remote.")

(defvar gitctl-default-limit 30
  "Default number of items to fetch in list views.")

(defvar gitctl-confirm-actions t
  "When non-nil, prompt before destructive actions (merge, delete, close).")

(defvar gitctl-number-width 6
  "Column width for PR/issue numbers.")

(defvar gitctl-title-width 50
  "Column width for PR/issue/repo titles.")

(defvar gitctl-author-width 16
  "Column width for author/creator names.")

(defvar gitctl-state-width 8
  "Column width for state labels (open, closed, merged).")

(defvar gitctl-date-width 10
  "Column width for date fields.")

(defvar gitctl-name-width 30
  "Column width for repository names.")

(defvar gitctl-desc-width 40
  "Column width for repository descriptions.")

;; ============================================================================
;; Faces
;; ============================================================================

(defface gitctl-header-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for section headers in gitctl buffers.")

(defface gitctl-separator-face
  '((t :inherit font-lock-comment-face))
  "Face for separator lines in gitctl buffers.")

(defface gitctl-open-face
  '((t :inherit success))
  "Face for open state labels.")

(defface gitctl-closed-face
  '((t :inherit error))
  "Face for closed state labels.")

(defface gitctl-merged-face
  '((t :inherit font-lock-builtin-face))
  "Face for merged state labels.")

;; ============================================================================
;; Backend — async gitctl wrapper
;; ============================================================================

(defun gitctl--build-base-args ()
  "Return base args list for gitctl: ([--config FILE] [--forge FORGE] etc)."
  (append
   (when gitctl-config  (list "--config" gitctl-config))
   (when gitctl-forge   (list "--forge" gitctl-forge))
   (when gitctl-remote  (list "--remote" gitctl-remote))
   (when gitctl-repo    (list "--repo" gitctl-repo))))

(defun gitctl--run-async (args callback)
  "Run gitctl with ARGS asynchronously.
CALLBACK is called as (ok output) when the process exits.
ok is t on exit-code 0, nil otherwise.  output is trimmed stdout."
  (let* ((cmd (append (list gitctl-cmd) (gitctl--build-base-args) args))
         (out-buf (generate-new-buffer " *gitctl-async*")))
    (make-process
     :name "gitctl"
     :buffer out-buf
     :command cmd
     :noquery t
     :sentinel
     (lambda (proc _event)
       (unless (process-live-p proc)
         (let* ((exit (process-exit-status proc))
                (out  (with-current-buffer (process-buffer proc)
                        (buffer-string))))
           (kill-buffer (process-buffer proc))
           (funcall callback (= exit 0) (string-trim out))))))))

(defun gitctl--parse-json (raw)
  "Parse RAW JSON string; return Lisp value or nil on failure."
  (condition-case nil
      (json-parse-string raw :object-type 'alist :array-type 'list)
    (error nil)))

;; ============================================================================
;; Per-buffer state
;; ============================================================================

(defvar-local gitctl--items nil
  "List of items (alists) displayed in the current buffer.")

(defvar-local gitctl--filter "open"
  "Current filter state: \"open\", \"closed\", or \"all\".")

(defvar-local gitctl--loading nil
  "Non-nil while an async fetch is in progress.")

(defvar-local gitctl--parent-buf nil
  "Buffer to return to when pressing BS/back.")

(defvar-local gitctl--context nil
  "Context alist for the current view, e.g. (:repo \"owner/repo\" :number 42).")

;; ============================================================================
;; Shared rendering utilities
;; ============================================================================

(defun gitctl--trunc (str width)
  "Truncate or pad STR to exactly WIDTH characters."
  (truncate-string-to-width (or str "") width nil ?\s t))

(defun gitctl--state-face (state)
  "Return face for STATE string."
  (cond ((member state '("open" "opened")) 'gitctl-open-face)
        ((member state '("merged"))        'gitctl-merged-face)
        (t                                  'gitctl-closed-face)))

(defun gitctl--render-header (title)
  "Insert a header line for TITLE in the current buffer."
  (let ((start (point)))
    (insert title "\n")
    (put-text-property start (point) 'font-lock-face 'gitctl-header-face))
  (let ((start (point)))
    (insert (make-string 60 ?─) "\n")
    (put-text-property start (point) 'font-lock-face 'gitctl-separator-face)))

(defun gitctl--go-back ()
  "Switch to the parent buffer, or bury current if no parent."
  (if (and gitctl--parent-buf (buffer-live-p gitctl--parent-buf))
      (switch-to-buffer gitctl--parent-buf)
    (bury-buffer)))

;; ============================================================================
;; Repos view
;; ============================================================================

(defvar-local gitctl--repos-list nil "Cached repo list.")

(defun gitctl--repos-fetch (buf)
  "Fetch repository list and render into BUF."
  (with-current-buffer buf
    (setq gitctl--loading t))
  (gitctl--run-async
   (list "repo" "list" "-o" "json"
         "--limit" (number-to-string gitctl-default-limit))
   (lambda (ok output)
     (when (buffer-live-p buf)
       (with-current-buffer buf
         (setq gitctl--loading nil)
         (if ok
             (progn
               (setq gitctl--repos-list (or (gitctl--parse-json output) '()))
               (gitctl--repos-render buf))
           (message "gitctl: failed to fetch repos: %s" output)))))))

(defun gitctl--repos-render (buf)
  "Render repo list into BUF."
  (with-current-buffer buf
    (let ((inhibit-read-only t))
      (erase-buffer)
      (gitctl--render-header "Repositories")
      (if (null gitctl--repos-list)
          (insert "  (no repositories found)\n")
        (dolist (repo gitctl--repos-list)
          (let* ((name  (alist-get 'full_name repo))
                 (desc  (or (alist-get 'description repo) ""))
                 (stars (or (alist-get 'stars_count repo)
                            (alist-get 'stargazers_count repo) 0))
                 (fork  (alist-get 'fork repo))
                 (line-start (point)))
            (insert (gitctl--trunc name gitctl-name-width)
                    "  "
                    (gitctl--trunc desc gitctl-desc-width)
                    (format "  ★%d" stars)
                    (if fork " [fork]" "")
                    "\n")
            (put-text-property line-start (+ line-start (length name))
                               'font-lock-face 'gitctl-header-face))))
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (forward-line 2))))  ; skip header

(define-derived-mode gitctl-repos-mode special-mode "Gitctl:Repos"
  "Major mode for the gitctl repository list."
  (setq truncate-lines t)
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "RET") #'gitctl-repo-open)
    (evil-local-set-key 'motion (kbd "RET") #'gitctl-repo-open)
    (evil-local-set-key 'normal (kbd "b")   #'gitctl-browse-item)
    (evil-local-set-key 'motion (kbd "b")   #'gitctl-browse-item)
    (evil-local-set-key 'normal (kbd "s")   #'gitctl-star-item)
    (evil-local-set-key 'normal (kbd "S")   #'gitctl-unstar-item)
    (evil-local-set-key 'normal (kbd "C")   #'gitctl-create-repo)
    (evil-local-set-key 'normal (kbd "g r") #'gitctl-repos-refresh)
    (evil-local-set-key 'motion (kbd "g r") #'gitctl-repos-refresh)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

(defun gitctl-repo-open ()
  "Open detail view for repo under cursor."
  (interactive)
  (let ((item (gitctl--item-at-line gitctl--repos-list)))
    (when item
      (gitctl--open-repo-detail item (current-buffer)))))

(defun gitctl-repos-refresh ()
  "Refresh the repository list."
  (interactive)
  (gitctl--repos-fetch (current-buffer)))

(defun gitctl--item-at-line (items)
  "Return the item from ITEMS corresponding to the current line."
  (let ((idx (- (line-number-at-pos) 3)))  ; skip 2 header lines + 1-indexed
    (when (and (>= idx 0) (< idx (length items)))
      (nth idx items))))

;; ============================================================================
;; Repo detail view
;; ============================================================================

(defun gitctl--open-repo-detail (repo parent-buf)
  "Open detail view for REPO alist, with PARENT-BUF as back target."
  (let* ((name (alist-get 'full_name repo))
         (buf  (get-buffer-create (format "*gitctl:repo:%s*" name))))
    (switch-to-buffer buf)
    (unless (eq major-mode 'gitctl-repo-detail-mode)
      (gitctl-repo-detail-mode))
    (setq gitctl--context (list :repo name)
          gitctl--parent-buf parent-buf)
    (gitctl--repo-detail-render buf repo)))

(defun gitctl--repo-detail-render (buf repo)
  "Render repo detail into BUF from REPO alist."
  (with-current-buffer buf
    (let ((inhibit-read-only t))
      (erase-buffer)
      (let* ((name  (alist-get 'full_name repo))
             (desc  (or (alist-get 'description repo) ""))
             (url   (or (alist-get 'html_url repo) ""))
             (stars (or (alist-get 'stars_count repo)
                        (alist-get 'stargazers_count repo) 0))
             (forks (or (alist-get 'forks_count repo) 0))
             (lang  (or (alist-get 'language repo) ""))
             (vis   (or (alist-get 'visibility repo)
                        (if (alist-get 'private repo) "private" "public"))))
        (gitctl--render-header name)
        (insert (format "  Description: %s\n" desc))
        (insert (format "  URL:         %s\n" url))
        (insert (format "  Language:    %s\n" lang))
        (insert (format "  Visibility:  %s\n" vis))
        (insert (format "  Stars: %d   Forks: %d\n\n" stars forks))
        (insert "  Navigation:\n")
        (insert "  p=PRs  i=Issues  r=Releases  gm=Mirrors  c=CI\n")
        (insert "  gl=Labels  gk=Commits  gn=Notifications\n")
        (insert "  gw=Webhooks  gK=SSH Keys  gs=Status\n")
        (insert "  ge=Edit  gb=Browse  BS=Back\n"))
      (set-buffer-modified-p nil)
      (goto-char (point-min)))))

(define-derived-mode gitctl-repo-detail-mode special-mode "Gitctl:Repo"
  "Major mode for a gitctl repository detail view."
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "p")   #'gitctl-open-prs)
    (evil-local-set-key 'normal (kbd "i")   #'gitctl-open-issues)
    (evil-local-set-key 'normal (kbd "r")   #'gitctl-open-releases)
    (evil-local-set-key 'normal (kbd "g m") #'gitctl-open-mirrors)
    (evil-local-set-key 'normal (kbd "c")   #'gitctl-open-ci)
    (evil-local-set-key 'normal (kbd "g l") #'gitctl-open-labels)
    (evil-local-set-key 'normal (kbd "g k") #'gitctl-open-commits)
    (evil-local-set-key 'normal (kbd "g n") #'gitctl-open-notifications)
    (evil-local-set-key 'normal (kbd "g w") #'gitctl-open-webhooks)
    (evil-local-set-key 'normal (kbd "g K") #'gitctl-open-keys)
    (evil-local-set-key 'normal (kbd "g s") #'gitctl-open-status)
    (evil-local-set-key 'normal (kbd "g e") #'gitctl-edit-repo)
    (evil-local-set-key 'normal (kbd "g b") #'gitctl-browse-item)
    (evil-local-set-key 'motion (kbd "g b") #'gitctl-browse-item)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

;; ============================================================================
;; PR list and detail
;; ============================================================================

(defun gitctl--prs-fetch (buf repo filter)
  "Fetch PRs for REPO with FILTER (open/closed/all) into BUF."
  (gitctl--run-async
   (append (list "pr" "list" "-o" "json"
                 "--limit" (number-to-string gitctl-default-limit))
           (when repo   (list "--repo" repo))
           (when filter (list "--state" filter)))
   (lambda (ok output)
     (when (buffer-live-p buf)
       (with-current-buffer buf
         (if ok
             (progn
               (setq gitctl--items (or (gitctl--parse-json output) '()))
               (gitctl--list-render buf "Pull Requests"
                                    #'gitctl--pr-format-line))
           (message "gitctl: failed to fetch PRs: %s" output)))))))

(defun gitctl--pr-format-line (pr)
  "Format PR alist as a display line string."
  (let* ((num   (or (alist-get 'number pr) 0))
         (title (or (alist-get 'title pr) ""))
         (state (or (alist-get 'state pr) ""))
         (auth  (or (alist-get 'login (alist-get 'user pr))
                    (alist-get 'login (alist-get 'author pr)) ""))
         (date  (or (alist-get 'created_at pr) "")))
    (format "%s  %s  %s  %s  %s"
            (gitctl--trunc (format "#%d" num) gitctl-number-width)
            (gitctl--trunc title gitctl-title-width)
            (gitctl--trunc state gitctl-state-width)
            (gitctl--trunc auth gitctl-author-width)
            (gitctl--trunc (substring date 0 (min 10 (length date)))
                           gitctl-date-width))))

(defun gitctl--list-render (buf title format-fn)
  "Render TITLE list into BUF using FORMAT-FN on each item in gitctl--items."
  (with-current-buffer buf
    (let ((inhibit-read-only t))
      (erase-buffer)
      (gitctl--render-header title)
      (if (null gitctl--items)
          (insert "  (no items)\n")
        (dolist (item gitctl--items)
          (insert (funcall format-fn item) "\n")))
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (forward-line 2))))

(define-derived-mode gitctl-prs-mode special-mode "Gitctl:PRs"
  "Major mode for the gitctl pull request list."
  (setq truncate-lines t)
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "RET") #'gitctl-pr-open)
    (evil-local-set-key 'motion (kbd "RET") #'gitctl-pr-open)
    (evil-local-set-key 'normal (kbd "C")   #'gitctl-create-pr)
    (evil-local-set-key 'normal (kbd "o")   (lambda () (interactive) (gitctl--prs-set-filter "open")))
    (evil-local-set-key 'normal (kbd "c")   (lambda () (interactive) (gitctl--prs-set-filter "closed")))
    (evil-local-set-key 'normal (kbd "a")   (lambda () (interactive) (gitctl--prs-set-filter "all")))
    (evil-local-set-key 'normal (kbd "g r") #'gitctl-prs-refresh)
    (evil-local-set-key 'motion (kbd "g r") #'gitctl-prs-refresh)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

(defun gitctl-pr-open ()
  "Open detail for PR under cursor."
  (interactive)
  (let ((item (gitctl--item-at-line gitctl--items)))
    (when item
      (gitctl--open-pr-detail item (current-buffer)))))

(defun gitctl-prs-refresh ()
  "Refresh PR list."
  (interactive)
  (gitctl--prs-fetch (current-buffer)
                     (plist-get gitctl--context :repo)
                     gitctl--filter))

(defun gitctl--prs-set-filter (f)
  "Set PR filter to F and refresh."
  (setq gitctl--filter f)
  (gitctl-prs-refresh))

(defun gitctl--open-pr-detail (pr parent-buf)
  "Open detail view for PR alist with PARENT-BUF as back target."
  (let* ((num  (or (alist-get 'number pr) 0))
         (repo (plist-get gitctl--context :repo))
         (buf  (get-buffer-create (format "*gitctl:pr:%s#%d*" repo num))))
    (switch-to-buffer buf)
    (unless (eq major-mode 'gitctl-pr-detail-mode)
      (gitctl-pr-detail-mode))
    (setq gitctl--context (list :repo repo :number num :pr pr)
          gitctl--parent-buf parent-buf)
    (gitctl--pr-detail-render buf pr)))

(defun gitctl--pr-detail-render (buf pr)
  "Render PR detail into BUF."
  (with-current-buffer buf
    (let ((inhibit-read-only t))
      (erase-buffer)
      (let* ((num   (or (alist-get 'number pr) 0))
             (title (or (alist-get 'title pr) ""))
             (state (or (alist-get 'state pr) ""))
             (auth  (or (alist-get 'login (alist-get 'user pr))
                        (alist-get 'login (alist-get 'author pr)) ""))
             (body  (or (alist-get 'body pr) ""))
             (url   (or (alist-get 'html_url pr) "")))
        (gitctl--render-header (format "PR #%d: %s" num title))
        (insert (format "  State:  %s\n" state))
        (insert (format "  Author: %s\n" auth))
        (insert (format "  URL:    %s\n\n" url))
        (let ((start (point)))
          (insert (make-string 40 ?─) "\n")
          (put-text-property start (point) 'font-lock-face 'gitctl-separator-face))
        (insert (if (string-empty-p body) "(no description)" body) "\n")
        (insert "\n  m=Merge  c=Close  r=Reopen  b=Browse  BS=Back\n"))
      (set-buffer-modified-p nil)
      (goto-char (point-min)))))

(define-derived-mode gitctl-pr-detail-mode special-mode "Gitctl:PR"
  "Major mode for a gitctl PR detail view."
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "m")   #'gitctl-merge-pr)
    (evil-local-set-key 'normal (kbd "c")   #'gitctl-close-pr)
    (evil-local-set-key 'normal (kbd "r")   #'gitctl-reopen-pr)
    (evil-local-set-key 'normal (kbd "b")   #'gitctl-browse-item)
    (evil-local-set-key 'motion (kbd "b")   #'gitctl-browse-item)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

(defun gitctl-merge-pr ()
  "Merge the current PR."
  (interactive)
  (let* ((num  (plist-get gitctl--context :number))
         (repo (plist-get gitctl--context :repo)))
    (when (or (not gitctl-confirm-actions)
              (y-or-n-p (format "Merge PR #%d?" num)))
      (gitctl--run-async
       (list "pr" "merge" (number-to-string num) "--repo" repo)
       (lambda (ok output)
         (if ok (message "gitctl: PR #%d merged" num)
           (message "gitctl: merge failed: %s" output)))))))

(defun gitctl-close-pr ()
  "Close the current PR."
  (interactive)
  (let* ((num  (plist-get gitctl--context :number))
         (repo (plist-get gitctl--context :repo)))
    (when (or (not gitctl-confirm-actions)
              (y-or-n-p (format "Close PR #%d?" num)))
      (gitctl--run-async
       (list "pr" "close" (number-to-string num) "--repo" repo)
       (lambda (ok output)
         (if ok (message "gitctl: PR #%d closed" num)
           (message "gitctl: close failed: %s" output)))))))

(defun gitctl-reopen-pr ()
  "Reopen the current PR."
  (interactive)
  (let* ((num  (plist-get gitctl--context :number))
         (repo (plist-get gitctl--context :repo)))
    (gitctl--run-async
     (list "pr" "reopen" (number-to-string num) "--repo" repo)
     (lambda (ok output)
       (if ok (message "gitctl: PR #%d reopened" num)
         (message "gitctl: reopen failed: %s" output))))))

;; ============================================================================
;; Issues list and detail
;; ============================================================================

(defun gitctl--issues-fetch (buf repo filter)
  "Fetch issues for REPO with FILTER into BUF."
  (gitctl--run-async
   (append (list "issue" "list" "-o" "json"
                 "--limit" (number-to-string gitctl-default-limit))
           (when repo   (list "--repo" repo))
           (when filter (list "--state" filter)))
   (lambda (ok output)
     (when (buffer-live-p buf)
       (with-current-buffer buf
         (if ok
             (progn
               (setq gitctl--items (or (gitctl--parse-json output) '()))
               (gitctl--list-render buf "Issues"
                                    #'gitctl--issue-format-line))
           (message "gitctl: failed to fetch issues: %s" output)))))))

(defun gitctl--issue-format-line (issue)
  "Format ISSUE alist as a display line."
  (let* ((num   (or (alist-get 'number issue) 0))
         (title (or (alist-get 'title issue) ""))
         (state (or (alist-get 'state issue) ""))
         (auth  (or (alist-get 'login (alist-get 'user issue))
                    (alist-get 'login (alist-get 'author issue)) "")))
    (format "%s  %s  %s  %s"
            (gitctl--trunc (format "#%d" num) gitctl-number-width)
            (gitctl--trunc title gitctl-title-width)
            (gitctl--trunc state gitctl-state-width)
            (gitctl--trunc auth gitctl-author-width))))

(define-derived-mode gitctl-issues-mode special-mode "Gitctl:Issues"
  "Major mode for the gitctl issue list."
  (setq truncate-lines t)
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "RET") #'gitctl-issue-open)
    (evil-local-set-key 'motion (kbd "RET") #'gitctl-issue-open)
    (evil-local-set-key 'normal (kbd "C")   #'gitctl-create-issue)
    (evil-local-set-key 'normal (kbd "o")   (lambda () (interactive) (setq gitctl--filter "open") (gitctl-issues-refresh)))
    (evil-local-set-key 'normal (kbd "c")   (lambda () (interactive) (setq gitctl--filter "closed") (gitctl-issues-refresh)))
    (evil-local-set-key 'normal (kbd "a")   (lambda () (interactive) (setq gitctl--filter "all") (gitctl-issues-refresh)))
    (evil-local-set-key 'normal (kbd "g r") #'gitctl-issues-refresh)
    (evil-local-set-key 'motion (kbd "g r") #'gitctl-issues-refresh)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

(defun gitctl-issue-open ()
  "Open detail for issue under cursor."
  (interactive)
  (let ((item (gitctl--item-at-line gitctl--items)))
    (when item
      (gitctl--open-issue-detail item (current-buffer)))))

(defun gitctl-issues-refresh ()
  "Refresh the issue list."
  (interactive)
  (gitctl--issues-fetch (current-buffer)
                        (plist-get gitctl--context :repo)
                        gitctl--filter))

(defun gitctl--open-issue-detail (issue parent-buf)
  "Open detail for ISSUE alist with PARENT-BUF as back target."
  (let* ((num  (or (alist-get 'number issue) 0))
         (repo (plist-get gitctl--context :repo))
         (buf  (get-buffer-create (format "*gitctl:issue:%s#%d*" repo num))))
    (switch-to-buffer buf)
    (unless (eq major-mode 'gitctl-issue-detail-mode)
      (gitctl-issue-detail-mode))
    (setq gitctl--context (list :repo repo :number num :issue issue)
          gitctl--parent-buf parent-buf)
    (gitctl--issue-detail-render buf issue)))

(defun gitctl--issue-detail-render (buf issue)
  "Render issue detail into BUF."
  (with-current-buffer buf
    (let ((inhibit-read-only t))
      (erase-buffer)
      (let* ((num   (or (alist-get 'number issue) 0))
             (title (or (alist-get 'title issue) ""))
             (state (or (alist-get 'state issue) ""))
             (auth  (or (alist-get 'login (alist-get 'user issue))
                        (alist-get 'login (alist-get 'author issue)) ""))
             (body  (or (alist-get 'body issue) ""))
             (url   (or (alist-get 'html_url issue) "")))
        (gitctl--render-header (format "Issue #%d: %s" num title))
        (insert (format "  State:  %s\n" state))
        (insert (format "  Author: %s\n" auth))
        (insert (format "  URL:    %s\n\n" url))
        (let ((start (point)))
          (insert (make-string 40 ?─) "\n")
          (put-text-property start (point) 'font-lock-face 'gitctl-separator-face))
        (insert (if (string-empty-p body) "(no description)" body) "\n")
        (insert "\n  c=Close  r=Reopen  b=Browse  BS=Back\n"))
      (set-buffer-modified-p nil)
      (goto-char (point-min)))))

(define-derived-mode gitctl-issue-detail-mode special-mode "Gitctl:Issue"
  "Major mode for a gitctl issue detail view."
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "c")   #'gitctl-close-issue)
    (evil-local-set-key 'normal (kbd "r")   #'gitctl-reopen-issue)
    (evil-local-set-key 'normal (kbd "b")   #'gitctl-browse-item)
    (evil-local-set-key 'motion (kbd "b")   #'gitctl-browse-item)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

(defun gitctl-close-issue ()
  "Close the current issue."
  (interactive)
  (let* ((num  (plist-get gitctl--context :number))
         (repo (plist-get gitctl--context :repo)))
    (when (or (not gitctl-confirm-actions)
              (y-or-n-p (format "Close issue #%d?" num)))
      (gitctl--run-async
       (list "issue" "close" (number-to-string num) "--repo" repo)
       (lambda (ok output)
         (if ok (message "gitctl: issue #%d closed" num)
           (message "gitctl: close failed: %s" output)))))))

(defun gitctl-reopen-issue ()
  "Reopen the current issue."
  (interactive)
  (let* ((num  (plist-get gitctl--context :number))
         (repo (plist-get gitctl--context :repo)))
    (gitctl--run-async
     (list "issue" "reopen" (number-to-string num) "--repo" repo)
     (lambda (ok output)
       (if ok (message "gitctl: issue #%d reopened" num)
         (message "gitctl: reopen failed: %s" output))))))

;; ============================================================================
;; Simple list modes (releases, ci, commits, labels, mirrors,
;;                   notifications, webhooks, keys)
;; ============================================================================

(defmacro gitctl--define-simple-list-mode (name lighter fetch-fn format-fn detail-fn)
  "Define a simple list mode NAME with LIGHTER, FETCH-FN, FORMAT-FN, DETAIL-FN."
  `(progn
     (define-derived-mode ,name special-mode ,lighter
       ,(format "Major mode for gitctl %s list." lighter)
       (setq truncate-lines t)
       (when (bound-and-true-p evil-mode)
         (evil-local-set-key 'normal (kbd "RET") (lambda () (interactive)
                                                   (let ((item (gitctl--item-at-line gitctl--items)))
                                                     (when item (funcall ,detail-fn item (current-buffer))))))
         (evil-local-set-key 'motion (kbd "RET") (lambda () (interactive)
                                                   (let ((item (gitctl--item-at-line gitctl--items)))
                                                     (when item (funcall ,detail-fn item (current-buffer))))))
         (evil-local-set-key 'normal (kbd "g r") (lambda () (interactive) (funcall ,fetch-fn (current-buffer) (plist-get gitctl--context :repo))))
         (evil-local-set-key 'motion (kbd "g r") (lambda () (interactive) (funcall ,fetch-fn (current-buffer) (plist-get gitctl--context :repo))))
         (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
         (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
         (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
         (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))))

(defun gitctl--generic-detail-render (buf title item)
  "Render a generic JSON item detail into BUF with TITLE."
  (with-current-buffer buf
    (let ((inhibit-read-only t))
      (erase-buffer)
      (gitctl--render-header title)
      (dolist (pair item)
        (when (cdr pair)
          (insert (format "  %-20s %s\n"
                          (format "%s:" (car pair))
                          (cdr pair)))))
      (set-buffer-modified-p nil)
      (goto-char (point-min)))))

(defun gitctl--releases-fetch (buf repo)
  "Fetch releases for REPO into BUF."
  (gitctl--run-async
   (append (list "release" "list" "-o" "json"
                 "--limit" (number-to-string gitctl-default-limit))
           (when repo (list "--repo" repo)))
   (lambda (ok output)
     (when (buffer-live-p buf)
       (with-current-buffer buf
         (if ok
             (progn
               (setq gitctl--items (or (gitctl--parse-json output) '()))
               (gitctl--list-render buf "Releases" #'gitctl--release-format-line))
           (message "gitctl: failed to fetch releases: %s" output)))))))

(defun gitctl--release-format-line (rel)
  "Format release REL as a display line."
  (let* ((tag  (or (alist-get 'tag_name rel) ""))
         (name (or (alist-get 'name rel) tag))
         (date (or (alist-get 'created_at rel) ""))
         (pre  (if (alist-get 'prerelease rel) "[pre]" "")))
    (format "%s  %s  %s"
            (gitctl--trunc tag 15)
            (gitctl--trunc name gitctl-title-width)
            (concat (gitctl--trunc (substring date 0 (min 10 (length date))) gitctl-date-width) " " pre))))

(define-derived-mode gitctl-releases-mode special-mode "Gitctl:Releases"
  "Major mode for the gitctl release list."
  (setq truncate-lines t)
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "RET") (lambda () (interactive)
                                              (let ((item (gitctl--item-at-line gitctl--items)))
                                                (when item
                                                  (let ((buf (get-buffer-create "*gitctl:release*")))
                                                    (switch-to-buffer buf)
                                                    (special-mode)
                                                    (setq gitctl--parent-buf (current-buffer))
                                                    (gitctl--generic-detail-render buf "Release" item))))))
    (evil-local-set-key 'motion (kbd "RET") (lambda () (interactive)
                                              (let ((item (gitctl--item-at-line gitctl--items)))
                                                (when item
                                                  (let ((buf (get-buffer-create "*gitctl:release*")))
                                                    (switch-to-buffer buf)
                                                    (special-mode)
                                                    (setq gitctl--parent-buf (current-buffer))
                                                    (gitctl--generic-detail-render buf "Release" item))))))
    (evil-local-set-key 'normal (kbd "g r") #'gitctl-releases-refresh)
    (evil-local-set-key 'motion (kbd "g r") #'gitctl-releases-refresh)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

(defun gitctl-releases-refresh ()
  "Refresh the releases list."
  (interactive)
  (gitctl--releases-fetch (current-buffer) (plist-get gitctl--context :repo)))

(defun gitctl--ci-fetch (buf repo)
  "Fetch CI pipelines for REPO into BUF."
  (gitctl--run-async
   (append (list "ci" "list" "-o" "json"
                 "--limit" (number-to-string gitctl-default-limit))
           (when repo (list "--repo" repo)))
   (lambda (ok output)
     (when (buffer-live-p buf)
       (with-current-buffer buf
         (if ok
             (progn
               (setq gitctl--items (or (gitctl--parse-json output) '()))
               (gitctl--list-render buf "CI Pipelines"
                                    (lambda (ci)
                                      (let* ((id     (or (alist-get 'id ci) ""))
                                             (status (or (alist-get 'status ci) ""))
                                             (ref    (or (alist-get 'ref ci) ""))
                                             (date   (or (alist-get 'created_at ci) "")))
                                        (format "%s  %s  %s  %s"
                                                (gitctl--trunc (format "%s" id) 8)
                                                (gitctl--trunc status 10)
                                                (gitctl--trunc ref 20)
                                                (gitctl--trunc (substring date 0 (min 10 (length date))) gitctl-date-width))))))
           (message "gitctl: failed to fetch CI: %s" output)))))))

(define-derived-mode gitctl-ci-mode special-mode "Gitctl:CI"
  "Major mode for the gitctl CI pipeline list."
  (setq truncate-lines t)
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "g r") #'gitctl-ci-refresh)
    (evil-local-set-key 'motion (kbd "g r") #'gitctl-ci-refresh)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

(defun gitctl-ci-refresh ()
  "Refresh CI list."
  (interactive)
  (gitctl--ci-fetch (current-buffer) (plist-get gitctl--context :repo)))

;; Generic simple list mode for commits, labels, mirrors, notifications,
;; webhooks, keys — all share the same basic pattern.

(defun gitctl--make-generic-list-mode-keymaps (refresh-fn)
  "Register standard keymaps in current mode, calling REFRESH-FN on gr."
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "g r") refresh-fn)
    (evil-local-set-key 'motion (kbd "g r") refresh-fn)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

(define-derived-mode gitctl-commits-mode special-mode "Gitctl:Commits"
  "Major mode for the gitctl commit list."
  (setq truncate-lines t)
  (gitctl--make-generic-list-mode-keymaps #'gitctl-commits-refresh))

(defun gitctl-commits-refresh ()
  "Refresh commits list."
  (interactive)
  (gitctl--run-async
   (append (list "commit" "list" "-o" "json" "--limit" (number-to-string gitctl-default-limit))
           (when (plist-get gitctl--context :repo) (list "--repo" (plist-get gitctl--context :repo))))
   (lambda (ok output)
     (when (buffer-live-p (current-buffer))
       (if ok
           (progn
             (setq gitctl--items (or (gitctl--parse-json output) '()))
             (gitctl--list-render (current-buffer) "Commits"
                                  (lambda (c)
                                    (let* ((sha     (or (alist-get 'sha c) ""))
                                           (msg     (or (alist-get 'message c)
                                                        (alist-get 'commit_message c) ""))
                                           (msg-1st (car (split-string msg "\n"))))
                                      (format "%s  %s"
                                              (gitctl--trunc (substring sha 0 (min 8 (length sha))) 8)
                                              (gitctl--trunc msg-1st gitctl-title-width))))))
         (message "gitctl: failed to fetch commits: %s" output))))))

(define-derived-mode gitctl-labels-mode special-mode "Gitctl:Labels"
  "Major mode for the gitctl label list."
  (setq truncate-lines t)
  (gitctl--make-generic-list-mode-keymaps #'gitctl-labels-refresh))

(defun gitctl-labels-refresh ()
  "Refresh labels list."
  (interactive)
  (gitctl--run-async
   (append (list "label" "list" "-o" "json")
           (when (plist-get gitctl--context :repo) (list "--repo" (plist-get gitctl--context :repo))))
   (lambda (ok output)
     (when (buffer-live-p (current-buffer))
       (if ok
           (progn
             (setq gitctl--items (or (gitctl--parse-json output) '()))
             (gitctl--list-render (current-buffer) "Labels"
                                  (lambda (l)
                                    (format "%s  %s"
                                            (gitctl--trunc (or (alist-get 'name l) "") 20)
                                            (gitctl--trunc (or (alist-get 'color l) "") 8)))))
         (message "gitctl: failed to fetch labels: %s" output))))))

(define-derived-mode gitctl-mirrors-mode special-mode "Gitctl:Mirrors"
  "Major mode for the gitctl mirror list."
  (setq truncate-lines t)
  (gitctl--make-generic-list-mode-keymaps #'gitctl-mirrors-refresh))

(defun gitctl-mirrors-refresh ()
  "Refresh mirrors list."
  (interactive)
  (gitctl--run-async
   (append (list "mirror" "list" "-o" "json")
           (when (plist-get gitctl--context :repo) (list "--repo" (plist-get gitctl--context :repo))))
   (lambda (ok output)
     (when (buffer-live-p (current-buffer))
       (if ok
           (progn
             (setq gitctl--items (or (gitctl--parse-json output) '()))
             (gitctl--list-render (current-buffer) "Mirrors"
                                  (lambda (m)
                                    (gitctl--trunc (or (alist-get 'remote_url m)
                                                       (alist-get 'remote_address m)
                                                       (format "%s" m)) 60))))
         (message "gitctl: failed to fetch mirrors: %s" output))))))

(define-derived-mode gitctl-notifications-mode special-mode "Gitctl:Notifications"
  "Major mode for the gitctl notification list."
  (setq truncate-lines t)
  (gitctl--make-generic-list-mode-keymaps #'gitctl-notifications-refresh))

(defun gitctl-notifications-refresh ()
  "Refresh notifications list."
  (interactive)
  (gitctl--run-async
   (list "notification" "list" "-o" "json" "--limit" (number-to-string gitctl-default-limit))
   (lambda (ok output)
     (when (buffer-live-p (current-buffer))
       (if ok
           (progn
             (setq gitctl--items (or (gitctl--parse-json output) '()))
             (gitctl--list-render (current-buffer) "Notifications"
                                  (lambda (n)
                                    (format "%s  %s"
                                            (gitctl--trunc (or (alist-get 'subject_type n) "") 10)
                                            (gitctl--trunc (or (alist-get 'subject_title n)
                                                               (alist-get 'title n) "") gitctl-title-width)))))
         (message "gitctl: failed to fetch notifications: %s" output))))))

(define-derived-mode gitctl-webhooks-mode special-mode "Gitctl:Webhooks"
  "Major mode for the gitctl webhook list."
  (setq truncate-lines t)
  (gitctl--make-generic-list-mode-keymaps #'gitctl-webhooks-refresh))

(defun gitctl-webhooks-refresh ()
  "Refresh webhooks list."
  (interactive)
  (gitctl--run-async
   (append (list "webhook" "list" "-o" "json")
           (when (plist-get gitctl--context :repo) (list "--repo" (plist-get gitctl--context :repo))))
   (lambda (ok output)
     (when (buffer-live-p (current-buffer))
       (if ok
           (progn
             (setq gitctl--items (or (gitctl--parse-json output) '()))
             (gitctl--list-render (current-buffer) "Webhooks"
                                  (lambda (w)
                                    (gitctl--trunc (or (alist-get 'config_url w)
                                                       (alist-get 'url w)
                                                       (format "%s" w)) 60))))
         (message "gitctl: failed to fetch webhooks: %s" output))))))

(define-derived-mode gitctl-keys-mode special-mode "Gitctl:SSHKeys"
  "Major mode for the gitctl SSH key list."
  (setq truncate-lines t)
  (gitctl--make-generic-list-mode-keymaps #'gitctl-keys-refresh))

(defun gitctl-keys-refresh ()
  "Refresh SSH keys list."
  (interactive)
  (gitctl--run-async
   (list "key" "list" "-o" "json")
   (lambda (ok output)
     (when (buffer-live-p (current-buffer))
       (if ok
           (progn
             (setq gitctl--items (or (gitctl--parse-json output) '()))
             (gitctl--list-render (current-buffer) "SSH Keys"
                                  (lambda (k)
                                    (format "%s  %s"
                                            (gitctl--trunc (or (alist-get 'title k) "") 30)
                                            (gitctl--trunc (or (alist-get 'key k) "") 30)))))
         (message "gitctl: failed to fetch keys: %s" output))))))

;; ============================================================================
;; Browse mode — search/filter repos
;; ============================================================================

(defun gitctl--browse-handle-write ()
  "Handle :w in browse mode — fetch repos with current filter fields.
Returns t to prevent file write."
  (let* ((lines   (split-string (buffer-string) "\n"))
         (get-val (lambda (label)
                    (let ((line (seq-find (lambda (l) (string-prefix-p (concat label ":") l)) lines)))
                      (when line
                        (string-trim (substring line (1+ (length label))))))))
         (query   (funcall get-val "Query"))
         (topic   (funcall get-val "Topic"))
         (lang    (funcall get-val "Language"))
         (args    (append (list "repo" "search" "-o" "json")
                          (when (and query (not (string-empty-p query))) (list "--query" query))
                          (when (and topic (not (string-empty-p topic))) (list "--topic" topic))
                          (when (and lang  (not (string-empty-p lang)))  (list "--language" lang)))))
    (gitctl--run-async args
      (lambda (ok output)
        (when (buffer-live-p (current-buffer))
          (if ok
              (progn
                (setq gitctl--items (or (gitctl--parse-json output) '()))
                (let ((inhibit-read-only nil))
                  (goto-char (point-max))
                  (let ((start (point)))
                    (insert "\n" (make-string 40 ?─) "\n")
                    (put-text-property start (point) 'font-lock-face 'gitctl-separator-face))
                  (if (null gitctl--items)
                      (insert "(no results)\n")
                    (dolist (repo gitctl--items)
                      (insert (format "%s  %s\n"
                                      (gitctl--trunc (or (alist-get 'full_name repo) "") gitctl-name-width)
                                      (gitctl--trunc (or (alist-get 'description repo) "") gitctl-desc-width)))))))
            (message "gitctl: search failed: %s" output))))))
  (set-buffer-modified-p nil)
  t)

(define-derived-mode gitctl-browse-mode text-mode "Gitctl:Browse"
  "Major mode for the gitctl repo browse/search buffer.
Type :w to search with the current filter values."
  (add-hook 'write-contents-functions #'gitctl--browse-handle-write nil t)
  (setq buffer-file-name
        (expand-file-name (format "gitctl-browse--%d" (emacs-pid))
                          temporary-file-directory))
  (set-buffer-modified-p nil)
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "RET") #'gitctl-browse-open-repo)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

(defun gitctl-browse-open-repo ()
  "Open repo detail for item under cursor in browse results."
  (interactive)
  (let ((item (gitctl--item-at-line gitctl--items)))
    (when item
      (gitctl--open-repo-detail item (current-buffer)))))

;; ============================================================================
;; Form mode — create / edit items
;; ============================================================================

(defvar-local gitctl-form--submit-fn nil
  "Function to call with parsed field alist when form is submitted (:w).")

(defvar-local gitctl-form--fields nil
  "List of field name strings expected in this form.")

(defun gitctl--form-handle-write ()
  "Handle :w in form mode — parse fields and call gitctl-form--submit-fn.
Returns t to prevent file write."
  (let* ((lines  (split-string (buffer-string) "\n"))
         (fields (make-hash-table :test #'equal)))
    (dolist (line lines)
      (when (string-match "^\\([A-Za-z_ ]+\\):\\s-*\\(.*\\)$" line)
        (puthash (string-trim (match-string 1 line))
                 (string-trim (match-string 2 line))
                 fields)))
    (when gitctl-form--submit-fn
      (funcall gitctl-form--submit-fn fields)))
  (set-buffer-modified-p nil)
  t)

(define-derived-mode gitctl-form-mode text-mode "Gitctl:Form"
  "Major mode for gitctl create/edit forms.  :w submits the form."
  (add-hook 'write-contents-functions #'gitctl--form-handle-write nil t)
  (setq buffer-file-name
        (expand-file-name (format "gitctl-form--%d" (emacs-pid))
                          temporary-file-directory))
  (set-buffer-modified-p nil)
  (when (bound-and-true-p evil-mode)
    (evil-local-set-key 'normal (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'motion (kbd "DEL") #'gitctl--go-back)
    (evil-local-set-key 'normal (kbd "q")   #'kill-current-buffer)
    (evil-local-set-key 'motion (kbd "q")   #'kill-current-buffer)))

(defun gitctl--open-form (title fields submit-fn parent-buf)
  "Open a form buffer with TITLE, FIELDS list, SUBMIT-FN, and PARENT-BUF."
  (let ((buf (generate-new-buffer (format "*gitctl:form:%s*" title))))
    (switch-to-buffer buf)
    (gitctl-form-mode)
    (setq gitctl-form--submit-fn submit-fn
          gitctl-form--fields fields
          gitctl--parent-buf parent-buf)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert "# Fill in the fields below, then :w to submit.\n")
      (insert "# Leave blank to skip optional fields.\n\n")
      (dolist (field fields)
        (insert (format "%s: \n" field))))
    (set-buffer-modified-p nil)
    (goto-char (point-min))
    (re-search-forward "^[A-Za-z]" nil t)
    (end-of-line)))

;; ============================================================================
;; Navigation helpers triggered from repo detail
;; ============================================================================

(defun gitctl--open-subview (mode fetch-fn title)
  "Open a sub-view buffer in MODE, fetch with FETCH-FN, titled TITLE."
  (let* ((repo    (plist-get gitctl--context :repo))
         (buf-name (format "*gitctl:%s:%s*" title repo))
         (parent  (current-buffer))
         (buf     (get-buffer-create buf-name)))
    (switch-to-buffer buf)
    (unless (eq major-mode mode)
      (funcall mode))
    (setq gitctl--context (list :repo repo)
          gitctl--parent-buf parent)
    (funcall fetch-fn buf repo)))

(defun gitctl-open-prs ()
  "Open PR list for the current repo."
  (interactive)
  (gitctl--open-subview 'gitctl-prs-mode
                        (lambda (buf repo) (gitctl--prs-fetch buf repo "open"))
                        "prs"))

(defun gitctl-open-issues ()
  "Open issue list for the current repo."
  (interactive)
  (gitctl--open-subview 'gitctl-issues-mode
                        (lambda (buf repo) (gitctl--issues-fetch buf repo "open"))
                        "issues"))

(defun gitctl-open-releases ()
  "Open releases list for the current repo."
  (interactive)
  (gitctl--open-subview 'gitctl-releases-mode #'gitctl--releases-fetch "releases"))

(defun gitctl-open-ci ()
  "Open CI pipeline list for the current repo."
  (interactive)
  (gitctl--open-subview 'gitctl-ci-mode #'gitctl--ci-fetch "ci"))

(defun gitctl-open-labels ()
  "Open labels list for the current repo."
  (interactive)
  (gitctl--open-subview 'gitctl-labels-mode
                        (lambda (buf repo)
                          (with-current-buffer buf
                            (setq gitctl--context (list :repo repo)))
                          (gitctl-labels-refresh))
                        "labels"))

(defun gitctl-open-commits ()
  "Open commits list for the current repo."
  (interactive)
  (gitctl--open-subview 'gitctl-commits-mode
                        (lambda (buf repo)
                          (with-current-buffer buf
                            (setq gitctl--context (list :repo repo)))
                          (gitctl-commits-refresh))
                        "commits"))

(defun gitctl-open-mirrors ()
  "Open mirrors list for the current repo."
  (interactive)
  (gitctl--open-subview 'gitctl-mirrors-mode
                        (lambda (buf repo)
                          (with-current-buffer buf
                            (setq gitctl--context (list :repo repo)))
                          (gitctl-mirrors-refresh))
                        "mirrors"))

(defun gitctl-open-notifications ()
  "Open notifications for the current user."
  (interactive)
  (let ((parent (current-buffer))
        (buf (get-buffer-create "*gitctl:notifications*")))
    (switch-to-buffer buf)
    (unless (eq major-mode 'gitctl-notifications-mode)
      (gitctl-notifications-mode))
    (setq gitctl--parent-buf parent)
    (gitctl-notifications-refresh)))

(defun gitctl-open-webhooks ()
  "Open webhooks list for the current repo."
  (interactive)
  (gitctl--open-subview 'gitctl-webhooks-mode
                        (lambda (buf repo)
                          (with-current-buffer buf
                            (setq gitctl--context (list :repo repo)))
                          (gitctl-webhooks-refresh))
                        "webhooks"))

(defun gitctl-open-keys ()
  "Open SSH keys list."
  (interactive)
  (let ((parent (current-buffer))
        (buf (get-buffer-create "*gitctl:keys*")))
    (switch-to-buffer buf)
    (unless (eq major-mode 'gitctl-keys-mode)
      (gitctl-keys-mode))
    (setq gitctl--parent-buf parent)
    (gitctl-keys-refresh)))

(defun gitctl-open-status ()
  "Open status view for the current repo."
  (interactive)
  (let* ((repo   (plist-get gitctl--context :repo))
         (parent (current-buffer))
         (buf    (get-buffer-create (format "*gitctl:status:%s*" repo))))
    (switch-to-buffer buf)
    (special-mode)
    (setq gitctl--parent-buf parent)
    (gitctl--run-async
     (append (list "status" "-o" "json")
             (when repo (list "--repo" repo)))
     (lambda (ok output)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (let ((inhibit-read-only t))
             (erase-buffer)
             (if ok
                 (progn
                   (gitctl--render-header (format "Status: %s" (or repo "(current)")))
                   (insert output "\n"))
               (insert "Failed to fetch status: " output "\n")))
           (set-buffer-modified-p nil)
           (goto-char (point-min))))))))

;; ============================================================================
;; Shared actions
;; ============================================================================

(defun gitctl-browse-item ()
  "Open the current item's URL in the browser."
  (interactive)
  (let* ((item (gitctl--item-at-line gitctl--items))
         (url  (or (and item (alist-get 'html_url item))
                   (and gitctl--context
                        (plist-get gitctl--context :html_url)))))
    (if url
        (browse-url url)
      (message "gitctl: no URL for this item"))))

(defun gitctl-star-item ()
  "Star the repo under cursor."
  (interactive)
  (let* ((item (gitctl--item-at-line gitctl--items))
         (name (and item (alist-get 'full_name item))))
    (when name
      (gitctl--run-async (list "repo" "star" "--repo" name)
        (lambda (ok _) (if ok (message "gitctl: starred %s" name)
                        (message "gitctl: star failed")))))))

(defun gitctl-unstar-item ()
  "Unstar the repo under cursor."
  (interactive)
  (let* ((item (gitctl--item-at-line gitctl--items))
         (name (and item (alist-get 'full_name item))))
    (when name
      (gitctl--run-async (list "repo" "unstar" "--repo" name)
        (lambda (ok _) (if ok (message "gitctl: unstarred %s" name)
                        (message "gitctl: unstar failed")))))))

(defun gitctl-create-repo ()
  "Open a form to create a new repository."
  (interactive)
  (gitctl--open-form "create-repo"
                     '("Name" "Description" "Visibility" "Template")
                     (lambda (fields)
                       (let* ((name (gethash "Name" fields))
                              (desc (gethash "Description" fields ""))
                              (vis  (gethash "Visibility" fields "public")))
                         (when (and name (not (string-empty-p name)))
                           (gitctl--run-async
                            (append (list "repo" "create" name)
                                    (unless (string-empty-p desc) (list "--description" desc))
                                    (list "--visibility" vis))
                            (lambda (ok output)
                              (if ok
                                  (progn (message "gitctl: repo created")
                                         (kill-current-buffer))
                                (message "gitctl: create failed: %s" output)))))))
                     (current-buffer)))

(defun gitctl-create-pr ()
  "Open a form to create a new PR."
  (interactive)
  (gitctl--open-form "create-pr"
                     '("Title" "Body" "Base" "Head")
                     (lambda (fields)
                       (let* ((title (gethash "Title" fields))
                              (body  (gethash "Body" fields ""))
                              (base  (gethash "Base" fields "main"))
                              (head  (gethash "Head" fields ""))
                              (repo  (plist-get gitctl--context :repo)))
                         (when (and title (not (string-empty-p title)))
                           (gitctl--run-async
                            (append (list "pr" "create"
                                          "--title" title
                                          "--base" base)
                                    (unless (string-empty-p head) (list "--head" head))
                                    (unless (string-empty-p body) (list "--body" body))
                                    (when repo (list "--repo" repo)))
                            (lambda (ok output)
                              (if ok
                                  (progn (message "gitctl: PR created")
                                         (kill-current-buffer))
                                (message "gitctl: PR create failed: %s" output)))))))
                     (current-buffer)))

(defun gitctl-create-issue ()
  "Open a form to create a new issue."
  (interactive)
  (gitctl--open-form "create-issue"
                     '("Title" "Body")
                     (lambda (fields)
                       (let* ((title (gethash "Title" fields))
                              (body  (gethash "Body" fields ""))
                              (repo  (plist-get gitctl--context :repo)))
                         (when (and title (not (string-empty-p title)))
                           (gitctl--run-async
                            (append (list "issue" "create" "--title" title)
                                    (unless (string-empty-p body) (list "--body" body))
                                    (when repo (list "--repo" repo)))
                            (lambda (ok output)
                              (if ok
                                  (progn (message "gitctl: issue created")
                                         (kill-current-buffer))
                                (message "gitctl: issue create failed: %s" output)))))))
                     (current-buffer)))

(defun gitctl-edit-repo ()
  "Open a form to edit the current repo."
  (interactive)
  (let ((repo (plist-get gitctl--context :repo)))
    (when repo
      (gitctl--open-form (format "edit-repo:%s" repo)
                         '("Description" "Visibility" "Website")
                         (lambda (fields)
                           (let ((desc (gethash "Description" fields ""))
                                 (vis  (gethash "Visibility" fields ""))
                                 (web  (gethash "Website" fields "")))
                             (gitctl--run-async
                              (append (list "repo" "edit" "--repo" repo)
                                      (unless (string-empty-p desc) (list "--description" desc))
                                      (unless (string-empty-p vis)  (list "--visibility" vis))
                                      (unless (string-empty-p web)  (list "--website" web)))
                              (lambda (ok output)
                                (if ok
                                    (progn (message "gitctl: repo updated")
                                           (kill-current-buffer))
                                  (message "gitctl: edit failed: %s" output))))))
                         (current-buffer)))))

;; ============================================================================
;; Public API
;; ============================================================================

;;;###autoload
(defun gitctl-repos ()
  "Open the gitctl repository list."
  (interactive)
  (let ((buf (get-buffer-create "*gitctl:repos*")))
    (switch-to-buffer buf)
    (unless (eq major-mode 'gitctl-repos-mode)
      (gitctl-repos-mode))
    (gitctl--repos-fetch buf)))

;;;###autoload
(defun gitctl-browse ()
  "Open the gitctl repository browser/search."
  (interactive)
  (let ((buf (generate-new-buffer "*gitctl:browse*")))
    (switch-to-buffer buf)
    (gitctl-browse-mode)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert "# Search for repositories.  Fill filters below, then :w to search.\n\n")
      (insert "Query: \n")
      (insert "Topic: \n")
      (insert "Language: \n"))
    (set-buffer-modified-p nil)
    (goto-char (point-min))
    (search-forward "Query: " nil t)))

;;;###autoload
(defun gitctl-open (&optional view)
  "Open a gitctl VIEW (repos, prs, issues, releases, etc.).
Without VIEW, opens the repo list."
  (interactive "sView (repos/prs/issues/releases/ci/labels/commits/notifications/webhooks/keys/browse): ")
  (pcase (and view (string-trim view))
    ((or "" "repos")     (gitctl-repos))
    ((pred null)         (gitctl-repos))
    ("browse"            (gitctl-browse))
    ("prs"               (gitctl--open-subview 'gitctl-prs-mode
                                               (lambda (buf repo) (gitctl--prs-fetch buf repo "open")) "prs"))
    ("issues"            (gitctl--open-subview 'gitctl-issues-mode
                                               (lambda (buf repo) (gitctl--issues-fetch buf repo "open")) "issues"))
    ("releases"          (gitctl--open-subview 'gitctl-releases-mode #'gitctl--releases-fetch "releases"))
    ("ci"                (gitctl--open-subview 'gitctl-ci-mode #'gitctl--ci-fetch "ci"))
    ("notifications"     (gitctl-open-notifications))
    ("keys"              (gitctl-open-keys))
    (_                   (gitctl-repos))))

;; ============================================================================
;; Evil Ex commands
;; ============================================================================

(with-eval-after-load 'evil
  (evil-ex-define-cmd "Gitctl"      #'gitctl-open)
  (evil-ex-define-cmd "GitctlBrowse" #'gitctl-browse)
  (evil-ex-define-cmd "GitctlHelp"
    (lambda ()
      (interactive)
      (let ((buf (get-buffer-create "*gitctl:help*")))
        (switch-to-buffer buf)
        (special-mode)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert "gitctl-emacs — Git forge management\n\n")
          (insert "Commands:\n")
          (insert "  :Gitctl repos           — Repository list\n")
          (insert "  :Gitctl prs             — PR list\n")
          (insert "  :Gitctl issues          — Issue list\n")
          (insert "  :Gitctl releases        — Release list\n")
          (insert "  :Gitctl ci              — CI pipeline list\n")
          (insert "  :Gitctl notifications   — Notification list\n")
          (insert "  :Gitctl keys            — SSH key list\n")
          (insert "  :GitctlBrowse           — Repo browser\n\n")
          (insert "In list views:\n")
          (insert "  RET  — open detail\n")
          (insert "  C    — create new\n")
          (insert "  b    — open in browser\n")
          (insert "  gr   — refresh\n")
          (insert "  BS   — go back\n")
          (insert "  q    — close\n"))
        (set-buffer-modified-p nil)
        (goto-char (point-min))
        (when (bound-and-true-p evil-mode)
          (evil-local-set-key 'normal (kbd "q") #'kill-current-buffer)
          (evil-local-set-key 'motion (kbd "q") #'kill-current-buffer))))))

(provide 'gitctl-emacs)
;;; gitctl-emacs.el ends here
