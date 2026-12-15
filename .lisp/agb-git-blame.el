;;; agb-git-blame.el --- Interactive git blame mode  -*- lexical-binding: t; -*-

(require 'diff-mode)
(require 'cl-lib)
(require 'hl-line)

;; Faces for syntax highlighting
(defface agb-git-blame-hash-face
  '((t :inherit font-lock-constant-face :weight bold))
  "Face for commit hashes in git blame output."
  :group 'agb-git-blame)

(defface agb-git-blame-author-face
  '((t :inherit font-lock-function-name-face))
  "Face for author names in git blame output."
  :group 'agb-git-blame)

(defface agb-git-blame-date-face
  '((t :inherit font-lock-comment-face))
  "Face for dates in git blame output."
  :group 'agb-git-blame)

(defface agb-git-blame-line-number-face
  '((t :inherit line-number))
  "Face for line numbers in git blame output."
  :group 'agb-git-blame)

(defface agb-git-blame-boundary-face
  '((t :inherit font-lock-warning-face))
  "Face for boundary commits (^) in git blame output."
  :group 'agb-git-blame)

(defface agb-git-blame-current-line-hash-face
  '((t :foreground "green" :weight bold))
  "Face for the commit hash on the current line."
  :group 'agb-git-blame)

(defvar-local agb-git-blame--current-hash-overlay nil
  "Overlay used to highlight the hash on the current line.")

(defvar agb-git-blame-font-lock-keywords
  `(;; Boundary commit (starts with ^)
    ("^\\(\\^[0-9a-f]+\\)" 1 'agb-git-blame-boundary-face)
    ;; Regular commit hash at start of line
    ("^\\([0-9a-f]\\{7,40\\}\\)" 1 'agb-git-blame-hash-face)
    ;; Author name (between hash and date, inside parens)
    ("^[0-9a-f^]+ (\\([^0-9]+\\)" 1 'agb-git-blame-author-face)
    ;; Date (various formats)
    ("\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\} [0-9:]+\\( [+-][0-9]+\\)?\\)" 1 'agb-git-blame-date-face)
    ;; Relative date
    ("\\([0-9]+ \\(seconds?\\|minutes?\\|hours?\\|days?\\|weeks?\\|months?\\|years?\\) ago\\)" 1 'agb-git-blame-date-face)
    ;; Line number before the closing paren
    ("\\s-+\\([0-9]+\\))\\s-" 1 'agb-git-blame-line-number-face))
  "Font-lock keywords for agb-git-blame-mode.")

(defvar agb-git-blame-mode-hook nil
  "Hook run after entering agb-git-blame-mode.")
(defvar agb-git-blame-last-temp-buffer nil
  "Last temporary buffer created for showing diffs or revisions.")
(defvar-local agb-git-blame-last-file nil
  "The file being blamed in this buffer.")
(defvar-local agb-git-blame-commit-chain nil
  "Stack of blames visited, for navigation with `n'.
Each entry is a list (REVISION FILE LINE). The car is the current view.")
(defvar agb-git-blame-last-blame-buffer nil
  "Last blame buffer created, for reuse when `agb-git-blame-reuse-buffers' is t.")
(defvar agb-git-blame-showing-smaller nil
  "Whether to use short blame format (-s flag).")
(defcustom agb-git-blame-date-format "format:%Y-%m-%d %H:%M"
  "Date format for git blame output.
Common values: \"relative\", \"local\", \"iso\", \"short\", \"human\".
Can also be a strftime format like \"format:%Y-%m-%d %H:%M\"."
  :group 'agb-git-blame
  :type '(choice (const :tag "ISO-like (2025-01-31 14:30)" "format:%Y-%m-%d %H:%M")
                 (const :tag "Month name (Jan 31 2025 14:30)" "format:%b %d %Y %H:%M")
                 (const :tag "Relative (e.g., 2 hours ago)" "relative")
                 (const :tag "ISO 8601" "iso")
                 (const :tag "Short (YYYY-MM-DD)" "short")
                 (string :tag "Custom format")))
(defcustom agb-git-blame-reuse-buffers
  t
  "Whether to reuse temp buffers for agb-git-blame."
  :group 'agb-git-blame
  :type 'boolean)

(defcustom agb-git-blame-follow-renames
  nil
  "Whether to follow file renames when blaming.
When non-nil, uses git blame -C -C -C to detect copies and renames.
Warning: This can be very slow on large repositories."
  :group 'agb-git-blame
  :type 'boolean)

(defcustom agb-git-blame-track-moves t
  "When non-nil, `p', `~' and `^' map the current line into the parent commit.
The commit's diff is used to find where the line was before.  Lines
that were moved, even to a different file, are followed to their
origin.  When nil, the parent is blamed at the same line number."
  :group 'agb-git-blame
  :type 'boolean)

(defcustom agb-git-blame-move-context 4
  "Number of neighbouring lines on each side used when matching moved lines."
  :group 'agb-git-blame
  :type 'integer)

(defcustom agb-git-blame-verbose nil
  "Controls logging verbosity for agb-git-blame.
nil means no logging.
t means log to *Messages* buffer via `message'.
A string means append to the file at that path."
  :group 'agb-git-blame
  :type '(choice (const :tag "No logging" nil)
                 (const :tag "Log to *Messages*" t)
                 (string :tag "Log to file")))

(defun agb-git-blame--log (format-string &rest args)
  "Log a message according to `agb-git-blame-verbose'.
FORMAT-STRING and ARGS are passed to `format'."
  (when agb-git-blame-verbose
    (let ((msg (apply #'format format-string args)))
      (if (stringp agb-git-blame-verbose)
          (with-temp-buffer
            (insert (format-time-string "[%Y-%m-%d %H:%M:%S] ")
                    msg "\n")
            (append-to-file (point-min) (point-max) agb-git-blame-verbose))
        (message "%s" msg)))))

(defvar agb-git-blame-mode-map nil)
;; assign command to keys
(setq agb-git-blame-mode-map (make-sparse-keymap))

(define-key agb-git-blame-mode-map (kbd "q") (function bury-buffer))
(define-key agb-git-blame-mode-map (kbd "r") (function agb-git-reblame-for-revision))
(define-key agb-git-blame-mode-map (kbd "p") (function agb-git-reblame-for-previous-revision-~))
(define-key agb-git-blame-mode-map (kbd "^") (function agb-git-reblame-for-previous-revision-^))
(define-key agb-git-blame-mode-map (kbd "~") (function agb-git-reblame-for-previous-revision-~))
(define-key agb-git-blame-mode-map (kbd "n") (function agb-git-reblame-pop))
(define-key agb-git-blame-mode-map (kbd "=") (function agb-git-blame-show-diff))
(define-key agb-git-blame-mode-map (kbd "+") (function agb-git-blame-show-diff-other-window))
(define-key agb-git-blame-mode-map (kbd "SPC") (function agb-git-blame-show-diff-other-window))
(define-key agb-git-blame-mode-map (kbd "DEL") (function agb-git-blame-show-diff-other-window-back))
(define-key agb-git-blame-mode-map (kbd "s") (function agb-git-blame-toggle-smaller))
(define-key agb-git-blame-mode-map (kbd "t") (function agb-git-blame-cycle-date-format))
(define-key agb-git-blame-mode-map (kbd "c") (function agb-git-blame-toggle-follow-renames))
(define-key agb-git-blame-mode-map (kbd "o") (function agb-git-blame-show-revision))
(define-key agb-git-blame-mode-map (kbd "f") (function agb-git-blame-show-revision))
(define-key agb-git-blame-mode-map (kbd "#") (function agb-git-blame-show-revision))
(define-key agb-git-blame-mode-map (kbd "<RET>") (function agb-git-blame-show-diff))
(define-key agb-git-blame-mode-map (kbd "<ENTER>") (function agb-git-blame-show-diff))

(define-derived-mode agb-git-blame-mode fundamental-mode "agb-git-blame"
  "Major mode for viewing git blame output."
  (setq font-lock-defaults '(agb-git-blame-font-lock-keywords))
  (font-lock-mode 1)
  (hl-line-mode 1)
  (use-local-map agb-git-blame-mode-map)
  (add-hook 'post-command-hook 'agb-git-blame-post-command-hook nil t)
  (run-hooks 'agb-git-blame-mode-hook)
  (setq buffer-read-only t))

(defun agb-git-blame-post-command-hook ()
  (when (eq major-mode 'agb-git-blame-mode)
    ;; Update current line hash highlight
    (save-excursion
      (beginning-of-line)
      (if (looking-at "\\([0-9a-f^]\\{7,40\\}\\)")
          (let ((start (match-beginning 1))
                (end (match-end 1)))
            (unless agb-git-blame--current-hash-overlay
              (setq agb-git-blame--current-hash-overlay (make-overlay start end))
              (overlay-put agb-git-blame--current-hash-overlay 'face 'agb-git-blame-current-line-hash-face))
            (move-overlay agb-git-blame--current-hash-overlay start end))
        (when agb-git-blame--current-hash-overlay
          (delete-overlay agb-git-blame--current-hash-overlay)
          (setq agb-git-blame--current-hash-overlay nil))))
    ;; Sync with magit-log if visible
    (let ((wlist (window-list))
          (cur (get-buffer-window (current-buffer)))
          (blame-commit (agb-git-blame-current-commit))
          (commit-length)
          (blame-file agb-git-blame-last-file))
      (while wlist
        (let ((buf (window-buffer (car wlist))))
          (when (and (string= (buffer-name buf) "*magit-log*")
                     (with-current-buffer buf
                       (save-excursion
                         (goto-char (point-min))
                         (when (and (looking-at "Commits for file \\(.*\\) in [^ ]+$")
                                    (string= blame-file
                                             (file-truename (buffer-substring-no-properties (match-beginning 1) (match-end 1)))))
                           (forward-line 1)
                           (skip-chars-forward "A-Fa-f0-9")
                           (setq commit-length (- (point) (line-beginning-position)))))))
            (select-window (get-buffer-window buf))
            (goto-char (point-min))
            (when (re-search-forward (concat "^" (substring blame-commit 0 commit-length) " ") nil t)
              (goto-char (line-beginning-position)))
            (select-window cur)
            (setq wlist nil)))
        (setq wlist (cdr wlist))))))

;; Hook is added/removed by the mode itself

;;;###autoload
(defun agb-git-blame (&optional revision file target-line chain)
  "Show git blame for FILE at REVISION, jumping to TARGET-LINE.
If called interactively with a prefix argument, prompt for REVISION.
FILE defaults to the current buffer's file or blame filename.
TARGET-LINE defaults to the current line number.
CHAIN, if given, is used as the navigation history for the new buffer
(its car should describe this view).  Otherwise a new entry is pushed
onto the history of the current blame buffer, if any."
  (interactive "P")
  (let* ((source-buf (current-buffer))
         (source-chain (when (eq major-mode 'agb-git-blame-mode)
                         (agb-git-blame--chain-with-current-line)))
         (blame-file (cond (file)
                           ((buffer-file-name))
                           ((agb-git-blame-filename))))
         (buf (get-buffer-create (format "*%s - Blame - %s*" blame-file (or revision "HEAD"))))
         (old-buf (if (eq source-buf agb-git-blame-last-blame-buffer)
                      agb-git-blame-last-blame-buffer
                    source-buf))
         (lineno (or target-line (line-number-at-pos))))
    (unless blame-file
      (error "Can't blame this file"))
    (cond ((null revision) (setq revision "HEAD"))
          ((listp revision) (setq revision (read-from-minibuffer "Committish: ")))
          (t))
    (unless chain
      (setq chain (cons (list revision blame-file lineno) source-chain)))
    ;; Don't kill old buffer yet - wait until we know blame succeeded
    (setq agb-git-blame-last-blame-buffer buf)
    (with-current-buffer buf
      (setq agb-git-blame-last-file blame-file)
      (setq buffer-read-only nil)
      (erase-buffer)
      ;; -f and -n make git print the file name and line number each line
      ;; had in the commit it is attributed to. They are stripped from the
      ;; display and stored as text properties.
      (let ((args (list "blame" "--no-progress" "-f" "-n"
                        (concat "--date=" agb-git-blame-date-format))))
        (when agb-git-blame-follow-renames
          (setq args (append args '("-C"))))
        (when agb-git-blame-showing-smaller
          (setq args (append args '("-s"))))
        (setq args (append args (list revision "--" blame-file)))
        (let* ((blame-dir (file-name-directory blame-file))
               ;; Use blame-dir if it exists, otherwise fall back to git root
               (default-directory (if (file-directory-p blame-dir)
                                      blame-dir
                                    (or (agb-git-blame-root-dir blame-dir) default-directory)))
               (process-environment (cons "GIT_PAGER=" process-environment))
               (process (make-process
                         :name "git-blame"
                         :buffer buf
                         :command (cons "git" args)
                         :stderr nil
                         :filter (agb-git-blame--make-filter buf)
                         :sentinel (agb-git-blame--make-sentinel buf old-buf lineno revision blame-file chain))))
          (set-process-query-on-exit-flag process nil))))
    (switch-to-buffer buf)))

(defun agb-git-blame--make-filter (buf)
  "Create a process filter that keeps cursor at top while output streams in."
  (lambda (_process output)
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (let ((inhibit-read-only t)
              (at-top (= (point) (point-min))))
          (save-excursion
            (goto-char (point-max))
            (insert output))
          (when at-top
            (goto-char (point-min))))))))

(defun agb-git-blame--date-format-fixed-width-p ()
  "Return t if current date format produces fixed-width output."
  (or (string-prefix-p "format:" agb-git-blame-date-format)
      (member agb-git-blame-date-format '("short" "iso" "iso-strict"))))

(defun agb-git-blame--align-output ()
  "Align blame output so the closing paren of metadata is at the same column.
Skips alignment if using a fixed-width date format."
  (unless (agb-git-blame--date-format-fixed-width-p)
    (goto-char (point-min))
    (let ((max-col 0))
      ;; First pass: find max column of ") "
      (while (re-search-forward ") " nil t)
        (setq max-col (max max-col (- (match-beginning 0) (line-beginning-position))))
        (forward-line 1)
        (beginning-of-line))
      ;; Second pass: pad each line to align
      (goto-char (point-min))
      (while (re-search-forward "\\() \\)" nil t)
        (let* ((current-col (- (match-beginning 0) (line-beginning-position)))
               (padding (- max-col current-col)))
          (when (> padding 0)
            (goto-char (match-beginning 0))
            (insert (make-string padding ? )))
          (forward-line 1)
          (beginning-of-line))))))

(defun agb-git-blame--find-old-name (file revision)
  "Find the previous name of FILE before REVISION.
Returns the relative path (to git root), or nil if not found."
  (let ((default-directory (or (agb-git-blame-root-dir (file-name-directory file))
                               default-directory))
        (relative-file (file-name-nondirectory file)))
    ;; Search for renames in the history leading up to this revision
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil
                                 "log" "--diff-filter=R" "-M"
                                 "--name-status" "-1" "--format="
                                 revision "--" (concat "*/" relative-file)))
        (goto-char (point-min))
        ;; Parse "R100\told-name\tnew-name" format
        (when (re-search-forward "^R[0-9]+\t\\([^\t\n]+\\)\t" nil t)
          (match-string 1))))))

(defun agb-git-blame--find-new-name (file)
  "Find the new name of FILE after it was renamed.
Returns the relative path (to git root), or nil if not found."
  (let ((default-directory (or (file-name-directory file) default-directory)))
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil
                                 "log" "--diff-filter=R"
                                 "--name-status" "-1" "--format="
                                 "--" file))
        (goto-char (point-min))
        ;; Parse "R100\told-name\tnew-name" format - we want the new name
        (when (re-search-forward "^R[0-9]+\t[^\t\n]+\t\\([^\t\n]+\\)" nil t)
          (match-string 1))))))

(defun agb-git-blame--find-file-at-revision (file revision)
  "Find what FILE was called at REVISION, following renames.
Returns the absolute path, or nil if not found."
  (let* ((default-directory (or (file-name-directory file) default-directory))
         (gitroot (agb-git-blame-root-dir))
         ;; First try: find old name (for backward navigation)
         (old-name (agb-git-blame--find-old-name file revision))
         ;; Second try: find new name (for forward navigation)
         (new-name (unless old-name (agb-git-blame--find-new-name file))))
    (cond
     ;; Check if old name exists at target revision
     (old-name
      (with-temp-buffer
        (when (zerop (call-process "git" nil t nil
                                   "cat-file" "-e"
                                   (concat revision ":" old-name)))
          (concat gitroot old-name))))
     ;; Check if new name exists at target revision
     (new-name
      (with-temp-buffer
        (when (zerop (call-process "git" nil t nil
                                   "cat-file" "-e"
                                   (concat revision ":" new-name)))
          (concat gitroot new-name)))))))

(defun agb-git-blame--make-sentinel (buf old-buf lineno revision file commit-chain)
  "Create a process sentinel for git blame in BUF.
OLD-BUF is the previous blame buffer to restore on failure.
LINENO is the target line, REVISION the commit spec, FILE the file path.
COMMIT-CHAIN is the navigation history."
  (lambda (_process _event)
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (goto-char (point-min))
        (if (looking-at "fatal")
            ;; Blame failed - try to follow rename, or go back to old buffer
            (let ((renamed-file (when agb-git-blame-follow-renames
                                  (agb-git-blame--find-file-at-revision file revision))))
              (if renamed-file
                  ;; Found renamed file - retry with the renamed path
                  (progn
                    (agb-git-blame--log "Following rename: %s -> %s (revision: %s)"
                                        file renamed-file revision)
                    ;; Restore old-buf first so recursive call has correct fallback
                    (when (and old-buf (buffer-live-p old-buf))
                      (setq agb-git-blame-last-blame-buffer old-buf))
                    (kill-buffer buf)
                    (agb-git-blame revision renamed-file lineno
                                   (cons (list revision renamed-file lineno)
                                         (cdr commit-chain))))
                ;; No rename found - restore old buffer and show friendly message
                (let ((error-text (buffer-substring-no-properties (point-min) (min (point-max) (+ (point-min) 200)))))
                  (agb-git-blame--log "No rename found for %s at %s. Fatal: %s" file revision error-text)
                  (kill-buffer buf)
                  (when (and old-buf (buffer-live-p old-buf) (not (eq buf old-buf)))
                    (setq agb-git-blame-last-blame-buffer old-buf)
                    (switch-to-buffer old-buf))
                  ;; Show user-friendly message
                  (if (string-match-p "no such path" error-text)
                      (message "No earlier history for this file at %s" revision)
                    (message "Git blame failed: %s" (string-trim error-text)))))))
          ;; Success - clean up old blame buffer if reusing (but not file buffers)
          (when (and agb-git-blame-reuse-buffers
                     old-buf
                     (buffer-live-p old-buf)
                     (not (eq buf old-buf))
                     (with-current-buffer old-buf
                       (eq major-mode 'agb-git-blame-mode)))
            (kill-buffer old-buf))
          (agb-git-blame--strip-metadata)
          ;; Align the closing paren of metadata section
          (agb-git-blame--align-output)
          (goto-char (point-min))
          (agb-git-blame-mode)
          ;; Set buffer-local vars AFTER mode activation (mode kills local vars)
          (setq agb-git-blame-last-file file)
          (setq agb-git-blame-commit-chain commit-chain)
          (setq buffer-read-only t)
          (goto-char (point-min))
          (when (> (count-lines (point-min) (point-max)) lineno)
            (forward-line (1- lineno)))
          (agb-git-blame--log "Git blame complete.")))))

(defun agb-git-blame--strip-metadata ()
  "Rewrite raw `git blame -f -n' output in the current buffer for display.
The file name and original line number go into the text properties
`agb-git-blame-file' and `agb-git-blame-orig-line' at the start of
each line.  The final line number column is removed."
  (goto-char (point-min))
  (while (not (eobp))
    ;; "hash file origline (author date finalline) code"  or with -s:
    ;; "hash file origline finalline) code"
    (when (looking-at (concat "\\(\\^?[0-9a-f]\\{7,40\\}\\) \\(.+?\\) +\\([0-9]+\\) "
                              "\\(?:(\\(.*?\\) +[0-9]+)\\| *[0-9]+)\\) "))
      (let ((hash (match-string 1))
            (filename (match-string 2))
            (orig-line (string-to-number (match-string 3)))
            (meta (match-string 4))
            (start (point)))
        (replace-match (if meta
                           (concat hash " (" meta ") ")
                         (concat hash ") "))
                       t t)
        (add-text-properties start (1+ start)
                             (list 'agb-git-blame-file filename
                                   'agb-git-blame-orig-line orig-line))))
    (forward-line 1)))

(defun agb-git-blame--chain-with-current-line ()
  "Return the navigation chain with the car's line set to point's line."
  (when-let* ((entry (car agb-git-blame-commit-chain)))
    (cons (list (nth 0 entry) (nth 1 entry) (line-number-at-pos))
          (cdr agb-git-blame-commit-chain))))

(defun agb-git-blame--refresh ()
  "Re-run the current blame without pushing a navigation entry."
  (when-let* ((chain (agb-git-blame--chain-with-current-line)))
    (let ((entry (car chain)))
      (agb-git-blame (nth 0 entry) (nth 1 entry) (nth 2 entry) chain))))

(defun agb-git-blame-current-orig-line ()
  "Return the line number the current line had in the commit it is from."
  (get-text-property (line-beginning-position) 'agb-git-blame-orig-line))

(defun agb-git-blame--normalize-line (line)
  "Collapse whitespace in LINE so indentation changes don't matter."
  (string-trim (replace-regexp-in-string "[ \t]+" " " line)))

(defun agb-git-blame--diff-hunks (root from to)
  "Parse `git diff -U0 -M FROM TO' run in ROOT.
Returns (HUNKS . RENAMES).  Each hunk is a vector
[OLD-FILE NEW-FILE OLD-START OLD-COUNT NEW-START NEW-COUNT REMOVED ADDED]
where REMOVED and ADDED are vectors of normalized lines and OLD-FILE is
nil for added files.  RENAMES is an alist of (NEW-FILE . OLD-FILE)."
  (let ((default-directory root)
        hunks renames old-file new-file rename-from)
    (with-temp-buffer
      (when (zerop (call-process "git" nil t nil "diff" "-U0" "-M"
                                 "--no-color" "--no-ext-diff" "--no-textconv"
                                 "--src-prefix=a/" "--dst-prefix=b/"
                                 from to "--"))
        (goto-char (point-min))
        (while (not (eobp))
          (cond
           ((looking-at "diff --git ")
            (setq old-file nil new-file nil rename-from nil)
            (forward-line 1))
           ((looking-at "rename from \\(.*\\)$")
            (setq rename-from (match-string-no-properties 1))
            (forward-line 1))
           ((looking-at "rename to \\(.*\\)$")
            (when rename-from
              (push (cons (match-string-no-properties 1) rename-from) renames))
            (forward-line 1))
           ((looking-at "--- \\(?:a/\\(.*\\)\\|/dev/null\\)$")
            (setq old-file (match-string-no-properties 1))
            (forward-line 1))
           ((looking-at "\\+\\+\\+ \\(?:b/\\(.*\\)\\|/dev/null\\)$")
            (setq new-file (match-string-no-properties 1))
            (forward-line 1))
           ((looking-at "@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@")
            (let* ((os (string-to-number (match-string 1)))
                   (oc (if (match-beginning 2) (string-to-number (match-string 2)) 1))
                   (ns (string-to-number (match-string 3)))
                   (nc (if (match-beginning 4) (string-to-number (match-string 4)) 1))
                   (ro oc) (rn nc) removed added)
              (forward-line 1)
              ;; Count lines so removed lines starting with "--" are not
              ;; mistaken for headers.
              (while (and (not (eobp)) (or (> ro 0) (> rn 0)))
                (let ((line (buffer-substring-no-properties
                             (min (1+ (point)) (line-end-position)) (line-end-position))))
                  (pcase (char-after)
                    (?- (push (agb-git-blame--normalize-line line) removed) (cl-decf ro))
                    (?+ (push (agb-git-blame--normalize-line line) added) (cl-decf rn))
                    (?\\ nil)
                    (_ (setq ro 0 rn 0))))
                (forward-line 1))
              (push (vector old-file new-file os oc ns nc
                            (vconcat (nreverse removed)) (vconcat (nreverse added)))
                    hunks)))
           (t (forward-line 1))))))
    (cons (nreverse hunks) renames)))

(defun agb-git-blame--line-weight (line)
  "Return how much a match on LINE says about a match.
Lines with fewer than 3 alphanumeric characters (braces, blank lines)
count for little."
  (if (< (cl-count-if (lambda (c) (or (and (>= c ?a) (<= c ?z))
                                      (and (>= c ?A) (<= c ?Z))
                                      (and (>= c ?0) (<= c ?9))))
                      line)
         3)
      0.2
    1.0))

(defun agb-git-blame--line-similarity (a b)
  "Return a similarity between 0.0 and 1.0 for normalized lines A and B."
  (let ((la (length a)) (lb (length b)))
    (cond ((string= a b) 1.0)
          ((or (zerop la) (zerop lb)) 0.0)
          ((< (/ (float (min la lb)) (max la lb)) 0.4) 0.0)
          (t
           (let* ((a2 (substring a 0 (min la 300)))
                  (b2 (substring b 0 (min lb 300)))
                  (sim (- 1.0 (/ (float (string-distance a2 b2))
                                 (max (length a2) (length b2))))))
             ;; Prefixes such as "inline " being added or removed
             (if (or (string-match-p (regexp-quote a) b)
                     (string-match-p (regexp-quote b) a))
                 (max sim 0.85)
               sim))))))

(defun agb-git-blame--find-origin (hunks hunk index)
  "Find where line INDEX of the added lines in HUNK came from.
HUNKS is every hunk of the commit, so lines moved between files are
found too.  A candidate is scored on how similar it is to the line plus
how many of the surrounding lines match.  Returns
(OLD-FILE OLD-LINE KIND) or nil."
  (let* ((hv (vconcat hunks))
         (added (aref hunk 7))
         (target (aref added index))
         (k agb-git-blame-move-context)
         (table (make-hash-table :test 'equal))
         (cands (make-hash-table :test 'equal))
         (total-removed 0)
         best best-score best-sim)
    ;; Index every removed line that has an old file
    (dotimes (hid (length hv))
      (let ((h (aref hv hid)))
        (when (aref h 0)
          (let ((rm (aref h 6)))
            (cl-incf total-removed (length rm))
            (dotimes (j (length rm))
              (push (cons hid j) (gethash (aref rm j) table)))))))
    ;; Candidates from exact matches of the line or its neighbours
    (cl-loop for d from (- k) to k
             for ai = (+ index d)
             when (and (>= ai 0) (< ai (length added))
                       (or (zerop d) (= (agb-git-blame--line-weight (aref added ai)) 1.0)))
             do (dolist (pos (gethash (aref added ai) table))
                  (let ((j (- (cdr pos) d)))
                    (when (and (>= j 0) (< j (length (aref (aref hv (car pos)) 6))))
                      (puthash (cons (car pos) j) t cands)))))
    ;; Fuzzy candidates for the line itself (in-place edits, small changes)
    (dotimes (hid (length hv))
      (let ((h (aref hv hid)))
        (when (and (aref h 0)
                   (or (eq h hunk)
                       (equal (aref h 1) (aref hunk 1))
                       (<= total-removed 5000)))
          (let ((rm (aref h 6)))
            (dotimes (j (length rm))
              (when (>= (agb-git-blame--line-similarity target (aref rm j)) 0.6)
                (puthash (cons hid j) t cands)))))))
    ;; Score
    (maphash
     (lambda (cand _)
       (let* ((h (aref hv (car cand)))
              (removed (aref h 6))
              (j (cdr cand))
              (sim (agb-git-blame--line-similarity target (aref removed j)))
              (score (* 2 sim (agb-git-blame--line-weight target))))
         (cl-loop for d from (- k) to k
                  for ai = (+ index d)
                  for rj = (+ j d)
                  when (and (/= d 0)
                            (>= ai 0) (< ai (length added))
                            (>= rj 0) (< rj (length removed))
                            (string= (aref added ai) (aref removed rj)))
                  do (cl-incf score (agb-git-blame--line-weight (aref added ai))))
         (when (eq h hunk)
           (cl-incf score 0.5))
         (when (or (null best-score) (> score best-score))
           (setq best (cons h j) best-score score best-sim sim))))
     cands)
    (agb-git-blame--log "find-origin: %d candidates, best score %s sim %s"
                        (hash-table-count cands) best-score best-sim)
    (when (and best
               (or (and (>= best-sim 0.6) (>= best-score 1.2))
                   (>= best-score 2.5)))
      (let ((h (car best)))
        (list (aref h 0)
              (+ (aref h 2) (cdr best))
              (if (eq h hunk) 'modified 'moved))))))

(defun agb-git-blame--trace-line (root commit parent file line)
  "Map LINE of FILE at COMMIT to its position at PARENT.
FILE is relative to ROOT.  Returns (OLD-FILE OLD-LINE KIND) where KIND
is `unchanged', `modified', `moved' or `inserted', or nil if the line
has no origin in PARENT."
  (let* ((diff (agb-git-blame--diff-hunks root parent commit))
         (hunks (car diff))
         (file-hunks (cl-remove-if-not (lambda (h) (equal (aref h 1) file)) hunks))
         (old-file (if file-hunks
                       (aref (car file-hunks) 0)
                     (or (cdr (assoc file (cdr diff))) file)))
         (delta 0)
         added-hunk)
    (cl-loop for h in file-hunks
             for oc = (aref h 3)
             for ns = (aref h 4)
             for nc = (aref h 5)
             do (cond ((and (> nc 0) (>= line ns) (< line (+ ns nc)))
                       (setq added-hunk h)
                       (cl-return))
                      ((if (> nc 0) (< line ns) (<= line ns))
                       (cl-return))
                      (t (cl-incf delta (- nc oc)))))
    (if (not added-hunk)
        (when old-file
          (list old-file (- line delta) 'unchanged))
      (let ((index (- line (aref added-hunk 4))))
        (or (agb-git-blame--find-origin hunks added-hunk index)
            ;; No match: go to where the hunk was in the old file
            (when old-file
              (let ((os (aref added-hunk 2))
                    (oc (aref added-hunk 3)))
                (if (> oc 0)
                    (list old-file (+ os (min index (1- oc))) 'inserted)
                  (list old-file (max os 1) 'inserted)))))))))

(defun agb-git-reblame-for-revision (&optional suffix)
  "Reblame the current file at the commit on this line, with optional SUFFIX.
SUFFIX is typically \"~\" or \"^\" to get the parent commit.  When
`agb-git-blame-track-moves' is non-nil the line is followed into the
parent, even when it was moved there from another file."
  (interactive)
  (when-let* ((commit (agb-git-blame-current-commit)))
    (let* ((file (agb-git-blame-current-file))
           (orig-line (or (agb-git-blame-current-orig-line) (line-number-at-pos)))
           (root (agb-git-blame-root-dir (file-name-directory agb-git-blame-last-file)))
           (rel (and root (string-prefix-p root file) (substring file (length root)))))
      (if (or (null suffix) (string= suffix "")
              (not agb-git-blame-track-moves) (null rel))
          (agb-git-blame (concat commit suffix) file
                         (if (or (null suffix) (string= suffix ""))
                             orig-line
                           (line-number-at-pos)))
        (let ((target (agb-git-blame--trace-line root commit (concat commit suffix) rel orig-line)))
          (if (not target)
              (message "Line was added in %s; it was not found anywhere in %s%s"
                       commit commit suffix)
            (cl-destructuring-bind (old-file old-line kind) target
              (unless (eq kind 'unchanged)
                (message (pcase kind
                           ('moved "Moved from %s:%d")
                           ('modified "Changed from %s:%d")
                           (_ (format "Line was introduced in %s; nearest position is %%s:%%d"
                                      commit)))
                         old-file old-line))
              (agb-git-blame (concat commit suffix) (concat root old-file) old-line))))))))

(defun agb-git-reblame-for-previous-revision-~ ()
  "Reblame at the parent commit using ~ suffix (first parent)."
  (interactive)
  (agb-git-reblame-for-revision "~"))

(defun agb-git-reblame-for-previous-revision-^ ()
  "Reblame at the parent commit using ^ suffix (first parent)."
  (interactive)
  (agb-git-reblame-for-revision "^"))

(defun agb-git-reblame-pop ()
  "Go back to the previous commit in the blame navigation history."
  (interactive)
  (let ((prev (cdr agb-git-blame-commit-chain)))
    (if (not prev)
        (message "No previous blame")
      (let ((entry (car prev)))
        (agb-git-blame (nth 0 entry) (nth 1 entry) (nth 2 entry) prev)))))

(defun agb-git-blame-filename ()
  "Extract the filename from a blame buffer name."
  (when (string-match "\\*\\(.*\\) - Blame - [^*]+\\*" (buffer-name))
    (match-string 1 (buffer-name))))

(defun agb-git-blame-current-commit ()
  "Return the commit hash at the beginning of the current blame line."
  (save-excursion
    (beginning-of-line)
    (when (looking-at "\\([0-9a-f]\\{7,40\\}\\)[ )]")
      (match-string-no-properties 1))))

(defun agb-git-blame-current-file ()
  "Return the full path of the file shown in the current blame line.
Checks for a stored text property (from -C flag output),
otherwise assumes it's the current file being blamed."
  (let ((stored-file (get-text-property (line-beginning-position) 'agb-git-blame-file)))
    (if stored-file
        (concat (agb-git-blame-root-dir) stored-file)
      agb-git-blame-last-file)))

(defun agb-git-blame-buffer-visible (buffer)
  "Return the window displaying BUFFER, or nil if not visible."
  (get-buffer-window buffer))

(defun agb-git-blame-show-diff (&optional otherwindow)
  "Show the diff for the commit on the current line.
With OTHERWINDOW as 1, scroll forward in the other window if visible.
With OTHERWINDOW as -1, scroll backward in the other window if visible.
With any other non-nil OTHERWINDOW, show in other window."
  (interactive "P")
  (when-let* ((commit (agb-git-blame-current-commit)))
    (let* ((bufname (format "*%s - %s*" (agb-git-blame-filename) commit))
           (buffer (get-buffer bufname))
           (visible (and buffer (agb-git-blame-buffer-visible buffer))))
      (if buffer
          (if otherwindow
              (if visible
                  (if (eql otherwindow 1)
                      (scroll-other-window)
                    (scroll-other-window-down nil))
                (when (= 1 (length (window-list)))
                  (split-window))
                (switch-to-buffer-other-window buffer)
                (other-window 1))
            (switch-to-buffer buffer))
        (when (and agb-git-blame-reuse-buffers
                   (buffer-live-p agb-git-blame-last-temp-buffer))
          (kill-buffer agb-git-blame-last-temp-buffer))
        (if (not otherwindow)
            (switch-to-buffer (get-buffer-create bufname))
          (when (= 1 (length (window-list)))
            (split-window-vertically))
          (switch-to-buffer-other-window (get-buffer-create bufname))
          (other-window 1))
        (setq agb-git-blame-last-temp-buffer (current-buffer))
        (erase-buffer)
        (call-process "git" nil (current-buffer) nil "show" commit)
        (goto-char (point-min))
        (diff-mode)
        (setq buffer-read-only t)))))

(defun agb-git-blame-show-diff-other-window ()
  "Show diff in other window, or scroll forward if already visible."
  (interactive)
  (agb-git-blame-show-diff 1))

(defun agb-git-blame-show-diff-other-window-back ()
  "Show diff in other window, or scroll backward if already visible."
  (interactive)
  (agb-git-blame-show-diff -1))


(defvar agb-git-blame-show-revision-keymap (make-sparse-keymap))
(define-key agb-git-blame-show-revision-keymap (kbd "q") 'bury-buffer)

(defun agb-git-blame-root-dir (&optional directory)
  "Find the git root directory containing DIRECTORY.
Returns the path with a trailing slash, or nil if not in a git repository."
  (unless directory (setq directory default-directory))
  (let ((check-dir (if (equal (substring directory -1) "/")
                       directory
                     (concat directory "/"))))
    (while (not (or (string-equal check-dir "/")
                    (file-exists-p (concat check-dir ".git"))))
      (setq check-dir (substring check-dir 0 (string-match "[^/]*/?$" check-dir))))
    (unless (string-equal check-dir "/") check-dir)))


(defun agb-git-blame-show-revision ()
  "Show the file content at the commit on the current line."
  (interactive)
  (let ((commit (agb-git-blame-current-commit))
        (gitroot (agb-git-blame-root-dir))
        (orig-line (agb-git-blame-current-orig-line)))
    (when (and commit gitroot)
      (let* ((fn (agb-git-blame-current-file))
             (bufname (format "*%s@%s*" fn commit)))
        (when (get-buffer bufname)
          (kill-buffer bufname))
        (when (and agb-git-blame-reuse-buffers
                   (buffer-live-p agb-git-blame-last-temp-buffer))
          (kill-buffer agb-git-blame-last-temp-buffer))
        (switch-to-buffer (get-buffer-create bufname))
        (setq agb-git-blame-last-temp-buffer (current-buffer))
        (let ((gitfn fn))
          (when (and (>= (length gitfn) (length gitroot))
                     (string= gitroot (substring gitfn 0 (length gitroot))))
            (setq gitfn (substring gitfn (length gitroot))))
          (call-process "git" nil (current-buffer) nil "show" (concat commit ":" gitfn)))
        (setq buffer-file-name fn)
        (set-auto-mode)
        (use-local-map agb-git-blame-show-revision-keymap)
        (setq buffer-file-name nil)
        (goto-char (point-min))
        (when orig-line
          (forward-line (1- orig-line)))
        (font-lock-ensure)
        (setq buffer-read-only t)))))

(defun agb-git-blame-toggle-smaller ()
  "Toggle short blame format (-s flag) and refresh the blame view."
  (interactive)
  (setq agb-git-blame-showing-smaller (not agb-git-blame-showing-smaller))
  (agb-git-blame--refresh))

(defvar agb-git-blame-date-format-cycle '("format:%Y-%m-%d %H:%M" "format:%b %d %Y %H:%M" "relative" "short")
  "List of date formats to cycle through with `agb-git-blame-cycle-date-format'.")

(defun agb-git-blame-cycle-date-format ()
  "Cycle through date formats and refresh the blame view."
  (interactive)
  (let* ((current-pos (cl-position agb-git-blame-date-format agb-git-blame-date-format-cycle :test #'string=))
         (next-pos (if current-pos
                       (mod (1+ current-pos) (length agb-git-blame-date-format-cycle))
                     0)))
    (setq agb-git-blame-date-format (nth next-pos agb-git-blame-date-format-cycle))
    (message "Date format: %s" agb-git-blame-date-format)
    (agb-git-blame--refresh)))

(defun agb-git-blame-toggle-follow-renames ()
  "Toggle following file renames (-C flag) and refresh the blame view."
  (interactive)
  (setq agb-git-blame-follow-renames (not agb-git-blame-follow-renames))
  (message "Follow renames: %s" (if agb-git-blame-follow-renames "enabled" "disabled"))
  (agb-git-blame--refresh))


(defun agb-git-blame-from-diff-get-line-number (for-previous-commit)
  "Get the line number in the file corresponding to current position in diff.
If FOR-PREVIOUS-COMMIT is non-nil, calculate line number for old version.
Returns the line number or nil if not found."
  (save-excursion
    (let ((current-line (line-number-at-pos))
          (line-num nil)
          (hunk-start-old nil)
          (hunk-start-new nil))
      ;; Find the hunk header backwards
      (when (re-search-backward "^@@ -\\([0-9]+\\),?[0-9]* \\+\\([0-9]+\\),?[0-9]* @@" nil t)
        (setq hunk-start-old (string-to-number (match-string 1)))
        (setq hunk-start-new (string-to-number (match-string 2)))
        (setq line-num (if for-previous-commit hunk-start-old hunk-start-new))
        ;; Count lines from hunk start to current position
        (forward-line 1)
        (while (< (line-number-at-pos) current-line)
          (let ((line-type (char-after)))
            (cond ((eq line-type ?+)
                   ;; Added lines only count in new version
                   (unless for-previous-commit
                     (cl-incf line-num)))
                  ((eq line-type ?-)
                   ;; Deleted lines only count in old version
                   (when for-previous-commit
                     (cl-incf line-num)))
                  ((eq line-type ? )
                   ;; Context lines count in both versions
                   (cl-incf line-num))))
          (forward-line 1)))
      line-num)))

(defun agb-git-blame-from-diff-get-commit-and-file (for-previous-commit)
  "Extract commit hash and file path from a git diff buffer.
If FOR-PREVIOUS-COMMIT is non-nil, calculate line number for the old version.
Returns a list (commit-hash file-path line-number) or nil if not found."
  (let ((commit-hash
         (save-excursion
           (when (re-search-backward "^commit \\([a-f0-9]\\{40\\}\\)" nil t)
             (match-string 1))))
        (file-path
         (save-excursion
           (when (re-search-backward "^diff --git [^ ]+ b/\\(.+\\)$" nil t)
             (match-string 1))))
        (line-number (agb-git-blame-from-diff-get-line-number for-previous-commit)))
    (cond ((and commit-hash file-path) (list commit-hash file-path line-number))
          ((and (null commit-hash) (null file-path))
           (message "Can't find commit or file")
           nil)
          ((null commit-hash)
           (message "Can't find commit")
           nil)
          ((null file-path)
           (message "Can't find file")
           nil))))

(defun agb-git-blame-from-diff-with-suffix (suffix)
  "Call agb-git-blame from a diff buffer with the given SUFFIX.
SUFFIX is typically \"~\" or \"^\" for parent commits, or \"\" for the commit itself."
  (let ((for-previous-commit (not (string= suffix ""))))
    (when-let* ((commit-and-file (agb-git-blame-from-diff-get-commit-and-file for-previous-commit)))
      (cl-destructuring-bind (commit-hash file-path line-number) commit-and-file
        (agb-git-blame (concat commit-hash suffix)
                       (concat (agb-git-blame-root-dir) file-path)
                       line-number)))))

(defun agb-git-blame-from-diff-tilde ()
  "Call agb-git-blame with ~ suffix from diff buffer."
  (interactive)
  (agb-git-blame-from-diff-with-suffix "~"))

(defun agb-git-blame-from-diff-caret ()
  "Call agb-git-blame with ^ suffix from diff buffer."
  (interactive)
  (agb-git-blame-from-diff-with-suffix "^"))

(defun agb-git-blame-from-diff ()
  "Call agb-git-blame with from diff buffer."
  (interactive)
  (agb-git-blame-from-diff-with-suffix ""))

;; Add keybindings to diff-mode
(eval-after-load 'diff-mode
  '(progn
     (define-key diff-mode-map (kbd "~") 'agb-git-blame-from-diff-tilde)
     (define-key diff-mode-map (kbd "^") 'agb-git-blame-from-diff-caret)
     (define-key diff-mode-map (kbd "b") 'agb-git-blame-from-diff)))


(provide 'agb-git-blame)
