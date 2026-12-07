;;; magit-review-prompt.el --- Copy diff excerpts for review -*- lexical-binding: t; -*-

(require 'magit-diff)

(defun my-magit-review--hunk-text (hunk &optional beg end)
  "Return HUNK text, with body lines limited to BEG and END if given."
  (let* ((start (oref hunk start))
         (body (oref hunk content))
         (stop (oref hunk end))
         (from (if beg (max beg body) body))
         (to (if end (min end stop) stop)))
    (if (< from to)
        (concat (buffer-substring-no-properties start body)
                (buffer-substring-no-properties from to))
      ;; A selection that touches only the heading selects the whole hunk.
      (buffer-substring-no-properties start stop))))

(defun my-magit-review--selected-text ()
  "Return the selected diff lines or the hunk at point, without properties."
  (if (and (use-region-p) (< (region-beginning) (region-end)))
      (let ((beg (save-excursion
                   (goto-char (region-beginning))
                   (line-beginning-position)))
            (end (save-excursion
                   ;; The region end is exclusive, including after Evil's `V'.
                   (goto-char (1- (region-end)))
                   (line-beginning-position 2)))
            hunks)
        (save-excursion
          (goto-char beg)
          (while (< (point) end)
            (let ((section (magit-section-at)))
              (if (magit-hunk-section-p section)
                  (progn
                    (push (my-magit-review--hunk-text section beg end) hunks)
                    (goto-char (oref section end)))
                (forward-line 1)))))
        (mapconcat #'identity (nreverse hunks) ""))
    (let ((section (magit-current-section)))
      (when (magit-hunk-section-p section)
        (my-magit-review--hunk-text section)))))

(defun my-magit-copy-review-prompt ()
  "Copy the commit hash and selected diff as an agent prompt.
Without a selection, copy the hunk at point.  With a prefix argument,
ask for a different prompt."
  (interactive)
  (unless (derived-mode-p 'magit-revision-mode)
    (user-error "Open a commit in Magit first"))
  (let ((diff (my-magit-review--selected-text))
        (hash (or (bound-and-true-p magit-buffer-revision-oid)
                  (and magit-buffer-revision
                       (magit-rev-parse (concat magit-buffer-revision "^{commit}"))))))
    (unless (and diff (not (string-empty-p diff)))
      (user-error "Select diff lines or move point to a hunk"))
    (unless hash (user-error "Cannot resolve the commit hash"))
    (let* ((default (format "Justify the following diff in commit %s" hash))
           (prompt (if current-prefix-arg
                       (read-string "Prompt: " default)
                     default)))
      (kill-new (concat prompt "\n" diff)))
    (setq deactivate-mark t)
    (message "Copied Magit review prompt")))

(provide 'magit-review-prompt)
;;; magit-review-prompt.el ends here
