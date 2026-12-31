;;; magit-log-ci.el --- Show the CI status of commits in Magit's logs -*- lexical-binding: t -*-

;; Author: toyboot4e
;; SPDX-License-Identifier: CC0-1.0
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.0"))
;; Keywords: vc, tools
;; URL: https://github.com/toyboot4e/magit-log-ci.el

;;; Commentary:

;; `magit-log-ci-mode' marks the commits in Magit's log and status buffers with the combined result of their checks on
;; GitHub.  The buffer shows at once, and the marks appear as `gh' answers in the background.
;;
;; A mark like "✗ [3/5]" also tells how many of the checks passed, counting the skipped ones.
;;
;; Results are remembered until Emacs exits once all the checks are done; the others are asked again on a refresh.
;; `magit-log-ci-update' asks for all of the buffer's commits again, for example after a rerun.

;;; Code:

(require 'cl-lib)
(require 'let-alist)
(require 'magit-log)
(require 'map)
(require 'seq)

(defgroup magit-log-ci nil
  "Show the CI status of commits in Magit's logs."
  :group 'magit-extensions)

(defcustom magit-log-ci-limit 256
  "The number of commits to ask about in a buffer, from the top."
  :type 'natnum)

(defcustom magit-log-ci-remotes '("upstream" "origin")
  "The remotes to look for a GitHub repository in, by priority."
  :type '(repeat string))

(defface magit-log-ci-success '((t :inherit success))
  "Face of the mark of a commit whose checks passed.")

(defface magit-log-ci-failure '((t :inherit error))
  "Face of the mark of a commit with a failed check.")

(defface magit-log-ci-pending '((t :inherit warning))
  "Face of the mark of a commit whose checks are running.")

;; GitHub takes time per commit, so small requests in parallel finish sooner than a large one
(defconst magit-log-ci--batch-size 25)

(defconst magit-log-ci--retry-seconds 30
  "How long to keep a result that may change, as Magit refreshes after every command.")

(defvar magit-log-ci--cache (make-hash-table :test 'equal)
  "From (REPO . HASH) to (RESULT . TIME), where RESULT is nil without an answer or checks.
Otherwise it is (STATE PASSED RUNNING TOTAL), the combined state and the numbers of checks.")

;; Skipped and neutral checks count as passed, like in GitHub's own "n / m checks OK"
(defconst magit-log-ci--passed-states '("SUCCESS" "NEUTRAL" "SKIPPED"))

(defconst magit-log-ci--running-states '("EXPECTED" "IN_PROGRESS" "PENDING" "QUEUED" "WAITING"))

(defvar-local magit-log-ci--repo nil
  "The (OWNER . NAME) on GitHub that the marks of this buffer are for.")

(defun magit-log-ci--find-repo ()
  "Return the (OWNER . NAME) of the current repository on GitHub, or nil."
  (seq-some (lambda (remote)
              (when-let* ((url (magit-get "remote" remote "url"))
                          ((string-match "\\(?:\\`\\|[/@]\\)github\\.com[:/]\\([^/]+\\)/\\([^/]+?\\)\\(?:\\.git\\)?/?\\'"
                                         url)))
                (cons (match-string 1 url) (match-string 2 url))))
            magit-log-ci-remotes))

(defun magit-log-ci--tag-summary ()
  "Leave a text property where the mark of the commit goes."
  (unless (eobp)
    (put-text-property (point) (1+ (point)) 'magit-log-ci t)))

(defun magit-log-ci--commits ()
  "Return the (HASH . POSITION) of the first `magit-log-ci-limit' commits in the buffer."
  (let ((pos (point-min)) (n 0) commits)
    (while (and (< n magit-log-ci-limit)
                (setq pos (text-property-any pos (point-max) 'magit-log-ci t)))
      (when-let* ((section (get-text-property pos 'magit-section))
                  ((eq (oref section type) 'commit))
                  (hash (oref section value))
                  ((string-match-p "\\`[0-9a-f]+\\'" hash)))
        (push (cons hash pos) commits)
        (cl-incf n))
      (setq pos (1+ pos)))
    (nreverse commits)))

(defun magit-log-ci--mark (result)
  "Return the mark for RESULT, or nil without one."
  (pcase-let* ((`(,state ,passed ,_ ,total) result)
               (`(,icon . ,face)
                (pcase state
                  ("SUCCESS" '("✓" . magit-log-ci-success))
                  ((or "FAILURE" "ERROR") '("✗" . magit-log-ci-failure))
                  ((or "PENDING" "EXPECTED") '("●" . magit-log-ci-pending)))))
    (when icon
      (propertize (format "%s [%d/%d] " icon passed total) 'face face))))

(defun magit-log-ci--draw (commits)
  "Put the marks known for COMMITS in the current buffer, in place of the old ones."
  (remove-overlays (point-min) (point-max) 'magit-log-ci t)
  (pcase-dolist (`(,hash . ,pos) commits)
    (when-let* ((mark (magit-log-ci--mark
                       (car (gethash (cons magit-log-ci--repo hash) magit-log-ci--cache))))
                (ov (make-overlay (1- pos) pos)))
      (overlay-put ov 'magit-log-ci t)
      (overlay-put ov 'evaporate t)
      ;; On the separator before the summary, as a `before-string' would not get the background of Magit's highlight
      (overlay-put ov 'display (concat (buffer-substring-no-properties (1- pos) pos) mark)))))

(defun magit-log-ci--redraw (repo)
  "Draw the marks again in the buffers that show commits of REPO."
  (dolist (buffer (buffer-list))
    (when (equal (buffer-local-value 'magit-log-ci--repo buffer) repo)
      (with-current-buffer buffer
        (magit-log-ci--draw (magit-log-ci--commits))))))

(defun magit-log-ci--wanted-p (repo hash)
  "Non-nil if the result of HASH in REPO is unknown, or may have changed."
  (pcase (gethash (cons repo hash) magit-log-ci--cache)
    ('nil t)
    ;; A failure is final only once the other checks are done, as their number is shown too
    (`((,(or "SUCCESS" "FAILURE" "ERROR") ,_ 0 ,_) . ,_) nil)
    (`(,_ . ,time) (> (- (float-time) time) magit-log-ci--retry-seconds))))

(defun magit-log-ci--query (repo hashes)
  (format "{repository(owner:%S,name:%S){%s}} fragment r on StatusCheckRollup{state contexts{totalCount \
checkRunCountsByState{state count} statusContextCountsByState{state count}}}"
          (car repo) (cdr repo)
          (mapconcat (lambda (hash)
                       (format "c%s:object(expression:%S){...on Commit{statusCheckRollup{...r}}}" hash hash))
                     hashes " ")))

(defun magit-log-ci--result (rollup)
  "Return the result in ROLLUP, the statusCheckRollup of a commit, or nil without one."
  (when rollup
    (let-alist rollup
      (let ((counts (seq-concatenate 'list .contexts.checkRunCountsByState .contexts.statusContextCountsByState)))
        (cl-flet ((sum (states)
                    (cl-loop for entry in counts
                             when (member (alist-get 'state entry) states)
                             sum (alist-get 'count entry))))
          (list .state (sum magit-log-ci--passed-states) (sum magit-log-ci--running-states)
                .contexts.totalCount))))))

(defun magit-log-ci--receive (repo hashes output)
  "Remember the results of HASHES in REPO from OUTPUT, the JSON that GitHub answered."
  (let ((answers (map-nested-elt (json-parse-string output :object-type 'alist :null-object nil)
                                 '(data repository))))
    (dolist (hash hashes)
      (puthash (cons repo hash)
               (cons (magit-log-ci--result
                      (map-nested-elt answers (list (intern (concat "c" hash)) 'statusCheckRollup)))
                     (float-time))
               magit-log-ci--cache))))

(defun magit-log-ci--fetch (repo hashes)
  "Ask GitHub for the results of HASHES in REPO, and draw them when they arrive."
  ;; Count as asked from now on, so that a refresh meanwhile does not ask again
  (dolist (hash hashes)
    (let ((key (cons repo hash)))
      (puthash key (cons (car (gethash key magit-log-ci--cache)) (float-time)) magit-log-ci--cache)))
  (let* ((errors (generate-new-buffer " *magit-log-ci-errors*" t))
         (process
          (make-process
           :name "magit-log-ci" :noquery t :connection-type 'pipe :coding 'utf-8
           :buffer (generate-new-buffer " *magit-log-ci*" t)
           :stderr (make-pipe-process :name "magit-log-ci-errors" :noquery t :buffer errors :sentinel #'ignore)
           :command '("gh" "api" "graphql" "-F" "query=@-")
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (unwind-protect
                   (if (zerop (process-exit-status process))
                       (progn
                         (magit-log-ci--receive repo hashes
                                                (with-current-buffer (process-buffer process) (buffer-string)))
                         (magit-log-ci--redraw repo))
                     (message "magit-log-ci: %s"
                              (string-trim (with-current-buffer errors (buffer-string)))))
                 (kill-buffer (process-buffer process))
                 (kill-buffer errors)))))))
    (process-send-string process (magit-log-ci--query repo hashes))
    (process-send-eof process)))

(defun magit-log-ci--refresh ()
  "Mark the commits in the current buffer, asking GitHub for the results that are missing."
  (when (derived-mode-p 'magit-log-mode 'magit-status-mode)
    (setq magit-log-ci--repo (and (executable-find "gh") (magit-log-ci--find-repo)))
    (when-let* ((repo magit-log-ci--repo)
                (commits (magit-log-ci--commits)))
      (magit-log-ci--draw commits)
      (dolist (hashes (seq-partition (seq-filter (lambda (hash) (magit-log-ci--wanted-p repo hash))
                                                 (delete-dups (mapcar #'car commits)))
                                     magit-log-ci--batch-size))
        (magit-log-ci--fetch repo hashes)))))

(defun magit-log-ci-update ()
  "Ask GitHub again for the results of all the commits in the current buffer."
  (interactive)
  (pcase-dolist (`(,hash . ,_) (magit-log-ci--commits))
    (remhash (cons magit-log-ci--repo hash) magit-log-ci--cache))
  (magit-log-ci--refresh))

;;;###autoload
(define-minor-mode magit-log-ci-mode
  "Show the CI status of commits in Magit's logs."
  :global t
  :group 'magit-log-ci
  (if magit-log-ci-mode
      (progn
        (add-hook 'magit-log-wash-summary-hook #'magit-log-ci--tag-summary t)
        (add-hook 'magit-refresh-buffer-hook #'magit-log-ci--refresh))
    (remove-hook 'magit-log-wash-summary-hook #'magit-log-ci--tag-summary)
    (remove-hook 'magit-refresh-buffer-hook #'magit-log-ci--refresh)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when magit-log-ci--repo
          (remove-overlays (point-min) (point-max) 'magit-log-ci t)
          (setq magit-log-ci--repo nil))))))

(provide 'magit-log-ci)

;;; magit-log-ci.el ends here
