;;; magit-log-ci-test.el --- Tests of magit-log-ci -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'magit-log-ci)

(defconst magit-log-ci-test--repo '("owner" . "name"))

(defmacro magit-log-ci-test--with-cache (&rest body)
  "Run BODY with an empty cache."
  (declare (indent 0))
  `(let ((magit-log-ci--cache (make-hash-table :test 'equal)))
     ,@body))

(defun magit-log-ci-test--find-repo (remotes)
  "The repository found with REMOTES, an alist from names to URLs."
  (cl-letf (((symbol-function 'magit-get) (lambda (&rest keys) (cdr (assoc (nth 1 keys) remotes)))))
    (magit-log-ci--find-repo)))

(ert-deftest magit-log-ci-test-finds-repo-in-url ()
  (dolist (url '("https://github.com/owner/name" "https://github.com/owner/name.git" "https://github.com/owner/name/"
                 "git@github.com:owner/name.git" "ssh://git@github.com/owner/name.git" "github.com:owner/name"))
    (should (equal (magit-log-ci-test--find-repo `(("origin" . ,url))) magit-log-ci-test--repo)))
  (dolist (url '("https://gitlab.com/owner/name" "https://notgithub.com/owner/name"))
    (should-not (magit-log-ci-test--find-repo `(("origin" . ,url))))))

(ert-deftest magit-log-ci-test-prefers-first-remote ()
  (should (equal (magit-log-ci-test--find-repo '(("origin" . "https://github.com/fork/name")
                                                 ("upstream" . "https://github.com/owner/name")))
                 magit-log-ci-test--repo)))

(ert-deftest magit-log-ci-test-receives-states ()
  (magit-log-ci-test--with-cache
    (magit-log-ci--receive
     magit-log-ci-test--repo '("aa" "bb" "cc")
     "{\"data\":{\"repository\":{\"caa\":{\"statusCheckRollup\":{\"state\":\"FAILURE\",\"contexts\":{\"totalCount\":9,\"checkRunCountsByState\":[{\"state\":\"SUCCESS\",\"count\":2},{\"state\":\"SKIPPED\",\"count\":1},{\"state\":\"FAILURE\",\"count\":1},{\"state\":\"IN_PROGRESS\",\"count\":2}],\"statusContextCountsByState\":[{\"state\":\"SUCCESS\",\"count\":2},{\"state\":\"PENDING\",\"count\":1}]}}},\"cbb\":{\"statusCheckRollup\":null},\"ccc\":null}}}")
    (should (equal (mapcar (lambda (hash) (car (gethash (cons magit-log-ci-test--repo hash) magit-log-ci--cache)))
                           '("aa" "bb" "cc"))
                   '(("FAILURE" 5 3 9) nil nil)))))

(ert-deftest magit-log-ci-test-asks-again-only-for-what-may-change ()
  (magit-log-ci-test--with-cache
    (should (magit-log-ci--wanted-p magit-log-ci-test--repo "aa"))
    (pcase-dolist (`(,result ,age ,wanted) '((("SUCCESS" 2 0 2) 9999 nil) (("FAILURE" 1 0 2) 9999 nil)
                                             (("ERROR" 1 0 2) 9999 nil) (("FAILURE" 0 1 2) 9999 t)
                                             (("FAILURE" 0 1 2) 0 nil) (("PENDING" 1 1 2) 0 nil)
                                             (("PENDING" 1 1 2) 9999 t) (nil 0 nil) (nil 9999 t)))
      (puthash (cons magit-log-ci-test--repo "aa") (cons result (- (float-time) age)) magit-log-ci--cache)
      (should (eq (and (magit-log-ci--wanted-p magit-log-ci-test--repo "aa") t) wanted)))))

(ert-deftest magit-log-ci-test-marks-states ()
  (pcase-dolist (`(,state . ,mark) '(("SUCCESS" . "✓ [1/2] ") ("FAILURE" . "✗ [1/2] ") ("ERROR" . "✗ [1/2] ")
                                     ("PENDING" . "● [1/2] ") ("EXPECTED" . "● [1/2] ")))
    (should (equal (magit-log-ci--mark (list state 1 0 2)) mark)))
  (should-not (magit-log-ci--mark nil)))

(ert-deftest magit-log-ci-test-draws-in-place-of-separator ()
  (magit-log-ci-test--with-cache
    (puthash (cons magit-log-ci-test--repo "aa") (cons '("SUCCESS" 2 0 2) 0) magit-log-ci--cache)
    (with-temp-buffer
      (insert "aa summary\n")
      (setq magit-log-ci--repo magit-log-ci-test--repo)
      (dotimes (_ 2)
        (magit-log-ci--draw '(("aa" . 4))))
      (let ((overlays (overlays-in (point-min) (point-max))))
        (should (length= overlays 1))
        (should (equal (overlay-start (car overlays)) 3))
        (should (equal (overlay-get (car overlays) 'display) " ✓ [2/2] "))))))

(provide 'magit-log-ci-test)

;;; magit-log-ci-test.el ends here
