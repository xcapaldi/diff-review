;;; diff-review-github-test.el --- Tests for diff-review-github  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with the selector "^diff-review-github-": the repository helpers come
;; from diff-review-test.el.  gh is never run: `diff-review-github--api' is
;; a fake GitHub that answers from a table and records each call.

;;; Code:

(require 'ert)
(load (expand-file-name "diff-review-test.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)
(require 'diff-review-github)

(defvar diff-review-github-test--calls nil
  "The calls the fake GitHub took, the latest first: (METHOD ENDPOINT INPUT).")

(defmacro diff-review-github-test--with-github (routes &rest body)
  "Run BODY with GitHub faked by ROUTES, an alist of (METHOD . ENDPOINT) to a
function of the input that returns the response as JSON text."
  (declare (indent 1))
  `(let ((diff-review-github-test--calls nil))
     (cl-letf (((symbol-function 'diff-review-github--api)
                (lambda (method endpoint &optional input)
                  (push (list method endpoint input) diff-review-github-test--calls)
                  (let ((route (or (cdr (assoc (cons method endpoint) ,routes))
                                   (error "No route for %s %s" method endpoint))))
                    (json-parse-string (funcall route input)
                                       :null-object nil :false-object nil))))
               ((symbol-function 'y-or-n-p) #'always))
       ,@body)))

(defun diff-review-github-test--posted (method endpoint)
  "The inputs of the calls of METHOD on ENDPOINT, the earliest first."
  (reverse (delq nil (mapcar (pcase-lambda (`(,m ,e ,input))
                               (and (equal m method) (equal e endpoint) (or input t)))
                             diff-review-github-test--calls))))

(defmacro diff-review-github-test--with-branch (&rest body)
  "Run BODY in the review of branch feature, which adds line 5 of a.txt.
`tip' is the branch's commit, `review' the review buffer."
  (declare (indent 0))
  `(diff-review-test--with-repo
     (let ((wt (diff-review-test--worktree repo "wt" "-b" "feature"))
           (diff-review-author "rev"))
       (diff-review-test--commit-in wt "a.txt" "a\nB\nc\nd\nE\n" "feature one")
       (delete-other-windows)
       (diff-review-branch "feature")
       (let ((tip (diff-review--git "rev-parse" "feature"))
             (review (current-buffer)))
         ,@body))))

(defun diff-review-github-test--file-data (review)
  "The file of REVIEW, parsed."
  (with-temp-buffer
    (insert-file-contents (buffer-file-name review))
    (json-parse-string (buffer-string) :null-object nil :false-object nil)))

(defun diff-review-github-test--pulls (tip)
  "The route of the pull request with TIP, number 7 of o/r."
  (cons (cons "GET" (format "repos/{owner}/{repo}/commits/%s/pulls" tip))
        (lambda (_) (format "[{\"number\": 7, \"state\": \"open\", \"head\": {\"sha\": %S},
                              \"base\": {\"repo\": {\"full_name\": \"o/r\"}}}]" tip))))

(ert-deftest diff-review-github-test-payload ()
  "A thread on the diff's lines goes on them, one outside its hunks and a
comment on the review go in the body, and the verdict is the event."
  (diff-review-github-test--with-branch
    (let ((blob (diff-review--git "rev-parse" "feature:a.txt")))
      (diff-review--add-comment "a.txt" '(4 . 5) blob "on the new line")
      (diff-review--add-comment "a.txt" '(1 . 1) blob "far from the change")
      (diff-review--add-comment nil nil nil "Overall fine.")
      (should (equal (alist-get 'event (car (diff-review-github--payload))) "COMMENT"))
      (diff-review-approve)
      (pcase-let ((`(,payload ,inline ,in-body) (diff-review-github--payload)))
        (should (equal (alist-get 'commit_id payload) tip))
        (should (equal (alist-get 'event payload) "APPROVE"))
        (should (equal (append (alist-get 'comments payload) nil)
                       '(((path . "a.txt") (start_line . 4) (start_side . "RIGHT")
                          (line . 5) (side . "RIGHT") (body . "on the new line")))))
        (should (= (length inline) 1))
        (should (= (length in-body) 2))
        (should (equal (alist-get 'body payload)
                       "**a.txt:1**\nfar from the change\n\nOverall fine.")))
      ;; GitHub's own JSON, for gh api --input.
      (diff-review-github-payload)
      (should (equal (alist-get 'event (json-read-from-string
                                        (with-current-buffer "*diff-review-github*"
                                          (buffer-string))))
                     "APPROVE")))))

(ert-deftest diff-review-github-test-push ()
  "Push posts the review, records GitHub's ids, posts the replies and the
resolved mark; a second push posts nothing again."
  (diff-review-github-test--with-branch
    (let* ((blob (diff-review--git "rev-parse" "feature:a.txt"))
           (resolved nil)
           (routes
            (list (diff-review-github-test--pulls tip)
                  (cons '("GET" . "repos/o/r/pulls/7")
                        (lambda (_) (format "{\"head\": {\"sha\": %S}}" tip)))
                  (cons '("POST" . "repos/o/r/pulls/7/reviews") (lambda (_) "{\"id\": 100}"))
                  (cons '("GET" . "repos/o/r/pulls/7/reviews/100/comments?per_page=100")
                        (lambda (_) "[{\"id\": 200, \"path\": \"a.txt\", \"body\": \"inline\"}]"))
                  (cons '("POST" . "repos/o/r/pulls/7/comments/200/replies")
                        (lambda (_) "{\"id\": 201}"))
                  (cons '("POST" . "repos/o/r/issues/7/comments") (lambda (_) "{\"id\": 300}"))
                  (cons '("POST" . "graphql")
                        (lambda (input)
                          (if (string-match-p "resolveReviewThread" (alist-get 'query input))
                              (progn (setq resolved t) "{}")
                            (format "{\"data\": {\"repository\": {\"pullRequest\": {
                                      \"reviewThreads\": {\"pageInfo\": {\"hasNextPage\": false},
                                      \"nodes\": [{\"id\": \"T1\", \"isResolved\": %s,
                                      \"comments\": {\"nodes\": [{\"databaseId\": 200}]}}]}}}}}"
                                    (if resolved "true" "false"))))))))
      (let ((inline (diff-review--add-comment "a.txt" '(5 . 5) blob "inline"))
            (wide (diff-review--add-comment nil nil nil "Overall")))
        (dolist (c (list inline wide))
          (diff-review--modify-comments
           (lambda ()
             (let ((live (diff-review--comment (gethash "id" c))))
               (puthash "replies" (vector (diff-review--message "rev" "and more")) live)
               (when (eq c inline) (puthash "resolved" t live)))))))
      (diff-review-request-changes)
      (diff-review-github-test--with-github routes
        (diff-review-github-push)
        (let ((review (car (diff-review-github-test--posted
                            "POST" "repos/o/r/pulls/7/reviews"))))
          (should (equal (alist-get 'event review) "REQUEST_CHANGES"))
          (should (equal (alist-get 'body review) "Overall")))
        (should (equal (diff-review-github-test--posted
                        "POST" "repos/o/r/pulls/7/comments/200/replies")
                       '(((body . "and more")))))
        (should (equal (diff-review-github-test--posted "POST" "repos/o/r/issues/7/comments")
                       '(((body . "> Overall\n\nand more")))))
        (should resolved)
        (let* ((data (diff-review-github-test--file-data review))
               (comments (gethash "comments" data)))
          (should (equal (map-nested-elt data '("github" "pr")) 7))
          (should (equal (map-nested-elt comments '(0 "github" "id")) 200))
          (should (equal (map-nested-elt comments '(0 "github" "thread")) "T1"))
          (should (equal (map-nested-elt comments '(0 "replies" 0 "github" "id")) 201))
          (should (equal (map-nested-elt comments '(1 "github" "review")) 100))
          (should (equal (map-nested-elt comments '(1 "replies" 0 "github" "issue")) 300))
          (should (equal (map-nested-elt data '("verdict" "github" "review")) 100)))
        ;; Nothing new: no review, no reply, no mutation.
        (setq diff-review-github-test--calls nil)
        (should-not (car (diff-review-github--payload)))
        (diff-review-github-push)
        (should-not (seq-filter (pcase-lambda (`(,m ,e ,input))
                                  (and (equal m "POST")
                                       (not (and (equal e "graphql")
                                                 (string-match-p "reviewThreads"
                                                                 (alist-get 'query input))))))
                                diff-review-github-test--calls))))))

(ert-deftest diff-review-github-test-pull ()
  "Pull brings threads with replies and resolved marks, review bodies, the
conversation and the verdict; a second pull adds nothing."
  (diff-review-github-test--with-branch
    (let ((routes
           (list (diff-review-github-test--pulls tip)
                 (cons '("GET" . "repos/o/r/pulls/7/comments?per_page=100&page=1")
                       (lambda (_)
                         (format "[{\"id\": 10, \"path\": \"a.txt\", \"line\": 5,
                                    \"original_line\": 5, \"side\": \"RIGHT\",
                                    \"commit_id\": %S, \"original_commit_id\": %S,
                                    \"user\": {\"login\": \"ann\"},
                                    \"created_at\": \"2026-12-01T09:00:00Z\", \"body\": \"Why?\"},
                                   {\"id\": 11, \"in_reply_to_id\": 10, \"path\": \"a.txt\",
                                    \"user\": {\"login\": \"bob\"},
                                    \"created_at\": \"2026-12-01T09:30:00Z\", \"body\": \"Because.\"}]"
                                 tip tip)))
                 (cons '("GET" . "repos/o/r/pulls/7/reviews?per_page=100&page=1")
                       (lambda (_)
                         (format "[{\"id\": 20, \"state\": \"CHANGES_REQUESTED\",
                                    \"body\": \"Please fix.\", \"commit_id\": %S,
                                    \"submitted_at\": \"2026-12-01T10:00:00Z\",
                                    \"user\": {\"login\": \"ann\"}}]" tip)))
                 (cons '("GET" . "repos/o/r/issues/7/comments?per_page=100&page=1")
                       (lambda (_)
                         "[{\"id\": 30, \"body\": \"Thanks!\", \"user\": {\"login\": \"carl\"},
                            \"created_at\": \"2026-12-01T11:00:00Z\"}]"))
                 (cons '("POST" . "graphql")
                       (lambda (_)
                         "{\"data\": {\"repository\": {\"pullRequest\": {\"reviewThreads\": {
                            \"pageInfo\": {\"hasNextPage\": false},
                            \"nodes\": [{\"id\": \"T10\", \"isResolved\": true,
                                         \"comments\": {\"nodes\": [{\"databaseId\": 10}]}}]}}}}}")))))
      (diff-review-github-test--with-github routes
        (dotimes (_ 2)
          (diff-review-github-pull)
          (let ((comments diff-review--comments))
            (should (= (length comments) 3))
            (let ((thread (aref comments 0)))
              (should (equal (gethash "path" thread) "a.txt"))
              (should (equal (gethash "lines" thread) [5 5]))
              (should (equal (gethash "blob" thread)
                             (diff-review--git "rev-parse" "feature:a.txt")))
              (should (equal (gethash "author" thread) "ann"))
              (should (gethash "resolved" thread))
              (should (equal (map-nested-elt thread '("github" "thread")) "T10"))
              (should (equal (mapcar (lambda (r) (gethash "body" r)) (gethash "replies" thread))
                             '("Because."))))
            (should (equal (gethash "body" (aref comments 1)) "Please fix."))
            (should-not (gethash "path" (aref comments 1)))
            (should (equal (gethash "body" (aref comments 2)) "Thanks!")))
          (should (eq (diff-review--turn) 'author))
          (should (equal (map-nested-elt diff-review--data '("verdict" "by")) "ann")))
        ;; What came from GitHub is not posted back.
        (should-not (car (diff-review-github--payload)))))))

(ert-deftest diff-review-github-test-needs-a-commit ()
  "A review of the worktree has no pull request."
  (diff-review-test--with-repo
    (diff-review-test--open repo)
    (should-error (diff-review-github-push) :type 'user-error)
    (should-error (diff-review-github-payload) :type 'user-error)))

(provide 'diff-review-github-test)
;;; diff-review-github-test.el ends here
