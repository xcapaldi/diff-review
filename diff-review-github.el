;;; diff-review-github.el --- Reviews on GitHub pull requests -*- lexical-binding: t; -*-

;; Author: Xiaoxing Hu <hi@xiaoxing.dev>
;; URL: https://github.com/xiaoxinghu/diff-review

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A branch's review is its pull request's review, kept in the review
;; file until it goes to GitHub, through the gh command line tool.
;;
;; `diff-review-github-push' posts what GitHub has not seen yet: the new
;; threads and the verdict as one review, in GitHub's own JSON, the body
;; of POST /repos/OWNER/REPO/pulls/N/reviews:
;;
;;   {"commit_id": "<the tip>",
;;    "event": "APPROVE",           or REQUEST_CHANGES, or COMMENT
;;    "body": "...",
;;    "comments": [{"path": "src/a.ts", "start_line": 12, "start_side": "RIGHT",
;;                  "line": 15, "side": "RIGHT", "body": "..."}]}
;;
;; then the new replies, and the resolved marks.  A thread GitHub cannot
;; anchor, outdated or outside the diff's hunks, and a comment on the
;; review as a whole, go in the review's body.  `diff-review-github-payload'
;; shows that JSON without posting it, for `gh api --input' or an agent.
;;
;; `diff-review-github-pull' brings the pull request's threads, replies,
;; resolved marks, review bodies, conversation and latest verdict into the
;; review file.  Replies and resolutions are made with the usual commands,
;; `diff-review-reply' and `diff-review-toggle-resolved', and go with the
;; next push.
;;
;; The file records what it took from GitHub, or gave it, under "github"
;; keys: the pull request at the top, a comment's or reply's id on each,
;; so nothing is posted or imported twice.

;;; Code:

(require 'diff-review)
(require 'iso8601)
(require 'map)

(declare-function js-json-mode "js" ())

;;;; gh

(defun diff-review-github--api (method endpoint &optional input)
  "Call METHOD on GitHub's ENDPOINT with gh, INPUT as the JSON body.
Return the response parsed, or nil for none.  Runs at the review's root,
so gh's {owner} and {repo} are its repository's.  The review buffer must
be current."
  (let* ((default-directory diff-review--root)
         (file (and input (make-nearby-temp-file "diff-review-github" nil ".json"))))
    (unwind-protect
        (with-temp-buffer
          (when file
            (with-temp-file file (insert (json-serialize input))))
          ;; stderr dropped: gh may print notices there
          (let ((status (apply #'process-file "gh" nil '(t nil) nil
                               "api" "-X" method endpoint
                               (and file (list "--input" (file-local-name file))))))
            (unless (zerop status)
              (error "GitHub API %s %s failed (%s): %s" method endpoint status
                     (if (zerop (buffer-size)) "see `gh auth status'"
                       (string-trim (buffer-string))))))
          (and (> (buffer-size) 0)
               (json-parse-string (buffer-string) :null-object nil :false-object nil)))
      (when file (delete-file file)))))

(defun diff-review-github--all (endpoint)
  "Every item of the list at GitHub's ENDPOINT, page by page, as a list."
  (cl-loop for page from 1
           for items = (diff-review-github--api
                        "GET" (format "%s%sper_page=100&page=%d" endpoint
                                      (if (string-search "?" endpoint) "&" "?") page))
           append (append items nil)
           while (= (length items) 100)))

(defconst diff-review-github--threads-query
  "query($owner: String!, $name: String!, $number: Int!, $after: String) {
  repository(owner: $owner, name: $name) {
    pullRequest(number: $number) {
      reviewThreads(first: 100, after: $after) {
        pageInfo { hasNextPage endCursor }
        nodes { id isResolved comments(first: 1) { nodes { databaseId } } } } } } }"
  "The pull request's threads: REST has no resolved mark.")

(defun diff-review-github--threads (repo number)
  "The threads of pull request NUMBER of REPO: (ROOT-ID NODE-ID RESOLVED) each."
  (pcase-let ((`(,owner ,name) (split-string repo "/")) (after nil) (threads nil) (more t))
    (while more
      (let* ((variables `((owner . ,owner) (name . ,name) (number . ,number)
                          ,@(and after `((after . ,after)))))
             (page (map-nested-elt (diff-review-github--api
                                    "POST" "graphql"
                                    `((query . ,diff-review-github--threads-query)
                                      (variables . ,variables)))
                                   '("data" "repository" "pullRequest" "reviewThreads"))))
        (seq-doseq (node (gethash "nodes" page))
          (when-let* ((root (map-nested-elt node '("comments" "nodes" 0 "databaseId"))))
            (push (list root (gethash "id" node) (gethash "isResolved" node)) threads)))
        (setq more (map-nested-elt page '("pageInfo" "hasNextPage"))
              after (map-nested-elt page '("pageInfo" "endCursor")))))
    threads))

;;;; What the file records of GitHub

(defun diff-review-github--of (table &optional key)
  "TABLE's record of GitHub, the table under its github key, or KEY in it."
  (let ((record (gethash "github" table)))
    (and (hash-table-p record) (if key (gethash key record) record))))

(defun diff-review-github--note (table &rest pairs)
  "Put PAIRS, key then value, into TABLE's record of GitHub, and return TABLE."
  (let ((record (or (diff-review-github--of table) (make-hash-table :test #'equal))))
    (while pairs (puthash (pop pairs) (pop pairs) record))
    (puthash "github" record table)
    table))

(defun diff-review-github--known-p (key id)
  "Whether a comment or a reply of the review has GitHub's ID under KEY."
  (seq-some (lambda (c)
              (or (equal (diff-review-github--of c key) id)
                  (seq-some (lambda (r) (equal (diff-review-github--of r key) id))
                            (gethash "replies" c))))
            diff-review--comments))

(defun diff-review-github--pr (&optional ask)
  "The pull request as (REPO . NUMBER), recorded in the review once found.
Found by the tip, or asked for with ASK.  The review buffer must be current."
  (let ((repo (diff-review-github--of diff-review--data "repo"))
        (number (diff-review-github--of diff-review--data "pr")))
    (unless (and repo number (not ask))
      (let ((pr (if ask
                    (diff-review-github--api
                     "GET" (format "repos/{owner}/{repo}/pulls/%d"
                                   (read-number "Pull request number: ")))
                  (let ((prs (diff-review-github--api
                              "GET" (format "repos/{owner}/{repo}/commits/%s/pulls"
                                            diff-review--tip))))
                    (or (seq-find (lambda (pr) (equal (map-nested-elt pr '("head" "sha"))
                                                      diff-review--tip))
                                  prs)
                        (seq-find (lambda (pr) (equal (gethash "state" pr) "open")) prs)
                        (user-error "No pull request has %s: push it and open one, \
or give its number with a prefix argument" diff-review--head-name))))))
        (setq repo (map-nested-elt pr '("base" "repo" "full_name"))
              number (gethash "number" pr))
        (diff-review-github--note diff-review--data "repo" repo "pr" number)))
    (cons repo number)))

(defun diff-review-github--check ()
  "Signal an error unless the review can meet GitHub's: of a commit, scanned."
  (unless diff-review--tip
    (user-error "A pull request is of commits: this review is of the worktree"))
  (when diff-review--moved
    (user-error "The branch has moved since the last scan: rescan with `g' first")))

;;;; The review GitHub takes

(defun diff-review-github--lines (comment blob)
  "COMMENT's lines as (FIRST . LAST) in BLOB, or nil when outdated there."
  (let ((lines (diff-review--comment-lines comment))
        (old (gethash "blob" comment)))
    (if (or (null old) (equal old blob))
        lines
      (let ((hunks (diff-review--hunks-between old blob)))
        (and (listp hunks) (diff-review--map-lines hunks lines))))))

(defun diff-review-github--hunk-ranges (file left)
  "FILE's hunks as the pull request's diff has them: (FIRST . LAST) each.
On the base's side when LEFT, else the tip's.  GitHub takes a comment
only on these lines, their context included."
  (let ((text (apply #'diff-review--git "diff" "--no-ext-diff" "--no-color" "-U3" "-M"
                     diff-review--base diff-review--tip "--"
                     (delq nil (list (plist-get file :old) (plist-get file :path))))))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (cl-loop while (re-search-forward diff-hunk-header-re-unified nil t)
               for start = (diff-review--hunk-field (if left 1 3))
               collect (cons start (+ start (diff-review--hunk-field (if left 2 4)) -1))))))

(defun diff-review-github--inline (comment)
  "COMMENT as an entry of a review's comments, or nil when GitHub cannot anchor it."
  (when-let* ((path (gethash "path" comment))
              (index (diff-review--file-index path))
              (file (diff-review--file index))
              (lines (diff-review-github--lines comment (plist-get file :hash)))
              (left (list (equal (plist-get file :status) "D")))   ; its blob is the base's
              ((seq-some (lambda (range) (and (<= (car range) (car lines))
                                              (<= (cdr lines) (cdr range))))
                         (diff-review-github--hunk-ranges file (car left)))))
    (let ((side (if (car left) "LEFT" "RIGHT")))
      `((path . ,path)
        ,@(and (< (car lines) (cdr lines))
               `((start_line . ,(car lines)) (start_side . ,side)))
        (line . ,(cdr lines)) (side . ,side)
        (body . ,(gethash "body" comment))))))

(defun diff-review-github--in-body (comment)
  "COMMENT as a paragraph of a review's body."
  (let ((lines (diff-review--comment-lines comment)))
    (if (null lines)
        (gethash "body" comment)
      (format "**%s:%s**\n%s" (gethash "path" comment)
              (if (= (car lines) (cdr lines)) (car lines)
                (format "%d-%d" (car lines) (cdr lines)))
              (gethash "body" comment)))))

(defun diff-review-github--verdict-posted-p (verdict)
  "Whether GitHub has VERDICT: a review of the same state on the same commit."
  (and (equal (diff-review-github--of verdict "state") (gethash "state" verdict))
       (equal (diff-review-github--of verdict "head") (gethash "head" verdict))))

(defun diff-review-github--event ()
  "The review's event: its verdict on the tip, unless GitHub has it."
  (let ((verdict (gethash "verdict" diff-review--data)))
    (or (and (hash-table-p verdict)
             (equal (gethash "head" verdict) diff-review--tip)
             (not (diff-review-github--verdict-posted-p verdict))
             (pcase (gethash "state" verdict)
               ("approved" "APPROVE")
               ("changes" "REQUEST_CHANGES")))
        "COMMENT")))

(defun diff-review-github--payload ()
  "The review GitHub has not seen, as its API takes it, and where each went.
\(PAYLOAD INLINE IN-BODY): PAYLOAD is nil when there is nothing to post,
INLINE pairs each comment posted on lines with its entry, and IN-BODY
lists the comments in the body.  The review buffer must be current."
  (let ((new (seq-remove #'diff-review-github--of diff-review--comments))
        inline in-body)
    (dolist (c new)
      (if-let* ((entry (diff-review-github--inline c)))
          (push (cons c entry) inline)
        (push c in-body)))
    (setq inline (nreverse inline) in-body (nreverse in-body))
    (let ((event (diff-review-github--event))
          (body (mapconcat #'diff-review-github--in-body in-body "\n\n")))
      (list (and (or inline in-body (not (equal event "COMMENT")))
                 `((commit_id . ,diff-review--tip)
                   (event . ,event)
                   ,@(and (not (string-empty-p body)) `((body . ,body)))
                   (comments . ,(vconcat (mapcar #'cdr inline)))))
            inline in-body))))

;;;; Commands

;;;###autoload
(defun diff-review-github-payload ()
  "Show the review `diff-review-github-push' would post, as GitHub's JSON.
It is the body of POST /repos/OWNER/REPO/pulls/N/reviews, so `gh api
--input' can post it as it is."
  (interactive)
  (let ((payload (diff-review--in-review
                  (diff-review-github--check)
                  (car (diff-review-github--payload)))))
    (with-current-buffer (get-buffer-create "*diff-review-github*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (if payload (json-serialize payload) "null"))
        (json-pretty-print-buffer))
      (js-json-mode)
      (pop-to-buffer (current-buffer)))))

(defun diff-review-github--change (fn)
  "Call FN to change the review, then write and redraw, even if FN fails.
What reached GitHub before a failure stays recorded, so it is not posted
twice.  The review buffer must be current."
  (let (failure)
    (diff-review--modify-comments
     (lambda () (condition-case err (funcall fn) (error (setq failure err)))))
    (when failure (signal (car failure) (cdr failure)))))

(defun diff-review-github--post-review (prefix payload inline in-body)
  "Post PAYLOAD at the pull request's PREFIX, and record where it went.
INLINE and IN-BODY are as `diff-review-github--payload' gives them."
  (let* ((review (gethash "id" (diff-review-github--api "POST" (concat prefix "/reviews")
                                                        payload)))
         (made (append (diff-review-github--api
                        "GET" (format "%s/reviews/%s/comments?per_page=100" prefix review))
                       nil))
         (verdict (gethash "verdict" diff-review--data)))
    ;; The review's comments carry no reference to ours: matched by place and text.
    (pcase-dolist (`(,c . ,entry) inline)
      (when-let* ((m (seq-find (lambda (m) (and (equal (gethash "path" m) (alist-get 'path entry))
                                                (equal (gethash "body" m) (alist-get 'body entry))))
                               made)))
        (setq made (delq m made))
        (diff-review-github--note c "id" (gethash "id" m))))
    (dolist (c in-body) (diff-review-github--note c "review" review))
    (unless (equal (alist-get 'event payload) "COMMENT")
      (diff-review-github--note verdict "review" review "state" (gethash "state" verdict)
                                "head" (gethash "head" verdict)))))

(defun diff-review-github--new-replies ()
  "The replies GitHub has not seen, as (COMMENT . REPLY), of threads it has."
  (cl-loop for c across diff-review--comments
           when (diff-review-github--of c)
           append (cl-loop for r across (or (gethash "replies" c) [])
                           unless (diff-review-github--of r) collect (cons c r))))

(defun diff-review-github--post-reply (repo number comment reply)
  "Post REPLY to COMMENT's thread on pull request NUMBER of REPO, and record it.
A thread in a review's body, or on the conversation, has no thread on
GitHub: the reply joins the conversation, quoting the comment."
  (let ((id (diff-review-github--of comment "id")))
    (diff-review-github--note
     reply (if id "id" "issue")
     (gethash "id"
              (if id
                  (diff-review-github--api
                   "POST" (format "repos/%s/pulls/%d/comments/%s/replies" repo number id)
                   `((body . ,(gethash "body" reply))))
                (diff-review-github--api
                 "POST" (format "repos/%s/issues/%d/comments" repo number)
                 `((body . ,(format "> %s\n\n%s" (diff-review--first-line comment)
                                    (gethash "body" reply))))))))))

(defun diff-review-github--resolve (threads push)
  "Sync which of THREADS are resolved: as the review has it with PUSH, else GitHub.
THREADS is as `diff-review-github--threads' gives them."
  (pcase-dolist (`(,root ,node ,resolved) threads)
    (when-let* ((c (seq-find (lambda (c) (equal (diff-review-github--of c "id") root))
                             diff-review--comments)))
      (diff-review-github--note c "thread" node)
      (unless (eq (not (gethash "resolved" c)) (not resolved))
        (cond (push
               (diff-review-github--api
                "POST" "graphql"
                `((query . ,(format "mutation($id: ID!) { %s(input: {threadId: $id}) \
{ thread { id } } }"
                                    (if resolved "unresolveReviewThread" "resolveReviewThread")))
                  (variables . ((id . ,node))))))
              (resolved (puthash "resolved" t c))
              (t (remhash "resolved" c)))))))

;;;###autoload
(defun diff-review-github-push (&optional ask)
  "Post to the branch's pull request what GitHub has not seen of the review.
The new threads and the verdict go as one review, see
`diff-review-github-payload', then the new replies, then the resolved
marks.  The pull request is the one with the tip, found once and
recorded; with ASK, interactively a prefix argument, its number is asked."
  (interactive "P")
  (diff-review--in-review
   (diff-review-github--check)
   (diff-review-github--change
    (lambda ()
      (pcase-let* ((`(,repo . ,number) (diff-review-github--pr ask))
                   (prefix (format "repos/%s/pulls/%d" repo number))
                   (`(,payload ,inline ,in-body) (diff-review-github--payload))
                   (head (map-nested-elt (diff-review-github--api "GET" prefix)
                                         '("head" "sha")))
                   ;; New threads' replies too: they follow their thread.
                   (replies (cl-loop for c across diff-review--comments
                                     sum (seq-count (lambda (r) (not (diff-review-github--of r)))
                                                    (gethash "replies" c)))))
        (unless (y-or-n-p
                 (format "Post to %s#%d: %s%d comment%s, %d repl%s, resolved marks%s? "
                         repo number
                         (pcase (alist-get 'event payload)
                           ("APPROVE" "approve, ") ("REQUEST_CHANGES" "request changes, ")
                           (_ ""))
                         (+ (length inline) (length in-body))
                         (if (= (+ (length inline) (length in-body)) 1) "" "s")
                         replies (if (= replies 1) "y" "ies")
                         (if (equal head diff-review--tip) ""
                           (format " (the pull request's head is %.7s, the review's %.7s)"
                                   head diff-review--tip))))
          (user-error "Nothing posted"))
        (when (and (equal (alist-get 'event payload) "REQUEST_CHANGES")
                   (null inline) (null in-body))   ; GitHub wants a word with it
          (setf (alist-get 'body payload) (diff-review--read-body "Changes requested")))
        (when payload (diff-review-github--post-review prefix payload inline in-body))
        (pcase-dolist (`(,c . ,r) (diff-review-github--new-replies))
          (diff-review-github--post-reply repo number c r))
        (diff-review-github--resolve (diff-review-github--threads repo number) t)
        (message "Posted to %s#%d" repo number))))))

(defun diff-review-github--anchor (comment)
  "Where GitHub's review COMMENT is in the review: (LINES . BLOB).
On the commit it was written on, which has its lines whatever came
after, else its latest; without either commit here, its lines without a
blob.  A comment on the base's side counts in the base."
  (let* ((path (gethash "path" comment))
         (left (equal (gethash "side" comment) "LEFT"))
         (default-directory diff-review--root)
         (blob (lambda (commit)
                 (and commit (diff-review--git-maybe "rev-parse" "--verify" "--quiet"
                                                     (concat commit ":" path)))))
         (lines (lambda (first last) (and last (cons (or first last) last)))))
    (or (and left (cons (funcall lines (gethash "original_start_line" comment)
                                 (gethash "original_line" comment))
                        (funcall blob diff-review--base)))
        (when-let* ((b (funcall blob (gethash "original_commit_id" comment))))
          (cons (funcall lines (gethash "original_start_line" comment)
                         (gethash "original_line" comment))
                b))
        (when-let* ((b (funcall blob (gethash "commit_id" comment)))
                    (l (funcall lines (gethash "start_line" comment) (gethash "line" comment))))
          (cons l b))
        (list (funcall lines (gethash "original_start_line" comment)
                       (gethash "original_line" comment))))))

(defun diff-review-github--message (comment &optional table)
  "GitHub's COMMENT, a review comment or any other, as a message in TABLE."
  (let ((m (or table (make-hash-table :test #'equal))))
    (puthash "author" (map-nested-elt comment '("user" "login")) m)
    (puthash "at" (or (gethash "created_at" comment) (gethash "submitted_at" comment)) m)
    (puthash "body" (gethash "body" comment) m)
    m))

(defun diff-review-github--add (c)
  "Add comment C to the review, with an id no other has."
  (puthash "id" (diff-review--comment-id) c)
  (unless (gethash "replies" c) (puthash "replies" [] c))
  (setq diff-review--comments (vconcat diff-review--comments (vector c))))

(defun diff-review-github--import-threads (comments)
  "Bring GitHub's review COMMENTS into the review: new threads, new replies."
  (let ((roots (seq-remove (lambda (m) (gethash "in_reply_to_id" m)) comments)))
    (dolist (root roots)
      (let ((c (seq-find (lambda (c) (equal (diff-review-github--of c "id") (gethash "id" root)))
                         diff-review--comments)))
        (unless c
          (pcase-let ((`(,lines . ,blob) (diff-review-github--anchor root)))
            (setq c (diff-review-github--message root (make-hash-table :test #'equal)))
            (puthash "path" (gethash "path" root) c)
            (puthash "lines" (vector (or (car lines) 1) (or (cdr lines) 1)) c)
            (when blob (puthash "blob" blob c))
            (diff-review-github--note c "id" (gethash "id" root))
            (diff-review-github--add c)))
        (let ((new (cl-loop for m in comments
                            when (and (equal (gethash "in_reply_to_id" m) (gethash "id" root))
                                      (not (diff-review-github--known-p "id" (gethash "id" m))))
                            collect (diff-review-github--note (diff-review-github--message m)
                                                              "id" (gethash "id" m)))))
          (when new
            (puthash "replies" (vconcat (gethash "replies" c) new) c)))))))

(defun diff-review-github--time (at)
  "AT, an RFC 3339 time, as a Lisp time; nil when it is not one."
  (ignore-errors (encode-time (iso8601-parse at))))

(defun diff-review-github--import-reviews (reviews)
  "Bring GitHub's REVIEWS into the review: their bodies, the latest verdict.
GitHub's verdict replaces the review's unless the review's is newer and
not posted yet."
  (dolist (r reviews)
    (unless (or (string-empty-p (or (gethash "body" r) ""))
                (diff-review-github--known-p "review" (gethash "id" r)))
      (diff-review-github--add (diff-review-github--note (diff-review-github--message r)
                                                         "review" (gethash "id" r)))))
  (when-let* ((r (car (last (seq-filter (lambda (r) (member (gethash "state" r)
                                                            '("APPROVED" "CHANGES_REQUESTED")))
                                        reviews))))
              (state (if (equal (gethash "state" r) "APPROVED") "approved" "changes"))
              (ours (let ((v (gethash "verdict" diff-review--data)))
                      (if (hash-table-p v) v (make-hash-table :test #'equal))))
              ((not (equal (diff-review-github--of ours "review") (gethash "id" r))))
              ((or (diff-review-github--verdict-posted-p ours)
                   (null (gethash "state" ours))
                   (time-less-p (diff-review-github--time (gethash "at" ours))
                                (diff-review-github--time (gethash "submitted_at" r))))))
    (puthash "state" state ours)
    (puthash "head" (gethash "commit_id" r) ours)
    (puthash "by" (map-nested-elt r '("user" "login")) ours)
    (puthash "at" (gethash "submitted_at" r) ours)
    (diff-review-github--note ours "review" (gethash "id" r) "state" state
                              "head" (gethash "commit_id" r))
    (puthash "verdict" ours diff-review--data)))

;;;###autoload
(defun diff-review-github-pull (&optional ask)
  "Bring the branch's pull request into the review.
Its threads with their replies and resolved marks, the bodies of its
reviews and its conversation as comments on the review, and its latest
verdict.  What the review has already is left as it is.  The pull
request is found as `diff-review-github-push' finds it; ASK is as there."
  (interactive "P")
  (diff-review--in-review
   (diff-review-github--check)
   (diff-review-github--change
    (lambda ()
      (pcase-let* ((`(,repo . ,number) (diff-review-github--pr ask))
                   (prefix (format "repos/%s/pulls/%d" repo number)))
        (diff-review-github--import-threads
         (diff-review-github--all (concat prefix "/comments")))
        (diff-review-github--import-reviews
         (diff-review-github--all (concat prefix "/reviews")))
        (dolist (m (diff-review-github--all (format "repos/%s/issues/%d/comments" repo number)))
          (unless (diff-review-github--known-p "issue" (gethash "id" m))
            (diff-review-github--add (diff-review-github--note (diff-review-github--message m)
                                                               "issue" (gethash "id" m)))))
        (diff-review-github--resolve (diff-review-github--threads repo number) nil)
        (message "Pulled %s#%d" repo number))))))

(provide 'diff-review-github)
;;; diff-review-github.el ends here
