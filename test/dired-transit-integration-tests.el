;;; dired-transit-integration-tests.el --- Real copies and moves -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Copies and moves real files from real Dired buffers through GNU cp and
;;  mv.  /dev/shm stands in for a second filesystem where it is one.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'dired-transit)

(defvar dired-transit-it--root nil
  "Directory the current spec works in.")

(defconst dired-transit-it--name-gen
  (gen/such-that (lambda (name) (not (member name '("." ".."))))
                 (gen/fmap (lambda (parts) (apply #'concat parts))
                           (gen/not-empty
                            (gen/list (gen/elements '("a" " " "\t" "\n" "'" "\"" "$" "-"
                                                      "\\" "é" "日本" "."))))))
  "File names with characters that break naive quoting and encoding.")

(defun dired-transit-it--hook ()
  "Stand in for a function a user put on a hook.")

(defun dired-transit-it--report (_sizes)
  "Stand in for the function du reports _SIZES to.")

(defun dired-transit-it--dir (name)
  "Return directory NAME under the spec's root, created if missing."
  (let ((dir (file-name-as-directory (expand-file-name name dired-transit-it--root))))
    (make-directory dir t)
    dir))

(defun dired-transit-it--file (dir name &optional content)
  "Create file NAME in DIR holding CONTENT, or NAME itself; return its path."
  (let ((file (expand-file-name name dir)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert (or content name)))
    file))

(defun dired-transit-it--read (file)
  "Return the contents of FILE."
  (with-temp-buffer
    (insert-file-contents-literally file)
    (buffer-string)))

(defun dired-transit-it--wait (predicate &optional seconds)
  "Handle process events until PREDICATE holds; fail after SECONDS, 10 by default."
  (let ((deadline (+ (float-time) (or seconds 10))))
    ;; process output and sentinels only run while Emacs waits for them
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (unless (funcall predicate)
      (error "Timed out waiting for %S" predicate))))

(defun dired-transit-it--state (job)
  "Return the state of JOB."
  (dired-transit-job-state job))

(defun dired-transit-it--settle ()
  "Wait until every job ended and its process is gone."
  (dired-transit-it--wait
   (lambda () (seq-every-p (lambda (job)
                             (and (memq (dired-transit-job-state job) '(done failed cancelled))
                                  (null (dired-transit-job-process job))
                                  (dired-transit-job-finished job)))
                           dired-transit--jobs))))

(defun dired-transit-it--do (command dir files dest)
  "Run COMMAND in a Dired buffer of DIR on FILES, with DEST as the target."
  (with-current-buffer (dired-noselect dir)
    (revert-buffer)
    (dired-unmark-all-marks)
    (dolist (file files)
      (dired-goto-file (expand-file-name file dir))
      (dired-mark 1))
    (cl-letf (((symbol-function 'dired-mark-read-file-name) (lambda (&rest _) dest)))
      (funcall command))))

(defun dired-transit-it--du (dir)
  "Return what du -sb says DIR holds, asked without dired-transit."
  (string-to-number (car (process-lines "du" "-s" "-b" dir))))

(defun dired-transit-it--slow (seconds)
  "Make every cp and mv wait SECONDS before it starts."
  (let ((command (symbol-function 'dired-transit--command)))
    (spy-on 'dired-transit--command :and-call-fake
            (lambda (&rest args)
              (append (list "sh" "-c" (format "sleep %s; exec \"$@\"" seconds) "sh")
                      (apply command args))))))

(defun dired-transit-it--other-fs ()
  "Return a scratch directory on another filesystem than the root, or nil."
  (when (and (file-directory-p "/dev/shm")
             (file-writable-p "/dev/shm")
             (not (equal (dired-transit--device "/dev/shm/")
                         (dired-transit--device dired-transit-it--root))))
    (file-name-as-directory (make-temp-file "/dev/shm/dired-transit-it" t))))

(defun dired-transit-it--cleanup ()
  "Stop every job, and kill the buffers of the spec's files."
  (dolist (job dired-transit--jobs)
    (when-let* ((process (dired-transit-job-process job)))
      (delete-process process))
    (when (buffer-live-p (dired-transit-job-log job))
      (kill-buffer (dired-transit-job-log job))))
  (setq dired-transit--jobs nil)
  (when dired-transit--timer
    (cancel-timer dired-transit--timer)
    (setq dired-transit--timer nil))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (or (derived-mode-p 'dired-mode 'dired-transit-list-mode) buffer-file-name)
        (set-buffer-modified-p nil)
        (kill-buffer buffer)))))

(describe "dired-transit"
  :var (src dst shm)
  (before-each
    (setq dired-transit-it--root (file-name-as-directory
                                  (file-truename (make-temp-file "dired-transit-it" t)))
          dired-transit--jobs nil
          dired-transit--last-id 0
          src (dired-transit-it--dir "src")
          dst (dired-transit-it--dir "dst")
          shm nil))
  (after-each
    (dired-transit-it--cleanup)
    (when shm (delete-directory shm t))
    (set-file-modes dst #o755)
    (delete-directory dired-transit-it--root t))

  (describe "copying"
    (it "copies a file into another directory in the background"
      (dired-transit-it--file src "a.txt" "hello")
      (dired-transit-it--do #'dired-transit-copy src '("a.txt") dst)
      (expect (length dired-transit--jobs) :to-equal 1)
      (dired-transit-it--settle)
      (expect (dired-transit-it--state (car dired-transit--jobs)) :to-be 'done)
      (expect (dired-transit-it--read (expand-file-name "a.txt" dst)) :to-equal "hello")
      (expect (file-exists-p (expand-file-name "a.txt" src)) :to-be t))

    (it "copies a tree with its links and file modes"
      (let ((dired-recursive-copies 'always)
            (tree (dired-transit-it--dir "src/tree")))
        (dired-transit-it--file tree "one" "1")
        (dired-transit-it--file tree "deep/two" "22")
        (set-file-modes (expand-file-name "one" tree) #o640)
        (make-symbolic-link "one" (expand-file-name "link" tree))
        (dired-transit-it--do #'dired-transit-copy src '("tree") dst)
        (dired-transit-it--settle)
        (let ((copy (expand-file-name "tree" dst)))
          (expect (dired-transit-it--read (expand-file-name "deep/two" copy)) :to-equal "22")
          (expect (file-symlink-p (expand-file-name "link" copy)) :to-equal "one")
          (expect (file-modes (expand-file-name "one" copy)) :to-equal #o640))))

    (it "passes names with quotes, dollars, tabs and accents through untouched"
      (let ((name "-a b'c\"$x\té.txt"))
        (dired-transit-it--file src name "odd")
        (dired-transit-it--do #'dired-transit-copy src (list name) dst)
        (dired-transit-it--settle)
        (expect (dired-transit-it--read (expand-file-name name dst)) :to-equal "odd")))

    (it "copies names that the default process coding cannot encode"
      (let ((file-name-coding-system nil)
            (default-file-name-coding-system 'utf-8-unix)
            (default-process-coding-system '(iso-latin-1-unix . iso-latin-1-unix))
            (name "日本 é.txt"))
        (dired-transit-it--file src name "abc")
        (dired-transit-it--do #'dired-transit-copy src (list name) dst)
        (dired-transit-it--settle)
        (expect (dired-transit-it--state (car dired-transit--jobs)) :to-be 'done)
        (expect (dired-transit-it--read (expand-file-name name dst)) :to-equal "abc")))

    (it "copies one file to a new name"
      (dired-transit-it--file src "a.txt" "hello")
      (dired-transit-it--do #'dired-transit-copy src '("a.txt") (expand-file-name "b.txt" dst))
      (dired-transit-it--settle)
      (expect (dired-transit-it--read (expand-file-name "b.txt" dst)) :to-equal "hello"))

    (it "creates a missing target directory when dired-create-destination-dirs says so"
      (let ((dired-create-destination-dirs 'always))
        (dired-transit-it--file src "a.txt" "hello")
        (dired-transit-it--do #'dired-transit-copy src '("a.txt") (expand-file-name "new/b.txt" dst))
        (dired-transit-it--settle)
        (expect (dired-transit-it--read (expand-file-name "new/b.txt" dst)) :to-equal "hello")))

    (it "says what it queued, and shows the job in an open queue buffer at once"
      (dired-transit-it--file src "a.txt" "hello")
      (dired-transit-list)
      (spy-on 'message)
      (spy-on 'dired-transit--measure)
      (dired-transit-it--do #'dired-transit-copy src '("a.txt") dst)
      (expect 'message :to-have-been-called-with "Queued %s of %s as job %d" 'copy "1 file" 1)
      (with-current-buffer dired-transit--buffer-name
        (expect (buffer-substring-no-properties (point-min) (point-max)) :to-match "queued")))

    (it "measures the files with du before it starts"
      (dired-transit-it--file src "five" "12345")
      (dired-transit-it--do #'dired-transit-copy src '("five") dst)
      (dired-transit-it--settle)
      (expect (dired-transit-job-sizes (car dired-transit--jobs)) :to-equal [5])
      (expect (dired-transit--progress (car dired-transit--jobs)) :to-equal '(5 . 5)))

    (it "counts a file du cannot find as empty, and leaves no du process behind"
      (let ((job (dired-transit--job :pairs (list (cons (expand-file-name "gone" src) "/x")
                                                  (cons (dired-transit-it--file src "two" "22") "/y")))))
        (dired-transit--measure job)
        (dired-transit-it--wait (lambda () (dired-transit-job-sizes job)))
        (expect (dired-transit-job-sizes job) :to-equal [0 2])
        (dired-transit-it--wait (lambda () (not (seq-some (lambda (process)
                                                            (string-prefix-p "dired-transit-du"
                                                                             (process-name process)))
                                                          (process-list))))
                                2)))

    (it "refuses to copy or move a directory into itself"
      (let ((dired-recursive-copies 'always)
            (tree (expand-file-name "tree" src))
            (target (expand-file-name "tree/sub/" src)))
        (dired-transit-it--dir "src/tree/sub")
        (expect (dired-transit--check-subdirs 'copy (list (cons tree (concat target "tree"))))
                :to-throw 'error (list (format-message "Cannot copy `%s' into its subdirectory `%s'"
                                                       tree (concat target "tree"))))
        (expect (dired-transit--check-subdirs 'move (list (cons tree (concat target "tree"))))
                :to-throw 'error (list (format-message "Cannot move `%s' into its subdirectory `%s'"
                                                       tree (concat target "tree"))))
        (expect (dired-transit-it--do #'dired-transit-copy src '("tree") target)
                :to-throw 'error)
        (expect dired-transit--jobs :to-be nil)))

    (it "leaves a directory alone when dired-recursive-copies is nil"
      (let ((dired-recursive-copies nil))
        (dired-transit-it--dir "src/tree")
        (dired-transit-it--do #'dired-transit-copy src '("tree") dst)
        (expect dired-transit--jobs :to-be nil)
        (expect (file-exists-p (expand-file-name "tree" dst)) :to-be nil)
        (with-current-buffer dired-log-buffer
          (expect (buffer-string) :to-match
                  (regexp-quote (format "Not copying directory %s" (expand-file-name "tree" src)))))))

    (it "asks before copying a directory when dired-recursive-copies is top"
      (let ((dired-recursive-copies 'top))
        (dired-transit-it--file src "tree/x" "x")
        (spy-on 'yes-or-no-p :and-return-value nil)
        (dired-transit-it--do #'dired-transit-copy src '("tree") dst)
        (expect 'yes-or-no-p :to-have-been-called-with
                (format "Copy %s recursively? " (expand-file-name "tree" src)))
        (expect dired-transit--jobs :to-be nil))))

  (describe "overwriting"
    (it "skips a file the user does not want overwritten"
      (dired-transit-it--file src "a.txt" "new")
      (dired-transit-it--file dst "a.txt" "old")
      (spy-on 'dired-query :and-return-value nil)
      (dired-transit-it--do #'dired-transit-copy src '("a.txt") dst)
      (expect dired-transit--jobs :to-be nil)
      (expect (dired-transit-it--read (expand-file-name "a.txt" dst)) :to-equal "old"))

    (it "overwrites a file the user agrees to, and lists it once"
      (dired-transit-it--file src "a.txt" "new")
      (dired-transit-it--file dst "a.txt" "old")
      (let ((listing (dired-noselect dst))
            (help nil))
        (spy-on 'dired-query :and-call-fake (lambda (&rest _) (setq help help-form) t))
        (dired-transit-it--do #'dired-transit-copy src '("a.txt") dst)
        (expect 'dired-query :to-have-been-called-with
                'overwrite-query "Overwrite `%s'?" (expand-file-name "a.txt" dst))
        (expect help :to-match "to overwrite file")
        (dired-transit-it--settle)
        (expect (dired-transit-it--read (expand-file-name "a.txt" dst)) :to-equal "new")
        (with-current-buffer listing
          (expect (how-many (rx "a.txt" eol) (point-min) (point-max)) :to-equal 1))))

    (it "backs up the old file first when dired-backup-overwrite says so"
      (dired-transit-it--file src "a.txt" "new")
      (dired-transit-it--file dst "a.txt" "old")
      (let ((dired-backup-overwrite 'always)
            (version-control nil))
        (spy-on 'dired-query :and-return-value t)
        (dired-transit-it--do #'dired-transit-copy src '("a.txt") dst)
        (dired-transit-it--settle)
        (expect (dired-transit-it--read (expand-file-name "a.txt~" dst)) :to-equal "old")
        (expect (dired-transit-it--read (expand-file-name "a.txt" dst)) :to-equal "new"))))

  (describe "moving"
    (it "renames within one filesystem at once, without a job"
      (let ((file (dired-transit-it--file src "a.txt" "hello")))
        (with-current-buffer (find-file-noselect file)
          (dired-transit-it--do #'dired-transit-move src '("a.txt") dst)
          (expect dired-transit--jobs :to-be nil)
          (expect (file-exists-p file) :to-be nil)
          (expect buffer-file-name :to-equal (expand-file-name "a.txt" dst)))))

    (it "moves across filesystems in the background, and follows the file"
      (setq shm (dired-transit-it--other-fs))
      (assume shm "/dev/shm is not another filesystem here")
      (let ((file (dired-transit-it--file src "a.txt" "hello"))
            (listing (dired-noselect src)))
        (with-current-buffer (find-file-noselect file)
          (dired-transit-it--do #'dired-transit-move src '("a.txt") shm)
          (expect (length dired-transit--jobs) :to-equal 1)
          (dired-transit-it--settle)
          (expect (dired-transit-it--state (car dired-transit--jobs)) :to-be 'done)
          (expect (file-exists-p file) :to-be nil)
          (expect (dired-transit-it--read (expand-file-name "a.txt" shm)) :to-equal "hello")
          (expect buffer-file-name :to-equal (expand-file-name "a.txt" shm)))
        (with-current-buffer listing
          (expect (dired-goto-file file) :to-be nil))))

    (it "leaves a moved file's buffer unmodified, even onto a file that has a buffer"
      (setq shm (dired-transit-it--other-fs))
      (assume shm "/dev/shm is not another filesystem here")
      (let* ((file (dired-transit-it--file src "a.txt" "new"))
             (target (dired-transit-it--file shm "a.txt" "old"))
             (moving (find-file-noselect file)))
        (find-file-noselect target)
        (spy-on 'dired-query :and-return-value t)
        (spy-on 'y-or-n-p :and-return-value t)
        (spy-on 'yes-or-no-p :and-return-value t)
        (dired-transit-it--do #'dired-transit-move src '("a.txt") shm)
        (dired-transit-it--settle)
        (expect 'y-or-n-p :not :to-have-been-called)
        (expect 'yes-or-no-p :not :to-have-been-called)
        (expect (buffer-file-name moving) :to-equal target)
        (expect (buffer-modified-p moving) :to-be nil)))

    ;; as Dired's own rename does, through `dired-rename-subdir'; under
    ;; HOME that leaves `default-directory' as it was (an Emacs bug)
    (it "moves a tree across filesystems and points its Dired buffer at the new place"
      (setq shm (dired-transit-it--other-fs))
      (assume shm "/dev/shm is not another filesystem here")
      (let* ((tree (dired-transit-it--dir "src/tree"))
             (inner (progn (dired-transit-it--file tree "x" "x") (dired-noselect tree)))
             (visiting (find-file-noselect (expand-file-name "x" tree))))
        (dired-transit-it--do #'dired-transit-move src '("tree") shm)
        (dired-transit-it--settle)
        (expect (file-exists-p tree) :to-be nil)
        (expect (dired-transit-it--read (expand-file-name "tree/x" shm)) :to-equal "x")
        (expect (caar (buffer-local-value 'dired-subdir-alist inner))
                :to-equal (expand-file-name "tree/" shm))
        (expect (buffer-file-name visiting) :to-equal (expand-file-name "tree/x" shm))))

    (it "keeps a moved file's mark in the destination listing"
      (setq shm (dired-transit-it--other-fs))
      (assume shm "/dev/shm is not another filesystem here")
      (dired-transit-it--file src "a.txt" "hello")
      (let ((listing (dired-noselect shm))
            (dired-keep-marker-rename t))
        (dired-transit-it--do #'dired-transit-move src '("a.txt") shm)
        (dired-transit-it--settle)
        (with-current-buffer listing
          (expect (dired-file-marker (expand-file-name "a.txt" shm)) :to-equal ?*))))

    (it "splits a mixed selection: renames here, queues the rest"
      (setq shm (dired-transit-it--other-fs))
      (assume shm "/dev/shm is not another filesystem here")
      (let ((far (dired-transit-it--file shm "far.txt" "far"))
            (near (dired-transit-it--file src "near.txt")))
        (with-current-buffer (dired-noselect src)
          (dired-transit--create-files
           (symbol-function 'dired-create-files) #'dired-rename-file "Move"
           (list near far)
           (lambda (from) (expand-file-name (file-name-nondirectory from) dst)) nil))
        (expect (file-exists-p (expand-file-name "near.txt" dst)) :to-be t)
        (expect (length dired-transit--jobs) :to-equal 1)
        (dired-transit-it--settle)
        (expect (dired-transit-it--read (expand-file-name "far.txt" dst)) :to-equal "far"))))

  (describe "failures"
    (it "reports what cp printed, and retries the files that failed"
      (assume (not (zerop (user-uid))) "root writes anywhere")
      (dired-transit-it--file src "a.txt" "hello")
      (set-file-modes dst #o555)
      (dired-transit-it--do #'dired-transit-copy src '("a.txt") dst)
      (dired-transit-it--settle)
      (let ((job (car dired-transit--jobs)))
        (expect (dired-transit-it--state job) :to-be 'failed)
        (expect (cdar (dired-transit-job-failures job)) :to-match "\\`cp: .*Permission denied\\'")
        (expect (dired-transit-retry (dired-transit--job :id 9 :state 'running)) :to-throw 'user-error)
        (expect (dired-transit-retry (dired-transit--job :id 9 :state 'done)) :to-throw 'user-error)
        (set-file-modes dst #o755)
        (setf (dired-transit-job-rate job) 5.0
              (dired-transit-job-current-bytes job) 3)
        (dired-transit-list)
        (dired-transit-retry job)
        (expect (list (dired-transit-job-state job) (dired-transit-job-index job)
                      (dired-transit-job-sizes job) (dired-transit-job-done-bytes job)
                      (dired-transit-job-current-bytes job) (dired-transit-job-rate job)
                      (dired-transit-job-failures job) (dired-transit-job-started job)
                      (dired-transit-job-finished job))
                :to-equal '(queued 0 nil 0 0 nil nil nil nil))
        (with-current-buffer dired-transit--buffer-name
          (expect (buffer-substring-no-properties (point-min) (point-max)) :to-match "queued"))
        (dired-transit-it--settle)
        (expect (dired-transit-it--state job) :to-be 'done)
        (expect (dired-transit-it--read (expand-file-name "a.txt" dst)) :to-equal "hello")))

    (it "blames only the file that failed, with only what cp said about it"
      (assume (not (zerop (user-uid))) "root reads anything")
      (dired-transit-it--file src "a" "a")
      (let ((b (dired-transit-it--file src "b" "b")))
        (set-file-modes b #o000)
        (unwind-protect
            (progn
              (dired-transit-it--do #'dired-transit-copy src '("a" "b") dst)
              (dired-transit-it--settle)
              (let ((job (car dired-transit--jobs)))
                (expect (dired-transit-it--state job) :to-be 'failed)
                (expect (mapcar #'car (dired-transit-job-failures job)) :to-equal (list b))
                (expect (cdar (dired-transit-job-failures job))
                        :to-match "\\`cp: [^\n]*Permission denied\\'")
                (expect (dired-transit-it--read (expand-file-name "a" dst)) :to-equal "a")))
          (set-file-modes b #o644))))

    (it "says failed when the command fails without a word"
      (spy-on 'dired-transit--command :and-return-value '("false"))
      (dired-transit-it--file src "a" "a")
      (dired-transit-it--do #'dired-transit-copy src '("a") dst)
      (dired-transit-it--settle)
      (expect (dired-transit-job-failures (car dired-transit--jobs))
              :to-equal (list (cons (expand-file-name "a" src) "failed")))))

  (describe "the queue"
    (it "runs two jobs on one filesystem one after the other"
      (dired-transit-it--slow 0.3)
      (dired-transit-it--file src "a" "a")
      (dired-transit-it--file src "b" "b")
      (dired-transit-it--do #'dired-transit-copy src '("a") dst)
      (dired-transit-it--do #'dired-transit-copy src '("b") dst)
      (pcase-let ((`(,first ,second) dired-transit--jobs))
        (dired-transit-it--wait (lambda () (eq (dired-transit-it--state first) 'running)))
        (expect (dired-transit-it--state second) :to-be 'queued)
        (dired-transit-it--settle)
        (expect (< (dired-transit-job-finished first) (dired-transit-job-started second))
                :to-be t)))

    (it "runs jobs on different filesystems side by side"
      (setq shm (dired-transit-it--other-fs))
      (assume shm "/dev/shm is not another filesystem here")
      (dired-transit-it--slow 0.5)
      (dired-transit-it--file src "a" "a")
      (dired-transit-it--file shm "b" "b")
      (let ((out (file-name-as-directory (expand-file-name "out" shm))))
        (make-directory out)
        (dired-transit-it--do #'dired-transit-copy src '("a") dst)
        (dired-transit-it--do #'dired-transit-copy shm '("b") out)
        (dired-transit-it--wait (lambda () (seq-every-p (lambda (job) (eq (dired-transit-it--state job) 'running))
                                                        dired-transit--jobs)))
        (dired-transit-it--settle)
        (expect (dired-transit-it--read (expand-file-name "b" out)) :to-equal "b")))

    (it "pauses, resumes and cancels a running job"
      (spy-on 'dired-transit--command :and-return-value '("sleep" "30"))
      (dired-transit-it--file src "a" "a")
      (dired-transit-list)
      (dired-transit-it--do #'dired-transit-copy src '("a") dst)
      (let ((job (car dired-transit--jobs)))
        (dired-transit-it--wait (lambda () (dired-transit-job-process job)))
        (dired-transit-pause job)
        (expect (dired-transit-it--state job) :to-be 'paused)
        (with-current-buffer dired-transit--buffer-name
          (expect (buffer-substring-no-properties (point-min) (point-max)) :to-match "paused"))
        (dired-transit-it--wait (lambda () (eq (process-status (dired-transit-job-process job)) 'stop)))
        (setf (dired-transit-job-sample job) (cons 0 99))
        (dired-transit-pause job)
        (expect (dired-transit-it--state job) :to-be 'running)
        (expect (cdr (dired-transit-job-sample job)) :to-equal 0)
        (expect (car (dired-transit-job-sample job)) :to-be-greater-than (1- (float-time)))
        (dired-transit-pause job)
        (dired-transit-cancel job)
        (dired-transit-it--settle)
        (expect (dired-transit-it--state job) :to-be 'cancelled)
        (expect (dired-transit-job-process job) :to-be nil)
        (expect (dired-transit-pause job) :to-throw 'user-error)
        (expect (dired-transit-cancel job) :to-throw 'user-error)))

    (it "copies several files as one job, one after another, and logs each command"
      (dolist (name '("a" "b" "c")) (dired-transit-it--file src name))
      (dired-transit-it--do #'dired-transit-copy src '("a" "b" "c") dst)
      (dired-transit-it--settle)
      (let ((job (car dired-transit--jobs)))
        (expect (dired-transit-it--state job) :to-be 'done)
        (expect (dired-transit-job-index job) :to-equal 3)
        (expect (dired-transit-job-current-bytes job) :to-equal 0)
        (expect (dired-transit-job-done-bytes job) :to-equal 3)
        (expect (mapcar (lambda (name) (dired-transit-it--read (expand-file-name name dst)))
                        '("a" "b" "c"))
                :to-equal '("a" "b" "c"))
        (with-current-buffer (dired-transit-job-log job)
          (expect (buffer-string)
                  :to-equal (mapconcat (lambda (name)
                                         (concat (combine-and-quote-strings
                                                  (dired-transit--command
                                                   'copy (expand-file-name name src)
                                                   (expand-file-name name dst) nil))
                                                 "\n"))
                                       '("a" "b" "c") "")))))

    (it "runs the progress timer while a job runs, and stops it after"
      (dired-transit-it--file src "a" "a")
      (dired-transit-it--do #'dired-transit-copy src '("a") dst)
      (dired-transit-it--settle)
      (expect dired-transit--timer :to-be nil)
      (dired-transit-it--slow 0.5)
      (dired-transit-it--file src "b" "b")
      (dired-transit-it--do #'dired-transit-copy src '("b") dst)
      (let ((job (cadr dired-transit--jobs)))
        (dired-transit-it--wait (lambda () (eq (dired-transit-it--state job) 'running)))
        (let ((timer dired-transit--timer))
          (expect (memq timer timer-list) :to-be-truthy)
          (dired-transit-it--settle)
          (expect dired-transit--timer :to-be nil)
          (expect (memq timer timer-list) :to-be nil))))

    (it "samples the running jobs on each tick, and leaves the others"
      (let* ((first (start-process "dired-transit-it" nil "sleep" "30"))
             (second (start-process "dired-transit-it" nil "sleep" "30"))
             (running (dired-transit--job :state 'running :sizes [100] :process first
                                          :pairs (list (cons "/a" (expand-file-name "x" dst)))
                                          :sample (cons (- (float-time) 1) 0)))
             (paused (dired-transit--job :state 'paused :sizes [100] :process second
                                         :pairs (list (cons "/b" (expand-file-name "y" dst)))
                                         :sample (cons (- (float-time) 1) 0))))
        (setq dired-transit--jobs (list running paused))
        (spy-on 'dired-transit--written :and-return-value 10)
        (spy-on 'dired-transit--refresh)
        (dired-transit--tick)
        (expect (dired-transit-job-current-bytes running) :to-equal 10)
        (expect (dired-transit-job-current-bytes paused) :to-equal 0)
        (expect 'dired-transit--refresh :to-have-been-called)))

    (it "stops measuring a destination once its file ends"
      (let* ((slow-du (dired-transit-it--file src "slow-du" "#!/bin/sh\nexec sleep 30\n"))
             (tree (dired-transit-it--dir "dst/tree"))
             (job (dired-transit--job :state 'paused :sizes [1 1]
                                      :pairs (list (cons (expand-file-name "t" src) tree)
                                                   (cons (expand-file-name "b" src)
                                                         (expand-file-name "b" dst))))))
        (set-file-modes slow-du #o755)
        (let ((dired-transit-du-program slow-du))
          (dired-transit--dest-bytes job))
        (setf (dired-transit-job-dest-bytes job) 5)
        (let ((du (dired-transit-job-du job)))
          (expect (process-live-p du) :to-be-truthy)
          (dired-transit--pair-ended job t)
          (expect (process-live-p du) :to-be nil)
          (expect (dired-transit-job-du job) :to-be nil)
          ;; the stopped du's sentinel still runs; its empty report must not count
          (accept-process-output nil 0.2)
          (expect (dired-transit-job-dest-bytes job) :to-equal 5))))

    (it "cancels a job that has not started"
      (dired-transit-it--slow 5)
      (dired-transit-it--file src "a" "a")
      (dired-transit-it--file src "b" "b")
      (dired-transit-it--do #'dired-transit-copy src '("a") dst)
      (dired-transit-it--do #'dired-transit-copy src '("b") dst)
      (pcase-let ((`(,first ,second) dired-transit--jobs))
        (dired-transit-it--wait (lambda () (eq (dired-transit-it--state first) 'running)))
        (dired-transit-cancel second)
        (expect (dired-transit-it--state second) :to-be 'cancelled)
        (dired-transit-cancel first)
        (dired-transit-it--settle)
        (expect (file-exists-p (expand-file-name "b" dst)) :to-be nil)))

    (it "waits on a paused job whose file ended, and goes on when resumed"
      (dired-transit-it--file src "a" "a")
      (dired-transit-it--file src "b" "b")
      (spy-on 'dired-transit--measure :and-call-fake
              (lambda (job) (setf (dired-transit-job-sizes job) [1 1])))
      (dired-transit-it--do #'dired-transit-copy src '("a" "b") dst)
      (let ((job (car dired-transit--jobs)))
        (setf (dired-transit-job-state job) 'paused)
        (dired-transit-list)
        (dired-transit--pair-ended job t)
        (with-current-buffer dired-transit--buffer-name
          (expect (buffer-substring-no-properties (point-min) (point-max)) :to-match " 2/2 "))
        (expect (dired-transit-job-index job) :to-equal 1)
        (expect (dired-transit-job-done-bytes job) :to-equal 1)
        (expect (dired-transit-job-process job) :to-be nil)
        (expect (dired-transit-it--state job) :to-be 'paused)
        (dired-transit-pause job)
        (dired-transit-it--settle)
        (expect (dired-transit-it--state job) :to-be 'done)
        (expect (dired-transit-it--read (expand-file-name "b" dst)) :to-equal "b")))

    (it "takes finished jobs out, and refuses to take out a running one"
      (spy-on 'dired-transit--command :and-return-value '("sleep" "30"))
      (dired-transit-it--file src "a" "a")
      (dired-transit-it--do #'dired-transit-copy src '("a") dst)
      (let ((job (car dired-transit--jobs)))
        (dired-transit-it--wait (lambda () (eq (dired-transit-it--state job) 'running)))
        (expect (dired-transit-remove job) :to-throw 'user-error)
        (dired-transit-cancel job)
        (dired-transit-it--settle)
        (dired-transit-list)
        (dired-transit-clear)
        (expect dired-transit--jobs :to-be nil)
        (expect (buffer-live-p (dired-transit-job-log job)) :to-be nil)
        (with-current-buffer dired-transit--buffer-name
          (expect (buffer-size) :to-equal 0))))

    (it "reorders queued jobs, and the queue buffer follows"
      (dired-transit-it--slow 5)
      (dolist (name '("a" "b" "c")) (dired-transit-it--file src name))
      (dolist (name '("a" "b" "c")) (dired-transit-it--do #'dired-transit-copy src (list name) dst))
      (dired-transit-list)
      (pcase-let ((`(,a ,b ,c) dired-transit--jobs)
                  (listed (lambda ()
                            (with-current-buffer dired-transit--buffer-name
                              (save-excursion
                                (goto-char (point-min))
                                (let (ids)
                                  (while (not (eobp))
                                    (push (tabulated-list-get-id) ids)
                                    (forward-line 1))
                                  (nreverse ids)))))))
        (dired-transit-move-up c)
        (expect dired-transit--jobs :to-equal (list a c b))
        (expect (funcall listed) :to-equal '(1 3 2))
        (dired-transit-move-down a)
        (expect dired-transit--jobs :to-equal (list c a b))
        (expect (funcall listed) :to-equal '(3 1 2))
        (dired-transit-move-up c)
        (expect dired-transit--jobs :to-equal (list c a b))))

    (it "calls dired-transit-finished-functions with each job that ends"
      (let* ((ended nil)
             (dired-transit-finished-functions (list (lambda (job) (push job ended)))))
        (dired-transit-it--file src "a" "a")
        (dired-transit-it--do #'dired-transit-copy src '("a") dst)
        (dired-transit-it--settle)
        (expect (length ended) :to-equal 1)
        (expect (car ended) :to-be (car dired-transit--jobs)))))

  (describe "Dired buffers"
    (it "lists a new copy in an open Dired buffer, with Dired's copy mark"
      (dired-transit-it--file src "a.txt" "hello")
      (let ((listing (dired-noselect dst))
            (dired-keep-marker-copy ?C))
        (dired-transit-it--do #'dired-transit-copy src '("a.txt") dst)
        (dired-transit-it--settle)
        (with-current-buffer listing
          (expect (dired-file-marker (expand-file-name "a.txt" dst)) :to-equal ?C))))

    (it "gives an unmarked copy no mark"
      (dired-transit-it--file src "a.txt" "hello")
      (let ((listing (dired-noselect dst))
            (dired-keep-marker-copy nil))
        (dired-transit-it--do #'dired-transit-copy src '("a.txt") dst)
        (dired-transit-it--settle)
        (with-current-buffer listing
          (expect (dired-goto-file (expand-file-name "a.txt" dst)) :to-be-truthy)
          (expect (dired-file-marker (expand-file-name "a.txt" dst)) :to-be nil))))

    (it "reverts the destination listing only when dired-do-revert-buffer asks for it"
      (dolist (name '("a" "b" "c" "d")) (dired-transit-it--file src name))
      (let ((listing (dired-noselect dst))
            (reverted nil))
        (dired-noselect src)
        (spy-on 'revert-buffer :and-call-fake (lambda (&rest _) (push (current-buffer) reverted)))
        (dolist (case `(("a" t t)
                        ("b" nil nil)
                        ("c" ,(lambda (dir) (equal dir dst)) t)
                        ("d" ,(lambda (_dir) nil) nil)))
          (pcase-let ((`(,name ,setting ,want) case))
            (let ((dired-do-revert-buffer setting))
              (dired-transit-it--do #'dired-transit-copy src (list name) dst)
              (setq reverted nil)
              (dired-transit-it--settle)
              (expect (cons name reverted) :to-equal (cons name (and want (list listing)))))))))

    (it "reverts a wildcard listing of the destination too"
      (dired-transit-it--file dst "0-old.txt")
      (dired-transit-it--file src "a.txt")
      (let ((dired-do-revert-buffer t)
            (listings (list (dired-noselect dst) (dired-noselect (expand-file-name "*.txt" dst)))))
        (dired-transit-it--do #'dired-transit-copy src '("a.txt") dst)
        (spy-on 'revert-buffer)
        (dired-transit-it--settle)
        (expect (mapcar #'spy-context-current-buffer (spy-calls-all 'revert-buffer))
                :to-have-same-items-as listings)))

    (it "says how each job ended"
      (dired-transit-it--file src "a" "a")
      (spy-on 'message)
      (dired-transit-it--do #'dired-transit-copy src '("a") dst)
      (dired-transit-it--settle)
      (expect 'message :to-have-been-called-with "%s" "Copy of 1 file done")))

  (describe "progress"
    (it "reads the bytes a process wrote from /proc"
      (assume (file-readable-p "/proc/self/io") "no Linux /proc here")
      (expect (dired-transit--written (emacs-pid)) :to-be-greater-than 0)
      (expect (dired-transit--written 0) :to-be nil))

    (it "counts nothing for a destination that is not there yet"
      (let* ((process (start-process "dired-transit-it" nil "sleep" "30"))
             (job (dired-transit--job :pairs (list (cons "/a" (expand-file-name "later" dst)))
                                      :sizes [100] :process process
                                      :sample (cons (float-time) 0))))
        (unwind-protect
            (progn
              (spy-on 'dired-transit--written :and-return-value nil)
              (dired-transit--sample job)
              (expect (dired-transit-job-current-bytes job) :to-equal 0)
              (spy-on 'dired-transit--written :and-return-value 1)
              (dired-transit--sample job)
              (expect (dired-transit-job-current-bytes job) :to-equal 1))
          (delete-process process))))

    (it "takes the bytes written, but never more than the file holds"
      (let* ((process (start-process "dired-transit-it" nil "sleep" "30"))
             (job (dired-transit--job :pairs (list (cons "/a" (expand-file-name "a" dst)))
                                      :sizes [100] :process process
                                      :sample (cons (- (float-time) 2) 0))))
        (unwind-protect
            (progn
              (spy-on 'dired-transit--written :and-return-value 40)
              (dired-transit--sample job)
              (expect (dired-transit-job-current-bytes job) :to-equal 40)
              (expect (dired-transit-job-rate job) :to-be-close-to 20.0 1)
              (expect (cdr (dired-transit-job-sample job)) :to-equal 40)
              (dired-transit--sample job)
              (expect (dired-transit-job-rate job) :to-be-close-to 14.0 1)
              (spy-on 'dired-transit--written :and-return-value 500)
              (dired-transit--sample job)
              (expect (dired-transit-job-current-bytes job) :to-equal 100))
          (delete-process process))))

    (it "leaves the rate alone when no time passed since the last sample"
      (let* ((process (start-process "dired-transit-it" nil "sleep" "30"))
             (job (dired-transit--job :pairs (list (cons "/a" (expand-file-name "a" dst)))
                                      :sizes [100] :process process
                                      :sample (cons 1000.0 0))))
        (unwind-protect
            (progn
              (spy-on 'dired-transit--written :and-return-value 40)
              (spy-on 'float-time :and-return-value 1000.0)
              (dired-transit--sample job)
              (expect (dired-transit-job-current-bytes job) :to-equal 40)
              (expect (dired-transit-job-rate job) :to-be nil)
              (expect (dired-transit-job-sample job) :to-equal '(1000.0 . 0)))
          (delete-process process))))

    (it "falls back to the size of the destination when nothing counts writes"
      (let* ((process (start-process "dired-transit-it" nil "sleep" "30"))
             (file (dired-transit-it--file dst "a" "1234567"))
             (tree (dired-transit-it--dir "dst/tree"))
             (job (dired-transit--job :pairs (list (cons "/a" file) (cons "/tree" tree))
                                      :sizes [100 100000] :process process
                                      :sample (cons (float-time) 0))))
        (unwind-protect
            (progn
              (spy-on 'dired-transit--written :and-return-value nil)
              (dired-transit--sample job)
              (expect (dired-transit-job-current-bytes job) :to-equal 7)
              (dired-transit-it--file tree "inner" (make-string 3000 ?x))
              (setf (dired-transit-job-index job) 1
                    (dired-transit-job-current-bytes job) 0)
              (dired-transit--sample job)
              (dired-transit-it--wait (lambda () (= (dired-transit-it--du tree)
                                                    (dired-transit-job-dest-bytes job))))
              (dired-transit--sample job)
              (expect (dired-transit-job-current-bytes job) :to-equal (dired-transit-it--du tree))
              (dired-transit-it--file tree "more" (make-string 5000 ?x))
              (dired-transit-it--wait (lambda () (null (dired-transit-job-du job))))
              (dired-transit--sample job)
              (dired-transit-it--wait (lambda () (= (dired-transit-it--du tree)
                                                    (dired-transit-job-dest-bytes job)))))
          (delete-process process)
          (dired-transit--stop-du job)))))

  (describe "du"
    (it "runs without buffer hooks or exit questions, under the package's name"
      (let ((file (dired-transit-it--file src "a" "abc"))
            (before (process-list))
            (buffer-list-update-hook (list #'dired-transit-it--hook)))
        (spy-on 'dired-transit-it--hook)
        (spy-on 'dired-transit-it--report)
        (dired-transit--du (list file) #'dired-transit-it--report)
        (let ((started (seq-difference (process-list) before)))
          (expect (mapcar #'process-type started) :to-have-same-items-as '(real pipe))
          (expect (seq-remove (lambda (process)
                                (string-prefix-p "dired-transit-du" (process-name process)))
                              started)
                  :to-be nil)
          (expect (seq-filter #'process-query-on-exit-flag started) :to-be nil))
        (dired-transit-it--wait (lambda () (spy-calls-any 'dired-transit-it--report)))
        (expect 'dired-transit-it--report :to-have-been-called-with (list (cons file 3)))
        (expect 'dired-transit-it--hook :not :to-have-been-called)))

    (it "reads back the size of any file name, whatever processes default to"
      (let ((file-name-coding-system nil)
            (default-file-name-coding-system 'utf-8-unix))
        (tc/checking "du names" (:num-tests 30 :max-size 10)
            [name dired-transit-it--name-gen
             coding (gen/elements '(utf-8-unix iso-latin-1-unix undecided-unix))
             size (gen/choose 0 3000)]
          (let ((file (dired-transit-it--file src name (make-string size ?x)))
                (default-process-coding-system (cons coding coding)))
            (spy-on 'dired-transit-it--report)
            (dired-transit--du (list file) #'dired-transit-it--report)
            (dired-transit-it--wait (lambda () (spy-calls-any 'dired-transit-it--report)))
            (expect 'dired-transit-it--report
                    :to-have-been-called-with (list (cons file size))))))))

  (describe "the queue buffer"
    (it "shows a line for each job, with keys for each action"
      (dired-transit-it--file src "a" "a")
      (dired-transit-it--do #'dired-transit-copy src '("a") dst)
      (dired-transit-it--settle)
      (dired-transit-list)
      (with-current-buffer dired-transit--buffer-name
        (expect major-mode :to-be 'dired-transit-list-mode)
        (expect (count-lines (point-min) (point-max)) :to-equal 1)
        (goto-char (point-min))
        (expect (dired-transit--job-at-point) :to-be (car dired-transit--jobs))
        (expect (buffer-substring-no-properties (point-min) (point-max)) :to-match "done"))
      (dolist (binding '(("P" . dired-transit-pause) ("k" . dired-transit-cancel)
                         ("r" . dired-transit-retry) ("d" . dired-transit-remove)
                         ("c" . dired-transit-clear) ("M-<up>" . dired-transit-move-up)
                         ("M-<down>" . dired-transit-move-down) ("RET" . dired-transit-visit)
                         ("l" . dired-transit-show-log)))
        (expect (keymap-lookup dired-transit-list-mode-map (car binding)) :to-be (cdr binding))))

    (it "opens in the selected window"
      (delete-other-windows)
      (dired-transit-list)
      (expect (buffer-name (window-buffer (selected-window))) :to-equal dired-transit--buffer-name))

    (it "keeps point on its job when it shows the queue again"
      (dolist (name '("a" "b")) (dired-transit-it--file src name))
      (dolist (name '("a" "b")) (dired-transit-it--do #'dired-transit-copy src (list name) dst))
      (dired-transit-it--settle)
      (dired-transit-list)
      (with-current-buffer dired-transit--buffer-name
        (goto-char (point-min))
        (forward-line 1)
        (expect (dired-transit--job-at-point) :to-be (cadr dired-transit--jobs)))
      (dired-transit-list)
      (with-current-buffer dired-transit--buffer-name
        (expect (dired-transit--job-at-point) :to-be (cadr dired-transit--jobs))))

    (it "visits the destination of a job in the selected window, at its file"
      (dired-transit-it--file dst "0-first" "listed before the copy")
      (dired-transit-it--file src "a" "a")
      (dired-transit-it--do #'dired-transit-copy src '("a") dst)
      (dired-transit-it--settle)
      (delete-other-windows)
      (dired-transit-visit (car dired-transit--jobs))
      (expect (length (window-list)) :to-equal 1)
      (expect major-mode :to-be 'dired-mode)
      (expect (dired-get-filename) :to-equal (expand-file-name "a" dst)))

    (it "visits the directory of a destination that is not there"
      (delete-other-windows)
      (dired-transit-visit (dired-transit--job :pairs (list (cons "/a" (expand-file-name "gone" dst)))))
      (expect major-mode :to-be 'dired-mode)
      (expect (expand-file-name default-directory) :to-equal dst))

    (it "shows a job's log"
      (let ((job (dired-transit--job :log (generate-new-buffer " *dired-transit-it-log*"))))
        (setq dired-transit--jobs (list job))
        (dired-transit-show-log job)
        (expect (get-buffer-window (dired-transit-job-log job)) :to-be-truthy)))

    (it "has nothing to say once a job's log is gone"
      (let ((job (dired-transit--job :log (generate-new-buffer " *dired-transit-it-log*")
                                     :log-start 1)))
        (kill-buffer (dired-transit-job-log job))
        (expect (dired-transit--output job) :to-equal "")))

    (it "starts each file afresh"
      (spy-on 'dired-transit--command :and-return-value '("sleep" "30"))
      (let ((job (dired-transit--job :id 7 :op 'copy :state 'running :sizes [5]
                                     :pairs (list (cons "/a" (expand-file-name "a" dst)))
                                     :current-bytes 3 :dest-bytes 9 :sample '(0 . 99)
                                     :log (generate-new-buffer " *dired-transit-it-log*"))))
        (setq dired-transit--jobs (list job))
        (with-current-buffer (dired-transit-job-log job)
          (insert "earlier\n")
          (goto-char (point-min)))
        (dired-transit--run-pair job)
        (with-current-buffer (dired-transit-job-log job)
          (expect (buffer-string) :to-equal "earlier\nsleep 30\n"))
        (expect (dired-transit-job-current-bytes job) :to-equal 0)
        (expect (dired-transit-job-dest-bytes job) :to-equal 0)
        (expect (cdr (dired-transit-job-sample job)) :to-equal 0)
        (expect (process-name (dired-transit-job-process job)) :to-equal "dired-transit-7")))

    (it "keeps the commands and their errors in the job's log"
      (dired-transit-it--file src "a" "a")
      (dired-transit-it--do #'dired-transit-copy src '("a") dst)
      (dired-transit-it--settle)
      (with-current-buffer (dired-transit-job-log (car dired-transit--jobs))
        (expect (buffer-string) :to-match (rx "cp -a --reflink=auto -T -- ")))))

  (describe "without GNU coreutils"
    (it "leaves the work to Dired"
      (spy-on 'dired-transit--available-p :and-return-value nil)
      (dired-transit-it--file src "a.txt" "hello")
      (dired-transit-it--do #'dired-transit-copy src '("a.txt") dst)
      (expect dired-transit--jobs :to-be nil)
      (expect (dired-transit-it--read (expand-file-name "a.txt" dst)) :to-equal "hello"))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

;;; dired-transit-integration-tests.el ends here
