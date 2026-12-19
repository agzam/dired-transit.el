;;; dired-transit-e2e.el --- Keystroke E2E of dired-transit -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Types each case's keys with `execute-kbd-macro' into real Dired and
;;  queue buffers in batch Emacs, waits for the queue, then checks the
;;  files.  `make test-e2e' runs it.
;;
;;; Code:

(require 'cl-lib)
(require 'dired-transit)

;;; Emacs as a person starts it

(dired-transit-mode 1)

;;; Helpers

(defvar dired-transit-e2e--root nil
  "Directory the current case works in.")

(defvar dired-transit-e2e--cases nil
  "List of (NAME . FUNCTION); FUNCTION signals `dired-transit-e2e-failed'.")

(define-error 'dired-transit-e2e-failed "Case failed")

(defmacro dired-transit-e2e-case (name &rest body)
  "Add a case called NAME that runs BODY."
  (declare (indent 1))
  `(add-to-list 'dired-transit-e2e--cases (cons ,name (lambda () ,@body)) t))

(defun dired-transit-e2e--expect (ok what)
  "Fail the case with WHAT unless OK."
  (unless ok
    (signal 'dired-transit-e2e-failed (list what))))

(defun dired-transit-e2e--dir (name)
  "Return directory NAME under the case's root, created if missing."
  (let ((dir (file-name-as-directory (expand-file-name name dired-transit-e2e--root))))
    (make-directory dir t)
    dir))

(defun dired-transit-e2e--file (dir name &optional content)
  "Create file NAME in DIR holding CONTENT, or NAME itself; return its path."
  (let ((file (expand-file-name name dir)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (insert (or content name)))
    file))

(defun dired-transit-e2e--read (file)
  "Return the contents of FILE, or nil when it is missing."
  (when (file-exists-p file)
    (with-temp-buffer
      (insert-file-contents-literally file)
      (buffer-string))))

(defun dired-transit-e2e--wait (predicate &optional seconds)
  "Handle process events until PREDICATE holds or SECONDS, 10 by default, pass."
  (let ((deadline (+ (float-time) (or seconds 10))))
    ;; process output and sentinels only run while Emacs waits for them
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall predicate)))

(defun dired-transit-e2e--settle ()
  "Wait until every job ended; fail the case when one does not."
  (dired-transit-e2e--expect
   (dired-transit-e2e--wait
    (lambda () (seq-every-p (lambda (job)
                              (and (memq (dired-transit-job-state job) '(done failed cancelled))
                                   (null (dired-transit-job-process job))))
                            dired-transit--jobs)))
   "jobs did not end"))

(defun dired-transit-e2e--visit (dir &optional file)
  "Show DIR in Dired in the selected window, at FILE when given."
  (switch-to-buffer (dired-noselect dir))
  (revert-buffer)
  (when file
    (dired-goto-file (expand-file-name file dir))))

(defun dired-transit-e2e--type (keys)
  "Type KEYS, in `kbd' notation; fail the case on an error."
  (condition-case err
      (let ((inhibit-message t))
        (execute-kbd-macro (kbd keys)))
    ((error quit)
     (signal 'dired-transit-e2e-failed
             (list (format "%s while typing %s" (error-message-string err) keys))))))

(defun dired-transit-e2e--other-fs ()
  "Return a scratch directory on another filesystem than the root, or nil."
  (when (and (file-writable-p "/dev/shm")
             (not (equal (dired-transit--device "/dev/shm/")
                         (dired-transit--device dired-transit-e2e--root))))
    (file-name-as-directory (make-temp-file "/dev/shm/dired-transit-e2e" t))))

(defun dired-transit-e2e--cleanup ()
  "Stop every job and kill every buffer the case made."
  (dolist (job dired-transit--jobs)
    (when-let* ((process (dired-transit-job-process job)))
      (delete-process process))
    (when (buffer-live-p (dired-transit-job-log job))
      (kill-buffer (dired-transit-job-log job))))
  (setq dired-transit--jobs nil)
  (dired-transit--refresh)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (or (derived-mode-p 'dired-mode 'dired-transit-list-mode) buffer-file-name)
        (set-buffer-modified-p nil)
        (kill-buffer buffer)))))

;;; Cases

(dired-transit-e2e-case "C copies the file at point in the background"
  (let ((src (dired-transit-e2e--dir "src"))
        (dst (dired-transit-e2e--dir "dst")))
    (dired-transit-e2e--file src "a.txt" "hello")
    (dired-transit-e2e--visit src "a.txt")
    (dired-transit-e2e--type (format "C C-a C-k %s RET" dst))
    (dired-transit-e2e--expect (= 1 (length dired-transit--jobs)) "no job queued")
    (dired-transit-e2e--settle)
    (dired-transit-e2e--expect (equal (dired-transit-e2e--read (expand-file-name "a.txt" dst))
                                      "hello")
                               "a.txt was not copied")))

(dired-transit-e2e-case "C copies marked files and a tree as one job"
  (let ((src (dired-transit-e2e--dir "src"))
        (dst (dired-transit-e2e--dir "dst"))
        (dired-recursive-copies 'always))
    (dired-transit-e2e--file src "a" "1")
    (dired-transit-e2e--file src "tree/b" "2")
    (dired-transit-e2e--visit src "a")
    (dired-transit-e2e--type "m")
    (dired-goto-file (expand-file-name "tree" src))
    (dired-transit-e2e--type (format "m C C-a C-k %s RET" dst))
    (dired-transit-e2e--expect (= 1 (length dired-transit--jobs)) "not one job")
    (dired-transit-e2e--settle)
    (dired-transit-e2e--expect (equal (dired-transit-e2e--read (expand-file-name "tree/b" dst)) "2")
                               "the tree was not copied")))

(dired-transit-e2e-case "C asks before copying a directory, and yes copies it"
  (let ((src (dired-transit-e2e--dir "src"))
        (dst (dired-transit-e2e--dir "dst"))
        (dired-recursive-copies 'top))
    (dired-transit-e2e--file src "tree/b" "2")
    (dired-transit-e2e--visit src "tree")
    (dired-transit-e2e--type (format "C C-a C-k %s RET yes RET" dst))
    (dired-transit-e2e--settle)
    (dired-transit-e2e--expect (equal (dired-transit-e2e--read (expand-file-name "tree/b" dst)) "2")
                               "the tree was not copied")))

(dired-transit-e2e-case "C asks before overwriting, and n keeps the old file"
  (let ((src (dired-transit-e2e--dir "src"))
        (dst (dired-transit-e2e--dir "dst")))
    (dired-transit-e2e--file src "a.txt" "new")
    (dired-transit-e2e--file dst "a.txt" "old")
    (dired-transit-e2e--visit src "a.txt")
    (dired-transit-e2e--type (format "C C-a C-k %s RET n" dst))
    (dired-transit-e2e--expect (null dired-transit--jobs) "a job was queued")
    (dired-transit-e2e--expect (equal (dired-transit-e2e--read (expand-file-name "a.txt" dst)) "old")
                               "the old file changed")))

(dired-transit-e2e-case "C asks before overwriting, and y replaces the old file"
  (let ((src (dired-transit-e2e--dir "src"))
        (dst (dired-transit-e2e--dir "dst")))
    (dired-transit-e2e--file src "a.txt" "new")
    (dired-transit-e2e--file dst "a.txt" "old")
    (dired-transit-e2e--visit src "a.txt")
    (dired-transit-e2e--type (format "C C-a C-k %s RET y" dst))
    (dired-transit-e2e--settle)
    (dired-transit-e2e--expect (equal (dired-transit-e2e--read (expand-file-name "a.txt" dst)) "new")
                               "the old file stayed")))

(dired-transit-e2e-case "R renames within one filesystem at once"
  (let ((src (dired-transit-e2e--dir "src"))
        (dst (dired-transit-e2e--dir "dst")))
    (dired-transit-e2e--file src "a.txt" "hello")
    (dired-transit-e2e--visit src "a.txt")
    (dired-transit-e2e--type (format "R C-a C-k %s RET" dst))
    (dired-transit-e2e--expect (null dired-transit--jobs) "a job was queued")
    (dired-transit-e2e--expect (equal (dired-transit-e2e--read (expand-file-name "a.txt" dst)) "hello")
                               "a.txt did not move")
    (dired-transit-e2e--expect (not (file-exists-p (expand-file-name "a.txt" src)))
                               "a.txt is still in the source")))

(dired-transit-e2e-case "R moves across filesystems in the background"
  (let ((src (dired-transit-e2e--dir "src"))
        (shm (dired-transit-e2e--other-fs)))
    (if (not shm)
        (princ "skip /dev/shm is not another filesystem here\n")
      (unwind-protect
          (progn
            (dired-transit-e2e--file src "a.txt" "hello")
            (dired-transit-e2e--visit src "a.txt")
            (dired-transit-e2e--type (format "R C-a C-k %s RET" shm))
            (dired-transit-e2e--expect (= 1 (length dired-transit--jobs)) "no job queued")
            (dired-transit-e2e--settle)
            (dired-transit-e2e--expect (equal (dired-transit-e2e--read (expand-file-name "a.txt" shm))
                                              "hello")
                                       "a.txt did not move")
            (dired-transit-e2e--expect (not (dired-goto-file (expand-file-name "a.txt" src)))
                                       "the source listing still shows a.txt"))
        (delete-directory shm t)))))

(dired-transit-e2e-case "the queue buffer pauses, resumes, cancels and clears a job"
  (let ((src (dired-transit-e2e--dir "src"))
        (dst (dired-transit-e2e--dir "dst")))
    (dired-transit-e2e--file src "a" "a")
    (cl-letf (((symbol-function 'dired-transit--command)
               (lambda (&rest _) '("sleep" "30"))))
      (dired-transit-e2e--visit src "a")
      (dired-transit-e2e--type (format "C C-a C-k %s RET" dst))
      (let ((job (car dired-transit--jobs)))
        (dired-transit-e2e--expect (dired-transit-e2e--wait
                                    (lambda () (eq (dired-transit-job-state job) 'running)))
                                   "the job did not start")
        (dired-transit-e2e--type "M-x dired-transit-list RET")
        (dired-transit-e2e--expect (eq major-mode 'dired-transit-list-mode) "no queue buffer")
        (goto-char (point-min))
        (dired-transit-e2e--type "P")
        (dired-transit-e2e--expect (eq (dired-transit-job-state job) 'paused) "P did not pause")
        (dired-transit-e2e--type "P")
        (dired-transit-e2e--expect (eq (dired-transit-job-state job) 'running) "P did not resume")
        (dired-transit-e2e--type "k")
        (dired-transit-e2e--settle)
        (dired-transit-e2e--expect (eq (dired-transit-job-state job) 'cancelled) "k did not cancel")
        (dired-transit-e2e--type "c")
        (dired-transit-e2e--expect (null dired-transit--jobs) "c did not clear")
        (dired-transit-e2e--expect (= (point-min) (point-max)) "the queue buffer is not empty")))))

(dired-transit-e2e-case "with the mode off, C is Dired's own copy"
  (let ((src (dired-transit-e2e--dir "src"))
        (dst (dired-transit-e2e--dir "dst")))
    (dired-transit-e2e--file src "a.txt" "hello")
    (dired-transit-e2e--visit src "a.txt")
    (dired-transit-mode -1)
    (unwind-protect
        (dired-transit-e2e--type (format "C C-a C-k %s RET" dst))
      (dired-transit-mode 1))
    (dired-transit-e2e--expect (null dired-transit--jobs) "a job was queued")
    (dired-transit-e2e--expect (equal (dired-transit-e2e--read (expand-file-name "a.txt" dst)) "hello")
                               "a.txt was not copied")))

;;; Runner

(defun dired-transit-e2e--run (case)
  "Run CASE in a fresh directory; print its verdict and return non-nil on success."
  (let ((dired-transit-e2e--root (file-name-as-directory
                                  (file-truename (make-temp-file "dired-transit-e2e" t)))))
    (unwind-protect
        (condition-case err
            (progn
              (funcall (cdr case))
              (princ (format "ok   %s\n" (car case)))
              t)
          (dired-transit-e2e-failed
           (princ (format "FAIL %s\n  %s\n" (car case) (cadr err)))
           nil)
          (error
           (princ (format "FAIL %s\n  %s\n" (car case) (error-message-string err)))
           nil))
      (dired-transit-e2e--cleanup)
      (delete-directory dired-transit-e2e--root t))))

(defun dired-transit-e2e-main ()
  "Run every case, print a summary, and exit with 1 when one failed."
  (princ (format "dired-transit-e2e on Emacs %s, %s\n" emacs-version
                 (dired-transit--program "cp")))
  (let* ((start (float-time))
         (failed (seq-count #'not (mapcar #'dired-transit-e2e--run dired-transit-e2e--cases))))
    (princ (format "dired-transit-e2e: %d cases, %d failed, %.1f s\n"
                   (length dired-transit-e2e--cases) failed (- (float-time) start)))
    (kill-emacs (min failed 1))))

(dired-transit-e2e-main)

;;; dired-transit-e2e.el ends here
