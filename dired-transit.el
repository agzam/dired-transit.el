;;; dired-transit.el --- Queued copy and move for Dired, with progress -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: December 18, 2026
;; Version: 0.1.0
;; Keywords: files convenience
;; Homepage: https://github.com/agzam/dired-transit.el
;; Package-Requires: ((emacs "29.1"))
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; `dired-transit-mode' sends Dired's copy and move to a background queue.
;; A move within one filesystem stays an instant rename.  The rest runs
;; GNU cp and mv, one job per filesystem at a time, with progress in the
;; mode line and in `dired-transit-list'.

;;; Code:

(require 'cl-lib)
(require 'dired)
(require 'dired-aux)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)

;; Bound around `dired-query' and `dired-handle-overwrite', as Dired does.
(defvar overwrite-query)
(defvar overwrite-backup-query)
(defvar dired-overwrite-confirmed)

(defgroup dired-transit nil
  "Queued copy and move for Dired."
  :group 'dired
  :prefix "dired-transit-")

(defcustom dired-transit-cp-program nil
  "GNU cp program, or nil to look for cp, gnucp and gcp."
  :type '(choice (const :tag "Look for cp, gnucp and gcp" nil) string))

(defcustom dired-transit-mv-program nil
  "GNU mv program, or nil to look for mv, gnumv and gmv."
  :type '(choice (const :tag "Look for mv, gnumv and gmv" nil) string))

(defcustom dired-transit-du-program nil
  "GNU du program, or nil to look for du, gnudu and gdu."
  :type '(choice (const :tag "Look for du, gnudu and gdu" nil) string))

(defcustom dired-transit-max-jobs 4
  "Most jobs that run at once, or nil for no limit."
  :type '(choice (const :tag "No limit" nil) natnum))

(defcustom dired-transit-jobs-per-device 1
  "Most running jobs that read or write one filesystem.
Parallel copies on one hard disk make it seek between files, which is
slower than copying them one after another."
  :type 'natnum)

(defcustom dired-transit-update-interval 1.0
  "Seconds between progress updates while a job is running."
  :type 'number)

(defcustom dired-transit-finished-functions nil
  "Functions called with a job that is done, failed or cancelled."
  :type 'hook)

(defface dired-transit-bar '((t :inherit success :inverse-video t))
  "Face of the done part of a progress bar.")

(defface dired-transit-bar-empty '((t :inherit shadow :inverse-video t))
  "Face of the rest of a progress bar.")

(defface dired-transit-failed '((t :inherit error))
  "Face of the state and error of a failed job.")

(defface dired-transit-paused '((t :inherit warning))
  "Face of the state of a paused or cancelled job.")

(defface dired-transit-done '((t :inherit success))
  "Face of the state of a finished job.")

(cl-defstruct (dired-transit-job (:constructor dired-transit--job)
                                 (:copier nil))
  "A copy or move of files, run as one cp or mv process per file."
  (id nil :documentation "Number of the job in the queue.")
  (op nil :documentation "Either `copy' or `move'.")
  (pairs nil :documentation "List of (FROM . TO) file names.")
  (markers nil :documentation "Alist of (TO . CHAR), the Dired marks of new files.")
  (deref nil :documentation "Non-nil to copy what symbolic links point to.")
  (devices nil :documentation "Device numbers of the filesystems the job touches.")
  (state 'queued :documentation "`queued', `running', `paused', `done', `failed' or `cancelled'.")
  (index 0 :documentation "Index in PAIRS of the file being processed.")
  (sizes nil :documentation "Vector of the bytes in PAIRS, nil until du reports.")
  (done-bytes 0 :documentation "Bytes of the pairs already processed.")
  (current-bytes 0 :documentation "Bytes written so far for the current pair.")
  (dest-bytes 0 :documentation "Size du last reported for the current destination.")
  (rate nil :documentation "Smoothed bytes per second.")
  (sample nil :documentation "Cons of the time and byte count of the last sample.")
  (started nil :documentation "Time the job started.")
  (finished nil :documentation "Time the job ended.")
  (process nil :documentation "The cp or mv process of the current pair.")
  (du nil :documentation "The du process measuring the current destination.")
  (failures nil :documentation "List of (FROM . MESSAGE) for the pairs that failed.")
  (log nil :documentation "Buffer with the commands run and their output.")
  (log-start nil :documentation "Position in LOG where the current pair's output starts."))

(defvar dired-transit--jobs nil
  "Jobs in queue order.")

(defvar dired-transit--last-id 0
  "Number of the last job queued.")

(defvar dired-transit--timer nil
  "Timer that samples progress while a job is running.")

(defvar dired-transit--programs nil
  "Alist of (NAME . PROGRAM) for the GNU tools looked up so far.")

(defconst dired-transit--buffer-name "*dired-transit*"
  "Name of the queue buffer.")

;;;; Programs

(defun dired-transit--gnu-p (program)
  "Return non-nil when PROGRAM is from GNU coreutils."
  (with-temp-buffer
    (and (eql 0 (ignore-errors (call-process program nil t nil "--version")))
         (progn (goto-char (point-min))
                (search-forward "GNU coreutils" nil t)))))

(defun dired-transit--find-gnu (name)
  "Return the first of NAME, gnuNAME and gNAME that is from GNU coreutils.
Ubuntu installs GNU coreutils with the gnu prefix where Rust ones are
the default, and Homebrew with the g prefix."
  (if-let* ((cached (assoc name dired-transit--programs)))
      (cdr cached)
    (let ((found (seq-find #'dired-transit--gnu-p
                           (mapcar (lambda (prefix) (concat prefix name)) '("" "gnu" "g")))))
      (push (cons name found) dired-transit--programs)
      found)))

(defun dired-transit--program (name)
  "Return the program to run for NAME, \"cp\", \"mv\" or \"du\", or nil."
  (or (pcase name
        ("cp" dired-transit-cp-program)
        ("mv" dired-transit-mv-program)
        ("du" dired-transit-du-program))
      (dired-transit--find-gnu name)))

(defun dired-transit--available-p ()
  "Return non-nil when GNU cp, mv and du are all found."
  (seq-every-p #'dired-transit--program '("cp" "mv" "du")))

(defun dired-transit--command (op from to deref)
  "Return the command line that does OP, `copy' or `move', from FROM to TO.
DEREF non-nil copies what symbolic links point to."
  (if (eq op 'copy)
      `(,(dired-transit--program "cp") "-a" "--reflink=auto"
        ,@(and deref '("-L")) "-T" "--" ,from ,to)
    `(,(dired-transit--program "mv") "-f" "-T" "--" ,from ,to)))

;;;; Routing

(defun dired-transit--device (file)
  "Return the device number of FILE, or of its closest existing parent."
  (if-let* ((attributes (file-attributes file)))
      (file-attribute-device-number attributes)
    (let ((parent (file-name-directory (directory-file-name file))))
      (unless (equal parent file)
        (dired-transit--device parent)))))

(defun dired-transit--parent (file)
  "Return the directory FILE is in."
  (file-name-directory (directory-file-name file)))

(defun dired-transit--route (op from to)
  "Return `queue' to queue OP, `copy' or `move', of FROM to TO, else `stock'.
`stock' leaves the file to Dired: a missing target, a remote file, or a
move within one filesystem, which is an instant rename."
  (let ((operation (if (eq op 'copy) 'copy-file 'rename-file)))
    (cond ((or (null to) (equal from to)) 'stock)
          ((or (find-file-name-handler from operation)
               (find-file-name-handler to operation))
           'stock)
          ((not (dired-transit--available-p)) 'stock)
          ((and (eq op 'move)
                (equal (dired-transit--device from)
                       (dired-transit--device (dired-transit--parent to))))
           'stock)
          (t 'queue))))

(defun dired-transit--create-files (orig file-creator operation fn-list
                                         name-constructor &optional marker-char)
  "Queue what FN-LIST would copy or move, and give the rest to ORIG.
ORIG is `dired-create-files', and FILE-CREATOR, OPERATION,
NAME-CONSTRUCTOR and MARKER-CHAR are its arguments."
  (let* ((op (pcase file-creator
               ('dired-copy-file 'copy)
               ('dired-rename-file 'move)))
         (routed (mapcar (lambda (from)
                           (let ((to (funcall name-constructor from)))
                             (list (if op (dired-transit--route op from to) 'stock)
                                   from to)))
                         fn-list))
         (stock (seq-keep (pcase-lambda (`(,route ,from ,_))
                            (and (eq route 'stock) from))
                          routed))
         (queued (seq-keep (pcase-lambda (`(,route ,from ,to))
                             (and (eq route 'queue) (cons from to)))
                           routed)))
    (when (and op (not (dired-transit--available-p)))
      (message "dired-transit: GNU cp, mv and du not found, so Dired does the work"))
    (when stock
      (funcall orig file-creator operation stock name-constructor marker-char))
    (when queued
      (dired-transit--enqueue op queued marker-char))))

(defmacro dired-transit--queueing (&rest body)
  "Run BODY with `dired-create-files' queueing what it would copy or move."
  (declare (indent 0) (debug t))
  (let ((orig (make-symbol "orig")))
    `(let ((,orig (symbol-function 'dired-create-files)))
       (cl-letf (((symbol-function 'dired-create-files)
                  (lambda (&rest args)
                    (apply #'dired-transit--create-files ,orig args))))
         ,@body))))

;;;###autoload
(defun dired-transit-copy (&optional arg)
  "Copy the marked files as `dired-do-copy' does, in the queue.
ARG is as in `dired-do-copy'."
  (interactive "P" dired-mode)
  (dired-transit--queueing (dired-do-copy arg)))

;;;###autoload
(defun dired-transit-move (&optional arg)
  "Move the marked files as `dired-do-rename' does, in the queue.
ARG is as in `dired-do-rename'."
  (interactive "P" dired-mode)
  (dired-transit--queueing (dired-do-rename arg)))

;;;; Queueing

(defun dired-transit--real-directory-p (file)
  "Return non-nil when FILE is a directory and not a link to one."
  (eq t (file-attribute-type (file-attributes file))))

(defun dired-transit--check-subdirs (op pairs)
  "Signal an error when OP of PAIRS would put a directory inside itself."
  (when-let* ((pair (seq-find (pcase-lambda (`(,from . ,to))
                                (and (dired-transit--real-directory-p from)
                                     (file-in-directory-p to from)))
                              pairs)))
    (error "Cannot %s `%s' into its subdirectory `%s'"
           (if (eq op 'copy) "copy" "move") (car pair) (cdr pair))))

(defun dired-transit--recursive-ok-p (from)
  "Return non-nil if `dired-recursive-copies' permits copying directory FROM."
  (pcase dired-recursive-copies
    ('nil (dired-log "Not copying directory %s: `dired-recursive-copies' is nil\n" from)
          nil)
    ('always t)
    (_ (yes-or-no-p (format "Copy %s recursively? " from)))))

(defun dired-transit--overwrite-ok-p (to)
  "Return non-nil when TO is free, or the user agrees to overwrite it."
  (or (not (file-exists-p to))
      (let ((help-form (format-message
                        (substitute-command-keys "\
Type \\`SPC' or \\`y' to overwrite file `%s',
\\`DEL' or \\`n' to skip to next,
\\`ESC' or \\`q' to not overwrite any of the remaining files,
\\`!' to overwrite all remaining files with no more questions.")
                        to)))
        (and (dired-query 'overwrite-query "Overwrite `%s'?" to)
             (let ((dired-overwrite-confirmed t))
               (dired-handle-overwrite to)
               t)))))

(defun dired-transit--confirm (op pair)
  "Ask what Dired asks before OP of PAIR; return non-nil to go ahead."
  (pcase-let ((`(,from . ,to) pair))
    (and (or (not (eq op 'copy))
             (not (dired-transit--real-directory-p from))
             (dired-transit--recursive-ok-p from))
         (dired-transit--overwrite-ok-p to)
         (progn (dired-maybe-create-dirs (file-name-directory to))
                t))))

(defun dired-transit--markers (pairs marker-char)
  "Return an alist of (TO . CHAR): the Dired mark for each new file of PAIRS.
MARKER-CHAR is as in `dired-create-files'."
  (seq-keep (pcase-lambda (`(,from . ,to))
              (when-let* ((char (cond ((integerp marker-char) marker-char)
                                      (marker-char (dired-file-marker from)))))
                (cons to char)))
            pairs))

(defun dired-transit--devices (pairs)
  "Return the device numbers of the filesystems that PAIRS read and write."
  (seq-uniq (seq-mapcat (pcase-lambda (`(,from . ,to))
                          (list (dired-transit--device from)
                                (dired-transit--device (dired-transit--parent to))))
                        pairs)))

(defun dired-transit--enqueue (op pairs marker-char)
  "Ask what Dired asks before OP of PAIRS, then queue the pairs kept.
MARKER-CHAR is as in `dired-create-files'."
  (dired-transit--check-subdirs op pairs)
  (let* ((overwrite-query nil)
         (overwrite-backup-query nil)
         (kept (seq-filter (lambda (pair) (dired-transit--confirm op pair)) pairs)))
    (if (null kept)
        (message "Nothing queued")
      (let* ((id (cl-incf dired-transit--last-id))
             (job (dired-transit--job
                   :id id :op op :pairs kept
                   :markers (dired-transit--markers kept marker-char)
                   :deref (and (eq op 'copy) dired-copy-dereference)
                   :devices (dired-transit--devices kept)
                   :log (generate-new-buffer (format " *dired-transit-%d*" id) t))))
        (setq dired-transit--jobs (append dired-transit--jobs (list job)))
        (dired-transit--measure job)
        (message "Queued %s of %s as job %d"
                 op (dired-transit--count-files (length kept)) id)
        (dired-transit--refresh)))))

(defun dired-transit--count-files (n)
  "Return \"N file\" or \"N files\"."
  (format "%d file%s" n (if (= n 1) "" "s")))

;;;; Measuring

(defun dired-transit--parse-du (text)
  "Return an alist of (FILE . BYTES) from TEXT, the output of du -0."
  (seq-keep (lambda (record)
              (when (string-match (rx bos (group (+ digit)) "\t" (group (* anychar)) eos)
                                  record)
                (cons (match-string 2 record)
                      (string-to-number (match-string 1 record)))))
            (split-string text "\0" t)))

(defun dired-transit--du (files callback)
  "Run du on FILES and call CALLBACK with an alist of (FILE . BYTES).
Return the du process."
  (let ((out (generate-new-buffer " *dired-transit-du*" t))
        (errors (make-pipe-process :name "dired-transit-du-errors"
                                   :noquery t :filter #'ignore :sentinel #'ignore)))
    (make-process
     :name "dired-transit-du"
     :buffer out
     :stderr errors
     :command `(,(dired-transit--program "du") "-s" "-b" "-0" "--" ,@files)
     :connection-type 'pipe
     :coding (or file-name-coding-system default-file-name-coding-system)
     :noquery t
     :sentinel (lambda (process _event)
                 (when (memq (process-status process) '(exit signal))
                   (unwind-protect
                       (funcall callback (with-current-buffer out
                                           (dired-transit--parse-du (buffer-string))))
                     (kill-buffer out)))))))

(defun dired-transit--measure (job)
  "Run du on the files of JOB, and schedule JOB when du reports."
  (let ((pairs (dired-transit-job-pairs job)))
    (dired-transit--du (mapcar #'car pairs)
                       (lambda (sizes)
                         (setf (dired-transit-job-sizes job)
                               (vconcat (mapcar (lambda (pair)
                                                  (alist-get (car pair) sizes 0 nil #'equal))
                                                pairs)))
                         (dired-transit--schedule)))))

(defun dired-transit--parse-io (text)
  "Return the wchar count in TEXT, the contents of a /proc/PID/io file."
  (when (string-match (rx bol "wchar: " (group (+ digit)) eol) text)
    (string-to-number (match-string 1 text))))

(defun dired-transit--written (pid)
  "Return the bytes process PID wrote so far, or nil without Linux /proc."
  (let ((file (format "/proc/%d/io" pid)))
    (when (file-readable-p file)
      (with-temp-buffer
        (when (ignore-errors (insert-file-contents-literally file) t)
          (dired-transit--parse-io (buffer-string)))))))

(defun dired-transit--pair (job)
  "Return the (FROM . TO) of JOB being processed."
  (nth (dired-transit-job-index job) (dired-transit-job-pairs job)))

(defun dired-transit--pair-size (job)
  "Return the bytes of the current pair of JOB."
  (if-let* ((sizes (dired-transit-job-sizes job)))
      (aref sizes (dired-transit-job-index job))
    0))

(defun dired-transit--dest-bytes (job)
  "Return the bytes at the destination of JOB's current pair so far."
  (let ((to (cdr (dired-transit--pair job))))
    (if (not (file-directory-p to))
        (or (file-attribute-size (file-attributes to)) 0)
      (unless (dired-transit-job-du job)
        ;; one du at a time, and only the job's current one reports: an
        ;; older du can exit first and report last
        (letrec ((du (dired-transit--du
                      (list to)
                      (lambda (sizes)
                        (when (eq du (dired-transit-job-du job))
                          (setf (dired-transit-job-du job) nil
                                (dired-transit-job-dest-bytes job)
                                (seq-reduce #'+ (mapcar #'cdr sizes) 0)))))))
          (setf (dired-transit-job-du job) du)))
      (dired-transit-job-dest-bytes job))))

(defun dired-transit--rate (rate seconds bytes)
  "Return RATE smoothed with BYTES written in SECONDS.
With RATE nil, return the rate of those BYTES alone."
  (let ((now (/ bytes (float seconds))))
    (if rate
        (+ (* 0.3 now) (* 0.7 rate))
      now)))

(defun dired-transit--progress (job)
  "Return (DONE . TOTAL), the bytes JOB processed and its size.
TOTAL is nil until du reports."
  (let* ((sizes (dired-transit-job-sizes job))
         (total (and sizes (seq-reduce #'+ sizes 0)))
         (done (+ (dired-transit-job-done-bytes job)
                  (dired-transit-job-current-bytes job))))
    (cons (if total (min done total) done) total)))

(defun dired-transit--fraction (job)
  "Return the part of JOB done, from 0.0 to 1.0, or nil when unknown."
  (pcase-let ((`(,done . ,total) (dired-transit--progress job)))
    (cond ((eq (dired-transit-job-state job) 'done) 1.0)
          ((and total (< 0 total)) (/ done (float total))))))

(defun dired-transit--sample (job)
  "Update the bytes written and the rate of JOB from its process."
  (when-let* ((process (dired-transit-job-process job))
              ((process-live-p process)))
    (let* ((written (or (dired-transit--written (process-id process)) 0))
           (bytes (if (< 0 written) written (dired-transit--dest-bytes job)))
           (current (min (dired-transit--pair-size job)
                         (max bytes (dired-transit-job-current-bytes job))))
           (done (+ (dired-transit-job-done-bytes job) current))
           (last (dired-transit-job-sample job))
           (now (float-time)))
      (setf (dired-transit-job-current-bytes job) current)
      (when (< (car last) now)
        (setf (dired-transit-job-rate job)
              (dired-transit--rate (dired-transit-job-rate job)
                                   (- now (car last))
                                   (max 0 (- done (cdr last))))
              (dired-transit-job-sample job) (cons now done))))))

(defun dired-transit--tick ()
  "Sample the running jobs and redisplay their progress."
  (mapc #'dired-transit--sample
        (seq-filter (lambda (job) (eq (dired-transit-job-state job) 'running))
                    dired-transit--jobs))
  (dired-transit--refresh))

;;;; Scheduling

(defun dired-transit--count-devices (job counts)
  "Return COUNTS, an alist of (DEVICE . JOBS), with the devices of JOB added."
  (seq-reduce (lambda (acc device)
                (cons (cons device (1+ (alist-get device acc 0 nil #'equal)))
                      (seq-remove (lambda (cell) (equal (car cell) device)) acc)))
              (dired-transit-job-devices job)
              counts))

(defun dired-transit--runnable (jobs max-jobs per-device)
  "Return the queued JOBS that may start now, in queue order.
At most MAX-JOBS jobs run, nil for no limit, and at most PER-DEVICE of
them touch one device.  A job waits until du reports its size."
  (let ((active (seq-filter (lambda (job)
                              (memq (dired-transit-job-state job) '(running paused)))
                            jobs)))
    (reverse
     (car (seq-reduce
           (pcase-lambda (`(,started ,running ,counts) job)
             (if (and (eq (dired-transit-job-state job) 'queued)
                      (dired-transit-job-sizes job)
                      (or (null max-jobs) (< running max-jobs))
                      (seq-every-p (lambda (device)
                                     (< (alist-get device counts 0 nil #'equal)
                                        per-device))
                                   (dired-transit-job-devices job)))
                 (list (cons job started)
                       (1+ running)
                       (dired-transit--count-devices job counts))
               (list started running counts)))
           jobs
           (list nil
                 (length active)
                 (seq-reduce (lambda (counts job) (dired-transit--count-devices job counts))
                             active nil)))))))

(defun dired-transit--schedule ()
  "Start the queued jobs that may run now."
  (mapc #'dired-transit--start
        (dired-transit--runnable dired-transit--jobs
                                 dired-transit-max-jobs
                                 dired-transit-jobs-per-device))
  (dired-transit--refresh))

(defun dired-transit--start (job)
  "Run JOB from its current pair."
  (setf (dired-transit-job-state job) 'running
        (dired-transit-job-started job) (or (dired-transit-job-started job) (float-time)))
  (dired-transit--run-pair job))

(defun dired-transit--run-pair (job)
  "Start cp or mv on the current pair of JOB."
  (pcase-let* ((`(,from . ,to) (dired-transit--pair job))
               (command (dired-transit--command (dired-transit-job-op job) from to
                                                (dired-transit-job-deref job)))
               (log (dired-transit-job-log job)))
    (with-current-buffer log
      (goto-char (point-max))
      (insert (combine-and-quote-strings command) "\n"))
    (setf (dired-transit-job-current-bytes job) 0
          (dired-transit-job-dest-bytes job) 0
          (dired-transit-job-log-start job) (with-current-buffer log (point-max))
          (dired-transit-job-sample job) (cons (float-time)
                                               (car (dired-transit--progress job)))
          (dired-transit-job-process job)
          (make-process :name (format "dired-transit-%d" (dired-transit-job-id job))
                        :buffer log
                        :command command
                        :connection-type 'pipe
                        :coding (or file-name-coding-system default-file-name-coding-system)
                        :sentinel #'dired-transit--sentinel))
    (process-put (dired-transit-job-process job) 'dired-transit-job job)))

(defun dired-transit--sentinel (process _event)
  "Go on with the job of PROCESS once PROCESS ends."
  (when (memq (process-status process) '(exit signal))
    (when-let* ((job (process-get process 'dired-transit-job)))
      (dired-transit--pair-ended job (and (eq (process-status process) 'exit)
                                          (zerop (process-exit-status process)))))))

(defun dired-transit--output (job)
  "Return what the process of JOB's current pair printed, trimmed."
  (let ((log (dired-transit-job-log job)))
    (if (buffer-live-p log)
        (with-current-buffer log
          (string-trim (buffer-substring (min (dired-transit-job-log-start job) (point-max))
                                         (point-max))))
      "")))

(defun dired-transit--stop-du (job)
  "Stop the du that measures the destination of JOB, and drop its report."
  (when-let* ((du (dired-transit-job-du job)))
    (setf (dired-transit-job-du job) nil)
    (delete-process du)))

(defun dired-transit--pair-ended (job ok)
  "Record that the current pair of JOB ended, OK or not, and go on."
  (let ((pair (dired-transit--pair job))
        (state (dired-transit-job-state job)))
    (setf (dired-transit-job-process job) nil)
    (dired-transit--stop-du job)
    (if (eq state 'cancelled)
        (dired-transit--finish job)
      (if ok
          (dired-transit--landed job pair)
        (push (cons (car pair)
                    (let ((output (dired-transit--output job)))
                      (if (string-empty-p output) "failed" output)))
              (dired-transit-job-failures job)))
      (setf (dired-transit-job-done-bytes job) (+ (dired-transit-job-done-bytes job)
                                                  (dired-transit--pair-size job))
            (dired-transit-job-current-bytes job) 0
            (dired-transit-job-index job) (1+ (dired-transit-job-index job)))
      (cond ((<= (length (dired-transit-job-pairs job)) (dired-transit-job-index job))
             (dired-transit--finish job))
            ((eq state 'running)
             (dired-transit--run-pair job))
            (t (dired-transit--refresh))))))

(defun dired-transit--moved (from to)
  "Point the buffers and Dired listings that showed FROM at TO."
  (when-let* ((buffer (get-file-buffer from)))
    (with-current-buffer buffer
      (set-visited-file-name to t t)))
  (dired-remove-file from)
  (when (file-directory-p to)
    (dired-rename-subdir from to)))

(defun dired-transit--landed (job pair)
  "Show the new file of PAIR, done by JOB, in Dired buffers."
  (pcase-let ((`(,from . ,to) pair))
    (when (eq (dired-transit-job-op job) 'move)
      (dired-transit--moved from to))
    ;; drops the line of a file the copy replaced
    (dired-remove-file to)
    (dired-add-file to (alist-get to (dired-transit-job-markers job) nil nil #'equal))))

(defun dired-transit--revert (job)
  "Revert JOB's destination listings when `dired-do-revert-buffer' asks."
  (dolist (dir (seq-uniq (mapcar (lambda (pair) (dired-transit--parent (cdr pair)))
                                 (dired-transit-job-pairs job))))
    (when (or (eq dired-do-revert-buffer t)
              (and (functionp dired-do-revert-buffer)
                   (funcall dired-do-revert-buffer dir)))
      (dired-fun-in-all-buffers dir nil #'revert-buffer))))

(defun dired-transit-summary (job)
  "Return a one-line report of how JOB ended."
  (let ((verb (if (eq (dired-transit-job-op job) 'copy) "Copy" "Move"))
        (files (dired-transit--count-files (length (dired-transit-job-pairs job)))))
    (pcase (dired-transit-job-state job)
      ('failed (format "%s failed for %d of %s: %s" verb
                       (length (dired-transit-job-failures job)) files
                       (cdar (dired-transit-job-failures job))))
      (state (format "%s of %s %s" verb files state)))))

(defun dired-transit--finish (job)
  "End JOB: set its state, revert Dired, report, start the next jobs."
  (setf (dired-transit-job-finished job) (float-time)
        (dired-transit-job-state job)
        (cond ((eq (dired-transit-job-state job) 'cancelled) 'cancelled)
              ((dired-transit-job-failures job) 'failed)
              (t 'done)))
  (dired-transit--revert job)
  (message "%s" (dired-transit-summary job))
  (run-hook-with-args 'dired-transit-finished-functions job)
  (dired-transit--schedule))

;;;; Control

(defun dired-transit--job-at-point ()
  "Return the job on the current line of the queue buffer."
  (let ((id (tabulated-list-get-id)))
    (or (seq-find (lambda (job) (eql (dired-transit-job-id job) id))
                  dired-transit--jobs)
        (user-error "No job on this line"))))

(defun dired-transit-pause (job)
  "Pause JOB if it is running, or let it go on if it is paused."
  (interactive (list (dired-transit--job-at-point)) dired-transit-list-mode)
  (let ((process (dired-transit-job-process job)))
    (pcase (dired-transit-job-state job)
      ('running
       (when process
         (signal-process process 'SIGSTOP))
       (setf (dired-transit-job-state job) 'paused))
      ('paused
       (setf (dired-transit-job-state job) 'running
             (dired-transit-job-sample job) (cons (float-time)
                                                  (car (dired-transit--progress job))))
       (if process
           (signal-process process 'SIGCONT)
         (dired-transit--run-pair job)))
      (state (user-error "Job %d is %s" (dired-transit-job-id job) state))))
  (dired-transit--refresh))

(defun dired-transit-cancel (job)
  "Stop JOB; what it copied so far stays."
  (interactive (list (dired-transit--job-at-point)) dired-transit-list-mode)
  (let ((process (dired-transit-job-process job)))
    (unless (memq (dired-transit-job-state job) '(queued running paused))
      (user-error "Job %d is %s" (dired-transit-job-id job) (dired-transit-job-state job)))
    (setf (dired-transit-job-state job) 'cancelled)
    (if process
        (progn (signal-process process 'SIGTERM)
               ;; a stopped process acts on SIGTERM only once it runs
               (signal-process process 'SIGCONT))
      (dired-transit--finish job))))

(defun dired-transit--unfinished (job)
  "Return the pairs of JOB that failed or did not run."
  (let ((failed (mapcar #'car (dired-transit-job-failures job)))
        (index (dired-transit-job-index job)))
    (seq-filter #'identity
                (seq-map-indexed (lambda (pair i)
                                   (and (or (<= index i) (member (car pair) failed))
                                        pair))
                                 (dired-transit-job-pairs job)))))

(defun dired-transit-retry (job)
  "Queue the files of JOB that failed or did not run, once more."
  (interactive (list (dired-transit--job-at-point)) dired-transit-list-mode)
  (unless (memq (dired-transit-job-state job) '(failed cancelled))
    (user-error "Job %d is %s" (dired-transit-job-id job) (dired-transit-job-state job)))
  (let ((pairs (dired-transit--unfinished job)))
    (setf (dired-transit-job-pairs job) pairs
          (dired-transit-job-state job) 'queued
          (dired-transit-job-index job) 0
          (dired-transit-job-sizes job) nil
          (dired-transit-job-done-bytes job) 0
          (dired-transit-job-current-bytes job) 0
          (dired-transit-job-rate job) nil
          (dired-transit-job-failures job) nil
          (dired-transit-job-started job) nil
          (dired-transit-job-finished job) nil)
    (dired-transit--measure job)
    (dired-transit--refresh)))

(defun dired-transit-remove (job)
  "Take JOB out of the queue; cancel it first if it is running."
  (interactive (list (dired-transit--job-at-point)) dired-transit-list-mode)
  (when (memq (dired-transit-job-state job) '(running paused))
    (user-error "Cancel job %d first" (dired-transit-job-id job)))
  (setq dired-transit--jobs (delq job dired-transit--jobs))
  (when (buffer-live-p (dired-transit-job-log job))
    (kill-buffer (dired-transit-job-log job)))
  (dired-transit--refresh))

(defun dired-transit-clear ()
  "Take the done, failed and cancelled jobs out of the queue."
  (interactive nil dired-transit-list-mode)
  (mapc #'dired-transit-remove
        (seq-filter (lambda (job)
                      (memq (dired-transit-job-state job) '(done failed cancelled)))
                    dired-transit--jobs)))

(defun dired-transit--swap (jobs job delta)
  "Return JOBS with JOB swapped with the job DELTA places away from it."
  (let* ((position (seq-position jobs job))
         (target (and position (+ position delta)))
         (other (and target (<= 0 target) (nth target jobs))))
    (if other
        (mapcar (lambda (j) (cond ((eq j job) other) ((eq j other) job) (t j))) jobs)
      jobs)))

(defun dired-transit-move-up (job)
  "Run JOB before the job above it."
  (interactive (list (dired-transit--job-at-point)) dired-transit-list-mode)
  (setq dired-transit--jobs (dired-transit--swap dired-transit--jobs job -1))
  (dired-transit--refresh))

(defun dired-transit-move-down (job)
  "Run JOB after the job below it."
  (interactive (list (dired-transit--job-at-point)) dired-transit-list-mode)
  (setq dired-transit--jobs (dired-transit--swap dired-transit--jobs job 1))
  (dired-transit--refresh))

(defun dired-transit-visit (job)
  "Show in Dired the destination of the first file of JOB."
  (interactive (list (dired-transit--job-at-point)) dired-transit-list-mode)
  (let ((to (cdar (dired-transit-job-pairs job))))
    (if (file-exists-p to)
        (dired-jump nil to)
      (dired (dired-transit--parent to)))))

(defun dired-transit-show-log (job)
  "Show the commands JOB ran and what they printed."
  (interactive (list (dired-transit--job-at-point)) dired-transit-list-mode)
  (display-buffer (dired-transit-job-log job)))

;;;; Display

(defun dired-transit--bar (fraction width)
  "Return a bar WIDTH columns wide, FRACTION of it filled."
  (let ((filled (round (* width (min 1.0 (max 0.0 (or fraction 0.0)))))))
    (concat (propertize (make-string filled ?\s) 'face 'dired-transit-bar)
            (propertize (make-string (- width filled) ?\s) 'face 'dired-transit-bar-empty))))

(defun dired-transit--eta (rate done total)
  "Return the time left for TOTAL bytes at RATE, DONE of them written."
  (when (and rate total (< 0 rate))
    (let ((seconds (round (/ (max 0 (- total done)) rate))))
      (format "%d:%02d:%02d" (/ seconds 3600) (% (/ seconds 60) 60) (% seconds 60)))))

(defun dired-transit--state-face (state)
  "Return the face for STATE."
  (pcase state
    ('failed 'dired-transit-failed)
    ((or 'paused 'cancelled) 'dired-transit-paused)
    ('done 'dired-transit-done)))

(defun dired-transit--describe (job)
  "Return the files of JOB, their destination and the first error."
  (pcase-let* ((pairs (dired-transit-job-pairs job))
               (`(,from . ,to) (car pairs))
               (error (cdar (dired-transit-job-failures job))))
    (concat (file-name-nondirectory (directory-file-name from))
            (if (cdr pairs) (format " +%d" (1- (length pairs))) "")
            " -> "
            (abbreviate-file-name (if (cdr pairs) (dired-transit--parent to) to))
            (if error (propertize (concat "  " error) 'face 'dired-transit-failed) ""))))

(defun dired-transit--row (job)
  "Return the cells of the line for JOB in the queue buffer."
  (pcase-let* ((`(,done . ,total) (dired-transit--progress job))
               (state (dired-transit-job-state job))
               (running (eq state 'running))
               (rate (dired-transit-job-rate job))
               (fraction (dired-transit--fraction job))
               (count (length (dired-transit-job-pairs job))))
    (vector (number-to-string (dired-transit-job-id job))
            (propertize (symbol-name state) 'face (dired-transit--state-face state))
            (symbol-name (dired-transit-job-op job))
            (dired-transit--bar fraction 20)
            (if fraction (format "%d%%" (floor (* 100 fraction))) "")
            (format "%s/%s" (file-size-human-readable done)
                    (if total (file-size-human-readable total) "?"))
            (if (and running rate) (concat (file-size-human-readable rate) "/s") "")
            (or (and running (dired-transit--eta rate done total)) "")
            (format "%d/%d" (min count (1+ (dired-transit-job-index job))) count)
            (dired-transit--describe job))))

(defun dired-transit--entries ()
  "Return the `tabulated-list-entries' of the queue buffer."
  (mapcar (lambda (job) (list (dired-transit-job-id job) (dired-transit--row job)))
          dired-transit--jobs))

(defvar-keymap dired-transit-list-mode-map
  :doc "Keymap of the queue buffer."
  :parent tabulated-list-mode-map
  "P" #'dired-transit-pause
  "k" #'dired-transit-cancel
  "r" #'dired-transit-retry
  "d" #'dired-transit-remove
  "c" #'dired-transit-clear
  "M-<up>" #'dired-transit-move-up
  "M-<down>" #'dired-transit-move-down
  "M-p" #'dired-transit-move-up
  "M-n" #'dired-transit-move-down
  "RET" #'dired-transit-visit
  "l" #'dired-transit-show-log)

(define-derived-mode dired-transit-list-mode tabulated-list-mode "Transit"
  "Major mode of the queue of Dired copy and move jobs."
  (setq tabulated-list-format [("#" 3 nil :right-align t)
                               ("State" 9 nil)
                               ("Op" 4 nil)
                               ("Progress" 20 nil)
                               ("%" 4 nil :right-align t)
                               ("Size" 15 nil :right-align t)
                               ("Speed" 9 nil :right-align t)
                               ("ETA" 8 nil :right-align t)
                               ("Files" 7 nil :right-align t)
                               ("What" 0 nil)]
        tabulated-list-padding 1
        tabulated-list-entries #'dired-transit--entries)
  (tabulated-list-init-header))

;;;###autoload
(defun dired-transit-list ()
  "Show the queue of Dired copy and move jobs."
  (interactive)
  (let ((buffer (get-buffer-create dired-transit--buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'dired-transit-list-mode)
        (dired-transit-list-mode))
      (tabulated-list-print t))
    (pop-to-buffer buffer)))

(defun dired-transit--percent (jobs)
  "Return the done part of JOBS as \"N%\", or \"...\" before du reports."
  (let* ((progress (mapcar #'dired-transit--progress jobs))
         (total (seq-reduce #'+ (seq-keep #'cdr progress) 0))
         (done (seq-reduce #'+ (mapcar #'car (seq-filter #'cdr progress)) 0)))
    (if (< 0 total)
        (format "%d%%" (floor (* 100 (/ done (float total)))))
      "...")))

(defun dired-transit--mode-line-text ()
  "Return the mode line text of the queue, or nil when it has no work."
  (when-let* ((active (seq-filter (lambda (job)
                                    (memq (dired-transit-job-state job) '(queued running paused)))
                                  dired-transit--jobs)))
    (propertize (format " Transit:%d %s" (length active) (dired-transit--percent active))
                'help-echo "mouse-1: show the queue"
                'mouse-face 'mode-line-highlight
                'local-map (make-mode-line-mouse-map 'mouse-1 #'dired-transit-list))))

(defvar dired-transit--mode-line '(:eval (dired-transit--mode-line-text))
  "Mode line construct that `dired-transit-mode' puts in `global-mode-string'.")
(put 'dired-transit--mode-line 'risky-local-variable t)

(defun dired-transit--update-timer ()
  "Run the progress timer while a job is running, and stop it after."
  (let ((running (seq-some (lambda (job) (eq (dired-transit-job-state job) 'running))
                           dired-transit--jobs)))
    (cond ((and running (not dired-transit--timer))
           (setq dired-transit--timer (run-at-time dired-transit-update-interval
                                                   dired-transit-update-interval
                                                   #'dired-transit--tick)))
          ((and dired-transit--timer (not running))
           (cancel-timer dired-transit--timer)
           (setq dired-transit--timer nil)))))

(defun dired-transit--refresh ()
  "Redisplay the queue buffer and the mode line."
  (dired-transit--update-timer)
  (when-let* ((buffer (get-buffer dired-transit--buffer-name)))
    (with-current-buffer buffer
      (when (derived-mode-p 'dired-transit-list-mode)
        (tabulated-list-print t t))))
  (force-mode-line-update t))

(defvar-keymap dired-transit-mode-map
  :doc "Keymap of `dired-transit-mode'."
  "<remap> <dired-do-copy>" #'dired-transit-copy
  "<remap> <dired-do-rename>" #'dired-transit-move)

;;;###autoload
(define-minor-mode dired-transit-mode
  "Copy and move in Dired through the background queue.
The mode line shows how far the queued jobs got."
  :global t
  :group 'dired-transit
  (if dired-transit-mode
      (progn
        (when (stringp global-mode-string)
          (setq global-mode-string (list "" global-mode-string)))
        (unless global-mode-string
          (setq global-mode-string (list "")))
        (add-to-list 'global-mode-string 'dired-transit--mode-line t))
    (setq global-mode-string (delq 'dired-transit--mode-line global-mode-string))))

(provide 'dired-transit)
;;; dired-transit.el ends here
