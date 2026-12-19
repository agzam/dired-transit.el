;;; dired-transit-tests.el --- Unit tests for dired-transit -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  The parts of dired-transit that need no process or file: parsers,
;;  the scheduler, routing decisions and what the queue buffer shows.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'dired-transit)

(defun dired-transit-tests--job (&rest props)
  "Return a job made from PROPS, a plist of slot values."
  (apply #'dired-transit--job props))

;;;; Generators

(defconst dired-transit-tests--name-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/not-empty
             (gen/list (gen/elements '("a" "Z" " " "\t" "\n" "'" "\"" "$" "*" "-"
                                       "\\" "é" "日本" "." "..")))))
  "File names with characters that break naive parsing and quoting.")

(defconst dired-transit-tests--job-gen
  (gen/let [state (gen/elements '(queued running paused done failed cancelled))
            sized gen/boolean
            devices (gen/not-empty (gen/list-distinct (gen/elements '(1 2 3 4))))]
    (dired-transit-tests--job :state state
                              :sizes (and sized [0])
                              :devices devices))
  "Jobs in any state, each touching one or more of four devices.")

(defun dired-transit-tests--device-count (jobs device)
  "Return how many of JOBS touch DEVICE."
  (seq-count (lambda (job) (member device (dired-transit-job-devices job))) jobs))

(defun dired-transit-tests--active (jobs)
  "Return the running and paused JOBS."
  (seq-filter (lambda (job) (memq (dired-transit-job-state job) '(running paused))) jobs))

;;;; Parsers

(describe "dired-transit--parse-du"
  (it "reads back every file and size that du -0 printed"
    (tc/checking "du round trip" 200
        [entries (gen/list (gen/tuple dired-transit-tests--name-gen gen/nat))]
      (let ((text (mapconcat (pcase-lambda (`[,name ,size]) (format "%d\t%s\0" size name))
                             entries "")))
        (expect (dired-transit--parse-du text)
                :to-equal (mapcar (pcase-lambda (`[,name ,size]) (cons name size))
                                  entries)))))

  (it "skips records that are not a size, a tab and a name"
    (expect (dired-transit--parse-du "12\t/a\0garbage\0\t/b\0") :to-equal '(("/a" . 12))))

  (it "returns nil for empty output"
    (expect (dired-transit--parse-du "") :to-be nil)))

(describe "dired-transit--parse-io"
  (it "finds wchar among the other counters, in any order"
    (tc/checking "wchar" 200
        [counters (gen/tuple gen/nat gen/nat gen/nat gen/nat gen/nat)
         wchar gen/large-integer
         position (gen/choose 0 5)]
      (let* ((wchar (abs wchar))
             (others (seq-mapn (lambda (key value) (format "%s: %d\n" key value))
                               '("rchar" "syscr" "syscw" "read_bytes" "write_bytes")
                               counters))
             (lines (append (seq-take others position)
                            (list (format "wchar: %d\n" wchar))
                            (seq-drop others position))))
        (expect (dired-transit--parse-io (apply #'concat lines)) :to-equal wchar))))

  (it "returns nil without a wchar line"
    (expect (dired-transit--parse-io "rchar: 10\nsyscr: 2\n") :to-be nil))

  (it "does not take cancelled_write_bytes or a wchar prefix for wchar"
    (expect (dired-transit--parse-io "xwchar: 5\ncancelled_write_bytes: 7\nwchar: 9\n")
            :to-equal 9)))

;;;; Commands

(describe "dired-transit--command"
  (before-each
    (spy-on 'dired-transit--program :and-call-fake (lambda (name) (concat "/bin/" name))))

  (it "passes FROM and TO as the last two arguments, after -T and --"
    (tc/checking "argv" 200
        [op (gen/elements '(copy move))
         from dired-transit-tests--name-gen
         to dired-transit-tests--name-gen
         deref gen/boolean]
      (let ((command (dired-transit--command op from to deref)))
        (expect (last command 4) :to-equal (list "-T" "--" from to)))))

  (it "copies with cp, keeping attributes and cloning where the filesystem can"
    (expect (dired-transit--command 'copy "/a" "/b" nil)
            :to-equal '("/bin/cp" "-a" "--reflink=auto" "-T" "--" "/a" "/b")))

  (it "follows symbolic links only when told to"
    (expect (dired-transit--command 'copy "/a" "/b" t)
            :to-equal '("/bin/cp" "-a" "--reflink=auto" "-L" "-T" "--" "/a" "/b")))

  (it "moves with mv, which renames when it can and copies when it must"
    (expect (dired-transit--command 'move "/a" "/b" t)
            :to-equal '("/bin/mv" "-f" "-T" "--" "/a" "/b"))))

(describe "dired-transit--program"
  (it "prefers the programs set by the user"
    (let ((dired-transit-cp-program "/opt/cp")
          (dired-transit-mv-program "/opt/mv")
          (dired-transit-du-program "/opt/du")
          (dired-transit--programs nil))
      (spy-on 'dired-transit--gnu-p)
      (expect (mapcar #'dired-transit--program '("cp" "mv" "du"))
              :to-equal '("/opt/cp" "/opt/mv" "/opt/du"))
      (expect 'dired-transit--gnu-p :not :to-have-been-called)))

  (it "takes the first of NAME, gnuNAME and gNAME that is GNU, and remembers it"
    (let ((dired-transit-mv-program nil)
          (dired-transit--programs nil)
          (asked nil))
      (spy-on 'dired-transit--gnu-p :and-call-fake
              (lambda (program) (push program asked) (equal program "gmv")))
      (expect (dired-transit--program "mv") :to-equal "gmv")
      (expect (dired-transit--program "mv") :to-equal "gmv")
      (expect (reverse asked) :to-equal '("mv" "gnumv" "gmv"))))

  (it "finds GNU du under Ubuntu's gnu prefix when du is another du"
    (let ((dired-transit-du-program nil)
          (dired-transit--programs nil))
      (spy-on 'dired-transit--gnu-p :and-call-fake
              (lambda (program) (member program '("gnudu" "gdu"))))
      (expect (dired-transit--program "du") :to-equal "gnudu")))

  (it "remembers that none is there"
    (let ((dired-transit-du-program nil)
          (dired-transit--programs nil))
      (spy-on 'dired-transit--gnu-p :and-return-value nil)
      (expect (dired-transit--program "du") :to-be nil)
      (expect (dired-transit--program "du") :to-be nil)
      (expect 'dired-transit--gnu-p :to-have-been-called-times 3)))

  (it "is available only when cp, mv and du are all found"
    (spy-on 'dired-transit--program :and-call-fake (lambda (name) (not (equal name "du"))))
    (expect (dired-transit--available-p) :to-be nil)
    (spy-on 'dired-transit--program :and-return-value "/bin/x")
    (expect (dired-transit--available-p) :to-be-truthy)))

(describe "dired-transit--find-gnu"
  (it "asks NAME, gnuNAME and gNAME in turn, stops at the first GNU one, and asks once"
    (tc/checking "find gnu" 200
        [name dired-transit-tests--name-gen
         prefixes (gen/list-distinct (gen/elements '("" "gnu" "g")))]
      (let* ((dired-transit--programs nil)
             (order (list name (concat "gnu" name) (concat "g" name)))
             (gnu (mapcar (lambda (prefix) (concat prefix name)) prefixes)))
        (spy-on 'dired-transit--gnu-p :and-call-fake (lambda (program) (member program gnu)))
        (let* ((found (dired-transit--find-gnu name))
               (asked (mapcar #'car (spy-calls-all-args 'dired-transit--gnu-p))))
          (expect asked :to-equal (seq-take order (if found (1+ (seq-position order found)) 3)))
          (expect (seq-filter (lambda (program) (member program gnu)) asked)
                  :to-equal (and found (list found)))
          (expect (dired-transit--find-gnu name) :to-equal found)
          (expect (spy-calls-count 'dired-transit--gnu-p) :to-equal (length asked)))))))

(describe "dired-transit--gnu-p"
  (it "tells GNU coreutils from other programs"
    (expect (dired-transit--gnu-p "true") :to-be-truthy)
    (expect (dired-transit--gnu-p "emacs") :to-be nil)
    (expect (dired-transit--gnu-p "no-such-program-dired-transit") :to-be nil)))

;;;; Routing

(describe "dired-transit--route"
  (before-each
    (spy-on 'dired-transit--available-p :and-return-value t)
    (spy-on 'dired-transit--device :and-call-fake
            (lambda (file) (if (string-prefix-p "/mnt/" file) 2 1))))

  (it "queues every local copy, on one disk or across"
    (expect (dired-transit--route 'copy "/home/a" "/home/b") :to-be 'queue)
    (expect (dired-transit--route 'copy "/home/a" "/mnt/a") :to-be 'queue))

  (it "leaves a move within one filesystem to Dired, which renames"
    (expect (dired-transit--route 'move "/home/a" "/home/x/a") :to-be 'stock))

  (it "queues a move across filesystems"
    (expect (dired-transit--route 'move "/home/a" "/mnt/a") :to-be 'queue))

  (it "compares the source with the directory the target goes into"
    (dired-transit--route 'move "/home/a" "/mnt/x/a")
    (expect 'dired-transit--device :to-have-been-called-with "/mnt/x/"))

  (it "leaves files without a target, or with themselves as target, to Dired"
    (expect (dired-transit--route 'copy "/home/a" nil) :to-be 'stock)
    (expect (dired-transit--route 'copy "/home/a" "/home/a") :to-be 'stock))

  (it "leaves remote files to Dired"
    (expect (dired-transit--route 'copy "/ssh:host:/a" "/home/a") :to-be 'stock)
    (expect (dired-transit--route 'move "/home/a" "/ssh:host:/a") :to-be 'stock))

  (it "leaves everything to Dired without GNU cp, mv and du"
    (spy-on 'dired-transit--available-p :and-return-value nil)
    (expect (dired-transit--route 'copy "/home/a" "/mnt/a") :to-be 'stock))

  (it "asks a file name handler about the operation at hand"
    (let ((file-name-handler-alist (cons '("\\`/home/only-copies/" . dired-transit-tests--handler)
                                         file-name-handler-alist)))
      (expect (dired-transit--route 'copy "/home/only-copies/a" "/home/a") :to-be 'stock)
      (expect (dired-transit--route 'move "/home/only-copies/a" "/mnt/a") :to-be 'queue))))

(defun dired-transit-tests--handler (operation &rest args)
  "A file name handler that handles only `copy-file'; OPERATION and ARGS as usual."
  (let ((inhibit-file-name-handlers (cons 'dired-transit-tests--handler
                                          inhibit-file-name-handlers))
        (inhibit-file-name-operation operation))
    (apply operation args)))
(put 'dired-transit-tests--handler 'operations '(copy-file))

(describe "dired-transit--device"
  (it "falls back to the closest existing parent of a missing file"
    (let ((dir (make-temp-file "dired-transit" t)))
      (unwind-protect
          (expect (dired-transit--device (expand-file-name "no/such/file" dir))
                  :to-equal (file-attribute-device-number (file-attributes dir)))
        (delete-directory dir t)))))

(describe "dired-transit--create-files"
  (before-each
    (spy-on 'dired-transit--available-p :and-return-value t)
    (spy-on 'dired-transit--enqueue))

  (it "splits the files between Dired and the queue, keeping their order"
    (spy-on 'dired-transit--route :and-call-fake
            (lambda (_op from _to) (if (string-suffix-p "s" from) 'stock 'queue)))
    (let (stock-args)
      (dired-transit--create-files
       (lambda (&rest args) (setq stock-args args))
       'dired-rename-file "Move" '("/a1" "/b-s" "/c2" "/d-s")
       (lambda (from) (concat "/t" from)) ?R)
      (expect (nth 2 stock-args) :to-equal '("/b-s" "/d-s"))
      (expect 'dired-transit--enqueue :to-have-been-called-with
              'move '(("/a1" . "/t/a1") ("/c2" . "/t/c2")) ?R)))

  (it "queues Dired's copies as copies"
    (spy-on 'dired-transit--route :and-return-value 'queue)
    (dired-transit--create-files #'ignore 'dired-copy-file "Copy" '("/a")
                                 (lambda (from) (concat "/t" from)) ?C)
    (expect 'dired-transit--enqueue :to-have-been-called-with 'copy '(("/a" . "/t/a")) ?C))

  (it "hands every other kind of operation to Dired untouched"
    (spy-on 'message)
    (let (stock-args)
      (dired-transit--create-files
       (lambda (&rest args) (setq stock-args args))
       'make-symbolic-link "Symlink" '("/a") #'identity nil)
      (expect (car stock-args) :to-be 'make-symbolic-link)
      (expect 'dired-transit--enqueue :not :to-have-been-called)
      (expect 'message :not :to-have-been-called)))

  (it "says when GNU cp, mv and du are missing, only for a copy or a move"
    (spy-on 'message)
    (dired-transit--create-files #'ignore 'dired-copy-file "Copy" '("/a") #'identity nil)
    (expect 'message :not :to-have-been-called)
    (spy-on 'dired-transit--available-p :and-return-value nil)
    (dired-transit--create-files #'ignore 'dired-copy-file "Copy" '("/a") #'identity nil)
    (expect 'message :to-have-been-called-with
            "dired-transit: GNU cp, mv and du not found, so Dired does the work")
    (spy-calls-reset 'message)
    (dired-transit--create-files #'ignore 'make-symbolic-link "Symlink" '("/a") #'identity nil)
    (expect 'message :not :to-have-been-called)))

(defun dired-transit-tests--hook ()
  "Stand in for a function a user put on a hook.")

(describe "dired-transit--enqueue"
  (it "creates the job's log buffer without running buffer hooks"
    (let ((dired-transit--jobs nil)
          (dired-transit--last-id 0)
          (dired-create-destination-dirs nil)
          (buffer-list-update-hook (list #'dired-transit-tests--hook)))
      (spy-on 'dired-transit-tests--hook)
      (spy-on 'dired-transit--measure)
      (spy-on 'message)
      (unwind-protect
          (progn
            (dired-transit--enqueue 'copy '(("/no/such/a" . "/no/such/b")) nil)
            (expect (length dired-transit--jobs) :to-equal 1)
            (expect 'dired-transit-tests--hook :not :to-have-been-called))
        (mapc (lambda (job) (kill-buffer (dired-transit-job-log job))) dired-transit--jobs)))))

;;;; Scheduling

(describe "dired-transit--runnable"
  (it "starts only queued jobs whose size is known, in queue order"
    (tc/checking "queued and sized" 300
        [jobs (gen/list dired-transit-tests--job-gen)
         max-jobs (gen/one-of [(gen/return nil) (gen/choose 1 4)])
         per-device (gen/choose 1 2)]
      (let ((started (dired-transit--runnable jobs max-jobs per-device)))
        (expect (seq-every-p (lambda (job)
                               (and (eq (dired-transit-job-state job) 'queued)
                                    (dired-transit-job-sizes job)))
                             started)
                :to-be t)
        (expect started :to-equal (seq-filter (lambda (job) (memq job started)) jobs)))))

  (it "never takes a device past its limit, nor the queue past MAX-JOBS"
    (tc/checking "limits" 300
        [jobs (gen/list dired-transit-tests--job-gen)
         max-jobs (gen/one-of [(gen/return nil) (gen/choose 1 4)])
         per-device (gen/choose 1 2)]
      (let* ((active (dired-transit-tests--active jobs))
             (started (dired-transit--runnable jobs max-jobs per-device)))
        (when max-jobs
          (expect (length started) :not :to-be-greater-than
                  (max 0 (- max-jobs (length active)))))
        (dolist (device '(1 2 3 4))
          (let ((before (dired-transit-tests--device-count active device)))
            (expect (+ before (dired-transit-tests--device-count started device))
                    :not :to-be-greater-than (max before per-device)))))))

  (it "leaves a startable job waiting only when a limit stops it"
    (tc/checking "maximal" 300
        [jobs (gen/list dired-transit-tests--job-gen)
         max-jobs (gen/one-of [(gen/return nil) (gen/choose 1 4)])
         per-device (gen/choose 1 2)]
      (let* ((started (dired-transit--runnable jobs max-jobs per-device))
             (running (append (dired-transit-tests--active jobs) started)))
        (dolist (job jobs)
          (when (and (eq (dired-transit-job-state job) 'queued)
                     (dired-transit-job-sizes job)
                     (not (memq job started)))
            (expect (or (and max-jobs (<= max-jobs (length running)))
                        (seq-some (lambda (device)
                                    (<= per-device
                                        (dired-transit-tests--device-count running device)))
                                  (dired-transit-job-devices job)))
                    :to-be-truthy))))))

  (it "runs two jobs on one disk one after the other, and other disks beside them"
    (let* ((a (dired-transit-tests--job :sizes [1] :devices '(1)))
           (b (dired-transit-tests--job :sizes [1] :devices '(1)))
           (c (dired-transit-tests--job :sizes [1] :devices '(2 3))))
      (expect (dired-transit--runnable (list a b c) nil 1) :to-equal (list a c))
      (expect (dired-transit--runnable (list a b c) nil 2) :to-equal (list a b c))
      (expect (dired-transit--runnable (list a b c) 1 1) :to-equal (list a))))

  (it "keeps a paused job's disk taken"
    (let ((paused (dired-transit-tests--job :state 'paused :sizes [1] :devices '(1)))
          (queued (dired-transit-tests--job :sizes [1] :devices '(1))))
      (expect (dired-transit--runnable (list paused queued) nil 1) :to-be nil)))

  (it "waits for du before starting a job"
    (let ((unsized (dired-transit-tests--job :devices '(1))))
      (expect (dired-transit--runnable (list unsized) nil 1) :to-be nil))))

(describe "dired-transit--count-devices"
  (it "adds one for each device of the job, keeping the other counts"
    (let ((job (dired-transit-tests--job :devices '(1 2))))
      (expect (sort (dired-transit--count-devices job '((2 . 3) (5 . 1)))
                    (lambda (a b) (< (car a) (car b))))
              :to-equal '((1 . 1) (2 . 4) (5 . 1))))))

(describe "dired-transit--swap"
  (it "keeps every job, and moves the job by DELTA when there is room"
    (tc/checking "swap" 200
        [n (gen/choose 1 6)
         i (gen/choose 0 5)
         delta (gen/elements '(-1 1))]
      (let* ((jobs (number-sequence 1 n))
             (job (nth (min i (1- n)) jobs))
             (swapped (dired-transit--swap jobs job delta))
             (before (seq-position jobs job))
             (target (+ before delta)))
        (expect (sort (copy-sequence swapped) #'<) :to-equal jobs)
        (expect (seq-position swapped job)
                :to-equal (if (and (<= 0 target) (< target n)) target before)))))

  (it "leaves the list alone for a job not in it"
    (expect (dired-transit--swap '(1 2) 3 -1) :to-equal '(1 2))))

;;;; Progress

(describe "dired-transit--rate"
  (it "starts from the first sample"
    (expect (dired-transit--rate nil 2 100) :to-equal 50.0))

  (it "stays between the old rate and the new sample"
    (tc/checking "smoothing" 200
        [rate (gen/choose 0 10000)
         seconds (gen/choose 1 10)
         bytes (gen/choose 0 100000)]
      (let ((new (/ bytes (float seconds)))
            (smoothed (dired-transit--rate rate seconds bytes)))
        (expect smoothed :not :to-be-less-than (min rate new))
        (expect smoothed :not :to-be-greater-than (max rate new))
        (unless (= rate new)
          (expect smoothed :not :to-equal (float rate)))))))

(describe "dired-transit--progress"
  (it "adds the bytes of the current pair to those of the finished ones"
    (let ((job (dired-transit-tests--job :sizes [10 20 30] :done-bytes 10 :current-bytes 5)))
      (expect (dired-transit--progress job) :to-equal '(15 . 60))))

  (it "never reports more than the total"
    (let ((job (dired-transit-tests--job :sizes [10] :done-bytes 8 :current-bytes 5)))
      (expect (dired-transit--progress job) :to-equal '(10 . 10))))

  (it "has no total before du reports"
    (let ((job (dired-transit-tests--job :current-bytes 5)))
      (expect (dired-transit--progress job) :to-equal '(5)))))

(describe "dired-transit--fraction"
  (it "is the done part of the total"
    (expect (dired-transit--fraction (dired-transit-tests--job :sizes [4] :current-bytes 1))
            :to-equal 0.25))

  (it "is full once the job is done, empty files included"
    (expect (dired-transit--fraction (dired-transit-tests--job :state 'done :sizes [0]))
            :to-equal 1.0))

  (it "is unknown for a total of zero, or before du reports"
    (expect (dired-transit--fraction (dired-transit-tests--job :sizes [0])) :to-be nil)
    (expect (dired-transit--fraction (dired-transit-tests--job)) :to-be nil))

  (it "is known for a total of one byte"
    (expect (dired-transit--fraction (dired-transit-tests--job :sizes [1] :current-bytes 1))
            :to-equal 1.0)))

(describe "dired-transit--pair-size"
  (it "is the size of the pair being processed, or 0 before du reports"
    (expect (dired-transit--pair-size (dired-transit-tests--job :sizes [3 7] :index 1))
            :to-equal 7)
    (expect (dired-transit--pair-size (dired-transit-tests--job :index 1)) :to-equal 0)))

(describe "dired-transit--unfinished"
  (it "keeps the failed pairs and those from the current one on"
    (let ((job (dired-transit-tests--job
                :pairs '(("/a" . "/x/a") ("/b" . "/x/b") ("/c" . "/x/c") ("/d" . "/x/d"))
                :index 2
                :failures '(("/a" . "Permission denied")))))
      (expect (dired-transit--unfinished job)
              :to-equal '(("/a" . "/x/a") ("/c" . "/x/c") ("/d" . "/x/d")))))

  (it "keeps only the failed pairs of a job that ran to the end"
    (let ((job (dired-transit-tests--job
                :pairs '(("/a" . "/x/a") ("/b" . "/x/b"))
                :index 2
                :failures '(("/b" . "No space left on device")))))
      (expect (dired-transit--unfinished job) :to-equal '(("/b" . "/x/b"))))))

;;;; Display

(defun dired-transit-tests--filled (bar)
  "Return how many columns of BAR are in the done face."
  (seq-count (lambda (i) (eq (get-text-property i 'face bar) 'dired-transit-bar))
             (number-sequence 0 (1- (length bar)))))

(describe "dired-transit--bar"
  (it "is always WIDTH columns, filled in proportion to FRACTION"
    (tc/checking "bar" 300
        [width (gen/choose 0 40)
         permille (gen/choose -500 1500)]
      (let* ((fraction (/ permille 1000.0))
             (bar (dired-transit--bar fraction width)))
        (expect (length bar) :to-equal width)
        (expect (string-match-p "\\`\\s-*\\'" bar) :to-be 0)
        (expect (dired-transit-tests--filled bar)
                :to-equal (round (* width (min 1.0 (max 0.0 fraction))))))))

  (it "fills more as FRACTION grows"
    (tc/checking "monotonic" 200
        [a (gen/choose 0 1000)
         b (gen/choose 0 1000)]
      (let ((low (dired-transit--bar (/ (min a b) 1000.0) 20))
            (high (dired-transit--bar (/ (max a b) 1000.0) 20)))
        (expect (dired-transit-tests--filled low)
                :not :to-be-greater-than (dired-transit-tests--filled high)))))

  (it "treats an unknown FRACTION as empty"
    (expect (get-text-property 0 'face (dired-transit--bar nil 3))
            :to-be 'dired-transit-bar-empty)))

(describe "dired-transit--eta"
  (it "formats the seconds left as H:MM:SS"
    (expect (dired-transit--eta 10 0 100) :to-equal "0:00:10")
    (expect (dired-transit--eta 1 0 3661) :to-equal "1:01:01")
    (expect (dired-transit--eta 1 0 3600) :to-equal "1:00:00")
    (expect (dired-transit--eta 1 0 3599) :to-equal "0:59:59")
    (expect (dired-transit--eta 1 0 61) :to-equal "0:01:01")
    (expect (dired-transit--eta 2 100 100) :to-equal "0:00:00"))

  (it "never counts down past zero"
    (expect (dired-transit--eta 1 100 100) :to-equal "0:00:00")
    (expect (dired-transit--eta 2 150 100) :to-equal "0:00:00"))

  (it "is nil without a rate or a total"
    (expect (dired-transit--eta nil 0 100) :to-be nil)
    (expect (dired-transit--eta 0 0 100) :to-be nil)
    (expect (dired-transit--eta 5 0 nil) :to-be nil)))

(describe "dired-transit--percent"
  (it "sums the jobs whose size is known"
    (expect (dired-transit--percent
             (list (dired-transit-tests--job :sizes [100] :current-bytes 50)
                   (dired-transit-tests--job :sizes [300] :current-bytes 50)
                   (dired-transit-tests--job :current-bytes 99)))
            :to-equal "25%"))

  (it "shows dots while no size is known"
    (expect (dired-transit--percent (list (dired-transit-tests--job))) :to-equal "..."))

  (it "counts a total of one byte, and ends at 100%"
    (expect (dired-transit--percent (list (dired-transit-tests--job :sizes [1] :current-bytes 1)))
            :to-equal "100%")))

(describe "dired-transit--describe"
  (it "names one file with its target"
    (expect (dired-transit--describe
             (dired-transit-tests--job :pairs '(("/a/b.mkv" . "/c/d.mkv"))))
            :to-equal "b.mkv -> /c/d.mkv"))

  (it "counts the other files and names the target directory"
    (expect (dired-transit--describe
             (dired-transit-tests--job :pairs '(("/a/b/" . "/c/b") ("/a/e" . "/c/e"))))
            :to-equal "b +1 -> /c/"))

  (it "adds the first error of a failed job"
    (expect (dired-transit--describe
             (dired-transit-tests--job :pairs '(("/a" . "/c/a"))
                                       :failures '(("/a" . "cp: denied"))))
            :to-equal "a -> /c/a  cp: denied")))

(describe "dired-transit-summary"
  (it "says how a job ended"
    (expect (dired-transit-summary
             (dired-transit-tests--job :op 'copy :state 'done :pairs '(("/a" . "/b"))))
            :to-equal "Copy of 1 file done")
    (expect (dired-transit-summary
             (dired-transit-tests--job :op 'move :state 'failed
                                       :pairs '(("/a" . "/b") ("/c" . "/d"))
                                       :failures '(("/c" . "mv: busy"))))
            :to-equal "Move failed for 1 of 2 files: mv: busy")
    (expect (dired-transit-summary
             (dired-transit-tests--job :op 'move :state 'cancelled :pairs '(("/a" . "/b"))))
            :to-equal "Move of 1 file cancelled")))

(describe "dired-transit--row"
  (it "shows a running job's numbers"
    (let* ((job (dired-transit-tests--job :id 7 :op 'copy :state 'running
                                          :pairs '(("/a" . "/b/a") ("/c" . "/b/c"))
                                          :index 1 :sizes [1024 1024]
                                          :done-bytes 1024 :current-bytes 512
                                          :rate 256.0))
           (row (dired-transit--row job)))
      (expect (aref row 0) :to-equal "7")
      (expect (aref row 1) :to-equal "running")
      (expect (aref row 2) :to-equal "copy")
      (expect (length (aref row 3)) :to-equal 20)
      (expect (aref row 4) :to-equal "75%")
      (expect (aref row 5) :to-equal "1.5k/2k")
      (expect (aref row 6) :to-equal "256/s")
      (expect (aref row 7) :to-equal "0:00:02")
      (expect (aref row 8) :to-equal "2/2")))

  (it "colors the state by how the job is doing"
    (expect (mapcar (lambda (state)
                      (get-text-property 0 'face
                                         (aref (dired-transit--row
                                                (dired-transit-tests--job :id 1 :op 'copy :state state
                                                                          :pairs '(("/a" . "/b"))))
                                               1)))
                    '(queued running paused cancelled failed done))
            :to-equal '(nil nil dired-transit-paused dired-transit-paused
                            dired-transit-failed dired-transit-done)))

  (it "hides speed and time left once a job stops running"
    (let ((row (dired-transit--row
                (dired-transit-tests--job :id 1 :op 'move :state 'paused
                                          :pairs '(("/a" . "/b")) :sizes [10]
                                          :rate 5.0))))
      (expect (aref row 6) :to-equal "")
      (expect (aref row 7) :to-equal "")))

  (it "shows a finished job full, and counts no file past the last"
    (let ((row (dired-transit--row
                (dired-transit-tests--job :id 1 :op 'copy :state 'done
                                          :pairs '(("/a" . "/b") ("/c" . "/d"))
                                          :index 2 :sizes [1 1] :done-bytes 2))))
      (expect (aref row 4) :to-equal "100%")
      (expect (aref row 8) :to-equal "2/2")))

  (it "leaves the numbers it does not know yet blank"
    (let ((row (dired-transit--row
                (dired-transit-tests--job :id 1 :op 'copy :state 'queued
                                          :pairs '(("/a" . "/b"))))))
      (expect (aref row 4) :to-equal "")
      (expect (aref row 5) :to-equal "0/?"))))

(describe "dired-transit--mode-line-text"
  (it "counts the jobs that have work left"
    (let ((dired-transit--jobs
           (list (dired-transit-tests--job :state 'running :sizes [10] :current-bytes 5)
                 (dired-transit-tests--job :state 'queued)
                 (dired-transit-tests--job :state 'done :sizes [10]))))
      (expect (substring-no-properties (dired-transit--mode-line-text))
              :to-equal " Transit:2 50%")
      (expect (get-text-property 0 'help-echo (dired-transit--mode-line-text))
              :to-equal "mouse-1: show the queue")
      (expect (keymap-lookup (get-text-property 0 'local-map (dired-transit--mode-line-text))
                             "<mode-line> <mouse-1>")
              :to-be 'dired-transit-list)))

  (it "is nil when nothing is left to do"
    (let ((dired-transit--jobs (list (dired-transit-tests--job :state 'failed))))
      (expect (dired-transit--mode-line-text) :to-be nil))))

(describe "dired-transit-mode"
  (it "takes over Dired's copy and move, and adds itself to the mode line"
    (let ((global-mode-string nil))
      (unwind-protect
          (progn
            (dired-transit-mode 1)
            (expect (command-remapping 'dired-do-copy) :to-be 'dired-transit-copy)
            (expect (command-remapping 'dired-do-rename) :to-be 'dired-transit-move)
            (expect global-mode-string :to-equal '("" dired-transit--mode-line))
            (dired-transit-mode 1)
            (expect global-mode-string :to-equal '("" dired-transit--mode-line)))
        (dired-transit-mode -1))
      (expect (command-remapping 'dired-do-copy) :to-be nil)
      (expect global-mode-string :to-equal '(""))))

  (it "keeps a mode line string it finds"
    (let ((global-mode-string "x"))
      (unwind-protect
          (progn
            (dired-transit-mode 1)
            (expect global-mode-string :to-equal '("" "x" dired-transit--mode-line)))
        (dired-transit-mode -1)))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

;;; dired-transit-tests.el ends here
