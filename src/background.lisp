(in-package :lem-modeline)

;;; Drawing never waits for a program or a disk. A segment asks for a value with
;;; REMEMBERED and gets the last one known; when it is old, a thread reads it
;;; again, and the screen is drawn once more only if it changed.

(defstruct entry value (time 0) busy)

(defvar *entries* (make-hash-table :test 'equal :synchronized t))

(defun seconds-now ()
  (/ (get-internal-real-time) internal-time-units-per-second))

(defun redraw-soon ()
  (send-event (lambda () (redraw-display))))

(defun refresh (entry function)
  (setf (entry-busy entry) t)
  (bt2:make-thread
   (lambda ()
     (let ((value (ignore-errors (funcall function)))
           (old (entry-value entry)))
       (setf (entry-value entry) value
             (entry-time entry) (seconds-now)
             (entry-busy entry) nil)
       (unless (equal value old) (redraw-soon))))
   :name "lem-modeline"))

(defun remembered (key seconds function)
  "The last known result of FUNCTION for KEY, read again after SECONDS."
  (let ((entry (or (gethash key *entries*)
                   (progn
                     ;; files opened long ago are not worth remembering
                     (when (< 500 (hash-table-count *entries*)) (clrhash *entries*))
                     (setf (gethash key *entries*) (make-entry :time nil))))))
    (when (and (not (entry-busy entry))
               (or (null (entry-time entry))
                   (< seconds (- (seconds-now) (entry-time entry)))))
      (refresh entry function))
    (entry-value entry)))

(defun forget (key)
  "Read KEY again the next time that it is needed, showing the old value until then."
  (let ((entry (gethash key *entries*)))
    (when entry (setf (entry-time entry) nil))))

(defun program-lines (directory program &rest args)
  "The lines that PROGRAM writes in DIRECTORY, or NIL when it fails."
  (let* ((out (make-string-output-stream))
         (process (sb-ext:run-program
                   program args
                   :search t :input nil :output out :error nil :directory directory
                   :external-format '(:utf-8 :replacement #\?)
                   :environment (append '("GIT_OPTIONAL_LOCKS=0" "LC_ALL=C.UTF-8")
                                        (remove-if (lambda (v) (uiop:string-prefix-p "LC_ALL=" v))
                                                   (sb-ext:posix-environ))))))
    (when (eql 0 (sb-ext:process-exit-code process))
      (uiop:split-string (string-right-trim '(#\Newline) (get-output-stream-string out))
                         :separator '(#\Newline)))))

;;; Git

(defun parse-git (lines)
  "(BRANCH STATE) from `git status --porcelain=v2 --branch' for one path."
  (let (branch commit (state :clean))
    (dolist (line lines)
      (flet ((after (prefix)
               (when (uiop:string-prefix-p prefix line) (subseq line (length prefix)))))
        (cond ((after "# branch.oid ") (setf commit (after "# branch.oid ")))
              ((after "# branch.head ") (setf branch (after "# branch.head ")))
              ((after "u ") (setf state :conflict))
              ((after "? ") (setf state :new))
              ((or (after "1 ") (after "2 "))
               (setf state (if (char= #\A (char line 2)) :new :changed))))))
    (when branch
      (list (if (and (string= branch "(detached)") commit)
                (subseq commit 0 (min 7 (length commit)))
                branch)
            state))))

(defun git-key (directory file) (list :git directory file))

(defun git-state (directory file)
  "(BRANCH STATE) of FILE, or of DIRECTORY without one; NIL outside a repository."
  (remembered (git-key directory file) *git-interval*
              (lambda ()
                (parse-git
                 (apply #'program-lines directory
                        "git" "--literal-pathspecs" "status" "--porcelain=v2" "--branch" "--no-ahead-behind"
                        (if file (list "--" file) (list "--untracked-files=no" "--" ".")))))))

;;; Version of the language

(defun parse-version (line)
  (when line (ppcre:scan-to-strings "\\d+(\\.\\d+)+" line)))

(defun language-version (mode-name directory)
  (let ((command (rest (assoc mode-name *version-commands* :test #'string-equal))))
    (when command
      (remembered (list :version command directory) 600
                  (lambda ()
                    (parse-version (first (apply #'program-lines directory command))))))))

;;; Project

(defun find-project (directory)
  "The closest folder above DIRECTORY with a repository, as a string."
  (loop :for folder := (pathname directory) :then parent
        :for parent := (uiop:pathname-parent-directory-pathname folder)
        :when (uiop:probe-file* (merge-pathnames ".git" folder))
          :return (uiop:native-namestring folder)
        :until (equal folder parent)))

(defun project-of (directory)
  (remembered (list :project directory) 60 (lambda () (find-project directory))))

;;; Battery

(defvar *power-directory* #p"/sys/class/power_supply/")

(defun read-battery ()
  "(PERCENT CHARGING-P), or NIL without a battery."
  (flet ((value (folder name)
           (ignore-errors
            (string-trim '(#\Newline #\Space)
                         (uiop:read-file-string (merge-pathnames name folder))))))
    (dolist (folder (uiop:subdirectories *power-directory*))
      ;; "Device" is the battery of a mouse or a keyboard
      (when (and (equal "Battery" (value folder "type"))
                 (not (equal "Device" (value folder "scope"))))
        (let ((percent (parse-integer (or (value folder "capacity") "") :junk-allowed t)))
          (when percent
            (return (list percent (and (member (value folder "status") '("Charging" "Full")
                                               :test #'equal)
                                       t)))))))))

(defun battery ()
  (remembered :battery 60 #'read-battery))
