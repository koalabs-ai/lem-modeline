(defpackage :lem-modeline/tests
  (:use :cl :rove :lem-modeline)
  (:import-from :lem-fake-interface #:with-fake-interface))
(in-package :lem-modeline/tests)

;; the clock starts a timer, and the fake screen has no timer service
(defclass quiet-timers (lem/common/timer:timer-manager) ())
(defmethod lem/common/timer:send-timer-notification ((manager quiet-timers) continue)
  (declare (ignore continue)))

(defmacro with-buffer ((buffer &optional (text "")) &body body)
  `(lem/common/timer:with-timer-manager (make-instance 'quiet-timers)
     (with-fake-interface ()
       ;; Lem 2.3.0 keeps the current buffer of the previous fake screen
       (setf (lem:current-buffer) (lem:window-buffer (lem:current-window)))
       (clrhash lem-modeline::*entries*)
       (let ((,buffer (lem:make-buffer "example")) (lem-modeline::*clock* t))
         (unwind-protect
              (progn (lem:switch-to-buffer ,buffer)
                     (lem:insert-string (lem:current-point) ,text)
                     (lem:buffer-start (lem:current-point))
                     ,@body)
           (disable)
           (lem:delete-other-windows)
           (lem:switch-to-buffer (lem:make-buffer "end"))
           (lem:delete-buffer ,buffer))))))

(defun drawn (&optional (window (lem:current-window)))
  "The texts on the left and on the right, as Lem asks for them."
  (let ((left '()) (right '()))
    (lem-core::modeline-apply window
                              (lambda (text attribute alignment)
                                (declare (ignore attribute))
                                (if (eq alignment :right) (push text right) (push text left)))
                              'lem:modeline)
    (list (format nil "~{~A~}" (reverse left)) (format nil "~{~A~}" right))))

(defun has (part text) (search part text))

(defun settle ()
  "Wait for the values that threads are reading."
  (loop :repeat 200
        :while (loop :for entry :being :the :hash-values :of lem-modeline::*entries*
                       :thereis (lem-modeline::entry-busy entry))
        :do (sleep 0.05)))

(defmacro with-folder ((folder) &body body)
  `(let ((,folder (ensure-directories-exist
                   (merge-pathnames (format nil "lem-modeline-~36R/" (random (expt 36 8) (make-random-state t)))
                                    (uiop:temporary-directory)))))
     (unwind-protect (progn ,@body)
       (uiop:delete-directory-tree ,folder :validate t))))

(defun git (folder &rest args)
  (uiop:run-program (list* "git" "-C" (uiop:native-namestring folder)
                           "-c" "user.name=Test" "-c" "user.email=test@example.com" args)))

(defun write-file (path text)
  (with-open-file (out (ensure-directories-exist path) :direction :output :if-exists :supersede)
    (write-string text out)))

(deftest turns-on-and-off
  (with-buffer (buffer)
    (let ((before (lem:variable-value 'lem:modeline-format :global)))
      (enable) (enable)
      (ok (lem-modeline::enabled-p))
      (disable)
      (ok (eq before (lem:variable-value 'lem:modeline-format :global))))))

(deftest draws-a-line
  (with-buffer (buffer (format nil "one~%two~%"))
    (enable)
    (let ((*icons* nil) (*battery* nil))
      (destructuring-bind (left right) (drawn)
        (ok (has "example" left))
        (ok (has "1:0  All" left))
        (ok (has "LF UTF-8" right))
        (ok (has "Fundamental" right))
        (ok (< (has "LF UTF-8" right) (has "Fundamental" right)) "same order as *right*")))
    (lem:redraw-display)
    (pass "the screen can be drawn")))

(deftest every-segment
  (with-buffer (buffer "one")
    (loop :for name :being :the :hash-keys :of lem-modeline::*segments*
          :do (ng (has "?" (format nil "~{~A~}"
                                   (mapcar #'first (lem-modeline::segment-pieces
                                                    name (lem:current-window) t))))
                  (format nil "~A works" name)))))

(deftest selection
  (with-buffer (buffer (format nil "one~%two~%"))
    (enable)
    (ng (has "2L" (first (drawn))))
    (lem:set-current-mark (lem:current-point))
    (lem:line-offset (lem:current-point) 1)
    (ok (has "2L 4C" (first (drawn))))))

(deftest narrow-windows
  (with-buffer (buffer)
    (let ((*icons* nil) (*battery* nil))
      (flet ((segments () (list (cons :file (list (piece "project/source/deep/" :muted) (piece "name.lisp")))
                                (cons :position (list (piece "1:0" :muted)))))
             (right () (list (cons :mode (list (piece "Lisp"))) (cons :time (list (piece "10:30")))))
             (names (list) (mapcar #'first list)))
        (multiple-value-bind (left right) (lem-modeline::fit (segments) (right) 100)
          (ok (equal '(:file :position) (names left)))
          (ok (equal '(:mode :time) (names right)))
          (ok (string= "project/source/deep/" (first (second (first left))))))
        (loop :for width :from 14 :to 60
              :do (multiple-value-bind (left right) (lem-modeline::fit (segments) (right) width)
                    (unless (<= (+ (lem-modeline::line-width left) (lem-modeline::line-width right)) width)
                      (fail (format nil "too wide for ~D" width)))
                    (when (< width 35) (ng (member :time (names right))))))
        (ok (string= "p/.s/d/" (lem-modeline::shorten-folders "project/.source/deep/")))))))

(deftest right-side-order
  (let ((icon (string (code-char #xf418))))
    (ok (equal (list icon " ma" "ñ" "n") (lem-modeline::runs (format nil "~A mañn" icon))))
    (ok (null (lem-modeline::runs "")))
    (ok (equal (list (list "x" 2) (list " a" 1) (list icon 1))
               (lem-modeline::from-the-edge (list (list (format nil "~A a" icon) 1) (list "x" 2)))))))

(deftest broken-segments
  (with-buffer (buffer)
    (enable)
    (define-segment :broken (window buffer active) (error "no"))
    (let ((*left* '(:broken :missing)))
      (ok (has "broken?" (first (drawn))))
      (ok (has "missing?" (first (drawn)))))
    (remhash :broken lem-modeline::*segments*)))

(deftest two-windows
  (with-buffer (buffer)
    (enable)
    (let ((first (lem:current-window)) (*icons* nil))
      (lem:split-window-vertically first)
      (let ((other (find first (lem:window-list) :test-not #'eq)))
        (lem:switch-to-window first)
        (ok (find #\: (second (drawn first))) "the clock is in the current window")
        (ng (find #\: (second (drawn other))) "and not in the other one")))))

(deftest icons-of-the-window
  (ok (= #xf240 (lem-modeline::window-icon #xf240)))
  (ok (= #xf1c9 (lem-modeline::window-icon #xe73c)))
  (ok (= #xf126 (lem-modeline::window-icon #xf418)))
  (ok (equal "fontawesome.ttf" (lem/common/character/icon:icon-value #xf126 :font))))

(deftest reads-git
  (ok (equal '("main" :clean) (lem-modeline::parse-git '("# branch.oid abc" "# branch.head main"))))
  (ok (equal '("1234567" :changed)
             (lem-modeline::parse-git '("# branch.oid 123456789" "# branch.head (detached)" "1 .M N... a"))))
  (ok (equal '("main" :new) (lem-modeline::parse-git '("# branch.head main" "? a"))))
  (ok (equal '("main" :new) (lem-modeline::parse-git '("# branch.head main" "1 A. N... a"))))
  (ok (equal '("main" :conflict) (lem-modeline::parse-git '("# branch.head main" "u UU N... a"))))
  (ok (null (lem-modeline::parse-git '())))
  (with-folder (folder)
    (let* ((file (merge-pathnames "src/a.txt" folder)) (name (uiop:native-namestring file))
           (odd (merge-pathnames (uiop:parse-native-namestring "src/[id] ñ.txt") folder))
           (directory (uiop:native-namestring (merge-pathnames "src/" folder))))
      (flet ((state (file) (lem-modeline::git-state directory file) (settle)
               (lem-modeline::git-state directory file)))
        (write-file file "a")
        (ok (null (state name)) "no repository")
        (clrhash lem-modeline::*entries*)
        (git folder "init" "-q" "-b" "work")
        (ok (equal '("work" :new) (state name)))
        (git folder "add" ".") (git folder "commit" "-qm" "One")
        (ok (equal '("work" :new) (state name)) "remembered")
        (lem-modeline::forget (lem-modeline::git-key directory name))
        (ok (equal '("work" :clean) (state name)))
        (write-file file "b")
        (lem-modeline::forget (lem-modeline::git-key directory name))
        (ok (equal '("work" :changed) (state name)))
        (write-file odd "c")
        (ok (equal '("work" :new) (state (uiop:native-namestring odd))))
        (ok (equal '("work" :changed) (state nil)) "a folder")
        (ok (string= (uiop:native-namestring (truename folder))
                     (uiop:native-namestring (truename (lem-modeline::find-project directory)))))))))

(deftest reads-versions-and-battery
  (ok (string= "3.13.1" (lem-modeline::parse-version "Python 3.13.1")))
  (ok (string= "22.1.0" (lem-modeline::parse-version "v22.1.0")))
  (ok (string= "1.84" (lem-modeline::parse-version "go version go1.84 linux/amd64")))
  (ok (null (lem-modeline::parse-version nil)))
  (with-folder (folder)
    (let ((lem-modeline::*power-directory* folder))
      (ok (null (lem-modeline::read-battery)))
      (flet ((battery (name &rest values)
               (loop :for (key value) :on values :by #'cddr
                     :do (write-file (merge-pathnames (format nil "~A/~A" name key) folder)
                                     (format nil "~A~%" value)))))
        (battery "mouse" "type" "Battery" "scope" "Device" "capacity" "10" "status" "Charging")
        (ok (null (lem-modeline::read-battery)))
        (battery "BAT0" "type" "Battery" "capacity" "64" "status" "Discharging")
        (ok (equal '(64 nil) (lem-modeline::read-battery)))
        (battery "BAT0" "status" "Charging")
        (ok (equal '(64 t) (lem-modeline::read-battery)))))))
