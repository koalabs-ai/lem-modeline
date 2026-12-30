;; Compiled files hold expanded macros of one build of Lem and fail in another.
;; ASDF does not know that, so the date of the running build goes in their names.
(defclass file-for-this-lem (cl-source-file) ())

(defmethod output-files :around ((operation compile-op) (file file-for-this-lem))
  (let ((build (or (ignore-errors (file-write-date sb-ext:*core-pathname*)) 0)))
    (values (mapcar (lambda (path)
                      (make-pathname :name (format nil "~A-~36R" (pathname-name path) build)
                                     :defaults path))
                    (call-next-method))
            t)))

(defsystem "lem-modeline"
  :description "A modern mode line for the Lem editor, inspired by doom-modeline for Emacs"
  :author "Miguel Valencia"
  :license "MIT"
  :version "0.1.0"
  ;; Inside a running Lem the system "lem" is already in the image; naming it
  ;; would make ASDF compile the editor again under itself.
  :depends-on #.(unless (find-package :lem) '("lem"))
  :default-component-class file-for-this-lem
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "config")
               (:file "background")
               (:file "segments")
               (:file "modeline"))
  :in-order-to ((test-op (test-op "lem-modeline/tests"))))

(defsystem "lem-modeline/tests"
  :depends-on ("lem-modeline" "lem" "lem-fake-interface" "rove")
  :pathname "tests"
  :components ((:file "main"))
  :perform (test-op (o c) (unless (symbol-call :rove :run-suite :lem-modeline/tests)
                      (error "Tests failed"))))
