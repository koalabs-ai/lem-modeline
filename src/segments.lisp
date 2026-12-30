(in-package :lem-modeline)

(defvar *segments* (make-hash-table))

(defmacro define-segment (name (window buffer active) &body body)
  "Define the segment NAME, a keyword for *left* or *right*.
BODY returns a list of pieces (see PIECE), or NIL to show nothing."
  `(progn
     (setf (gethash ,name *segments*)
           (lambda (,window ,buffer ,active)
             (declare (ignorable ,window ,buffer ,active))
             ,@body))
     ,name))

(defun piece (text &optional (color :text) bold)
  "TEXT in COLOR: :text :muted :accent :good :warning :bad :special, or \"#rrggbb\"."
  (list text color bold))

(define-segment :bar (window buffer active)
  (when *bar* (list (list " " (if active :bar :no-bar) nil))))

;;; File

(defun file-parts (buffer)
  "The folders to show before the name of BUFFER's file, and the name."
  (let ((file (buffer-filename buffer)))
    (if (or (null file) (eq *file-name-style* :name))
        (values nil (buffer-name buffer))
        (let* ((file (uiop:native-namestring file))
               (slash (position #\/ file :from-end t))
               (directory (subseq file 0 (1+ (or slash -1))))
               (root (project-of directory)))
          (values
           (when (and root (uiop:string-prefix-p root directory))
             (let ((above (position #\/ root :from-end t :end (max 0 (1- (length root))))))
               (subseq directory (if above (1+ above) 0))))
           ;; two files with the same name: Lem adds <2>, keep it
           (buffer-name buffer))))))

(defun shorten-folders (folders)
  "lem/src/display/ as l/s/d/."
  (format nil "~{~A~^/~}"
          (mapcar (lambda (name)
                    (subseq name 0 (min (length name) (if (uiop:string-prefix-p "." name) 2 1))))
                  (uiop:split-string folders :separator "/"))))

(defun buffer-icon (buffer)
  (let ((type (and (buffer-filename buffer) (pathname-type (buffer-filename buffer)))))
    (icon (or (cdr (assoc type *type-icons* :test #'equalp))
              (cdr (assoc (mode-name (buffer-major-mode buffer)) *mode-icons* :test #'equalp))
              :file))))

(define-segment :file (window buffer active)
  (multiple-value-bind (folders name) (file-parts buffer)
    (let ((icon (buffer-icon buffer))
          (modified (and (buffer-modified-p buffer)
                         (or (buffer-filename buffer)
                             (not (uiop:string-prefix-p "*" (buffer-name buffer)))))))
      (list (unless (string= icon "") (piece (format nil "~A " icon) :accent))
            (cond ((buffer-read-only-p buffer) (piece (format nil "~A " (icon :lock "%")) :warning))
                  (modified (piece (format nil "~A " (icon :modified "*")) :bad)))
            (when folders (piece folders :muted))
            (piece name (if modified :bad :text) t)))))

(define-segment :position (window buffer active)
  (list (piece (format nil "~D:~D  ~A"
                       (line-number-at-point (window-point window))
                       (point-column (window-point window))
                       (string-trim " " (modeline-posline window)))
               :muted)))

(define-segment :selection (window buffer active)
  (when (and active (buffer-mark-p buffer))
    (let* ((start (region-beginning buffer))
           (end (region-end buffer))
           (lines (1+ (- (line-number-at-point end) (line-number-at-point start)))))
      (unless (point= start end)
        ;; counting the characters of a whole big file at every key is slow
        (list (piece (if (< lines 2000)
                         (format nil "~DL ~DC" lines (count-characters start end))
                         (format nil "~DL" lines))
                     :accent))))))

;;; Code

(defun lsp-function (name)
  (let ((symbol (and (find-package :lem-lsp-mode) (find-symbol name :lem-lsp-mode))))
    (and symbol (fboundp symbol) symbol)))

(defun lsp-active-p (buffer)
  (let ((mode (and (find-package :lem-lsp-mode) (find-symbol "LSP-MODE" :lem-lsp-mode))))
    (and mode (mode-active-p buffer mode))))

(define-segment :lsp (window buffer active)
  (when (lsp-active-p buffer) (list (piece (icon :lsp "LSP") :good))))

(defun count-errors (buffer)
  "Errors, warnings and notes that the language server reported in BUFFER."
  (let ((overlays (lsp-function "BUFFER-DIAGNOSTIC-OVERLAYS")) (errors 0) (warnings 0) (notes 0))
    (when overlays
      (dolist (overlay (funcall overlays buffer))
        (let ((attribute (overlay-attribute overlay)))
          (cond ((not (symbolp attribute)) (incf errors))
                ((string= attribute "DIAGNOSTIC-ERROR-ATTRIBUTE") (incf errors))
                ((string= attribute "DIAGNOSTIC-WARNING-ATTRIBUTE") (incf warnings))
                (t (incf notes))))))
    (values errors warnings notes)))

(define-segment :errors (window buffer active)
  (multiple-value-bind (errors warnings notes) (count-errors buffer)
    (flet ((show (count name plain color)
             (when (plusp count)
               (piece (format nil "~A ~D " (icon name plain) count) color))))
      (cond ((plusp (+ errors warnings notes))
             (list (show errors :error "E" :bad)
                   (show warnings :warning "W" :warning)
                   (show notes :info "I" :accent)))
            ((lsp-active-p buffer) (list (piece (icon :good "ok") :good)))))))

(define-segment :encoding (window buffer active)
  (let* ((encoding (buffer-encoding buffer))
         (end (or (and encoding (encoding-end-of-line encoding)) :lf))
         (name (cond ((null encoding) "UTF-8")
                     ((typep encoding 'lem/buffer/encodings::internal-encoding)
                      (let ((format (lem/buffer/encodings::encoding-external-format encoding)))
                        (string-upcase (if (consp format) (first format) format))))
                     (t (string (type-of encoding)))))
         (end (if (member end '(:crlf :cr)) (string end) "LF")))
    (when (or (eq *encoding* t)
              (and *encoding* (not (and (string= name "UTF-8") (string= end "LF")))))
      (list (piece (format nil "~A ~A" end name) :muted)))))

(define-segment :mode (window buffer active)
  (let* ((name (mode-name (buffer-major-mode buffer)))
         (version (and (buffer-filename buffer)
                       (language-version name (buffer-directory buffer)))))
    (list (piece name :accent t)
          (when version (piece (format nil " ~A" version) :muted)))))

(define-segment :minor-modes (window buffer active)
  (let ((names (loop :for mode :in (append (buffer-minor-modes buffer) (lem-core::active-global-minor-modes))
                     :when (and (mode-name mode) (not (lem-core::mode-hide-from-modeline mode)))
                       :collect (mode-name mode))))
    (when names (list (piece (format nil "~{~A~^ ~}" names) :muted)))))

(define-segment :git (window buffer active)
  (let ((state (git-state (buffer-directory buffer)
                          (and (buffer-filename buffer)
                               (uiop:native-namestring (buffer-filename buffer))))))
    (when state
      (destructuring-bind (branch state) state
        (list (piece (format nil "~A~A" (icon :branch) (if *icons* " " ""))
                     (ecase state
                       (:clean :good) (:new :accent) (:changed :warning) (:conflict :bad)))
              (piece (if (< 28 (length branch))
                         (format nil "~A…" (subseq branch 0 27))
                         branch)
                     (ecase state
                       (:clean :good) (:new :accent) (:changed :warning) (:conflict :bad))))))))

;;; Computer

(define-segment :battery (window buffer active)
  (let ((state (and *battery* active (battery))))
    (when state
      (destructuring-bind (percent charging) state
        (list (piece (format nil "~A~D%"
                             (if *icons*
                                 (format nil "~A "
                                         (icon (cond (charging :charging)
                                                     ((< 85 percent) :battery-4)
                                                     ((< 60 percent) :battery-3)
                                                     ((< 35 percent) :battery-2)
                                                     ((< 10 percent) :battery-1)
                                                     (t :battery-0))))
                                 (if charging "+" ""))
                             percent)
                     (cond (charging :good) ((< percent 15) :bad) ((< percent 30) :warning)
                           (t :muted))))))))

(defun time-string ()
  (multiple-value-bind (second minute hour) (get-decoded-time)
    (declare (ignore second))
    (ecase *time-format*
      (:24h (format nil "~2,'0D:~2,'0D" hour minute))
      (:12h (format nil "~D:~2,'0D ~:[AM~;PM~]"
                    (1+ (mod (1- hour) 12)) minute (<= 12 hour))))))

(define-segment :time (window buffer active)
  (when (and *time-format* active) (list (piece (time-string) :text))))
