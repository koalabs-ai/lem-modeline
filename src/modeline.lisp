(in-package :lem-modeline)

;;; A mode line of Lem is a fixed list of elements with one color each, and the
;;; elements do not know about each other. Here the first element works out the
;;; whole line, so that a narrow window can lose segments, and each SLOT after it
;;; draws one piece.

(defparameter *slots* 120)

(defun segment-pieces (name window active)
  (let ((function (gethash name *segments*)))
    (if function
        (handler-case (remove nil (funcall function window (window-buffer window) active))
          ;; an error while drawing would leave Lem without a screen
          (error () (list (piece (format nil "~(~A~)?" name) :bad))))
        (list (piece (format nil "~(~A~)?" name) :bad)))))

(defun pieces-width (pieces)
  (reduce #'+ pieces :key (lambda (piece) (string-width (first piece)))))

(defun line-width (segments)
  "Width of SEGMENTS, a list of (NAME . PIECES), with a space on both sides of each."
  (loop :for (name . pieces) :in segments
        :when pieces
          :sum (+ (pieces-width pieces) (if (eq name :bar) 0 2))))

(defun shorten-file (segments excess)
  "Take EXCESS columns from the :file of SEGMENTS: first folders, then the name."
  (let* ((pieces (rest (assoc :file segments)))
         (folders (find-if (lambda (piece) (eq :muted (second piece))) pieces))
         (name (first (last pieces))))
    (when folders
      (let ((width (string-width (first folders))))
        (setf (first folders) (shorten-folders (first folders)))
        (decf excess (- width (string-width (first folders)))))
      (when (plusp excess)
        (decf excess (string-width (first folders)))
        (setf (first folders) "")))
    (when (and name (plusp excess))
      (let ((keep (max 8 (- (length (first name)) excess 1))))
        (when (< keep (length (first name)))
          (setf (first name) (format nil "~A…" (subseq (first name) 0 keep))))))))

(defun fit (left right width)
  "LEFT and RIGHT without the segments that do not fit in WIDTH."
  (flet ((excess () (- (+ (line-width left) (line-width right)) width)))
    (when (plusp (excess))
      (let* ((file (rest (assoc :file left)))
             (folders (find-if (lambda (piece) (eq :muted (second piece))) file)))
        (when folders (setf (first folders) (shorten-folders (first folders))))))
    (dolist (name *drop-order*)
      (unless (plusp (excess)) (return))
      (setf left (remove name left :key #'first)
            right (remove name right :key #'first)))
    (when (plusp (excess)) (shorten-file left (excess)))
    (values left right)))

(defun finished-pieces (segments active alignment)
  "The (TEXT ATTRIBUTE ALIGNMENT) of SEGMENTS, from left to right."
  (loop :for (name . pieces) :in segments
        :when pieces
          :append (flet ((space () (list " " (color-attribute :text) alignment)))
                    (append
                     (unless (eq name :bar) (list (space)))
                     (loop :for (text color bold) :in pieces
                           :collect (list text
                                          (case color
                                            (:bar (color-attribute :accent :bar t))
                                            (:no-bar (color-attribute :muted))
                                            (t (color-attribute (if active color :muted)
                                                                :bold (and bold active))))
                                          alignment))
                     (unless (eq name :bar) (list (space)))))))

(defun runs (text)
  "TEXT cut where Lem would cut it: ASCII together, any other character alone."
  (loop :with start := 0
        :for end := (when (< start (length text))
                      (if (< (char-code (char text start)) 128)
                          (or (position-if (lambda (char) (<= 128 (char-code char))) text :start start)
                              (length text))
                          (1+ start)))
        :while end
        :collect (subseq text start end)
        :do (setf start end)))

(defun from-the-edge (pieces)
  "PIECES in the order of the right side. Lem also cuts each text at its icons and
draws the parts backwards, so they go in already cut."
  (reverse (loop :for (text . rest) :in pieces
                 :append (loop :for run :in (runs text) :collect (cons run rest)))))

(defun status-width (window)
  "Columns that Lem and other packages add after ours, for example to say that a macro is recorded."
  (loop :for item :in (append (buffer-value (window-buffer window) 'lem-core::modeline-status-list)
                              lem-core::*modeline-status-list*)
        :sum (or (ignore-errors
                  (string-width (princ-to-string (convert-modeline-element
                                                  (if (consp item) (first item) item) window))))
                 0)))

(defvar *last-window* nil)

(defun active-p (window)
  "True for the current window, and for the one you were in while a prompt is open."
  (let ((current (current-window)))
    (when (or (null *last-window*) (deleted-window-p *last-window*)
              (member current (window-list)))
      (setf *last-window* current))
    (eq window *last-window*)))

(defun compose (window)
  "Everything WINDOW's mode line shows. The right side comes from the edge inwards, as Lem draws it."
  (let ((active (active-p window)) (*light* (light-line-p window)))
    (flet ((segments (names)
             (loop :for name :in names :collect (cons name (segment-pieces name window active)))))
      (multiple-value-bind (left right)
          (fit (segments *left*) (segments *right*) (- (window-width window) (status-width window)))
        (append (finished-pieces left active :left)
                (from-the-edge (finished-pieces right active :right)))))))

(defvar *line* '() "Pieces of the line being drawn that are still to be drawn.")

(defun first-slot (window)
  (start-clock)
  (setf *line* (compose window))
  (next-slot window))

(defun next-slot (window)
  (declare (ignore window))
  (let ((piece (pop *line*)))
    (if piece (values-list piece) (values "" nil :left))))

(defparameter *format* (cons 'first-slot (make-list (1- *slots*) :initial-element 'next-slot)))

;;; The clock

(defvar *clock* nil)

(defun start-clock ()
  "Draw again when the minute changes, which also refreshes the battery and git."
  (unless *clock*
    (setf *clock* (make-timer (lambda ()
                                (setf *clock* nil)
                                (when (enabled-p) (redraw-display)))
                              :name "lem-modeline"))
    (start-timer *clock* (* 1000 (- 60 (nth-value 0 (get-decoded-time)))))))

;;; On and off

(defvar *previous-format* nil)

(defun enabled-p ()
  (eq *format* (variable-value 'modeline-format :global)))

(defun file-saved (buffer)
  (when (buffer-filename buffer)
    (forget (git-key (buffer-directory buffer) (uiop:native-namestring (buffer-filename buffer))))))

(defun enable ()
  "Use this mode line in every window."
  (unless (enabled-p)
    (setf *previous-format* (variable-value 'modeline-format :global)
          (variable-value 'modeline-format :global) *format*)
    (add-hook (variable-value 'after-save-hook :global) 'file-saved)))

(defun disable ()
  "Go back to the mode line that was there before."
  (when (enabled-p)
    (setf (variable-value 'modeline-format :global) *previous-format*)
    (remove-hook (variable-value 'after-save-hook :global) 'file-saved)))

(define-command lem-modeline-mode () ()
  "Turn the mode line of lem-modeline on or off."
  (if (enabled-p) (disable) (enable))
  (message "lem-modeline is ~:[off~;on~]" (enabled-p)))
