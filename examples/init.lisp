;;;; An example of ~/.config/lem/init.lisp with lem-modeline.
;;;; Copy what you like: everything after the installation is optional.

(in-package :lem-user)

;;; Install: use ONE of these two.

;; Lem 2.3.0, after: git clone https://github.com/koalabs-ai/lem-modeline ~/.config/lem/lem-modeline
(asdf:load-asd (merge-pathnames "lem-modeline/lem-modeline.asd" (lem-home)))
(asdf:load-system :lem-modeline)

;; The development version of Lem downloads it by itself:
;; (lem-extension-manager:lem-use-package "lem-modeline"
;;   :source (:type :git :url "https://github.com/koalabs-ai/lem-modeline"))

(lem-modeline:enable)

;;; What it shows

;; (setf lem-modeline:*icons* nil)            ; the terminal has no Nerd Font
;; (setf lem-modeline:*file-name-style* :name)
;; (setf lem-modeline:*encoding* :unusual)    ; only when it is not UTF-8 with LF
;; (setf lem-modeline:*time-format* :12h)
;; (setf lem-modeline:*right* '(:errors :mode :git))

;;; A segment of your own

(lem-modeline:define-segment :words (window buffer active)
  (when (and active (string= "Markdown" (mode-name (buffer-major-mode buffer))))
    (list (lem-modeline:piece
           (format nil "~D words"
                   (length (ppcre:all-matches-as-strings "\\w+" (buffer-text buffer))))
           :muted))))

(setf lem-modeline:*right* (cons :words lem-modeline:*right*))

;;; Colors: the bar itself belongs to the theme of Lem

;; (set-attribute 'modeline :background "#b7c7ff" :foreground "#151515")
;; (set-attribute 'modeline-inactive :background "#dbdbdb" :foreground "#5b6270")
