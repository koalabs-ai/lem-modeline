#-sbcl (error "lem-modeline needs SBCL")

(uiop:define-package :lem-modeline
  (:use :cl :lem)
  (:documentation "A mode line with icons, project, git branch, errors, versions, battery and clock.")
  (:export
   ;; options
   #:*left* #:*right* #:*drop-order* #:*icons* #:*bar* #:*file-name-style*
   #:*encoding* #:*time-format* #:*battery* #:*version-commands* #:*git-interval*
   #:*light-colors* #:*dark-colors*
   ;; new segments
   #:define-segment #:piece #:icon
   ;; commands
   #:lem-modeline-mode #:enable #:disable))
