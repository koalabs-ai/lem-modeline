(in-package :lem-modeline)

(defvar *left* '(:bar :file :position :selection)
  "Segments on the left, in order.")

(defvar *right* '(:lsp :encoding :mode :git :errors :battery :time)
  "Segments on the right, in order. :minor-modes is also available.")

(defvar *drop-order* '(:encoding :battery :time :minor-modes :selection :lsp :git :errors :mode :position)
  "Segments that a narrow window loses, the first one first.")

(defvar *icons* t
  "Icons. A terminal needs a Nerd Font for them; the window of Lem does not. NIL writes everything with plain characters.")

(defvar *bar* t
  "The colored bar at the left edge of the current window.")

(defvar *file-name-style* :project
  ":project shows the path from the project's folder; :name, only the name.")

(defvar *encoding* t
  "T always shows the encoding, :unusual only when it is not UTF-8 with LF, NIL never.")

(defvar *time-format* :24h
  ":24h, :12h or NIL for no clock.")

(defvar *battery* t
  "Show the battery, on Linux computers that have one.")

(defvar *git-interval* 10
  "Seconds before the branch and the state of a file are read again.")

(defvar *version-commands*
  '(("Python" "python3" "--version")
    ("JavaScript" "node" "--version")
    ("TypeScript" "node" "--version")
    ("Go" "go" "version")
    ("Rust" "rustc" "--version")
    ("Ruby" "ruby" "--version"))
  "Name of a major mode, and the command that writes the version of its language.
NIL shows no versions.")

(defvar *light-colors*
  '(:text "#1c1c1c" :muted "#4e4e4e" :accent "#0a469e" :good "#17572a"
    :warning "#6d4300" :bad "#9c1024" :special "#7a2a9e")
  "Colors over a light mode line.")

(defvar *dark-colors*
  '(:text "#eeeeee" :muted "#a8a8a8" :accent "#6cb6ff" :good "#98d982"
    :warning "#f0c05a" :bad "#ff8a8a" :special "#d7a6ff")
  "Colors over a dark mode line.")

(defparameter *mode-icons*
  '(("Python" . #xe73c) ("JavaScript" . #xe74e) ("TypeScript" . #xe628) ("Rust" . #xe7a8)
    ("Go" . #xe627) ("Markdown" . #xe73e) ("HTML" . #xe736) ("CSS" . #xe749) ("Org" . #xe633)
    ("C" . #xe61e) ("C++" . #xe61d) ("Java" . #xe738) ("Ruby" . #xe739) ("PHP" . #xe73d)
    ("Lua" . #xe620) ("SQL" . #xf1c0) ("Shell" . #xf489) ("Terminal" . #xf489)
    ("Directory" . #xf07b) ("Dirvish" . #xf07b)))

(defparameter *type-icons*
  '(("py" . #xe73c) ("js" . #xe74e) ("mjs" . #xe74e) ("ts" . #xe628) ("tsx" . #xe628)
    ("rs" . #xe7a8) ("go" . #xe627) ("md" . #xe73e) ("html" . #xe736) ("css" . #xe749)
    ("org" . #xe633) ("svelte" . #xe697) ("c" . #xe61e) ("h" . #xe61e) ("cpp" . #xe61d)
    ("java" . #xe738) ("rb" . #xe739) ("php" . #xe73d) ("lua" . #xe620) ("sql" . #xf1c0)
    ("sh" . #xf489) ("bash" . #xf489) ("el" . #xe779)
    ("toml" . #xe615) ("yaml" . #xe615) ("yml" . #xe615) ("conf" . #xe615) ("json" . #xe615)
    ("png" . #xf1c5) ("jpg" . #xf1c5) ("svg" . #xf1c5) ("txt" . #xf15c)))

(defparameter *icon-codes*
  '(:file #xf15b :lock #xf023 :modified #xf0c7 :branch #xf418 :error #xf06a :warning #xf071
    :info #xf05a :good #xf00c :lsp #xf135 :time #xf017 :charging #xf0e7
    :battery-4 #xf240 :battery-3 #xf241 :battery-2 #xf242 :battery-1 #xf243 :battery-0 #xf244))

(defun own-window-p ()
  "True in the window of Lem (SDL2), which draws with fonts of its own and not a Nerd Font."
  (string= (type-of (implementation)) "SDL2"))

(defun window-icon (code)
  "CODE for the window of Lem, which carries Font Awesome: those icons have the same
codes in a Nerd Font. The rest are the icons of languages, and the branch."
  (let ((code (cond ((<= #xf000 code #xf2e0) code)
                    ((= code (getf *icon-codes* :branch)) #xf126)
                    ((= code #xf489) #xf120)
                    (t #xf1c9))))
    (unless (lem/common/character/icon:icon-code-p code)
      (lem/common/character/icon:register-icon (format nil "lem-modeline-~36R" code) code
                                               :font "fontawesome.ttf"))
    code))

(defun icon (name &optional (plain ""))
  "The icon NAME, a keyword of *icon-codes* or a character code; PLAIN without icons."
  (let ((code (if (integerp name) name (getf *icon-codes* name))))
    (cond ((not (and *icons* code)) plain)
          ((own-window-p) (string (code-char (window-icon code))))
          (t (string (code-char code))))))

(defvar *attributes* (make-hash-table :test 'equal))

(defvar *light* nil "True while drawing over a light mode line.")

(defun light-line-p (window)
  "True if WINDOW's mode line is light. Lem picks its background, and does so by the current window."
  (let ((color (attribute-background-color
                (ensure-attribute (if (eq window (current-window)) 'modeline 'modeline-inactive)))))
    (and color (lem/common/color:light-color-p color))))

(defun color-attribute (color &key bold bar)
  "The attribute for COLOR, a key of *dark-colors* or a string such as \"#ff0000\"."
  (let* ((colors (if *light* *light-colors* *dark-colors*))
         (hex (if (stringp color) color (getf colors color (getf colors :text))))
         (key (list hex bold bar)))
    (or (gethash key *attributes*)
        (setf (gethash key *attributes*)
              (if bar
                  (make-attribute :foreground hex :background hex)
                  (make-attribute :foreground hex :bold bold))))))
