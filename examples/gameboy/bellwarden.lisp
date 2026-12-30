;;;; bellwarden.lisp -- Bellwarden, a game of tactics with a story, for the Game Boy Color.
;;;;
;;;; Seven bells keep the Hush, a mist that takes voices, names and people, away from the vale of Orrin.  The Regent is having them melted
;;;; into one.  Wren, a ringer's apprentice, goes after hers with a hammer.  Thirteen battles, eleven friends, and two ends.
;;;;
;;;; Arrows move the cursor, A chooses, B goes back, START goes to the next friend who can still act, SELECT shows somebody's page.
;;;; The game saves itself at the start of every turn.
;;;;
;;;; Write the ROM with
;;;;   (load "examples/gameboy/bellwarden.lisp") (gb:write-rom "bellwarden.gbc")
;;;;
;;;; What to look at: places.lisp paints whole battlefields from letters and cuts them into tiles; tables.lisp has all the numbers;
;;;; story.lisp is everything that is said; FLOOD in engine.lisp finds where somebody can go, and FOE-TURN how the others think.
;;;; The code is more than fits beside its tables in 32 KB, so the Tool Kit puts about half of it in other banks, by itself.

(in-package :gb-user)

(defgame bellwarden :title "BELLWARDEN" :size 256 :color :only)

(defparameter *folder* "examples/gameboy/bellwarden/" "Where the other files are.")
(dolist (file '("art" "places" "figures" "faces" "tables" "music" "story" "engine"))
  (load (concatenate 'string *folder* file ".lisp")))
