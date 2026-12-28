;;;; lanterntide.lisp -- Lantern Tide, a pick-your-path story with changes of shape, for the Game Boy Color.
;;;;
;;;; Every witch on the island of Gullhithe has a lantern that burns in the color of her craft.  Fen Tallow's has never lit, and tonight the
;;;; sea has gone out and not come back.  There are 21 endings and ten shapes to be, and the album on the title page remembers them.
;;;;
;;;; UP and DOWN choose, A goes on, B reads the page before a choice again, START has a small menu.  The game saves itself.
;;;;
;;;; Write the ROM with
;;;;   (load "examples/gameboy/lanterntide.lisp") (gb:write-rom "lanterntide.gbc")
;;;;
;;;; What to look at: the whole story is one list in story.lisp, which is checked while the game is built, so that no path leads nowhere;
;;;; art.lisp has a pen and a function that finds seven palettes for a picture; CHANGE-SHAPE in engine.lisp turns Fen into something else.

(in-package :gb-user)

(defgame lanterntide :title "LANTERN TIDE" :size 128 :color :only)

(defparameter *folder* "examples/gameboy/lanterntide/" "Where the other files are.")
(dolist (file '("art" "figures" "scenes" "story" "music" "engine"))
  (load (concatenate 'string *folder* file ".lisp")))
