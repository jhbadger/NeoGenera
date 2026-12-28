;;;; fittingroom.lisp -- The Fitting Room, a paper doll for the Game Boy Color, after the Fitting Room of RetroUI.
;;;;
;;;; There are 171 things to wear, dyes for all of them, sums that say how stylish it is, and fourteen people who want her somewhere.
;;;; LEFT and RIGHT go through the headings, UP and DOWN through the list; A puts a thing on or takes it off; B turns her round; SELECT
;;;; opens the dye pot for what she has on; START has the menu.  The game saves itself.
;;;;
;;;; Write the ROM with
;;;;   (load "examples/gameboy/fittingroom.lisp") (gb:write-rom "fittingroom.gbc")
;;;;
;;;; What to look at: art.lisp draws everything with Lisp functions while the game is built, and DRESS in engine.lisp puts her together out
;;;; of up to eight layers of tiles and 40 sprites, in the second bank of video memory.

(in-package :gb-user)

(defgame fittingroom :title "FITTING ROOM" :size 128 :color :only)

(defparameter *folder* "examples/gameboy/fittingroom/" "Where the other files are.")
(dolist (file '("wardrobe" "art" "scenes" "people" "music" "engine"))
  (load (concatenate 'string *folder* file ".lisp")))
