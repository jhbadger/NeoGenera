;;; The Game Boy Tool Kit: a small typed Lisp that compiles to Game Boy cartridges -- examples/gameboy/bricks.lisp made into a ROM.
;;; expect: bricks.gb
;; Loading the game defines it; WRITE-ROM compiles it and writes a file that any Game Boy emulator plays.
(load "examples/gameboy/bricks.lisp")
(defvar *rom* (gb:write-rom "build/examples/bricks.gb"))

;; The machine code of one of its routines.
(gb:rom-listing *rom* 'move-paddle)

;; A game can be a few lines.
(in-package :gb-user)
(defgame hello)
(defroutine main () (print-at 3 8 "Hello, world!"))
(print (build-rom))
(terpri)
