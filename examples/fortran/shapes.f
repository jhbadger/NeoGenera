C -*- Mode: FORTRAN; Package: FTN-USER -*-
C     Objects in FORTRAN: INCLUDE 'CLOS' adds types, generic functions
C     and methods, compiled into CLOS.
      INCLUDE 'CLOS'
      PROGRAM SHAPES
      CLASS(SHAPE) ALL(4)
      CLASS(CIRCLE) WHEEL
      CLASS(RECT) DOOR, TILE
      INTEGER I
      WHEEL = NEW(CIRCLE)
      WHEEL%NAME = 'wheel'
      WHEEL%R = 0.5
      DOOR = NEW(RECT)
      CALL SETUP(DOOR, 'door', 0.9, 2.0)
      TILE = NEW(SQUARE)
      CALL SETUP(TILE, 'tile', 0.3, 0.3)
      ALL(1) = WHEEL
      ALL(2) = DOOR
      ALL(3) = TILE
      ALL(4) = NEW(CIRCLE)
      ALL(4)%NAME = 'coin'
      DO 10 I = 1, 4
         CALL DESCR(ALL(I))
   10 CONTINUE
      PRINT *, 'a wheel meeting a door ', MEET(WHEEL, DOOR)
      PRINT *, 'a door meeting a tile ', MEET(DOOR, TILE)
C     A conversion to a subtype is checked when the program runs
      TILE = ALL(3)
      TILE%W = 0.4
      CALL DESCR(TILE)
      END

      SUBROUTINE SETUP(X, NAME, W, H)
      CLASS(RECT) X
      CHARACTER*(*) NAME
      X%NAME = NAME
      X%W = W
      X%H = H
      END

      TYPE SHAPE
        CHARACTER*8 NAME /'shape'/
      END TYPE

      TYPE, EXTENDS(SHAPE) :: CIRCLE
        REAL R /1.0/
      END TYPE

      TYPE, EXTENDS(SHAPE) :: RECT
        REAL W, H
      END TYPE

      TYPE, EXTENDS(RECT) :: SQUARE
      END TYPE

      GENERIC REAL FUNCTION AREA(S)
      CLASS(SHAPE) S
      END

      GENERIC SUBROUTINE DESCR(S)
      CLASS(SHAPE) S
      END

C     Chosen by the types of both arguments
      GENERIC CHARACTER*9 FUNCTION MEET(A, B)
      CLASS(SHAPE) A, B
      END

      METHOD REAL FUNCTION AREA(C)
      CLASS(CIRCLE) C
      AREA = 3.14159265 * C%R**2
      END

      METHOD REAL FUNCTION AREA(R)
      CLASS(RECT) R
      AREA = R%W * R%H
      END

      METHOD SUBROUTINE DESCR(S)
      CLASS(SHAPE) S
      WRITE (*, 20) S%NAME, CLASSNAME(S), AREA(S)
   20 FORMAT (1X, A8, A8, '  area ', F7.3)
      END

      METHOD(AROUND) SUBROUTINE DESCR(S)
      CLASS(SQUARE) S
      IF (S%W .NE. S%H) PRINT *, '(not really square)'
      CALL NEXTMETHOD
      END

      METHOD CHARACTER*9 FUNCTION MEET(A, B)
      CLASS(SHAPE) A, B
      MEET = 'passes by'
      END

      METHOD CHARACTER*9 FUNCTION MEET(A, B)
      CLASS(CIRCLE) A
      CLASS(RECT) B
      MEET = 'rolls off'
      END

      METHOD CHARACTER*9 FUNCTION MEET(A, B)
      CLASS(RECT) A, B
      MEET = 'stacks up'
      END
