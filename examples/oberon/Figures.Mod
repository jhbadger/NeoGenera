(* N. Wirth, "Programming in Oberon", chapter 23: the base module of the figures editor.  An object is a pointer to a
   record with a procedure field called handle (its handler); an operation is a message, a record that extends Message,
   and the handler tells the messages apart by type tests.  Broadcast sends a message to every figure.  Rectangles.Mod,
   Circles.Mod and Blinkers.Mod add figures from other modules, and FiguresDemo.Mod puts it together. *)
MODULE Figures;
  TYPE Figure* = POINTER TO FigureDesc;
    Message* = RECORD END ;
    Handler* = PROCEDURE (f: Figure; VAR msg: Message);
    FigureDesc* = RECORD
      x*, y*, w*, h*: INTEGER; (*coordinates, width and height of object*)
      handle*: Handler;
      next: Figure (*next in list of figures*)
    END ;
    DrawMsg* = RECORD (Message) END ;
    MarkMsg* = RECORD (Message) on*: BOOLEAN END ;
    MoveMsg* = RECORD (Message) dx*, dy*: INTEGER END ;
  VAR root: Figure; (*the list of all figures*)

  PROCEDURE Add*(f: Figure);
  BEGIN f.next := root; root := f
  END Add;

  PROCEDURE Clear*;
  BEGIN root := NIL
  END Clear;

  PROCEDURE Broadcast*(VAR msg: Message);
    VAR f: Figure;
  BEGIN f := root; (*root is a global variable in the base module*)
    WHILE f # NIL DO f.handle(f, msg); f := f.next END
  END Broadcast;

BEGIN root := NIL
END Figures.
