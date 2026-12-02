(* N. Wirth, "Programming in Oberon", chapter 23.4: rectangles, a figure type in a module of its own, with its
   handler, written as the if-elsif cascade.  (PIO moves with msg(MoveMsg).x; the fields are dx and dy.) *)
MODULE Rectangles;
  IMPORT Figures, Texts, Oberon;
  TYPE Rectangle* = POINTER TO RectangleDesc;
    RectangleDesc = RECORD (Figures.FigureDesc) lw: INTEGER END ;
  VAR W: Texts.Writer;

  PROCEDURE Handle(f: Figures.Figure; VAR msg: Figures.Message);
    VAR r: Rectangle;
  BEGIN r := f(Rectangle);
    IF msg IS Figures.DrawMsg THEN (*draw rectangle r*)
      Texts.WriteString(W, "  rectangle at"); Texts.WriteInt(W, r.x, 4); Texts.WriteInt(W, r.y, 4);
      Texts.WriteString(W, " size"); Texts.WriteInt(W, r.w, 3); Texts.WriteInt(W, r.h, 3); Texts.WriteLn(W)
    ELSIF msg IS Figures.MarkMsg THEN
      Texts.WriteString(W, "  rectangle marked: ");
      IF msg(Figures.MarkMsg).on THEN Texts.WriteString(W, "on") ELSE Texts.WriteString(W, "off") END ;
      Texts.WriteLn(W)
    ELSIF msg IS Figures.MoveMsg THEN
      INC(r.x, msg(Figures.MoveMsg).dx); INC(r.y, msg(Figures.MoveMsg).dy)
    END ;
    Texts.Append(Oberon.Log, W.buf)
  END Handle;

  PROCEDURE New*(x, y, w, h: INTEGER);
    VAR r: Rectangle;
  BEGIN NEW(r); r.x := x; r.y := y; r.w := w; r.h := h; r.lw := 1; r.handle := Handle;
    Figures.Add(r)
  END New;

BEGIN Texts.OpenWriter(W)
END Rectangles.
