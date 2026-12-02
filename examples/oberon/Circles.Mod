(* N. Wirth, "Programming in Oberon", chapter 23.4: circles, whose handler uses the CASE statement on the message's
   type, the second form PIO shows.  In an arm the message has the type of its label. *)
MODULE Circles;
  IMPORT Figures, Texts, Oberon;
  TYPE Circle* = POINTER TO CircleDesc;
    CircleDesc = RECORD (Figures.FigureDesc) radius: INTEGER END ;
  VAR W: Texts.Writer;

  PROCEDURE Handle(f: Figures.Figure; VAR msg: Figures.Message);
    VAR c: Circle;
  BEGIN c := f(Circle);
    CASE msg OF
      Figures.DrawMsg:
        Texts.WriteString(W, "  circle at"); Texts.WriteInt(W, c.x, 4); Texts.WriteInt(W, c.y, 4);
        Texts.WriteString(W, " radius"); Texts.WriteInt(W, c.radius, 3); Texts.WriteLn(W) |
      Figures.MarkMsg:
        Texts.WriteString(W, "  circle marked: ");
        IF msg.on THEN Texts.WriteString(W, "on") ELSE Texts.WriteString(W, "off") END ;
        Texts.WriteLn(W) |
      Figures.MoveMsg: INC(c.x, msg.dx); INC(c.y, msg.dy)
    ELSE (*other messages are ignored*)
    END ;
    Texts.Append(Oberon.Log, W.buf)
  END Handle;

  PROCEDURE New*(x, y, radius: INTEGER);
    VAR c: Circle;
  BEGIN NEW(c); c.x := x; c.y := y; c.w := 2*radius; c.h := 2*radius; c.radius := radius; c.handle := Handle;
    Figures.Add(c)
  END New;

BEGIN Texts.OpenWriter(W)
END Circles.
