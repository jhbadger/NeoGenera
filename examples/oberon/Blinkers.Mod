(* N. Wirth, "Programming in Oberon", chapter 23.4: a module added later, with a new message BlinkMsg.  The figures
   of the other modules know nothing of it, and a broadcast of it falls through their handlers without effect. *)
MODULE Blinkers;
  IMPORT Figures, Texts, Oberon;
  TYPE Blinker* = POINTER TO BlinkerDesc;
    BlinkerDesc = RECORD (Figures.FigureDesc) rhythm: INTEGER END ;
    BlinkMsg* = RECORD (Figures.Message) rhythm*: INTEGER END ;
  VAR W: Texts.Writer;

  PROCEDURE Handle(f: Figures.Figure; VAR msg: Figures.Message);
    VAR b: Blinker;
  BEGIN b := f(Blinker);
    IF msg IS BlinkMsg THEN b.rhythm := msg(BlinkMsg).rhythm;
      Texts.WriteString(W, "  blinker blinks with rhythm"); Texts.WriteInt(W, b.rhythm, 3); Texts.WriteLn(W)
    ELSIF msg IS Figures.DrawMsg THEN
      Texts.WriteString(W, "  blinker at"); Texts.WriteInt(W, b.x, 4); Texts.WriteInt(W, b.y, 4); Texts.WriteLn(W)
    END ;
    Texts.Append(Oberon.Log, W.buf)
  END Handle;

  PROCEDURE New*(x, y: INTEGER);
    VAR b: Blinker;
  BEGIN NEW(b); b.x := x; b.y := y; b.w := 1; b.h := 1; b.handle := Handle;
    Figures.Add(b)
  END New;

  PROCEDURE Blink*(rhythm: INTEGER);
    VAR msg: BlinkMsg;
  BEGIN msg.rhythm := rhythm; Figures.Broadcast(msg)
  END Blink;

BEGIN Texts.OpenWriter(W)
END Blinkers.
