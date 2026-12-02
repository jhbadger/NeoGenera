(* The figures of chapter 23 together: two rectangles, a circle and a blinker, sent the messages of PIO.
   Oberon.Call FiguresDemo.Run ~ *)
MODULE FiguresDemo;
  IMPORT Figures, Rectangles, Circles, Blinkers, Texts, Oberon;
  VAR W: Texts.Writer;

  PROCEDURE Run*;
    VAR draw: Figures.DrawMsg; mark: Figures.MarkMsg; move: Figures.MoveMsg;
  BEGIN Figures.Clear;
    Rectangles.New(10, 20, 30, 40); Circles.New(5, 5, 7); Rectangles.New(0, 0, 4, 4); Blinkers.New(9, 9);
    Texts.WriteString(W, "draw:"); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf);
    Figures.Broadcast(draw);
    mark.on := TRUE; Texts.WriteString(W, "mark:"); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf);
    Figures.Broadcast(mark);
    move.dx := 100; move.dy := -1; Figures.Broadcast(move);
    Texts.WriteString(W, "moved, draw:"); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf);
    Figures.Broadcast(draw);
    Texts.WriteString(W, "blink:"); Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf);
    Blinkers.Blink(3)
  END Run;

BEGIN Texts.OpenWriter(W)
END FiguresDemo.
