(* N. Wirth, "Programming in Oberon", chapter 22: files and riders, and texts.  Run writes the squares 1..10 to a file
   with a rider, reads them back, writes a text file with a Texts.Writer, and reads that with a Texts.Scanner.
   Oberon.Call FileDemo.Run ~ *)
MODULE FileDemo;
  IMPORT Files, Texts, Oberon;
  VAR W: Texts.Writer;

  PROCEDURE Run*;
    VAR f: Files.File; r: Files.Rider; i, x, sum: INTEGER; ch: CHAR; T: Texts.Text; S: Texts.Scanner; name: ARRAY 32 OF CHAR;
      real: REAL;
  BEGIN
    f := Files.New("Squares.Data"); Files.Set(r, f, 0);
    FOR i := 1 TO 10 DO Files.WriteInt(r, i*i) END ;
    Files.WriteReal(r, 2.5); Files.WriteString(r, "end");
    Files.Register(f);
    f := Files.Old("Squares.Data"); Files.Set(r, f, 0); sum := 0;
    Files.ReadInt(r, x);
    WHILE ~r.eof & (Files.Pos(r) <= 40) DO sum := sum + x; Files.ReadInt(r, x) END ;
    Texts.WriteString(W, "sum of squares "); Texts.WriteInt(W, sum, 1); Texts.WriteString(W, ", length "); Texts.WriteInt(W, Files.Length(f), 1);
    Files.Set(r, f, 40); Files.ReadReal(r, real); Files.ReadString(r, name);
    Texts.WriteString(W, ", "); Texts.WriteRealFix(W, real, 1, 1); Texts.WriteString(W, " "); Texts.WriteString(W, name); Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf);
    (*a text built in a buffer, appended to a text, and scanned*)
    NEW(T); Texts.Open(T, "nonexistent.text");
    Texts.WriteString(W, "Squares "); Texts.WriteInt(W, 49, 1); Texts.WriteString(W, " -3 2.5E2 0FFH"); Texts.WriteLn(W);
    Texts.Append(T, W.buf);
    Texts.OpenScanner(S, T, 0); Texts.Scan(S);
    Texts.WriteString(W, "scanned: name "); Texts.WriteString(W, S.s);
    Texts.Scan(S); Texts.WriteString(W, ", int "); Texts.WriteInt(W, S.i, 1);
    Texts.Scan(S); Texts.WriteString(W, ", int "); Texts.WriteInt(W, S.i, 1);
    Texts.Scan(S); Texts.WriteString(W, ", real "); Texts.WriteReal(W, S.x, 12);
    Texts.Scan(S); Texts.WriteString(W, ", hex "); Texts.WriteInt(W, S.i, 1);
    Texts.Scan(S); Texts.WriteString(W, ", class "); Texts.WriteInt(W, S.class, 1); Texts.WriteLn(W);
    Texts.Append(Oberon.Log, W.buf)
  END Run;

BEGIN Texts.OpenWriter(W)
END FileDemo.
