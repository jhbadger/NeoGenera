(* A client of Buffer: puts 1, 2, 3 in and takes them out again.  With the fifo implementation it writes  1 2 3,
   with the stack implementation  3 2 1.  Oberon.Call BufferTest.Run ~ *)
MODULE BufferTest;
  IMPORT Buffer, Texts, Oberon;
  VAR W: Texts.Writer;

  PROCEDURE Run*;
    VAR i, x: INTEGER;
  BEGIN
    FOR i := 1 TO 3 DO IF Buffer.nonfull THEN Buffer.put(i) END END ;
    WHILE Buffer.nonempty DO Buffer.get(x); Texts.WriteInt(W, x, 2) END ;
    Texts.WriteLn(W); Texts.Append(Oberon.Log, W.buf)
  END Run;

BEGIN Texts.OpenWriter(W)
END BufferTest.
