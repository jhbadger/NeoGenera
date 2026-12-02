(* N. Wirth, "Programming in Oberon", chapter 22.4: the pattern for a command that takes its input by the conventions
   of PIO (a name, *, @ or an arrow follows the command).  It copies the input text to the log.  PIO writes
   Oberon.This.text; Oberon.This is a function, so the text is Oberon.This() and the reader starts at Oberon.pos.
     Oberon.Call ProgramPattern.SomeCommand MyFile.Text    copies a file
     Oberon.Call ProgramPattern.SomeCommand *              copies the marked text
     Oberon.Call ProgramPattern.SomeCommand @              copies from the selection on *)
MODULE ProgramPattern;
  IMPORT Texts, Oberon;
  VAR W: Texts.Writer; (*global writer*)

  PROCEDURE copy(VAR R: Texts.Reader);
    VAR ch: CHAR;
  BEGIN Texts.Read(R, ch);
    WHILE ~R.eot DO Texts.Write(W, ch); Texts.Read(R, ch) END
  END copy;

  PROCEDURE SomeCommand*;
    VAR R: Texts.Reader; (*local reader*) T: Texts.Text;
  BEGIN T := Oberon.This();
    IF T # NIL THEN
      Texts.OpenReader(R, T, Oberon.pos);
      copy(R); Texts.Append(Oberon.Log, W.buf)
    END
  END SomeCommand;

BEGIN Texts.OpenWriter(W)
END ProgramPattern.
