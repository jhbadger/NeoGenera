{ -*- Mode: PASCAL; Dialect: VS -*- }
{ Objects in Pascal: %include clos adds classes, generic functions and methods, compiled into CLOS. }
%include clos
PROGRAM shapes;

TYPE
  shape = CLASS
    name : string := 'shape'
  END;
  circle = CLASS (shape)
    r : real := 1.0
  END;
  rect = CLASS (shape)
    w, h : real
  END;
  square = CLASS (rect) END;

GENERIC FUNCTION area (s : shape) : real;
GENERIC PROCEDURE describe (s : shape);
GENERIC FUNCTION meet (a, b : shape) : string;       { chosen by both arguments }

METHOD FUNCTION area (c : circle) : real;
BEGIN area := 3.14159265 * c.r * c.r END;

METHOD FUNCTION area (r : rect) : real;
BEGIN area := r.w * r.h END;

METHOD PROCEDURE describe (s : shape);
BEGIN writeln(s.name:8, classname(s):8, '  area ', area(s):7:3) END;

METHOD PROCEDURE describe (s : square); AROUND;
BEGIN
  IF s.w <> s.h THEN write('(not really square) ');
  inherited
END;

METHOD FUNCTION meet (a, b : shape) : string;  BEGIN meet := 'pass by' END;
METHOD FUNCTION meet (a : circle; b : rect) : string;  BEGIN meet := 'rolls off' END;
METHOD FUNCTION meet (a, b : rect) : string;  BEGIN meet := 'stack up' END;

VAR
  all : ARRAY [1..4] OF shape;
  i : integer;
  wheel : circle;
  door, tile : rect;
  sq : square;
BEGIN
  wheel := new(circle); wheel.name := 'wheel'; wheel.r := 0.5;
  door := new(rect);
  WITH door DO BEGIN name := 'door'; w := 0.9; h := 2.0 END;
  tile := new(square);
  WITH tile DO BEGIN name := 'tile'; w := 0.3; h := 0.3 END;
  all[1] := wheel; all[2] := door; all[3] := tile; all[4] := new(circle);
  all[4].name := 'coin';
  FOR i := 1 TO 4 DO describe(all[i]);
  writeln('a wheel meeting a door ', meet(wheel, door), '; a door meeting a tile they ', meet(door, tile));
  sq := all[3] AS square;              { a conversion to a subclass, checked when it runs }
  sq.w := 0.4;
  describe(sq)
END.
