program testreais;
var
  x, y, z : real;
  i : integer;
  ok : boolean;
begin
  x := 2.5;
  i := 4;
  y := x * i;
  writeln('y = ', y);
  z := i / 8;
  writeln('z = ', z);
  z := -x;
  writeln('z = ', z);
  x := i;
  writeln('x = ', x);
  y := i + 1;
  writeln('y = ', y);
  if x < y then writeln('x < y') else writeln('x >= y');
  if y > 4 then writeln('y > 4');
  if x = 4 then writeln('x = 4');
  ok := (x <= y) and (y <> 5.0);
  writeln('ok = ', ok);
  ok := (x >= 4.0) or (y < 0);
  writeln('ok = ', ok)
end.