program testeif;
var a, b, x : integer;
begin
  a := 5;
  b := 3;
  if a > b then
    x := 1
  else
    x := 2;
  if (a > 0) and (b > 0) then
    x := x + 10;
  if not (a = b) or false then
    x := 0
end.