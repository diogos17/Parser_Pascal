program testewhile;
var i, soma : integer;
begin
  i := 1;
  soma := 0;
  while i <= 4 do
  begin
    if i mod 2 = 0 then
      soma := soma + i;
    i := i + 1
  end
end.