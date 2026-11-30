program testewhile;
var 
  i, soma : integer;
  str : string;
  bool : boolean;
begin
  i := 1;
  soma := 0;
  bool := i <= 4;
  ReAd(i, str);
  Write('ola', bool, 1+3);
  while bool do
  begin
    if i mod 2 = 0 then
      soma := soma + i;
    i := i + 1;
    bool := i<=4;
  end
end.