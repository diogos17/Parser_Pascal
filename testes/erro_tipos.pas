program errotipos;
var i, j : integer;
    r : real;
    s : string;
    b, c : boolean;
begin
  i := 1;
  r := i + 2.5;        { ok: integer promove-se a real }
  i := r;              { erro: real -> integer }
  s := 'ola' + 'x';    { ok }
  s := s - 'x';        { erro: - em strings }
  b := i < j;          { ok }
  c := b and (i > 0);  { ok }
  if i then            { erro: condicao nao e boolean }
    j := 1;
  i := 5 div 2.0;      { erro: div com real }
  j := k + 1           { erro: k nao declarada }
end.