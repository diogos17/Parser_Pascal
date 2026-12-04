program teste_completo;
var
  a, b, c : real;
  i, soma : integer;
  ok : boolean;
begin
  a := 3.5;
  b := 1.25;
  c := a + b;
  writeln(c);

  c := a - b;
  writeln(c);

  c := a * b;
  writeln(c);

  c := a / 2.0;
  writeln(c);

  i := 1;
  soma := 0;
  while i <= 4 do
  begin
    soma := soma + i;
    i := i + 1
  end;
  writeln(soma);

  ok := soma = 10;
  if ok then
    writeln('OK')
  else
    writeln('ERRO')
end.