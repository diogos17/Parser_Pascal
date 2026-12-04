program testmips;
var
  a, b, r : integer;
  ok : boolean;
begin
  write('a: ');
  read(a);
  write('b: ');
  read(b);

  writeln('--- aritmetica ---');
  r := a + b;  writeln('soma = ', r);
  r := a - b;  writeln('sub = ', r);
  r := a * b;  writeln('mul = ', r);
  r := a div b; writeln('div = ', r);
  r := a mod b; writeln('mod = ', r);
  r := -a;     writeln('neg = ', r);

  writeln('--- comparacoes ---');
  if a > b then writeln('a > b') else writeln('a <= b');
  if a = b then writeln('a = b') else writeln('a <> b');

  writeln('--- booleanos ---');
  ok := a > b;
  writeln('a > b: ', ok);
  ok := (a > 0) and (b > 0);
  writeln('ambos positivos: ', ok);
  ok := (a < 0) or (b < 0);
  writeln('algum negativo: ', ok);
  ok := not (a = b);
  writeln('a <> b: ', ok);
  writeln('direto: ', a < b);

  writeln('--- ciclo ---');
  r := a;
  while r > 0 do
  begin
    write(r, ' ');
    r := r - 1
  end;
  writeln;
  writeln('fim')
end.