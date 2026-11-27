program teste_op_while;
var i, acc, q, r : integer;
begin
  i := 0;
  acc := 1;
  while i < 4 do
  begin
    i := i + 1;
    acc := acc * i
  end;
  q := acc div 5;
  r := acc mod 5
end.