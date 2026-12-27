// A difference of LongWords, and a LongWord with a signed number, can be negative
program longword_arith; {$mode objfpc}
var n, m: LongWord; i, k: Integer; runs: Integer;
procedure S(const x: Int64); begin Write(x, ' '); end;
begin
  n := 0; m := 5; k := -1;
  S(n-1); S(n-m); S(m-n); S(n+k); S(k+n); S(m*k); S(k-n); WriteLn;
  m := $FFFFFFFF;
  S(-m); S(m*k); S(m div k); S(m xor k); S(m and k); S(m or k); S(not m); S(not n); WriteLn;
  WriteLn(n-1 < 0, ' ', n > k, ' ', n < k, ' ', n-1 = k, ' ', m = k);
  runs := 0;
  for i := 0 to n - 1 do Inc(runs);
  for i := n - 1 downto 0 do Inc(runs);
  WriteLn(runs);
  n := n - 1; WriteLn(n);
end.
