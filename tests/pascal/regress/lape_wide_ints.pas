{$mode lape}
// Lape computes + - * of integers in 64 bits. The expected text is Lape's own.
function Kind(x: Int32): string; overload; begin Result := 'Int32'; end;
function Kind(x: Int64): string; overload; begin Result := 'Int64'; end;
function Twice(x: Int32): Int32; begin Result := x * 2; end;

// SciMark: the product went negative before it became a Double
function NumFlops(N, nz, num_iterations: Int32): Double;
var actual_nz: Int32;
begin
  actual_nz := (nz div N) * N;
  Result := actual_nz * 2 * num_iterations;
end;

var
  a, b, c, i: Int32;
  u, v: UInt32;
  q: Int64;
  d: Double;
  arr: array of Int32;
  st: array[1..5] of Int32;
  s: string;
const
  K = 100000 * 100000;
begin
  WriteLn(NumFlops(1000, 5000, 262144));
  a := 100000; b := 100000; c := 3; u := 4000000000; v := 4000000000;
  q := a * b; WriteLn(q);
  d := a * b; WriteLn(d);
  WriteLn(a * b, ' ', a * b * 2.0, ' ', a * b div 1000, ' ', a * b mod 7);
  WriteLn(a * b > 0, ' ', Sqrt(a * b), ' ', Kind(a * b), ' ', Kind(a));
  WriteLn(u + v, ' ', u * v, ' ', c - u);
  // what is kept in 32 bits is cut as before
  a := a * b; WriteLn(a);
  WriteLn(Twice(c + 1), ' ', K, ' ', High(Int32) + 1);
  SetLength(arr, 5);
  arr[c + 1] := c + 4;
  st[c + 1] := arr[c + 1] * c;
  WriteLn(arr[4], ' ', st[4]);
  s := 'abcdef'; WriteLn(s[c + 1]);
  for i := c - 1 to c + 1 do Write(i, ' ');
  for i := c + 1 downto c - 1 do Write(i, ' ');
  WriteLn();
  c += 2000000000; WriteLn(c); WriteLn(c + c);
  WriteLn(Abs(c - 5 - c - c), ' ', (a + b) shr 1, ' ', -c * 2, ' ', c * c);
end.
