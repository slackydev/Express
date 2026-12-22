{ A store through a pointer that leads into the function's own frame, to
  variables next to the one it was made from. The JIT has those in registers,
  and has to find out that they changed. Goes by how Express lays out a frame:
  one after the other, 8 bytes each. Each loop has a `case`: that is where the
  JIT checks the address of a store. }
program jit_own_frame;
{$jit max}
type
  PInt64 = ^Int64; PInt32 = ^Int32; PByte = ^Byte; PDouble = ^Double; PSingle = ^Single;

// b and c are what the loop is about, a is only there to be pointed at
function Ints(n, step: Int64): Int64;
var a, b, c, pad, i: Int64; p: PByte;
begin
  a := 1; b := 2; c := 3; pad := 0; i := 0;
  p := PByte(@a);
  while i < n do
  begin
    b := b + i;
    c := c + b * 2;
    case i and 3 of
      0: b := b + 1;
      1: c := c + 2;
      2: b := b - 3;
      3: c := c + b;
    end;
    PInt64(p + step)^ := i * 100;
    b := b + 1;
    c := c + b;
    i := i + 1;
  end;
  Result := a * 1000000 + b * 1000 + c;
end;

// less than a whole variable, and a part of two
function Parts(n, step: Int64): Int64;
var a, b, c, pad, i: Int64; p: PByte;
begin
  a := 1; b := 2; c := 3; pad := 0; i := 0;
  p := PByte(@a);
  while i < n do
  begin
    b := b + i;
    c := c + b;
    case i and 3 of
      0: b := b + 1;
      1: c := c + 2;
      2: b := b - 3;
      3: c := c + b;
    end;
    PByte(p + step)^ := 77;
    PInt32(p + step + 5)^ := i;
    b := b + 1;
    c := c xor b;
    i := i + 1;
  end;
  Result := (a xor b) + c;
end;

function Floats(n, step: Int64): Double;
var a, b, c, d: Double; i: Int64; p: PByte;
begin
  a := 1; b := 2; c := 3; d := 0.5; i := 0;
  p := PByte(@a);
  while i < n do
  begin
    b := b * 1.25 + d;
    c := c + b;
    case i and 3 of
      0: b := b + 1;
      1: c := c + 2;
      2: b := b - 3;
      3: c := c + d;
    end;
    PDouble(p + step)^ := c * 0.5;
    d := d + b * 0.125;
    c := c + d;
    i := i + 1;
  end;
  Result := a + b * 10 + c * 100 + d * 1000;
end;

// the loop's own counter and limit
function Counter(n, step: Int64): Int64;
var a, i, sum: Int64; p: PByte;
begin
  a := 0; i := 0; sum := 0;
  p := PByte(@a);
  while i < n do
  begin
    sum := sum + i;
    case i and 3 of
      0: sum := sum + 1;
      1: sum := sum + 2;
      2: sum := sum - 3;
      3: sum := sum + i;
    end;
    if i = 5 then PInt64(p + step)^ := n - 3;
    i := i + 1;
  end;
  Result := sum * 100 + i + a;
end;

// elsewhere: nothing changes
function Outside(p: PInt64; n: Int64): Int64;
var b, c, i: Int64;
begin
  b := 2; c := 3; i := 0;
  while i < n do
  begin
    b := b + i;
    case i and 3 of
      0: b := b + 1;
      1: c := c + 2;
      2: b := b - 3;
      3: c := c + b;
    end;
    p^ := p^ + b;
    c := c + p^;
    i := i + 1;
  end;
  Result := b * 1000 + c;
end;

var
  k, g: Int64;
begin
  for k := 0 to 2 do WriteLn(Ints(10, k * 8), ' ', Parts(10, k * 8), ' ', Floats(10, k * 8):0:6);
  WriteLn(Counter(20, 0), ' ', Counter(20, 8), ' ', Counter(20, 16));
  g := 5;
  WriteLn(Outside(@g, 50), ' ', g);
end.
