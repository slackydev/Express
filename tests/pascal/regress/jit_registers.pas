program jit_registers;
{$jit max}
// The native JIT's register use (each was wrong under {$jit max}):
// P := Pointer(P^) reads P in the instruction that writes it; a negative
// narrow constant goes into an Int64 through a reference; a variant record
// copy reads one slot as a byte, a word, ... and as 8 bytes.
type
  TC = record
    Tag: Byte;
    case Integer of
      0: (B: Byte);
      1: (W: Word);
      2: (I: Int32);
      3: (F: Single);
      4: (D: Double);
      5: (Q: Int64);
  end;

function Deref(P: Pointer): PtrInt;
begin
  P := Pointer(P^);
  if P = nil then Exit(-1);
  Result := PtrInt(P);
end;

function Range(T: Int32; out Lo, Hi: Int64): Boolean;
begin
  Result := T > 0;
  case T of
    1: begin Lo := Low(Int32); Hi := High(Int32); end;
    2: begin Lo := Low(Int8); Hi := High(Int8); end;
  end;
end;

var Items: array of TC;

procedure Put(Idx: Int32; V: TC);
begin
  Items[Idx] := V;
end;

var x, s, a, b: Int64; i: Int32; c: TC;
begin
  x := 12345; s := 0;
  for i := 1 to 3 do s := s + Deref(@x);
  WriteLn(s);

  Range(1, a, b); WriteLn(a, ' ', b);
  Range(2, a, b); WriteLn(a, ' ', b);

  SetLength(Items, 4);
  c.Tag := 1; c.D := 1.5;
  for i := 0 to 3 do Put(i, c);
  WriteLn(Items[3].D);
end.
