// Halt runs finally blocks but no except handlers; a record of plain values
// casts to an ordinal of its size; procedure types without a parameter list,
// `of object`, and @Routine as the routine itself.
type
  TRGBA = record R, G, B, A: UInt8; end;
  TProc = procedure;
  TFunc = function: Int32;
  TMeth = procedure of object;

procedure Hello; begin WriteLn('hello'); end;
function Seven: Int32; begin Result := 7; end;

procedure Stop(n: Int32);
begin
  try
    if n = 0 then Halt;
    Stop(n - 1);
  finally
    WriteLn('finally ', n);
  end;
end;

var
  c: TRGBA;
  p: TProc;
  f: TFunc;
begin
  c := [255, 1, 0, 0];
  WriteLn(UInt32(c));
  p := @Hello;
  p();
  f := @Seven;
  WriteLn(f());
  try
    Stop(2);
  except
    WriteLn('not caught by except');
  end;
  WriteLn('not reached');
end.
