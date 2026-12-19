// Record inheritance, record constants, static type methods,
// type methods that shadow free routines, and default parameters
// reached from inside a routine.
type
  TBase = record
    x: Int32;
    const Kind = 'base';
  end;
  TChild = record(TBase)
    y: Int32;
  end;

function TBase.Seed: Int32; static;
begin
  Result := 21;
end;

function TBase.Twice: Int32; static;
begin
  Result := 2 * Self.Seed();
end;

procedure Int64.Inc(i: Int64 = 1);
begin
  Self := Self + i;
end;

procedure Int64.Bump();
begin
  Inc();
  Inc(10);
end;

procedure Show(s: string; n: Int32 = 7);
begin
  WriteLn(s, ' ', n);
end;

procedure Caller();
begin
  Show('inside');
end;

var
  c: TChild;
  n: Int64;
begin
  c.x := 1; c.y := 2;
  WriteLn(c.x + c.y, ' ', TChild.Kind, ' ', TBase.Kind);
  WriteLn(TBase.Twice());
  n := 1;
  n.Inc(2);
  n.Bump();
  WriteLn(n);
  Caller();
  WriteLn(StrToInt('x', 5), ' ', StrToInt('12'));
end.
