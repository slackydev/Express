// Lape: `override` on a routine that is not a class method shadows the earlier
// one with that signature; `inherited` calls it (a native one too)
procedure MyMethod(i: Int32);
begin
  WriteLn('base ', i);
end;

procedure MyMethod(i: Int32); override;
begin
  Write('over -> ');
  inherited();
end;

function Int64.ToS: string;
begin
  Result := 'S';
end;

function Int64.ToS: string; override;
begin
  Result := '64' + inherited();
end;

function Sqrt(v: Double): Double; override;
begin
  Result := inherited(v) + 1;
end;

var
  i: Int64 = 2;
begin
  MyMethod(1);
  WriteLn(i.ToS(), ' ', Sqrt(16));
end.
