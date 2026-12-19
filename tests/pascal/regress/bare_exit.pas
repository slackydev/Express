// bare Exit inside try/finally
{$assertions on}
function F(DoTry: Boolean): Boolean;
begin
  Result := False;
  if not DoTry then
    Exit(True)
  else
    try
      Exit;
    finally
      Result := True;
    end;
end;
begin
  Assert(F(False));
  Assert(F(True));
  WriteLn('ok');
end.
