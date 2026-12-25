program nested_shadowed_capture;
// a nested routine that is called by one with variables of the same names
function Outer(): Int64;
var V: Int64;
  procedure Fail(N: Int64);
  begin
    Result := Result + N; V := V + N;
  end;
  function Sib(): Int64;
  var V: Int64;
  begin
    Result := 100; V := 7;
    Fail(5);
    Result := Result + V;
  end;
begin
  Result := 1; V := 1;
  WriteLn(Sib());
  WriteLn(Result, ' ', V);
end;
begin
  WriteLn(Outer());
end.
