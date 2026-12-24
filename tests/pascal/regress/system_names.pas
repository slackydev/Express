{$mode lape}
program SystemNames;
{ System.X is Express's own X where the program has an X too, and the
  statements and special forms work with the System in front }
type
  TIntegers = array of Int32;
  TBox = record N: Int32; end;

function IntToStr(Value: Int64): String; overload;
begin
  Result := 'mine';
end;

function FormatFloat(Format: String; Value: Double): String; overload;
begin
  Result := 'mine';
end;

function Trunc(Value: Double): Int64; overload;
begin
  Result := -1;
end;

function TIntegers.Len: Int32;
begin
  Result := -1;
end;

// the method's own name is not in the way
function TBox.Abs(X: Int32): Int32;
begin
  Result := System.Abs(X) + N;
end;

var
  A: TIntegers;
  B: TBox;
  I: System.Int32;
  S: System.String;
begin
  WriteLn(IntToStr(5), ' ', System.IntToStr(5));
  WriteLn(FormatFloat('%.2f', 1.5), ' ', System.FormatFloat('%.2f', 1.5), ' ', Format('%.2f', [1.5]));
  WriteLn(Trunc(2.5), ' ', System.Trunc(2.5));
  S := System.Copy('hello', 1, 2);
  WriteLn(S);
  System.SetLength(A, 3);
  A[0] := 7;
  WriteLn(A.Len(), ' ', System.Length(A), ' ', System.Len(A), ' ', System.High(A));
  A += 8;
  WriteLn(System.Length(A), ' ', A[3]);
  B.N := 10;
  WriteLn(B.Abs(-5));
  I := 3;
  System.Inc(I);
  System.Inc(I, 2);
  System.Dec(I);
  System.Write(I);
  System.WriteLn(I:4);
  WriteLn(System.Format('%d %s', [I, 'x']), ' ', System.Assigned(nil), ' ', System.Ord('a'), ' ', System.High(Int32));
  WriteLn(System.Now > 1, ' ', System.PI > 3);
end.
