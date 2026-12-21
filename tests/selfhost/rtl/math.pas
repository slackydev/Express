unit Math;
{$zerobasedstrings off}
// FPC's Math, on Express's own math routines
interface

function Power(X, Y: Double): Double;
function Min(A, B: Int64): Int64; overload;
function Min(A, B: Double): Double; overload;
function Max(A, B: Int64): Int64; overload;
function Max(A, B: Double): Double; overload;

implementation

function Power(X, Y: Double): Double;
begin
  Result := System.Power(X, Y);
end;

function Min(A, B: Int64): Int64;
begin
  if A < B then Result := A else Result := B;
end;

function Min(A, B: Double): Double;
begin
  if A < B then Result := A else Result := B;
end;

function Max(A, B: Int64): Int64;
begin
  if A > B then Result := A else Result := B;
end;

function Max(A, B: Double): Double;
begin
  if A > B then Result := A else Result := B;
end;

end.
