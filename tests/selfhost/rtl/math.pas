unit Math;
{$zerobasedstrings off}
// FPC's Math, on Express's own math routines
interface

type
  TFPUException = (exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision);
  TFPUExceptionMask = set of TFPUException;
  TRoundToRange = -37..37;

// Express does not trap float errors: the mask is kept, nothing else
function GetExceptionMask: TFPUExceptionMask;
function SetExceptionMask(const Mask: TFPUExceptionMask): TFPUExceptionMask;

function IfThen(Cond: Boolean; A, B: Int64): Int64; overload;
function IfThen(Cond: Boolean; A, B: Double): Double; overload;

function Power(X, Y: Double): Double;
function Min(A, B: Int64): Int64; overload;
function Min(A, B: Double): Double; overload;
function Max(A, B: Int64): Int64; overload;
function Max(A, B: Double): Double; overload;

function RoundTo(const AValue: Double; const Digits: TRoundToRange): Double;

implementation

function RoundTo(const AValue: Double; const Digits: TRoundToRange): Double;
var F: Double; i: Int32;
begin
  F := 1;
  for i := 1 to Abs(Digits) do F := F * 10;
  if Digits < 0 then Result := Round(AValue * F) / F
  else Result := Round(AValue / F) * F;
end;

var
  FPUMask: TFPUExceptionMask;

function GetExceptionMask: TFPUExceptionMask;
begin
  Result := FPUMask;
end;

function SetExceptionMask(const Mask: TFPUExceptionMask): TFPUExceptionMask;
begin
  Result := FPUMask;
  FPUMask := Mask;
end;

function IfThen(Cond: Boolean; A, B: Int64): Int64;
begin
  if Cond then Result := A else Result := B;
end;

function IfThen(Cond: Boolean; A, B: Double): Double;
begin
  if Cond then Result := A else Result := B;
end;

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
