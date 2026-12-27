// virtual methods of a generic parent
{$mode objfpc}{$H+}
type
  TBase = class public function Nm: string; virtual; end;
  TV = class end;
  generic TI<_Type> = class(TBase) protected type PT = ^_Type; var FD: _Type; public
    function NewV(Val: _Type; AName: string = ''; P: Pointer = nil): TV; virtual;
    function NewP(Val: PT = nil): TV; virtual; end;
  TI32 = class(specialize TI<Int32>) public constructor Create(const N: string); virtual; end;
function TBase.Nm: string; begin Result := 'b'; end;
function TI.NewV(Val: _Type; AName: string = ''; P: Pointer = nil): TV; begin writeln(Val, AName); FD := Val; Result := nil; end;
function TI.NewP(Val: PT): TV; begin writeln(Val = nil); Result := nil; end;
constructor TI32.Create(const N: string); begin inherited Create; writeln(N); end;
var a: array[0..1] of TBase; v: Int32;
begin
  a[0] := TI32.Create('x'); v := 5;
  TI32(a[0]).NewV(v); TI32(a[0]).NewV(7, 'q');
end.
