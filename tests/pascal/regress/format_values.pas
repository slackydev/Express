{$mode lape}
program FormatValues;
{ Format with names of its helpers taken, other types in the next call,
  characters, positions and an empty list }
function FormatFloat(Format: String; Value: Double): String; overload;
begin
  Result := 'not this one';
end;

function FormatInt(Format: String; Value: Int64): String; overload;
begin
  Result := 'not this one';
end;

function IntToStr(Value: Int64): String; overload;
begin
  Result := 'not this one';
end;

type
  TPair = record A: Int32; B: Double; end;
var
  flops: array[0..5] of Double;
  s: Single; b: Byte; p: TPair; c: Char;
begin
  flops[0] := 123.45678; s := 2.25; b := 3; c := 'c'; p.A := 1; p.B := 0.5;
  WriteLn(Format('| Composite Score         MFlops: %8.3f',                [flops[0]]));
  WriteLn(Format('%f %f', [flops[0], s]));
  WriteLn(Format('%d %d', [b, 5]));
  WriteLn(Format('%s|%4s|%s', [c, 'x', 'text']));
  WriteLn(Format('%d %s', [5, 'x']));
  WriteLn(Format('%5d|%-5d|%x|%.4d|%%', [42, 42, 255, 7]));
  WriteLn(Format('%1:s %0:s', ['a', 'b']), Format('%0:d %0:5.3d %1:8.2f|', [7, s]));
  WriteLn('%d and %.1f'.Format([5, s]));
  WriteLn(Format('nothing', []));
  WriteLn(Format('100%%', []), ' ', p);
end.
