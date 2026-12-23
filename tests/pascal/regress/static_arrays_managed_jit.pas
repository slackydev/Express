// Static arrays whose items are strings, arrays, objects or records of them:
// in records, objects, arrays, by pointer and with the JIT
{$jit max}
type
  TStr3 = array[0..2] of string;
  PStr3 = ^TStr3;
  TIn = record s: TStr3; end;
  TOut = record a: array[0..1] of TIn; n: Int32; end;
  TBox = class
    outer: TOut; rows: array[0..19] of TIn; ring: array[0..1] of TBox;
    constructor Create;
    destructor Destroy; override;
  end;
  TChild = class(TBox) extra: array[2..3] of array of string; end;
  TFn = function(x: Int32): string;
  TFns = array[0..1] of TFn;
  TColor = (red, green, blue);
var live: Int32;
constructor TBox.Create; begin Inc(live); end;
destructor TBox.Destroy; begin Dec(live); inherited; end;
function A1(x: Int32): string; begin Result := 'a' + IntToStr(x); end;
function A2(x: Int32): string; begin Result := 'b' + IntToStr(x); end;
function Mk(n: Int32): TStr3;
var i: Int32;
begin for i := 0 to 2 do Result[i] := 's' + IntToStr(n + i); end;
function Rec(n: Int32): TStr3;
var t: TStr3;
begin
  if n = 0 then begin Result := Mk(0); Exit; end;
  t := Rec(n - 1); t[n mod 3] := t[n mod 3] + 'x'; Result := t;
end;
function Early(n: Int32): TStr3;
begin
  Result[0] := 'early'; if n = 1 then Exit(Mk(5)); Result[2] := 'late';
end;
procedure Swap3(var a, b: TStr3); var t: TStr3; begin t := a; a := b; b := t; end;
procedure Test;
const C: array[TColor] of string = ('r', 'g', 'b');
var o, o2: TOut; b: TBox; ch: TChild; p: PStr3; f: TFns; x, y: TStr3; l: array of TOut; i: Int32; k: TColor;
  ab: array[1..2] of array of string;
begin
  o.a[1].s := Mk(1); o2 := o; o2.a[1].s[0] := 'chg'; WriteLn(o.a[1].s, o2.a[1].s, o = o2, o.a[1].s = Mk(1));
  p := @o.a[1].s; p^[2] := 'viaptr'; y := p^; p^ := Mk(8); WriteLn(y, o.a[1].s);
  with o do begin a[0].s[1] := 'w'; WriteLn(a[0].s); end;
  WriteLn(Mk(3)[1], Rec(4), Early(1), Early(2));
  x := Mk(10); y := Mk(20); Swap3(x, y); Swap3(x, x); WriteLn(x, y);
  f[0] := @A1; f[1] := @A2; WriteLn(f[0](1), f[1](2));
  for k in TColor do Write(C[k]); WriteLn;
  b := TBox.Create; b.outer := o; b.rows[19].s[2] := 'r' + IntToStr(19); b.outer.a[0] := b.rows[19]; WriteLn(b.outer.a[0].s);
  ch := TChild.Create; ch.extra[3] := ['e' + IntToStr(1)]; ch.rows := b.rows; WriteLn(ch.extra[3], ch.rows[19].s);
  b.ring[1] := ch; ch := nil; WriteLn(live); b := nil; WriteLn(live);
  SetLength(l, 3); l[1] := o; l[2] := l[1]; l[1].a[1].s[0] := 'l'; WriteLn(l[2].a[1].s, l[1].a[1].s);
  ab[1] := ['m']; ab[2] := ab[1]; SetLength(ab[2], 2); WriteLn(ab, ' ', Length(ab[2]), Low(ab), High(ab));
  if 's8' in o.a[1].s then WriteLn('in');
  WriteLn(SizeOf(TStr3) = 3 * SizeOf(Pointer));
end;
begin
  Test; WriteLn(live);
  WriteLn(Copy(Mk(1), 1), Copy(Mk(1), 0, 2), Mk(1) = Mk(2), Mk(2) = Mk(2));
end.
