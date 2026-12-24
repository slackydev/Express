unit testffi;
// Calls between scripts and native code, with records of many sizes, arrays
// and numbers: do both sides see the same? With the JIT off and on.

{$i header.inc}

interface

// How many checks failed
function RunFFITests(): Int32;

implementation

uses
  SysUtils, xpr.Types, xpr.Express;

{$PACKRECORDS C}
type
  TB1  = record a: Byte; end;
  TB3  = record a, b, c: Byte; end;
  TI4  = record a: Int32; end;
  TW6  = record a, b, c: Int16; end;
  TI8  = record a, b: Int32; end;
  TF8  = record a, b: Single; end;
  TD8  = record a: Double; end;
  TI12 = record a, b, c: Int32; end;
  TF12 = record v: array[0..2] of Single; end;
  TI16 = record a, b: Int64; end;
  TD16 = record a, b: Double; end;
  TM16 = record a: Single; b: Int32; c: Double; end;
  TI24 = record a, b, c: Int64; end;
  TM40 = record a: Int8; b: Double; c: Int16; d: Single; e: Int64; f: Int32; end;
  TN56 = record h: Int8; v: array[0..2] of TM16; end;
  TA4  = array[0..3] of Int32;
  PInt32s = ^TA4;

// A record by value between other arguments, and one as the result
function SumB1(k: Int32; r: TB1; z: Double): Double; cdecl;   begin Result := k + z + r.a; end;
function SumB3(k: Int32; r: TB3; z: Double): Double; cdecl;   begin Result := k + z + r.a + 2*r.b + 3*r.c; end;
function SumI4(k: Int32; r: TI4; z: Double): Double; cdecl;   begin Result := k + z + r.a; end;
function SumW6(k: Int32; r: TW6; z: Double): Double; cdecl;   begin Result := k + z + r.a + 2*r.b + 3*r.c; end;
function SumI8(k: Int32; r: TI8; z: Double): Double; cdecl;   begin Result := k + z + r.a + 2*r.b; end;
function SumF8(k: Int32; r: TF8; z: Double): Double; cdecl;   begin Result := k + z + r.a + 2*r.b; end;
function SumD8(k: Int32; r: TD8; z: Double): Double; cdecl;   begin Result := k + z + r.a; end;
function SumI12(k: Int32; r: TI12; z: Double): Double; cdecl; begin Result := k + z + r.a + 2*r.b + 3*r.c; end;
function SumF12(k: Int32; r: TF12; z: Double): Double; cdecl; begin Result := k + z + r.v[0] + 2*r.v[1] + 3*r.v[2]; end;
function SumI16(k: Int32; r: TI16; z: Double): Double; cdecl; begin Result := k + z + r.a + 2*r.b; end;
function SumD16(k: Int32; r: TD16; z: Double): Double; cdecl; begin Result := k + z + r.a + 2*r.b; end;
function SumM16(k: Int32; r: TM16; z: Double): Double; cdecl; begin Result := k + z + r.a + 2*r.b + 3*r.c; end;
function SumI24(k: Int32; r: TI24; z: Double): Double; cdecl; begin Result := k + z + r.a + 2*r.b + 3*r.c; end;
function SumM40(k: Int32; r: TM40; z: Double): Double; cdecl;
begin Result := k + z + r.a + 2*r.b + 3*r.c + 4*r.d + 5*r.e + 6*r.f; end;
function SumN56(k: Int32; r: TN56; z: Double): Double; cdecl;
begin Result := k + z + r.h + 2*r.v[0].a + 3*r.v[1].b + 4*r.v[2].c; end;

function MakeB1(k: Int32): TB1; cdecl;   begin Result.a := k; end;
{$IFDEF WIN32}
// FPC cannot compile a cdecl function that returns 3 bytes here (internal error
// 200109227). What C makes of one, and of 6 bytes: it is given the address.
function MakeB3(var r: TB3; k: Int32): Pointer; cdecl; begin r.a := k; r.b := k+1; r.c := k+2; Result := @r; end;
function MakeW6(var r: TW6; k: Int32): Pointer; cdecl; begin r.a := k; r.b := k+1; r.c := k+2; Result := @r; end;
{$ELSE}
function MakeB3(k: Int32): TB3; cdecl;   begin Result.a := k; Result.b := k+1; Result.c := k+2; end;
function MakeW6(k: Int32): TW6; cdecl;   begin Result.a := k; Result.b := k+1; Result.c := k+2; end;
{$ENDIF}
function MakeI4(k: Int32): TI4; cdecl;   begin Result.a := k; end;
function MakeI8(k: Int32): TI8; cdecl;   begin Result.a := k; Result.b := k+1; end;
function MakeF8(k: Int32): TF8; cdecl;   begin Result.a := k; Result.b := k+1; end;
function MakeD8(k: Int32): TD8; cdecl;   begin Result.a := k; end;
function MakeI12(k: Int32): TI12; cdecl; begin Result.a := k; Result.b := k+1; Result.c := k+2; end;
function MakeF12(k: Int32): TF12; cdecl; begin Result.v[0] := k; Result.v[1] := k+1; Result.v[2] := k+2; end;
function MakeI16(k: Int32): TI16; cdecl; begin Result.a := k; Result.b := k+1; end;
function MakeD16(k: Int32): TD16; cdecl; begin Result.a := k; Result.b := k+1; end;
function MakeM16(k: Int32): TM16; cdecl; begin Result.a := k; Result.b := k+1; Result.c := k+2; end;
function MakeI24(k: Int32): TI24; cdecl; begin Result.a := k; Result.b := k+1; Result.c := k+2; end;
function MakeM40(k: Int32): TM40; cdecl;
begin Result.a := k; Result.b := k+1; Result.c := k+2; Result.d := k+3; Result.e := k+4; Result.f := k+5; end;
function MakeN56(k: Int32): TN56; cdecl;
begin FillChar(Result, SizeOf(Result), 0); Result.h := k; Result.v[0].a := k+1; Result.v[1].b := k+2; Result.v[2].c := k+3; end;

// More of them than there are registers
function Many(a, b, c, d: TI16; e: Int32; f: TI16): Int64; cdecl;
begin
  Result := a.a + 10*b.b + 100*c.a + 1000*d.b + 10000*e + 100000*f.a + 1000000*f.b;
end;

// C has a copy of its own of what it gets by value. By way of a pointer on
// x64 Windows, where this is what such a C function looks like.
function Changes({$IFDEF WIN64}var{$ENDIF} r: TI24): Int64; cdecl;
begin
  Result := r.a + r.b + r.c;
  r.a := 99;
  r.c := 98;
end;

function Digits(a: PInt32s; n: Int32): Int32; cdecl;
var i: Int32;
begin
  Result := 0;
  for i := 0 to n - 1 do Result := Result * 10 + a^[i];
end;

procedure Reverse(var a: TA4); cdecl;
var t: TA4;
begin
  t := a;
  a[0] := t[3]; a[1] := t[2]; a[2] := t[1]; a[3] := t[0];
end;

// The script's: by reference
type
  TTakeM40  = function(var r: TM40; k: Int32): Double; cdecl;
  TTakeN56  = procedure(k: Int8; var r: TN56); cdecl;
  TTakeA4   = function(var a: TA4; p: PInt32s; n: Int32): Int32; cdecl;
  TTakeNums = function(a: Int8; b: Single; c: UInt16; d: Double; e: Int64; f: UInt32; g: Boolean;
                       h: UInt8; i: Single; j: Int16; k: Pointer): Double; cdecl;

function CallM40(f: TTakeM40): Double; cdecl;
var r: TM40;
begin
  r := MakeM40(3);
  Result := f(r, 100) * 1000 + r.e;
end;

function CallN56(f: TTakeN56): Double; cdecl;
var r: TN56;
begin
  r := MakeN56(1);
  f(-5, r);
  Result := SumN56(0, r, 0);
end;

function CallA4(f: TTakeA4): Int32; cdecl;
var a: TA4;
begin
  a := Default(TA4);
  a[0] := 1; a[1] := 2; a[2] := 3; a[3] := 4;
  Result := f(a, @a, 4) * 10000 + Digits(@a, 4);
end;

function CallNums(f: TTakeNums): Double; cdecl;
var n: Int32;
begin
  n := 0;
  Result := f(-5, 0.5, 65000, 1.25, -5000000000, 4000000000, True, 250, -2.5, -300, @n) + n;
end;

const
  SIZES: array[0..14] of record
    Name, Fields: string;
    Sum, Make: Pointer;
    Set_: string;       // the fields to set to 3, 4, ..
    Want: Int32;        // what Sum makes of those
  end = (
    (Name: 'TB1';  Fields: 'a: UInt8';                 Sum: @SumB1;  Make: @MakeB1;  Set_: 'a'; Want: 3),
    (Name: 'TB3';  Fields: 'a, b, c: UInt8';           Sum: @SumB3;  Make: @MakeB3;  Set_: 'abc'; Want: 26),
    (Name: 'TI4';  Fields: 'a: Int32';                 Sum: @SumI4;  Make: @MakeI4;  Set_: 'a'; Want: 3),
    (Name: 'TW6';  Fields: 'a, b, c: Int16';           Sum: @SumW6;  Make: @MakeW6;  Set_: 'abc'; Want: 26),
    (Name: 'TI8';  Fields: 'a, b: Int32';              Sum: @SumI8;  Make: @MakeI8;  Set_: 'ab'; Want: 11),
    (Name: 'TF8';  Fields: 'a, b: Single';             Sum: @SumF8;  Make: @MakeF8;  Set_: 'ab'; Want: 11),
    (Name: 'TD8';  Fields: 'a: Double';                Sum: @SumD8;  Make: @MakeD8;  Set_: 'a'; Want: 3),
    (Name: 'TI12'; Fields: 'a, b, c: Int32';           Sum: @SumI12; Make: @MakeI12; Set_: 'abc'; Want: 26),
    (Name: 'TF12'; Fields: 'v: array[0..2] of Single'; Sum: @SumF12; Make: @MakeF12; Set_: ''; Want: 26),
    (Name: 'TI16'; Fields: 'a, b: Int64';              Sum: @SumI16; Make: @MakeI16; Set_: 'ab'; Want: 11),
    (Name: 'TD16'; Fields: 'a, b: Double';             Sum: @SumD16; Make: @MakeD16; Set_: 'ab'; Want: 11),
    (Name: 'TM16'; Fields: 'a: Single|b: Int32|c: Double'; Sum: @SumM16; Make: @MakeM16; Set_: 'abc'; Want: 26),
    (Name: 'TI24'; Fields: 'a, b, c: Int64';           Sum: @SumI24; Make: @MakeI24; Set_: 'abc'; Want: 26),
    (Name: 'TM40'; Fields: 'a: Int8|b: Double|c: Int16|d: Single|e: Int64|f: Int32';
                                                       Sum: @SumM40; Make: @MakeM40; Set_: 'abcdef'; Want: 133),
    (Name: 'TN56'; Fields: 'h: Int8|v: array[0..2] of TM16'; Sum: @SumN56; Make: @MakeN56; Set_: ''; Want: 50)
  );

  OTHERS: array[0..57] of string = (
    'type TMany = func(TI16, TI16, TI16, TI16, Int32, TI16): Int64; cdecl',
    'type TChanges = func(TI24): Int64; cdecl',
    'type TA4 = array[0..3] of Int32',
    'type TDigits = func(array of Int32, Int32): Int32; cdecl',
    'type TDigits4 = func(TA4, Int32): Int32; cdecl',
    'type TReverse = func(ref TA4); cdecl',
    'type TCaller = func(Pointer): Double; cdecl',
    'type TCallerInt = func(Pointer): Int32; cdecl',
    '',
    'func OnM40(ref r: TM40; k: Int32): Double; cdecl',
    '  Result := k + r.a + 2*r.b + 3*r.c + 4*r.d + 5*r.e + 6*r.f',
    '  r.e := 77',
    'func OnN56(k: Int8; ref r: TN56); cdecl',
    '  r.h := k',
    '  r.v[2].c := r.v[0].a + r.v[1].b',
    'func OnA4(ref a: TA4; p: ^Int32; n: Int32): Int32; cdecl',
    '  for(var i := 0; i < n; i += 1) do Result := Result * 10 + a[i]',
    '  a[1] := (p + 12)^',
    '  p^ := 8',
    'func OnNums(a: Int8; b: Single; c: UInt16; d: Double; e: Int64; f: UInt32; g: Bool;',
    '            h: UInt8; i: Single; j: Int16; k: ^Int32): Double; cdecl',
    '  k^ := 7',
    '  if g then return a + b + c + d + e + f + h + i + j',
    '',
    'func Main(): String',
    '  var p: TI16',
    '  p.a := 1',
    '  p.b := 2',
    '  var m: TMany := Pointer(PtrInt(%MANY))',
    '  var s := m(p, p, p, p, 5, p).ToStr()',
    '',
    '  var r: TI24',
    '  r.a := 1',
    '  r.b := 2',
    '  r.c := 3',
    '  var c: TChanges := Pointer(PtrInt(%CHANGES))',
    '  s += '' '' + c(r).ToStr() + r.a.ToStr() + r.b.ToStr() + r.c.ToStr()',
    '',
    '  var d: TDigits := Pointer(PtrInt(%DIGITS))',
    '  var d4: TDigits4 := Pointer(PtrInt(%DIGITS))',
    '  var rv: TReverse := Pointer(PtrInt(%REVERSE))',
    '  var a: array of Int32 := [1, 2, 3, 4, 5]',
    '  var a4: TA4',
    '  for(var i := 0; i < 4; i += 1) do a4[i] := i + 6',
    '  rv(a4)',
    '  s += '' '' + d(a, 5).ToStr() + '' '' + d4(a4, 4).ToStr()',
    '',
    '  var f: TCaller := Pointer(PtrInt(%CALLM40))',
    '  s += '' '' + Trunc(f(OnM40)).ToStr()',
    '  f := Pointer(PtrInt(%CALLN56))',
    '  s += '' '' + Trunc(f(OnN56)).ToStr()',
    '  var g: TCallerInt := Pointer(PtrInt(%CALLA4))',
    '  s += '' '' + g(OnA4).ToStr()',
    '  f := Pointer(PtrInt(%CALLNUMS))',
    '  if f(OnNums) = -999935055.75 + 7 then s += '' numbers''',
    '  return s',
    '',
    'var got := Main()'
  );
  WANT_OTHERS = '2152121 6123 12345 9876 233077 28 12348434 numbers';

var
  Failed: Int32;

function Address(P: Pointer): string;
begin
  Result := IntToStr(Int64(PtrUInt(P)));
end;

procedure Check(const What, Code, Want: string);
var
  Script: TExpress;
  Good: Boolean;
  JIT: string;
begin
  for JIT in ['off', 'max'] do
  begin
    Good   := False;
    Script := TExpress.Create();
    try
      try
        Script.Bind.AddVar('Good', @Good, Script.GetType(xtBool));
        Script.Context.LibrarySearchPaths.Add('../../');
        Script.Compile('{$jit ' + JIT + '}{$hints off}' + LineEnding + Code +
                       'Good := got = ''' + Want + '''' + LineEnding +
                       'if not Good then print got', 'ffi.xpr', xlExpress);
        Script.Run();
      except
        on E: Exception do WriteLn(E.Message);
      end;
    finally
      Script.Free();
    end;
    if Good then
      WriteLn('passed: ', What, ', JIT ', JIT)
    else
    begin
      WriteLn('FAIL: ', What, ', JIT ', JIT, ', not `', Want, '`');
      Inc(Failed);
    end;
  end;
end;

function RecordType(const Name, Fields: string): string;
begin
  Result := 'type ' + Name + ' = record' + LineEnding + '  ' +
            StringReplace(Fields, '|', LineEnding + '  ', [rfReplaceAll]) + LineEnding;
end;

function RunFFITests(): Int32;
var
  i, k: Int32;
  Types, Code, S: string;
begin
  Failed := 0;
  Types  := '';
  for i := 0 to High(SIZES) do
    with SIZES[i] do
    begin
      Types += RecordType(Name, Fields);
      Code := Types +
        'type TSum = func(Int32, ' + Name + ', Double): Double; cdecl' + LineEnding +
        'type TMake = func(Int32): ' + Name + '; cdecl' + LineEnding +
        'var sum: TSum := Pointer(PtrInt(' + Address(Sum) + '))' + LineEnding +
        'var make: TMake := Pointer(PtrInt(' + Address(Make) + '))' + LineEnding;
      if Set_ = '' then
        Code += 'var r := make(3)' + LineEnding
      else
      begin
        Code += 'var r: ' + Name + LineEnding;
        for k := 1 to Length(Set_) do
          Code += 'r.' + Set_[k] + ' := ' + IntToStr(k + 2) + LineEnding;
      end;
      // the second record comes from the other side
      Code += 'var got := sum(100, r, 0.5).ToStr() + '' '' + sum(-7, make(3), 0.5).ToStr()' + LineEnding;
      Check(Format('%s by value and as a result', [Name]), Code,
            IntToStr(Want + 100) + '.5 ' + FloatToStr(Want - 6.5));
    end;

  Code := Types;
  for S in OTHERS do Code += S + LineEnding;
  Code := StringReplace(Code, '%MANY',     Address(@Many),     []);
  Code := StringReplace(Code, '%CHANGES',  Address(@Changes),  []);
  Code := StringReplace(Code, '%DIGITS',   Address(@Digits),   [rfReplaceAll]);
  Code := StringReplace(Code, '%REVERSE',  Address(@Reverse),  []);
  Code := StringReplace(Code, '%CALLM40',  Address(@CallM40),  []);
  Code := StringReplace(Code, '%CALLN56',  Address(@CallN56),  []);
  Code := StringReplace(Code, '%CALLA4',   Address(@CallA4),   []);
  Code := StringReplace(Code, '%CALLNUMS', Address(@CallNums), []);
  Check('records, arrays and numbers in calls and callbacks', Code, WANT_OTHERS);

  Result := Failed;
end;

end.
