program native_callbacks;
// @Routine of a cdecl or stdcall routine is a pointer that native code can
// call, as in FPC. The convention may stand in a header only.
const
  {$IFDEF WINDOWS} LibC = 'msvcrt.dll'; {$ELSE} LibC = {$IFDEF DARWIN}'libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}; {$ENDIF}

type
  PInt32 = ^Int32;
  TCmp  = function(a, b: PInt32): Int32; cdecl;
  TCalc = function(x: Int32): Int32; stdcall;
  TPlain = function(x: Int32): Int32;
  TTools = record
    Cmp: TCmp;
    class function Down(a, b: PInt32): Int32; cdecl; static;
  end;

procedure qsort(base: Pointer; count, size: NativeInt; cmp: TCmp); cdecl;
  external {$IFDEF WINDOWS}'msvcrt.dll'{$ELSE}{$IFDEF DARWIN}'libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}{$ENDIF};
procedure qsort_p(base: Pointer; count, size: NativeInt; cmp: Pointer); cdecl;
  external {$IFDEF WINDOWS}'msvcrt.dll'{$ELSE}{$IFDEF DARWIN}'libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}{$ENDIF} name 'qsort';
function c_abs(x: Int32): Int32; cdecl;
  external {$IFDEF WINDOWS}'msvcrt.dll'{$ELSE}{$IFDEF DARWIN}'libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}{$ENDIF} name 'abs';

function Up(a, b: PInt32): Int32; cdecl; forward;

var
  List: array of Int32;

procedure SortUp;
begin
  qsort(@List[0], Length(List), SizeOf(Int32), @Up);
  WriteLn(List);
end;

function Up(a, b: PInt32): Int32;
begin
  Result := a^ - b^;
end;

class function TTools.Down(a, b: PInt32): Int32;
begin
  Result := b^ - a^;
end;

function UpVar(var a, b: Int32): Int32; cdecl;
begin
  Result := a - b;
end;

function Twice(x: Int32): Int32; winapi;
begin
  Result := x * 2;
end;

function Apply(F: TPlain; x: Int32): Int32;
begin
  Result := F(x);
end;

function Chosen(): TCmp;
begin
  Result := @Up;
end;

var
  T: TTools;
  Calc: TCalc;
  AbsPtr: function(x: Int32): Int32; cdecl;
  x, y: Int32;
begin
  List := [5, 3, 9, 1];
  SortUp;
  T.Cmp := @TTools.Down;
  qsort(@List[0], Length(List), SizeOf(Int32), T.Cmp);
  WriteLn(List);
  qsort_p(@List[0], Length(List), SizeOf(Int32), @UpVar);
  WriteLn(List);

  Calc := @Twice;
  WriteLn(Calc(21), ' ', Twice(4), ' ', Apply(@Twice, 5));
  WriteLn(Pointer(@Up) = Pointer(@Up), ' ', T.Cmp = @TTools.Down, ' ', @Up <> nil);
  x := 1; y := 4;
  T.Cmp := @Up;
  WriteLn(T.Cmp(@x, @y), ' ', Up(@x, @y));
  AbsPtr := @c_abs; // an imported routine: its own address
  WriteLn(AbsPtr(-7));

  var Temp := @Up; // the native pointer itself: a call of it goes through FFI
  WriteLn(Temp(@x, @y), ' ', Pointer(Temp) = Pointer(@Up));
  qsort(@List[0], Length(List), SizeOf(Int32), Temp);
  WriteLn(List);
  var Down := @TTools.Down;
  WriteLn(Down(@x, @y));
  WriteLn(Chosen()(@y, @x));
end.
