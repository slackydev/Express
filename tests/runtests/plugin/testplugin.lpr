library testplugin;
{
  A plugin as Simba loads them, for testlape: it says what it has through the
  exports at the end. Its functions are plain cdecl, but for one.
}
{$mode objfpc}{$H+}

uses
  SysUtils;

{$PACKRECORDS C} // as Express lays records out (on 32-bit Linux FPC does not by itself)
type
  TPoint      = record X, Y: Int32; end;
  TPointArray = array of TPoint;
  TSpot       = record X, Y: Double; end;       // 16 bytes, in float registers
  TMix        = record A: Double; B: Int32; end; // in one of each
  TQuad       = record A, B, C, D: TPoint; end; // 32 bytes
  TTiny       = packed record A, B, C: Byte; end;
  PTiny       = ^TTiny;
  PPointArray = ^TPointArray;
  PParamArray = ^TParamArray;
  TParamArray = array[Word] of Pointer;

function Add(A: Int32; B: Int64): Int32; cdecl;
begin
  Result := A + B;
end;

function Negate(A: Int8): Int8; cdecl;
begin
  Result := -A;
end;

function IsBig(D: Double; S: Single): Boolean; cdecl;
begin
  Result := D > S;
end;

function Half(D: Double): Single; cdecl;
begin
  Result := D / 2;
end;

function Swap(P: TPoint): TPoint; cdecl;
begin
  Result.X := P.Y;
  Result.Y := P.X;
  P.X := 0; // a copy
end;

function SwapConst(const P: TPoint): TPoint; cdecl;
begin
  Result.X := P.Y;
  Result.Y := P.X;
end;

function Move(const S: TSpot; By: Double): TSpot; cdecl;
begin
  Result.X := S.X + By;
  Result.Y := S.Y - By;
end;

function Mix(M: TMix; N: Int32): TMix; cdecl;
begin
  Result.A := M.B;
  Result.B := Trunc(M.A) + N;
end;

function Turn(Q: TQuad): TQuad; cdecl;
begin
  Result.A := Q.D;
  Result.B := Q.A;
  Result.C := Q.B;
  Result.D := Q.C;
  Q.A.X := 0;
end;

{$IFDEF WIN32}
// FPC cannot compile one that returns 3 bytes there (internal error 200109227).
// This is what it is to C: the result's address goes first, and comes back.
function Tiny(Res: PTiny; T: TTiny): PTiny; cdecl;
begin
  Res^.A := T.B;
  Res^.B := T.C;
  Res^.C := T.A;
  Result := Res;
end;
{$ELSE}
function Tiny(T: TTiny): TTiny; cdecl;
begin
  Result.A := T.B;
  Result.B := T.C;
  Result.C := T.A;
end;
{$ENDIF}

function Greet(const Who: String): String; cdecl;
begin
  Result := 'hello ' + Who;
end;

procedure Line(var A: TPointArray; N: Int32; out Sum: Int64); cdecl;
var i: Int32;
begin
  Sum := 0;
  SetLength(A, N);
  for i := 0 to N - 1 do
  begin
    A[i].X := i;
    A[i].Y := i * 2;
    Sum += i * 2;
  end;
end;

function Reversed(const A: TPointArray): TPointArray; cdecl;
var i: Int32;
begin
  Result := nil;
  SetLength(Result, Length(A));
  for i := 0 to High(A) do
    Result[High(A) - i] := A[i];
end;

function PointSum(constref P: TPoint): Int32; cdecl;
begin
  Result := P.X + P.Y;
end;

// as Lape calls the host's own
procedure Native(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := Length(PPointArray(Params^[0])^) + PInt32(Params^[1])^;
end;

type
  TEntry = record Addr: Pointer; Header: PChar; end;
const
  Functions: array[0..14] of TEntry = (
    (Addr: @Add;       Header: 'function PluginAdd(A: Int32; B: Int64): Int32;'),
    (Addr: @Negate;    Header: 'function PluginNegate(A: Int8): Int8'),
    (Addr: @IsBig;     Header: 'function PluginIsBig(D: Double; S: Single): Boolean;'),
    (Addr: @Half;      Header: 'function PluginHalf(D: Double): Single;'),
    (Addr: @Swap;      Header: 'function PluginSwap(P: TPluginPoint): TPluginPoint;'),
    (Addr: @SwapConst; Header: 'function PluginSwapConst(const P: TPluginPoint): TPluginPoint;'),
    (Addr: @Move;      Header: 'function PluginMove(const S: TPluginSpot; By: Double): TPluginSpot;'),
    (Addr: @Mix;       Header: 'function PluginMix(M: TPluginMix; N: Int32): TPluginMix;'),
    (Addr: @Turn;      Header: 'function PluginTurn(Q: TPluginQuad): TPluginQuad;'),
    (Addr: @Tiny;      Header: 'function PluginTiny(T: TPluginTiny): TPluginTiny;'),
    (Addr: @Greet;     Header: 'function PluginGreet(const Who: String): String;'),
    (Addr: @Line;      Header: 'procedure PluginLine(var A: TPluginPoints; N: Int32; out Sum: Int64);'),
    (Addr: @Reversed;  Header: 'function PluginReversed(const A: TPluginPoints): TPluginPoints;'),
    (Addr: @PointSum;  Header: 'function TPluginPoint.Sum: Int32;'),
    (Addr: @Native;    Header: 'function PluginNative(A: TPluginPoints; N: Int32): Int32; native;')
  );
  Types: array[0..5] of record Name, Str: PChar; end = (
    (Name: 'TPluginPoint';  Str: 'record X, Y: Int32; end;'),
    (Name: 'TPluginPoints'; Str: 'array of TPluginPoint'),
    (Name: 'TPluginSpot';   Str: 'record X, Y: Double; end;'),
    (Name: 'TPluginMix';    Str: 'record A: Double; B: Int32; end;'),
    (Name: 'TPluginQuad';   Str: 'record A, B, C, D: TPluginPoint; end;'),
    (Name: 'TPluginTiny';   Str: 'packed record A, B, C: Byte; end;')
  );
  Code: PChar =
    'const PLUGIN_NAME = ''test'';'#10 +
    'function PluginTwice(N: Int32): Int32;'#10 +
    'begin'#10 +
    '  Result := PluginAdd(N, N);'#10 +
    'end;'#10;

function GetFunctionCount: Int32; cdecl;
begin
  Result := Length(Functions);
end;

function GetFunctionInfo(Index: Int32; var Addr: Pointer; var Def: PChar): Int32; cdecl;
begin
  Addr := Functions[Index].Addr;
  StrPCopy(Def, Functions[Index].Header);
  Result := Index;
end;

function GetTypeCount: Int32; cdecl;
begin
  Result := Length(Types);
end;

function GetTypeInfo(Index: Int32; var Name, Def: PChar): Int32; cdecl;
begin
  StrPCopy(Name, Types[Index].Name);
  StrPCopy(Def, Types[Index].Str);
  Result := Index;
end;

function GetCodeLength: Int32; cdecl;
begin
  Result := StrLen(Code);
end;

procedure GetCode(var Buffer: PChar); cdecl;
begin
  StrCopy(Buffer, Code);
end;

// strings and arrays go both ways: one memory manager for the two
procedure SetPluginMemManager(MemMgr: TMemoryManager); cdecl;
begin
  SetMemoryManager(MemMgr);
end;

exports
  GetFunctionCount, GetFunctionInfo, GetTypeCount, GetTypeInfo,
  GetCodeLength, GetCode, SetPluginMemManager;

end.
