program external_ffi;
{$zerobasedstrings off}
// `external 'lib'` routines and cdecl routine types go through the FFI;
// System.Copy counts from 1 as Copy does; array[..] of PSomething of another
// name than known here stays a static array.
const
  {$IFDEF WINDOWS} LibC = 'msvcrt.dll'; {$ELSE} LibC = {$IFDEF DARWIN}'libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}; {$ENDIF}

function labs(x: Int32): Int32; cdecl; external {$IFDEF WINDOWS}'msvcrt.dll'{$ELSE}{$IFDEF DARWIN}'libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}{$ENDIF};
function c_abs(x: Int32): Int32; cdecl; external {$IFDEF WINDOWS}'msvcrt.dll'{$ELSE}{$IFDEF DARWIN}'libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}{$ENDIF} name 'abs';

type
  TRec = record a: Int32; n: UInt32; b: Int64; end;
  TMemset = function(var p: TRec; c: Int32; n: NativeUInt): Pointer; cdecl;
  PRec = ^TRec;
  TBox = record Items: array[0..7] of PRec; Count: Int32; end;

var
  M: TMemset;

procedure Fill(var R: TRec);
begin
  M(R, 1, 8); // a global routine variable, called inside a routine
end;

var R: TRec; B: TBox; s: string;
begin
  WriteLn(labs(-42), ' ', c_abs(-7));
  Pointer(M) := Pointer(GetProc(LoadLib(LibC), 'memset'));
  R.b := 3;
  Fill(R);
  WriteLn(R.a, ' ', R.n, ' ', R.b);
  s := 'libc.so.6::labs';
  WriteLn(System.Copy(s, 1, 9), '|', System.Copy(s, 12));
  WriteLn(SizeOf(B));
end.
