{ ============================================================================ }
{                          NATIVE FPC IMPLEMENTATIONS                          }
{ ============================================================================ }
// File: xpr.inc.import.system.inc

procedure _AtomicIncRef(const Params: PParamArray); cdecl;
var p: PSizeInt;
begin
  p := PSizeInt(Pointer(Params^[0]^) - 2*SizeOf(SizeInt));
  if p^ > 0 then  // skip rc=-1 (constants)
    {$IFDEF CPU64}
    InterlockedIncrement64(p^);
    {$ELSE}
    InterlockedIncrement(p^);
    {$ENDIF}
end;

// Frees an object that lost its last reference, and what it alone kept. Returns
// an object whose Free has to run first: see __object_free (system/internals.xpr).
procedure _ObjectRelease(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Pointer(Result^) := XprReleaseObject(Pointer(Params^[0]^), Boolean(Params^[1]^));
end;

procedure _ObjectFreeBody(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PtrInt(Result^) := XprFreeBody(Pointer(Params^[0]^));
  if PtrInt(Result^) <> -1 then XprMarkDestroyed(Pointer(Params^[0]^));
end;

// See __object_destroy (system/internals.xpr)
procedure _ObjectMarkDestroyed(const Params: PParamArray; const Result: Pointer); cdecl;
var Body: PtrInt;
begin
  Body := XprFreeBody(Pointer(Params^[0]^));
  if (Body = -1) or not XprMarkDestroyed(Pointer(Params^[0]^)) then Body := -1;
  PtrInt(Result^) := Body;
end;

procedure _ObjectFinish(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Pointer(Result^) := XprFinishDestroyed(Pointer(Params^[0]^));
end;

// What SetLen calls for a length that no memory has room for. The routines that
// do the work are called by compiled code, and must not raise (XprSetJITCallable).
procedure _OutOfMemory(const Params: PParamArray); cdecl;
begin
  raise EOutOfMemory.Create('Out of memory');
end;

// SetLen of an array whose items need no disposal and no assign (no
// managed items): __array_setlength (system/internals.xpr) for that case,
// done natively. It was the most run code in the self-host, interpreted.
// (p: Pointer; NewLen, ElSize: Int): Pointer
procedure _ArraySetLengthRaw(const Params: PParamArray; const Result: Pointer); cdecl;
const
  HeaderSize = 2 * SizeOf(SizeInt);
var
  p, NewP: PByte;
  NewLen, ElSize, OldLen, CopyLen, NewSz: SizeInt;
  q: Pointer;
begin
  p      := PByte(Params^[0]^);
  NewLen := SizeInt(Params^[1]^);
  ElSize := SizeInt(Params^[2]^);
  if NewLen < 0 then NewLen := 0;

  if p = nil then
  begin
    if NewLen = 0 then begin PPointer(Result)^ := nil; Exit; end;
    p := AllocMem(NewLen * ElSize + HeaderSize);
    PSizeInt(p)[0] := 1;
    PSizeInt(p)[1] := NewLen - 1;
    PPointer(Result)^ := p + HeaderSize;
    Exit;
  end;

  OldLen := PSizeInt(p)[-1] + 1;
  p := p - HeaderSize;

  // not owned (a constant, or a static array seen as an array), or shared:
  // a new array gets a copy, an owner's reference is let go of
  if (PSizeInt(p)^ < 0) or (PSizeInt(p)^ > 1) then
  begin
    if PSizeInt(p)^ > 1 then
      {$IFDEF CPU64}InterlockedDecrement64(PSizeInt(p)^){$ELSE}InterlockedDecrement(PSizeInt(p)^){$ENDIF};
    if NewLen = 0 then begin PPointer(Result)^ := nil; Exit; end;
    NewP := AllocMem(NewLen * ElSize + HeaderSize);
    PSizeInt(NewP)[0] := 1;
    PSizeInt(NewP)[1] := NewLen - 1;
    CopyLen := OldLen;
    if NewLen < CopyLen then CopyLen := NewLen;
    if CopyLen > 0 then Move((p + HeaderSize)^, (NewP + HeaderSize)^, CopyLen * ElSize);
    PPointer(Result)^ := NewP + HeaderSize;
    Exit;
  end;

  // the last owner: in place
  if NewLen = OldLen then begin PPointer(Result)^ := p + HeaderSize; Exit; end;
  if NewLen = 0 then begin FreeMem(p); PPointer(Result)^ := nil; Exit; end;
  q := p; NewSz := NewLen * ElSize + HeaderSize;
  q := ReAllocMem(q, NewSz);
  p := q;
  PSizeInt(p)[0] := 1;
  PSizeInt(p)[1] := NewLen - 1;
  if NewLen > OldLen then FillByte((p + HeaderSize + OldLen * ElSize)^, (NewLen - OldLen) * ElSize, 0);
  PPointer(Result)^ := p + HeaderSize;
end;

procedure _AtomicDecRef(const Params: PParamArray); cdecl;
var p: PSizeInt;
begin
  p := PSizeInt(Pointer(Params^[0]^) - 2*SizeOf(SizeInt));
  if p^ > 0 then  // skip rc=-1 (constants)
    {$IFDEF CPU64}
    InterlockedDecrement64(p^);
    {$ELSE}
    InterlockedDecrement(p^);
    {$ENDIF}
end;



// -----------------------------------
// Native string
// -----------------------------------
procedure _AnsiSetLength(const Params: PParamArray); cdecl;
begin
  SetLength(AnsiString(Params^[0]^), SizeInt(Params^[1]^));
end;

procedure _UnicodeSetLength(const Params: PParamArray); cdecl;
begin
  SetLength(UnicodeString(Params^[0]^), SizeInt(Params^[1]^));
end;

// UTF-8, which a String has, to UTF-16 and back. A broken sequence becomes a
// character that stands for it, it does not raise.
procedure UnitsToUTF8(P: PUnicodeChar; Count: SizeInt; out S: AnsiString);
var
  n: SizeInt;
begin
  S := '';
  if (P = nil) or (Count <= 0) then Exit;
  {$IFDEF EXPRESS}
  S := UTF16ToStr(P, Count);
  {$ELSE}
  SetLength(S, Count * 3);
  n := UnicodeToUtf8(PAnsiChar(@S[1]), Length(S) + 1, P, Count);
  SetLength(S, Max(0, n - 1)); // it counts the zero at the end
  {$ENDIF}
end;

procedure _UTF16ToStr(const Params: PParamArray; const Result: Pointer); cdecl;
var
  P: PUnicodeChar;
  n: SizeInt;
  S: AnsiString;
begin
  P := PPointer(Params^[0])^;
  n := Int64(Params^[1]^);
  if (n < 0) and (P <> nil) then
  begin
    n := 0;
    while P[n] <> #0 do Inc(n);
  end;
  UnitsToUTF8(P, n, S);
  PAnsiString(Result)^ := S;
end;

// The runtime class name of an object (TObject.ClassName): the header
// before the fields holds the index of its class table, which carries the name.
procedure _ClassNameOf(const Params: PParamArray; const Result: Pointer); cdecl;
var
  Obj, Interp, BC: Pointer;
  ID: SizeInt;
begin
  Obj := PPointer(Params^[0])^;
  XprGetCurrentContext(Interp, BC);
  if (Obj = nil) or (BC = nil) then
  begin
    PAnsiString(Result)^ := '';
    Exit;
  end;
  ID := PSizeInt(Obj - 3*SizeOf(SizeInt))^;
  if (ID < 0) or (ID > PBytecode(BC)^.ClassVMTs.High) then
    PAnsiString(Result)^ := ''
  else
    PAnsiString(Result)^ := PBytecode(BC)^.ClassVMTs.Data[ID].Name;
end;

// -----------------------------------
// Class references: a class's number + 1, nil is none
// -----------------------------------

// The table of a class, nil when Ref holds none
function ClassTable(Ref: Pointer): TVirtualMethodTable;
var
  Interp, BC: Pointer;
begin
  Result := nil;
  XprGetCurrentContext(Interp, BC);
  if (BC <> nil) and (PtrInt(Ref) > 0) and (PtrInt(Ref) <= PBytecode(BC)^.ClassVMTs.Size) then
    Result := PBytecode(BC)^.ClassVMTs.Data[PtrInt(Ref) - 1];
end;

function RefOfObject(Obj: Pointer): Pointer;
begin
  Result := nil;
  if Obj <> nil then
    Result := Pointer(PSizeInt(Obj - 3*SizeOf(SizeInt))^ + 1);
end;

function RefInherits(Ref, Other: Pointer): Boolean;
var
  Table: TVirtualMethodTable;
  i: Int32;
begin
  Table := ClassTable(Ref);
  if (Table = nil) or (Other = nil) then Exit(False);
  for i := 0 to High(Table.Interfaces) do
    if Table.Interfaces[i] = PtrInt(Other) - 1 then Exit(True);
  while Table <> nil do
  begin
    if Table.SelfID = PtrInt(Other) - 1 then Exit(True);
    Table := ClassTable(Pointer(PtrInt(Table.ParentID) + 1));
  end;
  Result := False;
end;

procedure _ClassRefOf(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PPointer(Result)^ := RefOfObject(PPointer(Params^[0])^);
end;

procedure _ClassRefName(const Params: PParamArray; const Result: Pointer); cdecl;
var Table: TVirtualMethodTable;
begin
  Table := ClassTable(PPointer(Params^[0])^);
  if Table = nil then PAnsiString(Result)^ := ''
  else                PAnsiString(Result)^ := Table.Name;
end;

procedure _ClassRefParent(const Params: PParamArray; const Result: Pointer); cdecl;
var Table: TVirtualMethodTable;
begin
  PPointer(Result)^ := nil;
  Table := ClassTable(PPointer(Params^[0])^);
  if Table <> nil then PPointer(Result)^ := Pointer(PtrInt(Table.ParentID) + 1);
end;

procedure _ClassRefInherits(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PBoolean(Result)^ := RefInherits(PPointer(Params^[0])^, PPointer(Params^[1])^);
end;

procedure _ClassRefSize(const Params: PParamArray; const Result: Pointer); cdecl;
var Table: TVirtualMethodTable;
begin
  PSizeInt(Result)^ := 0;
  Table := ClassTable(PPointer(Params^[0])^);
  if Table <> nil then PSizeInt(Result)^ := Table.ObjectSize;
end;

procedure _ClassRefGUID(const Params: PParamArray; const Result: Pointer); cdecl;
var Table: TVirtualMethodTable;
begin
  Table := ClassTable(PPointer(Params^[0])^);
  if Table = nil then PAnsiString(Result)^ := ''
  else                PAnsiString(Result)^ := Table.GUID;
end;

procedure _ClassIs(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PBoolean(Result)^ := RefInherits(RefOfObject(PPointer(Params^[0])^), PPointer(Params^[1])^);
end;

procedure _ClassNew(const Params: PParamArray; const Result: Pointer); cdecl;
type
  PInterpreter = ^TInterpreter;
var
  Table: TVirtualMethodTable;
  Interp, BC: Pointer;
begin
  Table := ClassTable(PPointer(Params^[0])^);
  if Table = nil then
    raise RuntimeError.Create('Cannot create an object: the class reference is nil');
  XprGetCurrentContext(Interp, BC);
  PPointer(Result)^ := PInterpreter(Interp)^.NewObject(PBytecode(BC)^, Table.SelfID, Table.ObjectSize);
end;

// does it, or an ancestor, give its fields values where they are declared?
procedure _ClassHasInit(const Params: PParamArray; const Result: Pointer); cdecl;
var Table: TVirtualMethodTable;
begin
  Table := ClassTable(PPointer(Params^[0])^);
  PBoolean(Result)^ := (Table <> nil) and (Table.Methods[VMT_INIT_SLOT] <> -1);
end;

// does the object's class implement the interface with that GUID?
procedure _ClassHasGUID(const Params: PParamArray; const Result: Pointer); cdecl;
var
  Table: TVirtualMethodTable;
  i: Int32;
  GUID: string;
begin
  PBoolean(Result)^ := False;
  GUID  := UpperCase(PAnsiString(Params^[1])^);
  Table := ClassTable(RefOfObject(PPointer(Params^[0])^));
  if (Table = nil) or (GUID = '') then Exit;
  for i := 0 to High(Table.Interfaces) do
    if ClassTable(Pointer(PtrInt(Table.Interfaces[i]) + 1)).GUID = GUID then
    begin
      PBoolean(Result)^ := True;
      Exit;
    end;
end;

procedure _AnsiRefcount(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PSizeInt(Result)^ := StringRefCount(AnsiString(Params^[0]^));
end;

procedure _UnicodeRefcount(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PSizeInt(Result)^ := StringRefCount(UnicodeString(Params^[0]^));
end;

// ------------------------------
// Time & Date
// ------------------------------
procedure _GetTickCount(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := SysUtils.GetTickCount64();
end;

procedure _MarkTime(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := MarkTime();
end;

procedure _UnixTime(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := DateUtils.DateTimeToUnix(Now());
end;

procedure _Now(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := SysUtils.Now();
end;

procedure _Date(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := SysUtils.Date();
end;

procedure _Time(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := SysUtils.Time();
end;

procedure _EncodeDate(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := SysUtils.EncodeDate(Int64(Params^[0]^), Int64(Params^[1]^), Int64(Params^[2]^));
end;

procedure _EncodeTime(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := SysUtils.EncodeTime(Int64(Params^[0]^), Int64(Params^[1]^), Int64(Params^[2]^), Int64(Params^[3]^));
end;

procedure _DecodeDate(const Params: PParamArray); cdecl;
var
  y, m, d: Word;
begin
  SysUtils.DecodeDate(Double(Params^[0]^), y, m, d);
  PInt64(Params^[1])^ := y;
  PInt64(Params^[2])^ := m;
  PInt64(Params^[3])^ := d;
end;

procedure _DecodeTime(const Params: PParamArray); cdecl;
var
  h, m, s, ms: Word;
begin
  SysUtils.DecodeTime(Double(Params^[0]^), h, m, s, ms);
  PInt64(Params^[1])^ := h;
  PInt64(Params^[2])^ := m;
  PInt64(Params^[3])^ := s;
  PInt64(Params^[4])^ := ms;
end;

procedure _DateTimeToUnix(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := DateUtils.DateTimeToUnix(Double(Params^[0]^));
end;

procedure _UnixToDateTime(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := DateUtils.UnixToDateTime(Int64(Params^[0]^));
end;

procedure _FormatDateTime(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := SysUtils.FormatDateTime(PAnsiString(Params^[0])^, Double(Params^[1]^));
end;

procedure _Sleep(const Params: PParamArray); cdecl;
begin
  if Int64(Params^[0]^) > 0 then
    SignalWait(nil, Int64(Params^[0]^))
  else
    Sleep(0);
end;

// ------------------------------
// String Conversions
// ------------------------------
procedure _IntToStr(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := IntToStr(Int64(Params^[0]^));
end;

procedure _UIntToStr(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := IntToStr(UInt64(Params^[0]^));
end;

procedure _FloatToStr(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := FloatToStr(Double(Params^[0]^));
end;

procedure _PtrToStr(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := IntToHex(PtrUInt(Params^[0]^));
end;

procedure _StrToInt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := StrToInt64Def(PAnsiString(Params^[0])^, 0);
end;

procedure _Halt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  raise EXprHalt.Create('Halt');
end;

procedure _StrToIntDef(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := StrToInt64Def(AnsiString(Params^[0]^), Int64(Params^[1]^));
end;

procedure _IntToHex(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := IntToHex(Int64(Params^[0]^), Int64(Params^[1]^));
end;

procedure _StrToFloat(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := StrToFloatDef(PAnsiString(Params^[0])^, 0.0);
end;

procedure _StrToFloatDef(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := StrToFloatDef(PAnsiString(Params^[0])^, PDouble(Params^[1])^);
end;

// ------------------------------
// Character/Ordinal Conversions
// ------------------------------
procedure _Ord(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Ord(AnsiChar(Params^[0]^));
end;

procedure _Chr(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiChar(Result^) := Chr(Int64(Params^[0]^));
end;

// ------------------------------
// String
// ------------------------------
procedure _Lowercase(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := Lowercase(AnsiString(Params^[0]^));
end;

procedure _Uppercase(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := Uppercase(AnsiString(Params^[0]^));
end;

procedure _Capitalize(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := AnsiProperCase(AnsiString(Params^[0]^),[#32]);
end;

// ------------------------------
// Format helper
// ------------------------------
procedure _FormatInt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := Format(AnsiString(Params^[0]^), [Int64(Params^[1]^)]);
end;

// A printf spec ('%.2f') goes to Format. Without a `%` the spec is a Pascal
// picture ('0.00', '#,##0.0'), as Pascal's FormatFloat takes it.
procedure _FormatFloat(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  if Pos('%', AnsiString(Params^[0]^)) > 0 then
    AnsiString(Result^) := Format(AnsiString(Params^[0]^), [Double(Params^[1]^)])
  else
    AnsiString(Result^) := FormatFloat(AnsiString(Params^[0]^), Double(Params^[1]^));
end;

procedure _FormatStr(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := Format(AnsiString(Params^[0]^), [AnsiString(Params^[1]^)]);
end;

// ------------------------------
// Math
// ------------------------------
procedure _Inc64(const Params: PParamArray); cdecl;
begin
  Inc(Int64(Params^[0]^));
end;

procedure _Dec64(const Params: PParamArray); cdecl;
begin
  Dec(Int64(Params^[0]^));
end;

procedure _RandInt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  if Int64(Params^[1]^) <= Int64(Params^[0]^) then
    Int64(Result^) := Int64(Params^[0]^)
  else
    Int64(Result^) := System.Random(Int64(Params^[1]^) - Int64(Params^[0]^) + 1) + Int64(Params^[0]^);
end;

procedure _RandomFloat(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := Random();
end;

procedure _Sin(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := Sin(Double(Params^[0]^));
end;

procedure _Cos(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := Cos(Double(Params^[0]^));
end;

procedure _Sqrt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := Sqrt(Double(Params^[0]^));
end;

procedure _Ln(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := Ln(Double(Params^[0]^));
end;

procedure _Trunc(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Trunc(Double(Params^[0]^));
end;

procedure _Floor(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Floor(Double(Params^[0]^));
end;

procedure _Ceil(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Ceil(Double(Params^[0]^));
end;

procedure _Round(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Round(Double(Params^[0]^));
end;

procedure _RoundTo(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := RoundTo(Double(Params^[0]^), TRoundToRange(-Int64(Params^[1]^)));
end;

procedure _AbsInt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Abs(Int64(Params^[0]^));
end;

procedure _AbsFloat(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := Abs(Double(Params^[0]^));
end;

procedure _MinInt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Min(Int64(Params^[0]^), Int64(Params^[1]^));
end;

procedure _MaxInt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Max(Int64(Params^[0]^), Int64(Params^[1]^));
end;

procedure _Tan(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := Tan(Double(Params^[0]^));
end;

procedure _ArcTan(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := ArcTan(Double(Params^[0]^));
end;

procedure _ArcSin(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := ArcSin(Double(Params^[0]^));
end;

procedure _ArcCos(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := ArcCos(Double(Params^[0]^));
end;

procedure _ArcTan2(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := ArcTan2(Double(Params^[0]^), Double(Params^[1]^));
end;

procedure _Exp(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := Exp(Double(Params^[0]^));
end;

procedure _Frac(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := Frac(Double(Params^[0]^));
end;

procedure _Power(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := Power(Double(Params^[0]^), Double(Params^[1]^));
end;


// -----------------------------------
// File & Directory Manipulation
// -----------------------------------
procedure _FileExists(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := SysUtils.FileExists(PAnsiString(Params^[0])^);
end;

procedure _DirectoryExists(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := SysUtils.DirectoryExists(PAnsiString(Params^[0])^);
end;

procedure _DeleteFile(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := SysUtils.DeleteFile(PAnsiString(Params^[0])^);
end;

procedure _ExtractFilePath(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := SysUtils.ExtractFilePath(PAnsiString(Params^[0])^);
end;

procedure _ExtractFileName(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := SysUtils.ExtractFileName(PAnsiString(Params^[0])^);
end;

// Text output without a line break, for Write-style statements (XTree_Write)
procedure _WriteNoLn(const Params: PParamArray; const Result: Pointer); cdecl;
var
  Interp: ^TInterpreter;
  Current, BC: Pointer;
begin
  XprGetCurrentContext(Current, BC);
  Interp := Current;
  Interp^.WriteOutput(PAnsiString(Params^[0])^, False);
end;

// Ordinal string comparison: <0, 0, >0
procedure _StrCompare(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt64(Result)^ := CompareStr(PAnsiString(Params^[0])^, PAnsiString(Params^[1])^);
end;

// Right-align a value's text in Width characters (Pascal `x:w`)
procedure _PadLeft(const Params: PParamArray; const Result: Pointer); cdecl;
var S: AnsiString; W: Int64;
begin
  S := PAnsiString(Params^[0])^;
  W := PInt64(Params^[1])^;
  if Length(S) < W then S := StringOfChar(' ', W - Length(S)) + S;
  PAnsiString(Result)^ := S;
end;

// Fixed-point float text with Decimals digits, right-aligned (Pascal `x:w:d`)
procedure _FormatFixed(const Params: PParamArray; const Result: Pointer); cdecl;
var S: AnsiString; W, D: Int64; FS: TFormatSettings;
begin
  FS := DefaultFormatSettings;
  FS.DecimalSeparator := '.';
  W := PInt64(Params^[1])^;
  D := PInt64(Params^[2])^;
  if D < 0 then D := 0;
  S := FloatToStrF(PDouble(Params^[0])^, ffFixed, 18, D, FS);
  if Length(S) < W then S := StringOfChar(' ', W - Length(S)) + S;
  PAnsiString(Result)^ := S;
end;

procedure _ExtractFileExt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := SysUtils.ExtractFileExt(PAnsiString(Params^[0])^);
end;

procedure _GetFileSize(const Params: PParamArray; const Result: Pointer); cdecl;
var
  H: THandle;
begin
  // read-only open, so read-only files work too
  H := FileOpen(PAnsiString(Params^[0])^, fmOpenRead or fmShareDenyNone);
  if H = THandle(-1) then
    Int64(Result^) := -1
  else
  begin
    Int64(Result^) := FileSeek(H, Int64(0), fsFromEnd);
    FileClose(H);
  end;
end;

procedure _ReadFile(const Params: PParamArray; const Result: Pointer); cdecl;
var
  Stream: TMemoryStream;
  S: AnsiString;
begin
  if SysUtils.FileExists(PAnsiString(Params^[0])^) then
  begin
    Stream := TMemoryStream.Create;
    try
      Stream.LoadFromFile(PAnsiString(Params^[0])^);
      SetLength(S, Stream.Size);
      if Stream.Size > 0 then
        Stream.ReadBuffer(S[1], Stream.Size);
      AnsiString(Result^) := S;
    finally
      Stream.Free;
    end;
  end else
    AnsiString(Result^) := '';
end;

procedure _WriteFile(const Params: PParamArray; const Result: Pointer); cdecl;
var
  Stream: TMemoryStream;
  S: AnsiString;
begin
  Stream := TMemoryStream.Create;
  try
    S := PAnsiString(Params^[1])^;
    if Length(S) > 0 then
      Stream.WriteBuffer(S[1], Length(S));
    try
      Stream.SaveToFile(PAnsiString(Params^[0])^);
      Boolean(Result^) := True;
    except
      Boolean(Result^) := False;
    end;
  finally
    Stream.Free;
  end;
end;

procedure _AppendFile(const Params: PParamArray; const Result: Pointer); cdecl;
var
  Stream: TMemoryStream;
  S: AnsiString;
begin
  Stream := TMemoryStream.Create;
  try
    if SysUtils.FileExists(PAnsiString(Params^[0])^) then
      Stream.LoadFromFile(PAnsiString(Params^[0])^);
    Stream.Position := Stream.Size;
    S := PAnsiString(Params^[1])^;
    if Length(S) > 0 then
      Stream.WriteBuffer(S[1], Length(S));
    try
      Stream.SaveToFile(PAnsiString(Params^[0])^);
      Boolean(Result^) := True;
    except
      Boolean(Result^) := False;
    end;
  finally
    Stream.Free;
  end;
end;

// -----------------------------------
// Pointer Manipulation
// -----------------------------------
procedure _FreeMem(const Params: PParamArray); cdecl;
begin
  FreeMem(Pointer(Params^[0]^));
end;

procedure _AllocMem(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Pointer(Result^) := AllocMem(SizeInt(Params^[0]^));
end;

procedure _GetMem(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Pointer(Result^) := GetMem(SizeInt(Params^[0]^));
end;

procedure _ReallocMem(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Pointer(Result^) := ReAllocMem(PPointer(Params^[0])^, SizeInt(Params^[1]^));
end;

procedure _FillByte(const Params: PParamArray); cdecl;
begin
  FillByte(Pointer(Params^[0]^)^, SizeInt(Params^[1]^), Byte(Params^[2]^));
end;

procedure _Move(const Params: PParamArray); cdecl;
begin
  Move(Pointer(Params^[0]^)^, Pointer(Params^[1]^)^, SizeInt(Params^[2]^));
end;

procedure _GetMemoryManager(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  GetMemoryManager(TMemoryManager(Result^));
end;

// ---- threading
procedure _ThreadJoin(const Params: PParamArray; const Result: Pointer); cdecl;
var Outside: Int32;
begin
  Outside := XprStepOut();
  WaitForThreadTerminate(TThreadID(Int64(Params^[0]^)), High(LongInt));
  UInt32(Result^) := CloseThread(TThreadID(Int64(Params^[0]^)));
  XprStepIn(Outside);
end;

// The fields of a TSignal: see system/threading.xpr
procedure _SignalSet(const Params: PParamArray); cdecl;
begin
  SignalSet(PPointer(Params^[0])^);
end;

procedure _MainThreadRun(const Params: PParamArray); cdecl;
begin
  RunOnMainThread(TMainThreadJob(PPointer(Params^[0])^));
end;

procedure _SignalReset(const Params: PParamArray); cdecl;
begin
  SignalReset(PPointer(Params^[0])^);
end;

procedure _SignalWait(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := SignalWait(PPointer(Params^[0])^, Int64(Params^[1]^));
end;

procedure _ThreadSuspend(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  UInt32(Result^) := SuspendThread(TThreadID(Int64(Params^[0]^)));
end;

procedure _ThreadResume(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  UInt32(Result^) := ResumeThread(TThreadID(Int64(Params^[0]^)));
end;

procedure _ThreadClose(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  UInt32(Result^) := CloseThread(TThreadID(Int64(Params^[0]^)));
end;

procedure _ThreadID(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  UInt64(Result^) := UInt64(PtrUInt(GetThreadID)); // pthread_t is 64-bit on Unix
end;

// the exception that is being handled, without a reference of its own
procedure _HandledException(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PPointer(Result)^ := GHandledException;
end;

procedure _CSInit(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Pointer(Result^) := GetMem(SizeOf(TRTLCriticalSection));
  InitCriticalSection(TRTLCriticalSection(Pointer(Result^)^));
  //Pointer(Params^[0]^) := Pointer(Result^)
end;

procedure _CSLock(const Params: PParamArray); cdecl;
var Outside: Int32;
begin
  {$IFNDEF EXPRESS}
  if TryEnterCriticalSection(PRTLCriticalSection(PPointer(Params^[0])^)^) <> 0 then Exit;
  {$ENDIF}
  Outside := XprStepOut();
  EnterCriticalSection(PRTLCriticalSection(PPointer(Params^[0])^)^);
  XprStepIn(Outside);
end;

procedure _CSTryLock(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PBoolean(Result)^ := TryEnterCriticalSection(PRTLCriticalSection(PPointer(Params^[0])^)^) <> 0;
end;

procedure _CSUnlock(const Params: PParamArray); cdecl;
begin
  LeaveCriticalSection(PRTLCriticalSection(PPointer(Params^[0])^)^);
end;

procedure _CSDestroy(const Params: PParamArray); cdecl;
begin
  DoneCriticalSection(PRTLCriticalSection(PPointer(Params^[0])^)^);
  FreeMem(PPointer(Params^[0])^);
  PPointer(Params^[0])^ := nil;
end;


// ------------------------------
// FFI / Dynamic Library Loading
// ------------------------------

procedure _LoadLib(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Int64(LoadLibrary(PAnsiString(Params^[0])^));
end;

procedure _FreeLib(const Params: PParamArray); cdecl;
begin
  FreeLibrary(TLibHandle(Int64(Params^[0]^)));
end;

procedure _GetProc(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Int64(PtrUInt(GetProcAddress(TLibHandle(Int64(Params^[0]^)),  PAnsiString(Params^[1])^)));
end;


procedure _FreeCallback(const Params: PParamArray); cdecl;
var FuncPtr: Pointer;
begin
  FuncPtr := Pointer(Params^[0]^);
  XprUnregisterAndFreeClosure(FuncPtr);
end;


// ------------------------------
// Sockets
// ------------------------------

procedure _fpSocket(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpSocket(
    Int32(Params^[0]^),
    Int32(Params^[1]^),
    Int32(Params^[2]^)
  );
end;

procedure _fpConnect(const Params: PParamArray; const Result: Pointer); cdecl;
var Outside: Int32;
begin
  Outside := XprStepOut();
  Int32(Result^) := fpConnect(
    Int32(Params^[0]^),
    PSockAddr(Params^[1]^),
    Int32(Params^[2]^)
  );
  XprStepIn(Outside);
end;

procedure _fpBind(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpBind(
    Int32(Params^[0]^),
    PSockAddr(Params^[1]^),
    TSockLen(Params^[2]^)
  );
end;

procedure _fpListen(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpListen(
    Int32(Params^[0]^),
    Int32(Params^[1]^)
  );
end;

procedure _fpAccept(const Params: PParamArray; const Result: Pointer); cdecl;
var Outside: Int32;
begin
  Outside := XprStepOut();
  Int32(Result^) := fpAccept(
    Int32(Params^[0]^),
    PSockAddr(Params^[1]^),
    PSockLen(Params^[2])
  );
  XprStepIn(Outside);
end;

procedure _fpRecv(const Params: PParamArray; const Result: Pointer); cdecl;
var Outside: Int32;
begin
  Outside := XprStepOut();
  Int32(Result^) := fpRecv(
    Int32(Params^[0]^),
    Pointer(Params^[1]^),
    Int32(Params^[2]^),
    Int32(Params^[3]^)
  );
  XprStepIn(Outside);
end;

procedure _fpRecvFrom(const Params: PParamArray; const Result: Pointer); cdecl;
var Outside: Int32;
begin
  Outside := XprStepOut();
  Int32(Result^) := fpRecvFrom(
    Int32(Params^[0]^),
    Pointer(Params^[1]^),
    Int32(Params^[2]^),
    Int32(Params^[3]^),
    PSockAddr(Params^[4]^),
    PSockLen(Params^[5])
  );
  XprStepIn(Outside);
end;

procedure _fpSend(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpSend(
    Int32(Params^[0]^),
    Pointer(Params^[1]^),
    Int32(Params^[2]^),
    Int32(Params^[3]^)
  );
end;

procedure _fpSendTo(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpSendTo(
    Int32(Params^[0]^),
    Pointer(Params^[1]^),
    Int32(Params^[2]^),
    Int32(Params^[3]^),
    PSockAddr(Params^[4]^),
    TSockLen(Params^[5]^)
  );
end;

procedure _fpClose(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := CloseSocket(Int32(Params^[0]^));
end;

procedure _fpSetSockOpt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpSetSockOpt(
    Int32(Params^[0]^),
    Int32(Params^[1]^),
    Int32(Params^[2]^),
    Pointer(Params^[3]^),
    Int32(Params^[4]^)
  );
end;

procedure _fpGetSockOpt(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpGetSockOpt(
    Int32(Params^[0]^),
    Int32(Params^[1]^),
    Int32(Params^[2]^),
    Pointer(Params^[3]^),
    PSockLen(Params^[4])
  );
end;

procedure _fpSelect(const Params: PParamArray; const Result: Pointer); cdecl;
var Outside: Int32;
begin
  Outside := XprStepOut();
  {$IFDEF UNIX}
  Int32(Result^) := BaseUnix.fpSelect(
    Int32(Params^[0]^),
    PFDSet(Pointer(Params^[1]^)),
    PFDSet(Pointer(Params^[2]^)),
    PFDSet(Pointer(Params^[3]^)),
    PTimeVal(Pointer(Params^[4]^))
  );
  {$ELSE}
  Int32(Result^) := -1; // not available on this platform yet
  {$ENDIF}
  XprStepIn(Outside);
end;

procedure _fpShutdown(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpShutdown(
    Int32(Params^[0]^),
    Int32(Params^[1]^)
  );
end;

procedure _fpGetSockName(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpGetSockName(
    Int32(Params^[0]^),
    PSockAddr(Params^[1]^),
    PSockLen(Params^[2]^)
  );
end;

procedure _fpGetPeerName(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpGetPeerName(
    Int32(Params^[0]^),
    PSockAddr(Params^[1]^),
    PSockLen(Params^[2]^)
  );
end;


// ------------------------------
// Networking
// ------------------------------

procedure _htons(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  UInt16(Result^) := htons(UInt16(Params^[0]^));
end;

procedure _htonl(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  UInt32(Result^) := htonl(UInt32(Params^[0]^));
end;

procedure _ntohs(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  UInt16(Result^) := ntohs(UInt16(Params^[0]^));
end;

procedure _ntohl(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  UInt32(Result^) := ntohl(UInt32(Params^[0]^));
end;



// ------------------------------
// Serial
// ------------------------------

procedure _SerOpen(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := SerOpen(string(Params^[0]^));
end;

procedure _SerClose(const Params: PParamArray); cdecl;
begin
  SerClose(Int32(Params^[0]^));
end;

procedure _SerSetParams(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  SerSetParams(
    TSerialHandle(Params^[0]^),
    Int32(Params^[1]^),
    Int32(Params^[2]^),
    TParityType(Params^[3]^),
    Int32(Params^[4]^),
    TSerialFlags(Params^[5]^)
  );
end;

procedure _SerRead(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := SerRead(
    Int32(Params^[0]^),
    PChar(Params^[1]^)^,
    Int32(Params^[2]^)
  );
end;

procedure _SerWrite(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := SerWrite(
    Int32(Params^[0]^),
    PChar(Params^[1]^)^,
    Int32(Params^[2]^)
  );
end;

procedure _SerSync(const Params: PParamArray); cdecl;
begin
  SerSync(Int32(Params^[0]^));
end;

procedure _SerFlushOutput(const Params: PParamArray); cdecl;
begin
  SerFlushOutput(Int32(Params^[0]^));
end;



// ------------------------------
// What the units in system/rtl are made of: number formatting, files by
// handle, folders and the process
// ------------------------------

// Fmt is Ord(TFloatFormat). The separators are the unit's to put in
procedure _FloatToStrF(const Params: PParamArray; const Result: Pointer); cdecl;
var Settings: TFormatSettings;
begin
  Settings := DefaultFormatSettings;
  Settings.DecimalSeparator  := '.';
  Settings.ThousandSeparator := ',';
  AnsiString(Result^) := FloatToStrF(Double(Params^[0]^), TFloatFormat(Int64(Params^[1]^)),
    Int64(Params^[2]^), Int64(Params^[3]^), Settings);
end;

procedure _FileOpen(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Int64(FileOpen(AnsiString(Params^[0]^), Int64(Params^[1]^)));
end;

procedure _FileCreate(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Int64(FileCreate(AnsiString(Params^[0]^)));
end;

procedure _StdHandle(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  case Int64(Params^[0]^) of
    0: Int64(Result^) := Int64(StdInputHandle);
    1: Int64(Result^) := Int64(StdOutputHandle);
  else
    Int64(Result^) := Int64(StdErrorHandle);
  end;
end;

procedure _FileRead(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := FileRead(THandle(Int64(Params^[0]^)), PByte(Params^[1]^)^, Int64(Params^[2]^));
end;

procedure _FileWrite(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := FileWrite(THandle(Int64(Params^[0]^)), PByte(Params^[1]^)^, Int64(Params^[2]^));
end;

procedure _FileSeek(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := FileSeek(THandle(Int64(Params^[0]^)), Int64(Params^[1]^), Int64(Params^[2]^));
end;

procedure _FileClose(const Params: PParamArray); cdecl;
begin
  FileClose(THandle(Int64(Params^[0]^)));
end;

procedure _FileTruncate(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := FileTruncate(THandle(Int64(Params^[0]^)), Int64(Params^[1]^));
end;

procedure _RenameFile(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := RenameFile(AnsiString(Params^[0]^), AnsiString(Params^[1]^));
end;

procedure _CreateDir(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := CreateDir(AnsiString(Params^[0]^));
end;

procedure _RemoveDir(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := RemoveDir(AnsiString(Params^[0]^));
end;

procedure _GetCurrentDir(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := GetCurrentDir();
end;

procedure _SetCurrentDir(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := SetCurrentDir(AnsiString(Params^[0]^));
end;

procedure _FileAge(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := FileAge(AnsiString(Params^[0]^));
end;

procedure _FileSetDate(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := FileSetDate(AnsiString(Params^[0]^), Int64(Params^[1]^));
end;

procedure _FileDateToDateTime(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := FileDateToDateTime(Int64(Params^[0]^));
end;

procedure _DateTimeToFileDate(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := DateTimeToFileDate(Double(Params^[0]^));
end;

// All that is in a folder: name, attributes, size and age of each entry, with
// a #0 after every one of the four
procedure _ListDir(const Params: PParamArray; const Result: Pointer); cdecl;
var
  Found: TSearchRec;
  S: AnsiString;
begin
  S := '';
  if FindFirst(AnsiString(Params^[0]^), faAnyFile, Found) = 0 then
    repeat
      S := S + Found.Name + #0 + IntToStr(Found.Attr) + #0 + IntToStr(Found.Size) + #0 + IntToStr(Found.Time) + #0;
    until FindNext(Found) <> 0;
  FindClose(Found);
  AnsiString(Result^) := S;
end;

procedure _GetEnv(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := GetEnvironmentVariable(AnsiString(Params^[0]^));
end;

procedure _ProgramArgCount(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := ParamCount();
end;

procedure _ProgramArg(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := ParamStr(Int64(Params^[0]^));
end;

procedure _GetProcessID(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := GetProcessID();
end;

procedure _GetLastOSError(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := GetLastOSError();
end;

procedure _SysErrorMessage(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := SysErrorMessage(Int64(Params^[0]^));
end;

// Runs a program and waits for it. Its arguments come joined by #0.
procedure _Execute(const Params: PParamArray; const Result: Pointer); cdecl;
var
  Args: TStringArray;
begin
  Args := nil;
  if AnsiString(Params^[1]^) <> '' then Args := AnsiString(Params^[1]^).Split([#0]);
  Int64(Result^) := ExecuteProcess(AnsiString(Params^[0]^), Args);
end;

// bytes on the drive (0: the current one), or -1
procedure _DiskFree(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := DiskFree(Int64(Params^[0]^));
end;

procedure _DiskSize(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := DiskSize(Int64(Params^[0]^));
end;

procedure _FileSetAttr(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := FileSetAttr(AnsiString(Params^[0]^), Int64(Params^[1]^));
end;

// what a symbolic link points at, or ''
procedure _ReadLink(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := {$IFDEF UNIX}fpReadLink(AnsiString(Params^[0]^)){$ELSE}''{$ENDIF};
end;

procedure _EnvCount(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := GetEnvironmentVariableCount();
end;

procedure _EnvString(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := GetEnvironmentString(Int64(Params^[0]^));
end;

// String (UTF-8) and UnicodeString (UTF-16)
procedure _ToWide(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  UnicodeString(Result^) := UTF8Decode(AnsiString(Params^[0]^));
end;

procedure _ToUTF8(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := RawByteString(UTF8Encode(UnicodeString(Params^[0]^)));
  SetCodePage(RawByteString(Result^), CP_ACP, False);
end;

procedure _WideAdd(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  UnicodeString(Result^) := UnicodeString(Params^[0]^) + UnicodeString(Params^[1]^);
end;

// by the numbers of the characters
procedure _WideCompare(const Params: PParamArray; const Result: Pointer); cdecl;
var
  A, B: UnicodeString;
  i: SizeInt;
begin
  A := UnicodeString(Params^[0]^);
  B := UnicodeString(Params^[1]^);
  Int64(Result^) := Length(A) - Length(B);
  for i := 1 to Min(Length(A), Length(B)) do
    if A[i] <> B[i] then
    begin
      Int64(Result^) := Ord(A[i]) - Ord(B[i]);
      Exit;
    end;
end;

// minutes to add to local time for UTC
procedure _LocalTimeOffset(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := GetLocalTimeOffset();
end;
