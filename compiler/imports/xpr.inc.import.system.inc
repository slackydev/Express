{ ============================================================================ }
{                          NATIVE FPC IMPLEMENTATIONS                          }
{ ============================================================================ }
// File: xpr.inc.import.system.inc

const
  // Text of numbers and dates is the same everywhere, whatever the system is set to
  Plain: TFormatSettings = (
    CurrencyFormat: 1;
    NegCurrFormat: 5;
    ThousandSeparator: ',';
    DecimalSeparator: '.';
    CurrencyDecimals: 2;
    DateSeparator: '-';
    TimeSeparator: ':';
    ListSeparator: ',';
    CurrencyString: '$';
    ShortDateFormat: 'd/m/y';
    LongDateFormat: 'dd" "mmmm" "yyyy';
    TimeAMString: 'AM';
    TimePMString: 'PM';
    ShortTimeFormat: 'hh:nn';
    LongTimeFormat: 'hh:nn:ss';
    ShortMonthNames: ('Jan','Feb','Mar','Apr','May','Jun','Jul','Aug','Sep','Oct','Nov','Dec');
    LongMonthNames: ('January','February','March','April','May','June','July','August','September','October','November','December');
    ShortDayNames: ('Sun','Mon','Tue','Wed','Thu','Fri','Sat');
    LongDayNames: ('Sunday','Monday','Tuesday','Wednesday','Thursday','Friday','Saturday');
    TwoDigitYearCenturyWindow: 50;
  );

// A path, or other text for the system: the program's text is UTF-8
function Wide(P: Pointer): UnicodeString;
begin
  Result := UTF8Decode(PRawByteString(P)^);
end;

procedure _AtomicIncRef(const Params: PParamArray); cdecl;
begin
  KeepValue(Pointer(Params^[0]^));
end;

// Frees an object that lost its last reference, and what it alone kept. Returns
// an object whose Free has to run first: see __object_free (system/internals.xpr).
procedure _ObjectRelease(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Pointer(Result^) := ReleaseObject(Pointer(Params^[0]^), Boolean(Params^[1]^));
end;

procedure _ObjectFreeBody(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Pointer(Result^) := ClassOf(Pointer(Params^[0]^))^.FreeBody;
end;

// What SetLen calls for a length that no memory has room for
procedure _OutOfMemory(const Params: PParamArray); cdecl;
begin
  raise EOutOfMemory.Create('Out of memory');
end;

// SetLen of an array whose items need no disposal and no assign (no
// managed items): __array_setlength (system/internals.xpr) for that case,
// done natively.
// (p: Pointer; NewLen, ElSize: Int): Pointer
procedure _ArraySetLengthRaw(const Params: PParamArray; const Result: Pointer); cdecl;
var
  p, NewP: PByte;
  NewLen, ElSize, OldLen, Size: SizeInt;
begin
  p      := PByte(Params^[0]^);
  NewLen := SizeInt(Params^[1]^);
  ElSize := SizeInt(Params^[2]^);
  if NewLen < 0 then NewLen := 0;
  OldLen := 0;
  if p <> nil then OldLen := PSizeInt(p)[-1] + 1;
  Size := NewLen * ElSize + ARRAY_HEADER;

  // of others too, or a constant: a new array gets a copy
  if (p = nil) or (PSizeInt(p)[-2] <> 1) then
  begin
    NewP := nil;
    if NewLen > 0 then
    begin
      NewP := AllocMem(Size) + ARRAY_HEADER;
      PSizeInt(NewP)[-2] := 1;
      PSizeInt(NewP)[-1] := NewLen - 1;
      if NewLen < OldLen then OldLen := NewLen;
      if OldLen > 0 then Move(p^, NewP^, OldLen * ElSize);
    end;
    DropArray(p);
    PPointer(Result)^ := NewP;
    Exit;
  end;

  // the last owner: in place
  p := p - ARRAY_HEADER;
  if NewLen = 0 then
  begin
    FreeMem(p);
    PPointer(Result)^ := nil;
    Exit;
  end;
  if SizeInt(MemSize(p)) < Size then             p := ReallocMem(p, WithRoom(Size))
  else if SizeInt(MemSize(p)) > 2 * Size + 64 then p := ReallocMem(p, Size);
  p := p + ARRAY_HEADER;
  PSizeInt(p)[-1] := NewLen - 1;
  if NewLen > OldLen then FillChar(p[OldLen * ElSize], (NewLen - OldLen) * ElSize, 0);
  PPointer(Result)^ := p;
end;

procedure _AtomicDecRef(const Params: PParamArray); cdecl;
var p: PSizeInt;
begin
  p := PSizeInt(Pointer(Params^[0]^) - ARRAY_HEADER);
  if p^ > 0 then InterlockedDecrement64(p^); // a constant keeps its -1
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

// The runtime class name of an object (TObject.ClassName): the header
// before the fields holds the index of its class table, which carries the name.
procedure _ClassNameOf(const Params: PParamArray; const Result: Pointer); cdecl;
var Obj: Pointer;
begin
  Obj := PPointer(Params^[0])^;
  if Obj = nil then PAnsiString(Result)^ := ''
  else              PAnsiString(Result)^ := ClassOf(Obj)^.Name;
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
  AnsiString(Result^) := SysUtils.FormatDateTime(PAnsiString(Params^[0])^, Double(Params^[1]^), Plain);
end;

procedure _Sleep(const Params: PParamArray); cdecl;
begin
  if Int64(Params^[0]^) >= 0 then Sleep(Int64(Params^[0]^));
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
  AnsiString(Result^) := FloatToStr(Double(Params^[0]^), Plain);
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
  HaltProgram(0);
end;

procedure _HaltCode(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  HaltProgram(Int64(Params^[0]^));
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
  Double(Result^) := StrToFloatDef(PAnsiString(Params^[0])^, 0.0, Plain);
end;

procedure _StrToFloatDef(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Double(Result^) := StrToFloatDef(PAnsiString(Params^[0])^, PDouble(Params^[1])^, Plain);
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
  AnsiString(Result^) := Format(AnsiString(Params^[0]^), [Int64(Params^[1]^)], Plain);
end;

// A printf spec ('%.2f') goes to Format. Without a `%` the spec is a Pascal
// picture ('0.00', '#,##0.0'), as Pascal's FormatFloat takes it.
procedure _FormatFloat(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  if Pos('%', AnsiString(Params^[0]^)) > 0 then
    AnsiString(Result^) := Format(AnsiString(Params^[0]^), [Double(Params^[1]^)], Plain)
  else
    AnsiString(Result^) := FormatFloat(AnsiString(Params^[0]^), Double(Params^[1]^), Plain);
end;

procedure _FormatStr(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  AnsiString(Result^) := Format(AnsiString(Params^[0]^), [AnsiString(Params^[1]^)], Plain);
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
  Int64(Result^) := Floor64(Double(Params^[0]^));
end;

procedure _Ceil(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := Ceil64(Double(Params^[0]^));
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
  Boolean(Result^) := SysUtils.FileExists(Wide(Params^[0]));
end;

procedure _DirectoryExists(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := SysUtils.DirectoryExists(Wide(Params^[0]));
end;

procedure _DeleteFile(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := SysUtils.DeleteFile(Wide(Params^[0]));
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
begin
  CurrentThread()^.Owner.Write(PPChar(Params^[0])^, Length(PAnsiString(Params^[0])^), False);
end;

// The same, to stderr
procedure _WriteError(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  CurrentThread()^.Owner.WriteError(PPChar(Params^[0])^, Length(PAnsiString(Params^[0])^));
end;

procedure _ParamCount(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int64(Result^) := High(CurrentThread()^.Owner.Arguments);
  if Int64(Result^) < 0 then Int64(Result^) := System.ParamCount();
end;

procedure _ParamStr(const Params: PParamArray; const Result: Pointer); cdecl;
var
  Owner: TProgram;
  i: Int64;
begin
  Owner := CurrentThread()^.Owner;
  i     := Int64(Params^[0]^);
  if (i = 0) or (Length(Owner.Arguments) = 0) then
    AnsiString(Result^) := System.ParamStr(i)
  else if (i > 0) and (i < Length(Owner.Arguments)) then
    AnsiString(Result^) := Owner.Arguments[i]
  else
    AnsiString(Result^) := '';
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
var S: AnsiString; W, D: Int64;
begin
  W := PInt64(Params^[1])^;
  D := PInt64(Params^[2])^;
  if D < 0 then D := 0;
  S := FloatToStrF(PDouble(Params^[0])^, ffFixed, 18, D, Plain);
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
  H := FileOpen(Wide(Params^[0]), fmOpenRead or fmShareDenyNone);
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
  H: THandle;
  S: AnsiString;
  Size, Done: Int64;
  n: LongInt;
begin
  S := '';
  H := FileOpen(Wide(Params^[0]), fmOpenRead or fmShareDenyNone);
  if H <> THandle(-1) then
  begin
    Size := FileSeek(H, Int64(0), fsFromEnd);
    FileSeek(H, Int64(0), fsFromBeginning);
    if Size > 0 then SetLength(S, Size);
    Done := 0;
    while Done < Size do
    begin
      n := FileRead(H, S[Done + 1], Min(Size - Done, 1 shl 30));
      if n <= 0 then Break;
      Inc(Done, n);
    end;
    SetLength(S, Done);
    FileClose(H);
  end;
  AnsiString(Result^) := S;
end;

function PutFile(H: THandle; const S: AnsiString): Boolean;
var
  Done: Int64;
  n: LongInt;
begin
  if H = THandle(-1) then Exit(False);
  FileSeek(H, Int64(0), fsFromEnd);
  Done := 0;
  while Done < Length(S) do
  begin
    n := FileWrite(H, S[Done + 1], Min(Length(S) - Done, 1 shl 30));
    if n <= 0 then Break;
    Inc(Done, n);
  end;
  FileClose(H);
  Result := Done = Length(S);
end;

procedure _WriteFile(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Boolean(Result^) := PutFile(FileCreate(Wide(Params^[0])), PAnsiString(Params^[1])^);
end;

procedure _AppendFile(const Params: PParamArray; const Result: Pointer); cdecl;
var H: THandle;
begin
  H := FileOpen(Wide(Params^[0]), fmOpenWrite or fmShareDenyWrite);
  if H = THandle(-1) then H := FileCreate(Wide(Params^[0]));
  Boolean(Result^) := PutFile(H, PAnsiString(Params^[1])^);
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
begin
  WaitForThreadTerminate(TThreadID(Int64(Params^[0]^)), High(LongInt));
  UInt32(Result^) := CloseThread(TThreadID(Int64(Params^[0]^)));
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

procedure _CSInit(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Pointer(Result^) := GetMem(SizeOf(TRTLCriticalSection));
  InitCriticalSection(TRTLCriticalSection(Pointer(Result^)^));
  //Pointer(Params^[0]^) := Pointer(Result^)
end;

procedure _CSLock(const Params: PParamArray); cdecl;
begin
  EnterCriticalSection(PRTLCriticalSection(PPointer(Params^[0])^)^);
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
  Int64(Result^) := Int64(LoadLibrary(Wide(Params^[0])));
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
begin
  FreeCallback(Pointer(Params^[0]^));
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
begin
  Int32(Result^) := fpConnect(
    Int32(Params^[0]^),
    PSockAddr(Params^[1]^),
    Int32(Params^[2]^)
  );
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
begin
  Int32(Result^) := fpAccept(
    Int32(Params^[0]^),
    PSockAddr(Params^[1]^),
    PSockLen(Params^[2])
  );
end;

procedure _fpRecv(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpRecv(
    Int32(Params^[0]^),
    Pointer(Params^[1]^),
    Int32(Params^[2]^),
    Int32(Params^[3]^)
  );
end;

procedure _fpRecvFrom(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpRecvFrom(
    Int32(Params^[0]^),
    Pointer(Params^[1]^),
    Int32(Params^[2]^),
    Int32(Params^[3]^),
    PSockAddr(Params^[4]^),
    PSockLen(Params^[5])
  );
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
begin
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
end;

procedure _fpShutdown(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  Int32(Result^) := fpShutdown(
    Int32(Params^[0]^),
    Int32(Params^[1]^)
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
