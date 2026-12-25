unit SysUtils;
{$zerobasedstrings off}
// Stand-in for FPC's SysUtils: only what Express's own source uses, so it can
// be compiled. Bodies are simple or empty; the point is the declarations.
interface

type
  // FPC System types the source names
  PUInt32 = ^UInt32;
  PInt32 = ^Int32;
  PInt64 = ^Int64;
  PUInt64 = ^UInt64;
  PUInt8 = ^UInt8;
  PByte = ^UInt8;
  PPointer = ^Pointer;
  PWord = ^UInt16;
  PCardinal = ^UInt32;
  PSizeInt = ^SizeInt;
  PInt8 = ^Int8;
  PUInt16 = ^UInt16;
  PInt16 = ^Int16;
  PDouble = ^Double;
  PSingle = ^Single;
  PBoolean = ^Boolean;
  PPtrInt = ^PtrInt;
  PPtrUInt = ^PtrUInt;
  PLongint = ^Int32;
  PLongWord = ^UInt32;
  PSmallInt = ^Int16;
  PShortInt = ^Int8;
  PQWord = ^UInt64;
  PExtended = ^Double;
  PAnsiChar = ^AnsiChar;
  PUnicodeChar = ^UnicodeChar;
  PWideChar = ^UnicodeChar;
  PSizeUInt = ^SizeUInt;
  TPointerArray = array[0..134217726] of Pointer;
  TSysCharSet = set of AnsiChar;
  THandle = Int64;
  TFloatFormat = (ffGeneral, ffExponent, ffFixed, ffNumber, ffCurrency);
  PPointerArray = ^TPointerArray;
  PNativeInt = ^NativeInt;
  PNativeUInt = ^NativeUInt;

  // FPC's Variant, as far as Express's source uses it: a tagged value
  Variant = record
    VType: UInt16;
    VInt: Int64;
    VFloat: Double;
    VStr: string;
  end;

  TFormatSettings = record
    DecimalSeparator: Char;
    ThousandSeparator: Char;
  end;

  TextFile = Pointer;

const
  varEmpty = 0; varNull = 1; varSmallint = 2; varInteger = 3; varSingle = 4;
  varDouble = 5; varBoolean = 11; varShortInt = 16; varByte = 17; varWord = 18;
  varLongWord = 19; varInt64 = 20; varQWord = 21; varUInt64 = 21; varString = 256;
  varOleStr = 8; varUString = 258;

operator := (x: Int64): Variant;
operator := (x: Double): Variant;
operator := (x: string): Variant;
operator := (x: Boolean): Variant;
operator := (v: Variant): Int64;
operator := (v: Variant): Double;
operator := (v: Variant): string;
operator := (v: Variant): Boolean;
operator := (v: Variant): AnsiChar;
operator := (v: Variant): UnicodeChar;
operator + (a, b: Variant): Variant;
operator - (a, b: Variant): Variant;
operator * (a, b: Variant): Variant;
operator / (a, b: Variant): Variant;
operator div (a, b: Variant): Variant;
operator = (a, b: Variant): Boolean;
operator <> (a, b: Variant): Boolean;
operator < (a, b: Variant): Boolean;
operator <= (a, b: Variant): Boolean;
operator > (a, b: Variant): Boolean;
operator >= (a, b: Variant): Boolean;
function Null: Variant;
// no host backtrace to dump here
procedure DumpExceptionBacktrace(var F: TextFile);
function VarIsNull(const V: Variant): Boolean;
function VarType(const V: Variant): UInt16;
function VarToStr(const V: Variant): string;

var
  FormatSettings: TFormatSettings;
  DefaultFormatSettings: TFormatSettings;
  Output: TextFile;

type
  TReplaceFlags = set of (rfReplaceAll, rfIgnoreCase);

function Pos(const Sub, S: string): Int32;
procedure UniqueString(var S: string);
function StringRefCount(const S: string): SizeInt;
function Trim(const S: string): string;
function SameText(const A, B: string): Boolean;
function CompareStr(const A, B: string): Int32;
function GetTickCount64: UInt64;
function StringOfChar(C: Char; N: Int32): string;
function FloatToStrF(Value: Double; Format: TFloatFormat; Precision, Digits: Int32; const FS: TFormatSettings): string;
function FileOpen(const FileName: string; Mode: Int32): Int64;
function FileSeek(Handle: Int64; Offset: Int64; Origin: Int32): Int64;
procedure FileClose(Handle: Int64);

const
  fmOpenRead = 0;
  fmOpenWrite = 1;
  fmOpenReadWrite = 2;
  fmShareDenyNone = $40;
  fsFromBeginning = 0;
  fsFromCurrent = 1;
  fsFromEnd = 2;
function IntToHex(Value: UInt64): string;
procedure DecodeDate(D: Double; var Year, Month, Day: Word);
procedure DecodeTime(D: Double; var Hour, Min, Sec, MSec: Word);
function CompareText(const A, B: string): Int32;
function BoolToStr(B: Boolean; UseBoolStrs: Boolean = False): string;
function StringReplace(const S, OldPattern, NewPattern: string; Flags: TReplaceFlags): string;
function ExtractFileDir(const FileName: string): string;
function ExpandFileName(const FileName: string): string;
function ChangeFileExt(const FileName, Ext: string): string;
function Concat(const A, B: string): string;
function UTF8Decode(const S: string): string;
function CompareMem(P1, P2: Pointer; Length: SizeInt): Boolean;

procedure Flush(var F: TextFile);
// each %.. spec takes the next item, already a string; %% is a %. Of the rest only
// the width counts: %5s, %-5s, %.2d
function Format(const Fmt: string; const Args: array of const): string;
function FileExists(const FileName: string): Boolean;
function FileAge(const FileName: string): Int64;
function RenameFile(const OldName, NewName: string): Boolean;
function DeleteFile(const FileName: string): Boolean;
function ForceDirectories(const Dir: string): Boolean;
function GetProcessID: Int32;
function RolDWord(Value: UInt32; N: Int32): UInt32;
function GetCurrentDir: string;
function string.StartsWith(const Value: string): Boolean;
function string.Split(const Sep: string): TStringArray; overload;
function string.Split(const Seps: array of string): TStringArray; overload;
// SysUtils' string helpers
function string.ToInt64: Int64;
function string.ToInteger: Int32;
function string.ToBoolean: Boolean;
function string.ToExtended: Double;
function string.ToDouble: Double;
function string.Replace(const OldPattern, NewPattern: string; Flags: TReplaceFlags): string;
// SysUtils' type helpers for integers
function Int32.ToString: string;
function Int64.ToString: string;
function string.EndsWith(const Value: string): Boolean;
function IncludeTrailingPathDelimiter(const S: string): string;
function IncludeTrailingBackslash(const S: string): string;
function FloatToStr(Value: Double; const FS: TFormatSettings): string;
function StrToFloat(const S: string; const FS: TFormatSettings): Double;
function TryStrToInt64(const S: string; out Value: Int64): Boolean;
function StrToFloatDef(const S: string; const Default: Double; const FS: TFormatSettings): Double;
function StrToFloatDef(const S: string; const Default: Double): Double;
function TryStrToInt(const S: string; out Value: Int32): Boolean;
function BoolToStr(B: Boolean; const TrueS, FalseS: string): string;


implementation

function TryStrToInt64(const S: string; out Value: Int64): Boolean;
var i, d: Int32; neg: Boolean; v: UInt64;
begin
  Result := False;
  Value := 0;
  if Length(S) = 0 then Exit;
  i := 1;
  neg := S[1] = '-';
  if (S[1] = '-') or (S[1] = '+') then Inc(i);
  if i > Length(S) then Exit;
  v := 0;
  // $FF and 0x/0X hex, as FPC's Val takes them (the tokenizer passes $7F000001)
  if (S[i] = '$') or ((S[i] = '0') and (i < Length(S)) and ((S[i+1] = 'x') or (S[i+1] = 'X'))) then
  begin
    if S[i] = '$' then Inc(i) else Inc(i, 2);
    if i > Length(S) then Exit;
    while i <= Length(S) do
    begin
      case S[i] of
        '0'..'9': d := Ord(S[i]) - 48;
        'a'..'f': d := Ord(S[i]) - 87;
        'A'..'F': d := Ord(S[i]) - 55;
      else
        Exit;
      end;
      if v shr 60 <> 0 then Exit;
      v := (v shl 4) or UInt64(d);
      Inc(i);
    end;
    if neg then Value := -Int64(v) else Value := Int64(v);
    Exit(True);
  end;
  while i <= Length(S) do
  begin
    if (S[i] < '0') or (S[i] > '9') then Exit;
    d := Ord(S[i]) - 48;
    if v > ((UInt64(9223372036854775807) + 1) - UInt64(d)) div 10 then Exit;
    v := v * 10 + UInt64(d);
    Inc(i);
  end;
  if (not neg) and (v > UInt64(9223372036854775807)) then Exit;
  if neg then Value := -Int64(v) else Value := Int64(v);
  Result := True;
end;

function BoolToStr(B: Boolean; const TrueS, FalseS: string): string;
begin
  if B then Result := TrueS else Result := FalseS;
end;

function TryStrToInt(const S: string; out Value: Int32): Boolean;
var v: Int64;
begin
  Result := TryStrToInt64(S, v) and (v >= -2147483648) and (v <= 2147483647);
  if Result then Value := v else Value := 0;
end;

function RolDWord(Value: UInt32; N: Int32): UInt32;
begin
  Result := (Value shl N) or (Value shr (32 - N));
end;

function FileExists(const FileName: string): Boolean;
begin
  Result := System.FileExists(FileName);
end;

function FileAge(const FileName: string): Int64;
begin
  Result := System.FileAge(FileName);
end;

function RenameFile(const OldName, NewName: string): Boolean;
begin
  Result := System.RenameFile(OldName, NewName);
end;

function DeleteFile(const FileName: string): Boolean;
begin
  Result := System.DeleteFile(FileName);
end;

function ForceDirectories(const Dir: string): Boolean;
begin
  if (Dir = '') or DirectoryExists(Dir) then Exit(True);
  ForceDirectories(ExtractFileDir(Dir));
  Result := CreateDir(Dir);
end;

function GetProcessID: Int32;
begin
  Result := System.GetProcessID();
end;

function FloatToStr(Value: Double; const FS: TFormatSettings): string;
begin
  Result := ToStr(Value);
end;

function StrToFloat(const S: string; const FS: TFormatSettings): Double;
begin
  Result := StrToFloat(S);
end;

function StrToFloatDef(const S: string; const Default: Double; const FS: TFormatSettings): Double;
begin
  try
    Result := StrToFloat(S);
  except
    Result := Default;
  end;
end;

function StrToFloatDef(const S: string; const Default: Double): Double;
begin
  Result := StrToFloatDef(S, Default, FormatSettings);
end;


function Format(const Fmt: string; const Args: array of const): string;
var
  i, n, Width, Digits: Int32;
  Left, Point: Boolean;
  Item: string;
begin
  Result := '';
  n := 0;
  i := 1;
  while i <= Length(Fmt) do
  begin
    if (Fmt[i] = '%') and (i < Length(Fmt)) then
    begin
      Inc(i);
      if Fmt[i] = '%' then
        Result += '%'
      else
      begin
        Width  := 0;
        Digits := 0;
        Left   := False;
        Point  := False;
        while (i < Length(Fmt)) and not (Fmt[i] in ['a'..'z', 'A'..'Z']) do
        begin
          if Fmt[i] = '-' then Left := True
          else if Fmt[i] = '.' then Point := True
          else if Fmt[i] in ['0'..'9'] then
          begin
            if Point then Digits := Digits * 10 + Ord(Fmt[i]) - 48
            else          Width  := Width * 10 + Ord(Fmt[i]) - 48;
          end;
          Inc(i);
        end;
        Item := '';
        if n <= High(Args) then Item := Args[n];
        if Fmt[i] in ['d', 'x', 'X'] then
          while Length(Item) < Digits do Item := '0' + Item;
        if Left then
          while Length(Item) < Width do Item := Item + ' '
        else
          while Length(Item) < Width do Item := ' ' + Item;
        Result += Item;
        Inc(n);
      end;
    end else
      Result += Fmt[i];
    Inc(i);
  end;
end;

function string.Split(const Sep: string): TStringArray;
begin
  Result := Self.Split([Sep]);
end;

// at each place one of Seps starts, as SysUtils does (the first that matches wins)
function string.Split(const Seps: array of string): TStringArray;
var
  i, j, start: Int32;
  hit: Boolean;
begin
  Result := [];
  start := 1;
  i := 1;
  while i <= Length(Self) do
  begin
    hit := False;
    for j := 0 to High(Seps) do
      if (Seps[j] <> '') and (Copy(Self, i, Length(Seps[j])) = Seps[j]) then
      begin
        Result += Copy(Self, start, i - start);
        i := i + Length(Seps[j]);
        start := i;
        hit := True;
        Break;
      end;
    if not hit then Inc(i);
  end;
  Result += Copy(Self, start, Length(Self) - start + 1);
end;

function string.ToInt64: Int64;
begin
  Result := StrToInt64(Self);
end;

function string.ToInteger: Int32;
begin
  Result := StrToInt(Self);
end;

function string.ToBoolean: Boolean;
begin
  Result := SameText(Self, 'true') or (Self = '1') or SameText(Self, '-1');
end;

function string.ToExtended: Double;
begin
  Result := StrToFloat(Self);
end;

function string.ToDouble: Double;
begin
  Result := StrToFloat(Self);
end;

function string.Replace(const OldPattern, NewPattern: string; Flags: TReplaceFlags): string;
begin
  Result := StringReplace(Self, OldPattern, NewPattern, Flags);
end;

function Int32.ToString: string;
begin
  Result := IntToStr(Self);
end;

function Int64.ToString: string;
begin
  Result := IntToStr(Self);
end;

function string.StartsWith(const Value: string): Boolean;
begin
  Result := Copy(Self, 1, Length(Value)) = Value;
end;

function string.EndsWith(const Value: string): Boolean;
begin
  Result := (Length(Value) <= Length(Self)) and
            (Copy(Self, Length(Self) - Length(Value) + 1, Length(Value)) = Value);
end;

operator := (x: Int64): Variant;
begin
  Result.VType := varInt64; Result.VInt := x; Result.VFloat := x; Result.VStr := '';
end;

operator := (x: Double): Variant;
begin
  Result.VType := varDouble; Result.VFloat := x; Result.VInt := Trunc(x); Result.VStr := '';
end;

operator := (x: string): Variant;
begin
  Result.VType := varString; Result.VStr := x; Result.VInt := 0; Result.VFloat := 0;
end;

operator := (x: Boolean): Variant;
begin
  Result.VType := varBoolean; Result.VInt := Ord(x); Result.VFloat := Ord(x); Result.VStr := '';
end;

operator := (v: Variant): Int64;
begin
  if v.VType = varString then Result := StrToInt64Def(v.VStr, 0) else Result := v.VInt;
end;

operator := (v: Variant): Double;
begin
  Result := v.VFloat;
end;

operator := (v: Variant): string;
begin
  Result := VarToStr(v);
end;

operator := (v: Variant): Boolean;
begin
  Result := v.VInt <> 0;
end;

operator := (v: Variant): AnsiChar;
begin
  if v.VType <> varString then Result := Chr(v.VInt)
  else if v.VStr = '' then Result := #0
  else Result := v.VStr[1];
end;

operator := (v: Variant): UnicodeChar;
var c: AnsiChar;
begin
  c := v;
  Result := c;
end;

function Null: Variant;
begin
  Result.VType := varNull; Result.VInt := 0; Result.VFloat := 0; Result.VStr := '';
end;

function VarIsNull(const V: Variant): Boolean;
begin
  Result := V.VType = varNull;
end;

function VarType(const V: Variant): UInt16;
begin
  Result := V.VType;
end;

function VarToStr(const V: Variant): string;
begin
  case V.VType of
    varString: Result := V.VStr;
    varDouble, varSingle: Result := FloatToStr(V.VFloat);
    varBoolean: if V.VInt <> 0 then Result := 'True' else Result := 'False';
    varNull, varEmpty: Result := '';
  else
    Result := IntToStr(V.VInt);
  end;
end;

// Text of its own: in Express a string that is assigned is shared, also when it changes
procedure UniqueString(var S: string);
begin
  if S <> '' then S := Copy(S, 1, Length(S));
end;

// FPC's header layout is not Express's: callers that probe it see it fail
function StringRefCount(const S: string): SizeInt;
begin
  Result := -1;
end;

function Pos(const Sub, S: string): Int32;
var i: Int32;
begin
  Result := 0;
  if Length(Sub) = 0 then Exit;
  for i := 1 to Length(S) - Length(Sub) + 1 do
    if Copy(S, i, Length(Sub)) = Sub then
      Exit(i);
end;

function Trim(const S: string): string;
var a, b: Int32;
begin
  a := 1; b := Length(S);
  while (a <= b) and (S[a] <= ' ') do Inc(a);
  while (b >= a) and (S[b] <= ' ') do Dec(b);
  Result := Copy(S, a, b - a + 1);
end;

procedure DecodeDate(D: Double; var Year, Month, Day: Word);
var y, m, dd: Int64;
begin
  DecodeDate(D, y, m, dd);
  Year := y; Month := m; Day := dd;
end;

procedure DecodeTime(D: Double; var Hour, Min, Sec, MSec: Word);
var h, m, s, ms: Int64;
begin
  DecodeTime(D, h, m, s, ms);
  Hour := h; Min := m; Sec := s; MSec := ms;
end;

function IntToHex(Value: UInt64): string;
begin
  Result := IntToHex(Int64(Value), 16);
end;

function StringOfChar(C: Char; N: Int32): string;
var i: Int32;
begin
  Result := '';
  for i := 1 to N do Result := Result + C;
end;

function FloatToStrF(Value: Double; Format: TFloatFormat; Precision, Digits: Int32; const FS: TFormatSettings): string;
begin
  // fixed point with Digits decimals; the other formats fall back to it
  Result := FormatFloat('0.' + StringOfChar('0', Digits), Value);
  if Digits = 0 then Result := FormatFloat('0', Value);
end;

// files go through Express's own ReadFile/WriteFile: no handles here
function FileOpen(const FileName: string; Mode: Int32): Int64;
begin
  Result := -1;
end;

function FileSeek(Handle: Int64; Offset: Int64; Origin: Int32): Int64;
begin
  Result := -1;
end;

procedure FileClose(Handle: Int64);
begin
end;

function GetTickCount64: UInt64;
begin
  Result := GetTickCount();
end;

function CompareStr(const A, B: string): Int32;
var i, n: Int32;
begin
  n := Length(A);
  if Length(B) < n then n := Length(B);
  for i := 1 to n do
    if A[i] <> B[i] then
      Exit(Ord(A[i]) - Ord(B[i]));
  Result := Length(A) - Length(B);
end;

function CompareText(const A, B: string): Int32;
begin
  Result := CompareStr(LowerCase(A), LowerCase(B));
end;

function SameText(const A, B: string): Boolean;
begin
  Result := LowerCase(A) = LowerCase(B);
end;

function BoolToStr(B: Boolean; UseBoolStrs: Boolean = False): string;
begin
  if UseBoolStrs then
  begin
    if B then Result := 'True' else Result := 'False';
  end
  else if B then Result := '-1' else Result := '0';
end;

function StringReplace(const S, OldPattern, NewPattern: string; Flags: TReplaceFlags): string;
var i: Int32;
begin
  Result := '';
  i := 1;
  while i <= Length(S) do
  begin
    if (Length(OldPattern) > 0) and (Copy(S, i, Length(OldPattern)) = OldPattern) then
    begin
      Result := Result + NewPattern;
      i := i + Length(OldPattern);
      if not (rfReplaceAll in Flags) then
        Exit(Result + Copy(S, i, Length(S)));
    end else
    begin
      Result := Result + S[i];
      Inc(i);
    end;
  end;
end;

function ExtractFileDir(const FileName: string): string;
var i: Int32;
begin
  i := Length(FileName);
  while (i > 0) and not (FileName[i] in ['/', '\', ':']) do Dec(i);
  // without the delimiter, but for that of the root
  if (i > 1) and (FileName[i] <> ':') and not (FileName[i - 1] in ['/', '\', ':']) then Dec(i);
  Result := Copy(FileName, 1, i);
end;

function ExpandFileName(const FileName: string): string;
begin
  Result := System.ExpandFileName(FileName);
end;

function ChangeFileExt(const FileName, Ext: string): string;
var i: Int32;
begin
  i := Length(FileName);
  while (i > 0) and not (FileName[i] in ['.', '/', '\', ':']) do Dec(i);
  if (i > 0) and (FileName[i] = '.') then
    Result := Copy(FileName, 1, i - 1) + Ext
  else
    Result := FileName + Ext;
end;

function Concat(const A, B: string): string;
begin
  Result := A + B;
end;

function UTF8Decode(const S: string): string;
begin
  Result := S;
end;

function CompareMem(P1, P2: Pointer; Length: SizeInt): Boolean;
var i: SizeInt;
begin
  for i := 0 to Length - 1 do
    if PByte(P1)[i] <> PByte(P2)[i] then Exit(False);
  Result := True;
end;

function GetCurrentDir: string;
begin
  Result := System.GetCurrentDir();
end;

function IncludeTrailingPathDelimiter(const S: string): string;
begin
  Result := S;
  if (Length(S) = 0) or not (S[Length(S)] in ['/', '\']) then Result := S + {$IFDEF WINDOWS}'\'{$ELSE}'/'{$ENDIF};
end;

function IncludeTrailingBackslash(const S: string): string;
begin
  Result := IncludeTrailingPathDelimiter(S);
end;

procedure Flush(var F: TextFile);
begin
end;

// Variant arithmetic: strings concatenate, a float on either side makes it
// a float operation, anything else is an Int64 one
function VarIsFloat(const V: Variant): Boolean;
begin
  Result := (V.VType = varDouble) or (V.VType = varSingle);
end;

operator + (a, b: Variant): Variant;
begin
  if (a.VType = varString) or (b.VType = varString) then Result := VarToStr(a) + VarToStr(b)
  else if VarIsFloat(a) or VarIsFloat(b) then Result := a.VFloat + b.VFloat
  else Result := a.VInt + b.VInt;
end;

operator - (a, b: Variant): Variant;
begin
  if VarIsFloat(a) or VarIsFloat(b) then Result := a.VFloat - b.VFloat
  else Result := a.VInt - b.VInt;
end;

operator * (a, b: Variant): Variant;
begin
  if VarIsFloat(a) or VarIsFloat(b) then Result := a.VFloat * b.VFloat
  else Result := a.VInt * b.VInt;
end;

operator / (a, b: Variant): Variant;
begin
  Result := a.VFloat / b.VFloat;
end;

operator div (a, b: Variant): Variant;
begin
  Result := a.VInt div b.VInt;
end;

// -1, 0 or 1
function VarCompare(const a, b: Variant): Int32;
begin
  if (a.VType = varString) or (b.VType = varString) then
  begin
    if VarToStr(a) < VarToStr(b) then Result := -1
    else if VarToStr(a) > VarToStr(b) then Result := 1
    else Result := 0;
  end
  else if VarIsFloat(a) or VarIsFloat(b) then
  begin
    if a.VFloat < b.VFloat then Result := -1
    else if a.VFloat > b.VFloat then Result := 1
    else Result := 0;
  end else
  begin
    if a.VInt < b.VInt then Result := -1
    else if a.VInt > b.VInt then Result := 1
    else Result := 0;
  end;
end;

operator = (a, b: Variant): Boolean;
begin
  Result := VarCompare(a, b) = 0;
end;

operator <> (a, b: Variant): Boolean;
begin
  Result := VarCompare(a, b) <> 0;
end;

operator < (a, b: Variant): Boolean;
begin
  Result := VarCompare(a, b) < 0;
end;

operator <= (a, b: Variant): Boolean;
begin
  Result := VarCompare(a, b) <= 0;
end;

operator > (a, b: Variant): Boolean;
begin
  Result := VarCompare(a, b) > 0;
end;

operator >= (a, b: Variant): Boolean;
begin
  Result := VarCompare(a, b) >= 0;
end;

procedure DumpExceptionBacktrace(var F: TextFile);
begin
end;

end.
