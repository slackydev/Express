{
  What FPC's System unit has for loosely typed values: Variant (with TVarData,
  the same thing seen from the inside) and TVarRec, an item of an
  `array of const`. There for all Pascal source without asking.

  This one is written in Pascal, because both types are defined by fields that
  share their storage, and only a Pascal record has a `case` part.

  A Variant's conversions and operators give what FPC's variants unit gives.
  Strings are one kind here (varString); Currency is a Double and TDateTime
  too, so only VarFromDateTime makes a varDate.
}
unit variant;

{$zerobasedstrings off}

interface

const
  varEmpty = 0; varNull = 1; varSmallInt = 2; varInteger = 3; varSingle = 4;
  varDouble = 5; varCurrency = 6; varDate = 7; varOleStr = 8; varDispatch = 9;
  varError = 10; varBoolean = 11; varVariant = 12; varUnknown = 13;
  varDecimal = 14; varShortInt = 16; varByte = 17; varWord = 18;
  varLongWord = 19; varInt64 = 20; varQWord = 21; varRecord = 36;
  varWord64 = varQWord; varUInt64 = varQWord;
  varStrArg = $48; varUStrArg = $49;
  varString = $100; varAny = $101; varUString = $102;
  varTypeMask = $fff; varArray = $2000; varByRef = $4000;

  vtInteger = 0; vtBoolean = 1; vtChar = 2; vtExtended = 3; vtString = 4;
  vtPointer = 5; vtPChar = 6; vtObject = 7; vtClass = 8; vtWideChar = 9;
  vtPWideChar = 10; vtAnsiString = 11; vtCurrency = 12; vtVariant = 13;
  vtInterface = 14; vtWideString = 15; vtInt64 = 16; vtQWord = 17;
  vtUnicodeString = 18;

type
  TVarType = Word;
  EVariantError = class(Exception)
  end;
  EVariantParamNotFoundError = class(EVariantError)
  end;
  EVariantInvalidOpError = class(EVariantError)
  end;
  EVariantTypeCastError = class(EVariantError)
  end;
  EVariantOverflowError = class(EVariantError)
  end;
  EVariantInvalidArgError = class(EVariantError)
  end;
  EVariantBadVarTypeError = class(EVariantError)
  end;
  EVariantBadIndexError = class(EVariantError)
  end;
  EVariantArrayLockedError = class(EVariantError)
  end;
  EVariantNotAnArrayError = class(EVariantError)
  end;
  EVariantArrayCreateError = class(EVariantError)
  end;
  EVariantNotImplError = class(EVariantError)
  end;
  EVariantOutOfMemoryError = class(EVariantError)
  end;
  EVariantUnexpectedError = class(EVariantError)
  end;
  EVariantDispatchError = class(EVariantError)
  end;
  EVariantRangeCheckError = class(EVariantOverflowError)
  end;
  EVariantInvalidNullOpError = class(EVariantInvalidOpError)
  end;

  TVariantArray = class;

  // FText and FArray own what VString, VUString, VOleStr and VArray point at
  Variant = record
    VType: TVarType;
    FText: string;
    FArray: TVariantArray;
    VObject: TObject;       // varUnknown: an interface, varAny: an object
    case Integer of
      0: (VInt64: Int64);
      1: (VSmallInt: SmallInt);
      2: (VInteger: LongInt);
      3: (VSingle: Single);
      4: (VDouble: Double);
      5: (VDate: Double);
      6: (VCurrency: Currency);
      7: (VOleStr: Pointer);
      8: (VDispatch: Pointer);
      9: (VError: LongInt);
      10: (VBoolean: Boolean);
      11: (VUnknown: Pointer);
      12: (VUString: Pointer);
      13: (VShortInt: ShortInt);
      14: (VByte: Byte);
      15: (VWord: Word);
      16: (VLongWord: LongWord);
      17: (VQWord: QWord);
      18: (VWord64: QWord);
      19: (VString: Pointer);
      20: (VAny: Pointer);
      21: (VArray: Pointer);
      22: (VPointer: Pointer);
  end;
  OleVariant = Variant;
  TVarData = Variant;
  PVariant = ^Variant;
  POleVariant = ^Variant;
  PVarData = ^Variant;

  // the items of a varArray value, the first index varies slowest. Copies of
  // the variant share it until one is written to: see VarArrayPut
  TVariantArray = class
    ItemType: TVarType;
    Lo, Len: array of SizeInt;
    Items: array of Variant;
    Locks: Integer;            // VarArrayLock in the variants unit
    Raw: array of Byte;        // the items as plain memory while it is locked
    function IndexOf(const Indices: array of LongInt): SizeInt;
  end;

  TVarRec = record
    VObject: TObject;
    FHold: array of Int64;     // what the pointers below point at
    FHoldText: array of string;
    FHoldVar: array of Variant;
    VType: SizeInt;
    case Integer of
      0: (VInteger: LongInt);
      1: (VBoolean: Boolean);
      2: (VChar: AnsiChar);
      3: (VExtended: ^Double);
      4: (VString: PString);
      5: (VPointer: Pointer);
      6: (VPChar: PChar);
      8: (VClass: Pointer);
      9: (VWideChar: WideChar);
      10: (VPWideChar: PChar);
      11: (VAnsiString: Pointer);
      12: (VCurrency: ^Currency);
      13: (VVariant: PVariant);
      14: (VInterface: Pointer);
      15: (VWideString: Pointer);
      16: (VInt64: ^Int64);
      17: (VQWord: ^QWord);
      18: (VUnicodeString: Pointer);
  end;
  PVarRec = ^TVarRec;

  TVarOp = (opAdd, opSubtract, opMultiply, opDivide, opIntDivide, opModulus,
    opShiftLeft, opShiftRight, opAnd, opOr, opXor, opCompare, opNegate, opNot,
    opCmpEq, opCmpNe, opCmpLt, opCmpLe, opCmpGt, opCmpGe, opPower);

operator := (x: ShortInt): Variant;
operator := (x: Byte): Variant;
operator := (x: SmallInt): Variant;
operator := (x: Word): Variant;
operator := (x: LongInt): Variant;
operator := (x: LongWord): Variant;
operator := (x: Int64): Variant;
operator := (x: QWord): Variant;
operator := (x: Single): Variant;
operator := (x: Double): Variant;
operator := (x: Boolean): Variant;
operator := (x: AnsiChar): Variant;
operator := (x: WideChar): Variant;
operator := (x: string): Variant;
operator := (const x: UnicodeString): Variant;

// UnicodeString is UTF-16, a String is UTF-8
operator := (const s: string): UnicodeString;
operator := (const s: UnicodeString): string;
operator := (c: WideChar): UnicodeString;
operator := (c: AnsiChar): UnicodeString;
operator + (const a: UnicodeString; const b: string): UnicodeString;
operator + (const a: string; const b: UnicodeString): UnicodeString;
operator + (const a: UnicodeString; b: WideChar): UnicodeString;
operator + (const a: UnicodeString; b: AnsiChar): UnicodeString;
operator = (const a: UnicodeString; const b: UnicodeString): Boolean;
operator = (const a: UnicodeString; const b: string): Boolean;
operator = (const a: string; const b: UnicodeString): Boolean;
operator <> (const a: UnicodeString; const b: UnicodeString): Boolean;
operator <> (const a: UnicodeString; const b: string): Boolean;
operator <> (const a: string; const b: UnicodeString): Boolean;
operator < (const a: UnicodeString; const b: UnicodeString): Boolean;
operator < (const a: UnicodeString; const b: string): Boolean;
operator < (const a: string; const b: UnicodeString): Boolean;
operator <= (const a: UnicodeString; const b: UnicodeString): Boolean;
operator <= (const a: UnicodeString; const b: string): Boolean;
operator <= (const a: string; const b: UnicodeString): Boolean;
operator > (const a: UnicodeString; const b: UnicodeString): Boolean;
operator > (const a: UnicodeString; const b: string): Boolean;
operator > (const a: string; const b: UnicodeString): Boolean;
operator >= (const a: UnicodeString; const b: UnicodeString): Boolean;
operator >= (const a: UnicodeString; const b: string): Boolean;
operator >= (const a: string; const b: UnicodeString): Boolean;

// the text a PChar points at
operator := (p: PChar): string;

operator := (const v: Variant): ShortInt;
operator := (const v: Variant): Byte;
operator := (const v: Variant): SmallInt;
operator := (const v: Variant): Word;
operator := (const v: Variant): LongInt;
operator := (const v: Variant): LongWord;
operator := (const v: Variant): Int64;
operator := (const v: Variant): QWord;
operator := (const v: Variant): Single;
operator := (const v: Variant): Double;
operator := (const v: Variant): Boolean;
operator := (const v: Variant): AnsiChar;
operator := (const v: Variant): WideChar;
operator := (const v: Variant): string;
operator := (const v: Variant): UnicodeString;

operator + (const a, b: Variant): Variant;
operator - (const a, b: Variant): Variant;
operator * (const a, b: Variant): Variant;
operator / (const a, b: Variant): Variant;
operator div (const a, b: Variant): Variant;
operator mod (const a, b: Variant): Variant;
operator ** (const a, b: Variant): Variant;
operator shl (const a, b: Variant): Variant;
operator shr (const a, b: Variant): Variant;
operator and (const a, b: Variant): Variant;
operator or (const a, b: Variant): Variant;
operator xor (const a, b: Variant): Variant;
operator - (const a: Variant): Variant;
operator not (const a: Variant): Variant;
operator = (const a, b: Variant): Boolean;
operator <> (const a, b: Variant): Boolean;
operator < (const a, b: Variant): Boolean;
operator <= (const a, b: Variant): Boolean;
operator > (const a, b: Variant): Boolean;
operator >= (const a, b: Variant): Boolean;

function Unassigned: Variant;
function Null: Variant;

function VarArrayGet(const A: Variant; const Indices: array of LongInt): Variant;
procedure VarArrayPut(var A: Variant; const Value: Variant; const Indices: array of LongInt);
procedure VarArrayRedim(var A: Variant; HighBound: SizeInt);

// v converted to the kind VT, as VarAsType and VarCast do it
function __VarConvert(const v: Variant; VT: TVarType): Variant;
function UnicodeString.ToStr(): string;
function WideChar.ToStr(): string;
function Variant.ToStr(): string;
function __VarText(const v: Variant): string;
function __VarCompare(const a, b: Variant; Op: TVarOp): Integer;
function __VarTypeText(VT: TVarType): string;
procedure __VarCastError(From, Into: TVarType);

// an item of an `array of const`: the compiler calls these
function __VarRec(x: LongInt): TVarRec;
function __VarRec(x: Int64): TVarRec;
function __VarRec(x: QWord): TVarRec;
function __VarRec(x: Double): TVarRec;
function __VarRec(x: Boolean): TVarRec;
function __VarRec(x: AnsiChar): TVarRec;
function __VarRec(x: WideChar): TVarRec;
function __VarRec(const x: string): TVarRec;
function __VarRec(x: PChar): TVarRec;
function __VarRec(x: Pointer): TVarRec;
function __VarRec(x: TObject): TVarRec;
function __VarRec(x: TClass): TVarRec;
function __VarRec(const x: Variant): TVarRec;

implementation

type
  // what kind an operation works in: the order is that of KIND below
  TKind = (kEmpty, kError, kInt, kBool, kFloat, kDate, kCurr, kInt64, kNull, kText);

function KindOf(VT: TVarType): TKind;
begin
  case VT of
    varEmpty: Result := kEmpty;
    varNull: Result := kNull;
    varSmallInt, varInteger, varShortInt, varByte, varWord: Result := kInt;
    varLongWord, varInt64, varQWord: Result := kInt64;
    varSingle, varDouble: Result := kFloat;
    varCurrency: Result := kCurr;
    varDate: Result := kDate;
    varBoolean: Result := kBool;
    varString, varUString, varOleStr: Result := kText;
  else
    Result := kError;
  end;
end;

function __VarTypeText(VT: TVarType): string;
begin
  case VT and varTypeMask of
    varEmpty: Result := 'Empty';
    varNull: Result := 'Null';
    varSmallInt: Result := 'Smallint';
    varInteger: Result := 'Integer';
    varSingle: Result := 'Single';
    varDouble: Result := 'Double';
    varCurrency: Result := 'Currency';
    varDate: Result := 'Date';
    varOleStr: Result := 'OleStr';
    varDispatch: Result := 'Dispatch';
    varError: Result := 'Error';
    varBoolean: Result := 'Boolean';
    varVariant: Result := 'Variant';
    varUnknown: Result := 'Unknown';
    varDecimal: Result := 'Decimal';
    varShortInt: Result := 'ShortInt';
    varByte: Result := 'Byte';
    varWord: Result := 'Word';
    varLongWord: Result := 'DWord';
    varInt64: Result := 'Int64';
    varQWord: Result := 'QWord';
    varString: Result := 'String';
    varUString: Result := 'UString';
    varAny: Result := 'Any';
  else
    Result := '$' + IntToHex(VT, 4);
  end;
  if (VT and varArray) <> 0 then Result := 'Array of ' + Result;
  if (VT and varByRef) <> 0 then Result := 'Ref to ' + Result;
end;

procedure __VarCastError(From, Into: TVarType);
begin
  if From <> varNull then raise EVariantError.Create('Invalid variant type cast');
  raise EVariantTypeCastError.Create('Could not convert variant of type (' + __VarTypeText(From) +
    ') into type (' + __VarTypeText(Into) + ')');
end;

procedure BadOperation(const a, b: Variant; Op: TVarOp);
const
  SIGNS: array of string = ['+', '-', '*', '/', 'div', 'mod', 'shl', 'shr', 'and', 'or', 'xor', '',
    '-', 'not', '=', '<>', '<', '<=', '>', '>=', '**'];
begin
  if (Op = opNegate) or (Op = opNot) then
    raise EVariantInvalidOpError.Create('Invalid variant operation ' + SIGNS[Ord(Op)] + ' ' + __VarTypeText(a.VType));
  raise EVariantInvalidOpError.Create('Invalid variant operation ' + __VarTypeText(a.VType) + ' ' +
    SIGNS[Ord(Op)] + ' ' + __VarTypeText(b.VType));
end;

function ParseInt(const S: string; out V: Int64): Boolean;
begin
  V := StrToInt64Def(S, 1);
  Result := (V <> 1) or (StrToInt64Def(S, 2) = 1);
end;

function ParseFloat(const S: string; out V: Double): Boolean;
begin
  V := StrToFloat(S, 1);
  Result := (V <> 1) or (StrToFloat(S, 2) = 1);
end;

function AsFloat(const v: Variant; Into: TVarType): Double;
begin
  Result := 0;
  case v.VType of
    varEmpty: ;
    varSmallInt, varInteger, varShortInt, varByte, varWord, varLongWord, varInt64:
      Result := v.VInt64;
    varQWord: Result := v.VQWord;
    varSingle, varDouble, varDate, varCurrency: Result := v.VDouble;
    varBoolean: if v.VInt64 <> 0 then Result := -1; // as a WordBool is
    varString, varUString, varOleStr:
      if not ParseFloat(v.FText, Result) then __VarCastError(v.VType, Into);
  else
    __VarCastError(v.VType, Into);
  end;
end;

function AsInt(const v: Variant; Into: TVarType): Int64;
begin
  Result := 0;
  case v.VType of
    varEmpty: ;
    varSmallInt, varInteger, varShortInt, varByte, varWord, varLongWord, varInt64, varQWord:
      Result := v.VInt64;
    varBoolean: if v.VInt64 <> 0 then Result := -1; // as a WordBool is
    varSingle, varDouble, varDate, varCurrency: Result := Round(v.VDouble);
    varString, varUString, varOleStr:
      if not ParseInt(v.FText, Result) then Result := Round(AsFloat(v, Into));
  else
    __VarCastError(v.VType, Into);
  end;
end;

function AsBool(const v: Variant): Boolean;
var S: string; N: Double;
begin
  Result := False;
  case v.VType of
    varEmpty: ;
    varString, varUString, varOleStr:
      begin
        S := LowerCase(v.FText);
        if S = 'true' then Result := True
        else if S <> 'false' then
        begin
          if not ParseFloat(S, N) then __VarCastError(v.VType, varBoolean);
          Result := N <> 0;
        end;
      end;
    varSingle, varDouble, varDate, varCurrency: Result := v.VDouble <> 0;
  else
    Result := AsInt(v, varBoolean) <> 0;
  end;
end;

function __VarText(const v: Variant): string;
begin
  case v.VType of
    varEmpty: Result := '';
    varString, varUString, varOleStr: Result := v.FText;
    varSmallInt, varInteger, varShortInt, varByte, varWord, varLongWord, varInt64:
      Result := IntToStr(v.VInt64);
    varQWord: Result := UIntToStr(v.VQWord);
    varBoolean: if v.VInt64 <> 0 then Result := 'True' else Result := 'False';
    varSingle: Result := __FloatToStrF(v.VDouble, 0, 7, 0);
    varDouble, varCurrency: Result := __FloatToStrF(v.VDouble, 0, 15, 0);
    varDate:
      if Frac(v.VDouble) = 0 then Result := FormatDateTime('d-m-yy', v.VDouble)
      else if Trunc(v.VDouble) = 0 then Result := FormatDateTime('hh:nn:ss', v.VDouble)
      else Result := FormatDateTime('d-m-yy hh:nn:ss', v.VDouble);
  else
    __VarCastError(v.VType, varString);
  end;
end;

function WideChar.ToStr(): string;
var u: UnicodeString;
begin
  u := Self;
  Result := __ToUTF8(u);
end;

function UnicodeString.ToStr(): string;
begin
  Result := __ToUTF8(Self);
end;

// what WriteLn and ToString show of one
function Variant.ToStr(): string;
begin
  Result := __VarText(Self);
end;

// (v may be what a value is assigned to, with what that had)
procedure ClearFields(var v: Variant);
begin
  if v.FArray <> nil then v.FArray := nil;
  if v.VObject <> nil then v.VObject := nil;
  if v.FText <> '' then v.FText := '';
end;

procedure SetInt(var v: Variant; VT: TVarType; x: Int64);
begin
  ClearFields(v);
  v.VType := VT;
  v.VInt64 := x;
end;

procedure SetFloat(var v: Variant; VT: TVarType; x: Double);
begin
  ClearFields(v);
  v.VType := VT;
  v.VDouble := x;
end;

procedure SetText(var v: Variant; VT: TVarType; const x: string);
begin
  if v.FArray <> nil then v.FArray := nil;
  if v.VObject <> nil then v.VObject := nil;
  v.VType := VT;
  v.FText := x;
  v.VString := Pointer(v.FText);
end;

function __VarConvert(const v: Variant; VT: TVarType): Variant;
begin
  if v.VType = VT then Exit(v);
  if (v.VType = varNull) and (VT <> varEmpty) then __VarCastError(varNull, VT);
  case VT of
    varEmpty: ;
    varNull: SetInt(Result, varNull, 0);
    varShortInt: SetInt(Result, VT, ShortInt(AsInt(v, VT)));
    varByte: SetInt(Result, VT, Byte(AsInt(v, VT)));
    varSmallInt: SetInt(Result, VT, SmallInt(AsInt(v, VT)));
    varWord: SetInt(Result, VT, Word(AsInt(v, VT)));
    varInteger: SetInt(Result, VT, LongInt(AsInt(v, VT)));
    varLongWord: SetInt(Result, VT, LongWord(AsInt(v, VT)));
    varInt64, varQWord: SetInt(Result, VT, AsInt(v, VT));
    varSingle, varDouble, varDate, varCurrency: SetFloat(Result, VT, AsFloat(v, VT));
    varBoolean: SetInt(Result, VT, Ord(AsBool(v)));
    varString, varUString, varOleStr: SetText(Result, VT, __VarText(v));
    varVariant: Result := v;
  else
    __VarCastError(v.VType, VT);
  end;
end;

operator := (x: ShortInt): Variant;
begin
  SetInt(Result, varShortInt, x);
end;

operator := (x: Byte): Variant;
begin
  SetInt(Result, varByte, x);
end;

operator := (x: SmallInt): Variant;
begin
  SetInt(Result, varSmallInt, x);
end;

operator := (x: Word): Variant;
begin
  SetInt(Result, varWord, x);
end;

operator := (x: LongInt): Variant;
begin
  SetInt(Result, varInteger, x);
end;

operator := (x: LongWord): Variant;
begin
  SetInt(Result, varLongWord, x);
end;

operator := (x: Int64): Variant;
begin
  SetInt(Result, varInt64, x);
end;

operator := (x: QWord): Variant;
begin
  Result.VType := varQWord;
  Result.VQWord := x;
end;

operator := (x: Single): Variant;
begin
  SetFloat(Result, varSingle, x);
end;

operator := (x: Double): Variant;
begin
  SetFloat(Result, varDouble, x);
end;

operator := (x: Boolean): Variant;
begin
  SetInt(Result, varBoolean, Ord(x));
end;

operator := (x: AnsiChar): Variant;
begin
  SetText(Result, varString, '' + x);
end;

operator := (x: WideChar): Variant;
begin
  SetText(Result, varString, '' + x);
end;

operator := (const x: UnicodeString): Variant;
begin
  SetText(Result, varString, __ToUTF8(x));
end;

operator := (x: string): Variant;
begin
  SetText(Result, varString, x);
end;

procedure NotNull(const v: Variant; Into: TVarType);
begin
  if v.VType = varNull then __VarCastError(varNull, Into);
end;

operator := (const s: string): UnicodeString;
begin
  Result := __ToWide(s);
end;

operator := (const s: UnicodeString): string;
begin
  Result := __ToUTF8(s);
end;

operator := (c: WideChar): UnicodeString;
begin
  SetLength(Result, 1);
  Result[1] := c;
end;

operator := (c: AnsiChar): UnicodeString;
begin
  Result := __ToWide(string(c));
end;

operator + (const a: UnicodeString; const b: string): UnicodeString;
begin
  Result := __WideAdd(a, __ToWide(b));
end;

operator + (const a: string; const b: UnicodeString): UnicodeString;
begin
  Result := __WideAdd(__ToWide(a), b);
end;

operator + (const a: UnicodeString; b: WideChar): UnicodeString;
begin
  Result := a;
  SetLength(Result, Length(a) + 1);
  Result[Length(a) + 1] := b;
end;

operator + (const a: UnicodeString; b: AnsiChar): UnicodeString;
begin
  Result := __WideAdd(a, __ToWide(string(b)));
end;

operator = (const a: UnicodeString; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(a, b) = 0;
end;

operator = (const a: UnicodeString; const b: string): Boolean;
begin
  Result := __WideCompare(a, __ToWide(b)) = 0;
end;

operator = (const a: string; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(__ToWide(a), b) = 0;
end;

operator <> (const a: UnicodeString; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(a, b) <> 0;
end;

operator <> (const a: UnicodeString; const b: string): Boolean;
begin
  Result := __WideCompare(a, __ToWide(b)) <> 0;
end;

operator <> (const a: string; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(__ToWide(a), b) <> 0;
end;

operator < (const a: UnicodeString; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(a, b) < 0;
end;

operator < (const a: UnicodeString; const b: string): Boolean;
begin
  Result := __WideCompare(a, __ToWide(b)) < 0;
end;

operator < (const a: string; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(__ToWide(a), b) < 0;
end;

operator <= (const a: UnicodeString; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(a, b) <= 0;
end;

operator <= (const a: UnicodeString; const b: string): Boolean;
begin
  Result := __WideCompare(a, __ToWide(b)) <= 0;
end;

operator <= (const a: string; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(__ToWide(a), b) <= 0;
end;

operator > (const a: UnicodeString; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(a, b) > 0;
end;

operator > (const a: UnicodeString; const b: string): Boolean;
begin
  Result := __WideCompare(a, __ToWide(b)) > 0;
end;

operator > (const a: string; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(__ToWide(a), b) > 0;
end;

operator >= (const a: UnicodeString; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(a, b) >= 0;
end;

operator >= (const a: UnicodeString; const b: string): Boolean;
begin
  Result := __WideCompare(a, __ToWide(b)) >= 0;
end;

operator >= (const a: string; const b: UnicodeString): Boolean;
begin
  Result := __WideCompare(__ToWide(a), b) >= 0;
end;

operator := (p: PChar): string;
var n: SizeInt;
begin
  Result := '';
  if p = nil then Exit;
  n := 0;
  while p[n] <> #0 do Inc(n);
  SetLength(Result, n);
  if n > 0 then Move(p^, Result[1], n);
end;

operator := (const v: Variant): ShortInt;
begin
  Result := AsInt(v, varInt64);
end;

operator := (const v: Variant): Byte;
begin
  Result := AsInt(v, varInt64);
end;

operator := (const v: Variant): SmallInt;
begin
  Result := AsInt(v, varInt64);
end;

operator := (const v: Variant): Word;
begin
  Result := AsInt(v, varInt64);
end;

operator := (const v: Variant): LongInt;
begin
  Result := AsInt(v, varInt64);
end;

operator := (const v: Variant): LongWord;
begin
  Result := AsInt(v, varInt64);
end;

operator := (const v: Variant): Int64;
begin
  Result := AsInt(v, varInt64);
end;

operator := (const v: Variant): QWord;
begin
  Result := QWord(AsInt(v, varQWord));
end;

operator := (const v: Variant): Single;
begin
  Result := AsFloat(v, varSingle);
end;

operator := (const v: Variant): Double;
begin
  Result := AsFloat(v, varDouble);
end;

operator := (const v: Variant): Boolean;
begin
  NotNull(v, varBoolean);
  Result := AsBool(v);
end;

operator := (const v: Variant): AnsiChar;
var S: string;
begin
  S := __VarText(v);
  if S = '' then Result := #0 else Result := S[1];
end;

operator := (const v: Variant): WideChar;
var S: string;
begin
  S := __VarText(v);
  if S = '' then Result := #0 else Result := S[1];
end;

operator := (const v: Variant): UnicodeString;
begin
  Result := __ToWide(__VarText(v));
end;

operator := (const v: Variant): string;
begin
  Result := __VarText(v);
end;

function CompareKind(a, b: TKind): TKind;
begin
  if (a = kError) or (b = kError) then Exit(kError);
  if (a = kEmpty) or (b = kEmpty) then Exit(kEmpty);
  if (a = kNull) or (b = kNull) then Exit(kNull);
  if (a = kDate) or (b = kDate) then Exit(kDate);
  if (a = kCurr) or (b = kCurr) then Exit(kCurr);
  if (a = kFloat) or (b = kFloat) then Exit(kFloat);
  if (a = kText) or (b = kText) then
  begin
    if (a = b) or (a = kBool) or (b = kBool) then Exit(kText);
    Exit(kFloat);
  end;
  if (a = kInt64) or (b = kInt64) then Exit(kInt64);
  Result := b; // Integer and Boolean: that of the right operand
end;

function OperationKind(a, b: TKind): TKind;
begin
  Result := CompareKind(a, b);
  if (Result = kText) and (a <> b) then Result := kBool;
end;

function CompareFloat(a, b: Double): Integer;
begin
  if a < b then Result := -1 else if a > b then Result := 1 else Result := 0;
end;

function CompareInt(a, b: Int64): Integer;
begin
  if a < b then Result := -1 else if a > b then Result := 1 else Result := 0;
end;

// < 0, 0 or > 0. For = and <> a difference is < 0
function __VarCompare(const a, b: Variant; Op: TVarOp): Integer;
var ka, kb, k: TKind;
begin
  ka := KindOf(a.VType);
  kb := KindOf(b.VType);
  k := CompareKind(ka, kb);
  case k of
    kEmpty, kNull:
      if ka <> k then Result := 1
      else if kb <> k then Result := -1
      else Result := 0;
    kInt: Result := CompareInt(AsInt(a, varInteger), AsInt(b, varInteger));
    kInt64: Result := CompareInt(AsInt(a, varInt64), AsInt(b, varInt64));
    kBool: Result := CompareInt(Ord(AsBool(a)), Ord(AsBool(b)));
    kFloat, kDate, kCurr: Result := CompareFloat(AsFloat(a, varDouble), AsFloat(b, varDouble));
    kText: Result := __StrCompare(__VarText(a), __VarText(b));
  else
    if (a.VType = b.VType) and ((Op = opCmpEq) or (Op = opCmpNe)) then
    begin
      if (a.VObject = b.VObject) and (a.FArray = b.FArray) then Result := 0 else Result := -1;
    end else
    begin
      BadOperation(a, b, Op);
      Result := 0;
    end;
  end;
end;

function IntPower(Base, Exponent: Int64; out Fits: Boolean): Int64;
var i: Int64;
begin
  Result := 1;
  Fits := Exponent >= 0;
  for i := 1 to Exponent do
  begin
    if (Result <> 0) and (Abs(Double(Result) * Double(Base)) > 9.2e18) then
    begin
      Fits := False;
      Exit;
    end;
    Result := Result * Base;
  end;
end;

// Int64 arithmetic that says whether the result fits
function IntOp(a, b: Int64; Op: TVarOp; out Fits: Boolean): Int64;
begin
  Fits := True;
  Result := 0;
  case Op of
    opAdd:
      begin
        Result := a + b;
        Fits := ((a xor Result) and (b xor Result)) >= 0;
      end;
    opSubtract:
      begin
        Result := a - b;
        Fits := ((a xor b) and (a xor Result)) >= 0;
      end;
    opMultiply:
      begin
        Result := a * b;
        Fits := Abs(Double(a) * Double(b)) < 9.2e18;
      end;
    opPower: Result := IntPower(a, b, Fits);
    opIntDivide: Result := a div b;
    opModulus: Result := a mod b;
    opShiftLeft: Result := a shl b;
    opShiftRight: Result := a shr b;
    opAnd: Result := a and b;
    opOr: Result := a or b;
    opXor: Result := a xor b;
  end;
end;

function FloatOp(const a, b: Variant; Op: TVarOp; VT: TVarType): Variant;
var l, r: Double;
begin
  l := AsFloat(a, varDouble);
  r := AsFloat(b, varDouble);
  case Op of
    opAdd: l := l + r;
    opSubtract: l := l - r;
    opMultiply: l := l * r;
    opDivide:
      begin
        if r = 0 then raise EZeroDivide.Create('Floating point division by zero');
        l := l / r;
      end;
    opPower: l := Power(l, r);
  else
    BadOperation(a, b, Op);
  end;
  SetFloat(Result, VT, l);
end;

function NullOp(const a, b: Variant; Op: TVarOp): Variant;
begin
  SetInt(Result, varNull, 0);
  if Op = opAnd then
  begin
    if (a.VType <> varNull) and not AsBool(a) then Exit(a);
    if (b.VType <> varNull) and not AsBool(b) then Exit(b);
  end
  else if Op = opOr then
  begin
    if (a.VType <> varNull) and AsBool(a) then Exit(a);
    if (b.VType <> varNull) and AsBool(b) then Exit(b);
  end;
end;

function VarOperation(const a, b: Variant; Op: TVarOp): Variant;
var
  k: TKind;
  x: Int64;
  Fits, l, r: Boolean;
begin
  k := OperationKind(KindOf(a.VType), KindOf(b.VType));
  // division is a float's, div and the like are an integer's
  if (Op = opDivide) and (k in [kInt, kInt64, kBool, kText]) then k := kFloat;
  if (Op in [opIntDivide, opModulus, opShiftLeft, opShiftRight]) and
     (k in [kBool, kFloat, kDate, kCurr, kText]) then k := kInt64;
  if (Op in [opAnd, opOr, opXor]) and (k in [kFloat, kDate, kCurr, kText]) then k := kInt64;
  if (Op in [opAdd, opSubtract, opMultiply, opPower]) and (k = kBool) then k := kInt;
  if (Op <> opAdd) and (k = kText) then k := kFloat;

  case k of
    kEmpty: ; // Unassigned
    kNull: Result := NullOp(a, b, Op);
    kText: SetText(Result, varString, __VarText(a) + __VarText(b));
    kBool:
      begin
        l := AsBool(a);
        r := AsBool(b);
        case Op of
          opAnd: l := l and r;
          opOr: l := l or r;
          opXor: l := l xor r;
        end;
        SetInt(Result, varBoolean, Ord(l));
      end;
    kInt, kInt64:
      begin
        x := IntOp(AsInt(a, varInt64), AsInt(b, varInt64), Op, Fits);
        if not Fits then Result := FloatOp(a, b, Op, varDouble)
        else if (x >= -2147483648) and (x <= 2147483647) and
                ((k = kInt) or (Op in [opIntDivide..opXor])) and
                (KindOf(a.VType) <> kInt64) and (KindOf(b.VType) <> kInt64) then
          SetInt(Result, varInteger, x)
        else
          SetInt(Result, varInt64, x);
      end;
    kFloat: Result := FloatOp(a, b, Op, varDouble);
    kDate: Result := FloatOp(a, b, Op, varDate);
    kCurr: Result := FloatOp(a, b, Op, varCurrency);
  else
    BadOperation(a, b, Op);
  end;
end;

operator + (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opAdd);
end;

operator - (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opSubtract);
end;

operator * (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opMultiply);
end;

operator / (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opDivide);
end;

operator div (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opIntDivide);
end;

operator mod (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opModulus);
end;

operator ** (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opPower);
end;

operator shl (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opShiftLeft);
end;

operator shr (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opShiftRight);
end;

operator and (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opAnd);
end;

operator or (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opOr);
end;

operator xor (const a, b: Variant): Variant;
begin
  Result := VarOperation(a, b, opXor);
end;

operator - (const a: Variant): Variant;
begin
  case KindOf(a.VType) of
    kEmpty: SetInt(Result, varSmallInt, 0);
    kNull: Result := a;
    kInt, kBool: SetInt(Result, varInteger, -AsInt(a, varInteger));
    kInt64: SetInt(Result, varInt64, -AsInt(a, varInt64));
    kDate, kCurr: SetFloat(Result, a.VType, -a.VDouble);
    kFloat, kText: SetFloat(Result, varDouble, -AsFloat(a, varDouble));
  else
    BadOperation(a, a, opNegate);
  end;
end;

operator not (const a: Variant): Variant;
begin
  case KindOf(a.VType) of
    kEmpty: SetInt(Result, varInteger, -1);
    kNull: Result := a;
    kBool: SetInt(Result, varBoolean, Ord(not AsBool(a)));
    kInt, kInt64: SetInt(Result, a.VType, not a.VInt64);
    kFloat, kText, kDate, kCurr: SetInt(Result, varInt64, not AsInt(a, varInt64));
  else
    BadOperation(a, a, opNot);
  end;
end;

operator = (const a, b: Variant): Boolean;
begin
  Result := __VarCompare(a, b, opCmpEq) = 0;
end;

operator <> (const a, b: Variant): Boolean;
begin
  Result := __VarCompare(a, b, opCmpNe) <> 0;
end;

operator < (const a, b: Variant): Boolean;
begin
  Result := __VarCompare(a, b, opCmpLt) < 0;
end;

operator <= (const a, b: Variant): Boolean;
begin
  Result := __VarCompare(a, b, opCmpLe) <= 0;
end;

operator > (const a, b: Variant): Boolean;
begin
  Result := __VarCompare(a, b, opCmpGt) > 0;
end;

operator >= (const a, b: Variant): Boolean;
begin
  Result := __VarCompare(a, b, opCmpGe) >= 0;
end;

function Unassigned: Variant;
begin
  Result.VType := varEmpty;
end;

function Null: Variant;
begin
  Result.VType := varNull;
end;

function TVariantArray.IndexOf(const Indices: array of LongInt): SizeInt;
var i: Integer;
begin
  Result := 0;
  if Length(Indices) <> Length(Len) then
    raise EVariantBadIndexError.Create('Variant array bounds error');
  for i := 0 to High(Indices) do
  begin
    if (Indices[i] < Lo[i]) or (Indices[i] >= Lo[i] + Len[i]) then
      raise EVariantBadIndexError.Create('Variant array bounds error');
    Result := Result * Len[i] + (Indices[i] - Lo[i]);
  end;
end;

procedure NeedsArray(const A: Variant);
begin
  if A.FArray = nil then raise EVariantInvalidArgError.Create('Invalid argument: ' + __VarTypeText(A.VType));
end;

// A's own items, not those of a copy of it as well
procedure OwnArray(var A: Variant);
var
  Mine: TVariantArray;
  i: SizeInt;
begin
  NeedsArray(A);
  if PSizeInt(PtrUInt(Pointer(A.FArray)) - 2 * SizeOf(SizeInt))^ <= 1 then Exit;
  Mine := TVariantArray.Create;
  Mine.ItemType := A.FArray.ItemType;
  SetLength(Mine.Lo, Length(A.FArray.Lo));
  SetLength(Mine.Len, Length(A.FArray.Len));
  for i := 0 to High(Mine.Lo) do
  begin
    Mine.Lo[i]  := A.FArray.Lo[i];
    Mine.Len[i] := A.FArray.Len[i];
  end;
  SetLength(Mine.Items, Length(A.FArray.Items));
  for i := 0 to High(Mine.Items) do Mine.Items[i] := A.FArray.Items[i];
  A.FArray := Mine;
  A.VArray := Pointer(Mine);
end;

function VarArrayGet(const A: Variant; const Indices: array of LongInt): Variant;
begin
  NeedsArray(A);
  Result := A.FArray.Items[A.FArray.IndexOf(Indices)];
end;

procedure VarArrayPut(var A: Variant; const Value: Variant; const Indices: array of LongInt);
var V: Variant;
begin
  OwnArray(A);
  V := Value;
  if A.FArray.ItemType <> varVariant then V := __VarConvert(Value, A.FArray.ItemType);
  A.FArray.Items[A.FArray.IndexOf(Indices)] := V;
end;

procedure VarArrayRedim(var A: Variant; HighBound: SizeInt);
var Last, i, Per: SizeInt;
begin
  OwnArray(A);
  Last := High(A.FArray.Len);
  if Last <> 0 then
    raise EVariantError.Create('Only a variant array of one dimension can be resized');
  Per := HighBound - A.FArray.Lo[0] + 1;
  i := A.FArray.Len[0];
  A.FArray.Len[0] := Per;
  SetLength(A.FArray.Items, Per);
  while (A.FArray.ItemType <> varVariant) and (i < Per) do
  begin
    A.FArray.Items[i] := __VarConvert(Unassigned, A.FArray.ItemType);
    Inc(i);
  end;
end;

function __VarRec(x: LongInt): TVarRec;
begin
  Result.VType := vtInteger;
  Result.VInteger := x;
end;

function __VarRec(x: Int64): TVarRec;
begin
  Result.VType := vtInt64;
  SetLength(Result.FHold, 1);
  Result.FHold[0] := x;
  Result.VPointer := Pointer(@Result.FHold[0]);
end;

function __VarRec(x: QWord): TVarRec;
begin
  Result := __VarRec(Int64(x));
  Result.VType := vtQWord;
end;

function __VarRec(x: Double): TVarRec;
begin
  Result.VType := vtExtended;
  SetLength(Result.FHold, 1);
  Result.VPointer := Pointer(@Result.FHold[0]);
  Result.VExtended^ := x;
end;

function __VarRec(x: Boolean): TVarRec;
begin
  Result.VType := vtBoolean;
  Result.VBoolean := x;
end;

function __VarRec(x: AnsiChar): TVarRec;
begin
  Result.VType := vtChar;
  Result.VChar := x;
end;

function __VarRec(x: WideChar): TVarRec;
begin
  Result.VType := vtWideChar;
  Result.VWideChar := x;
end;

function __VarRec(const x: string): TVarRec;
begin
  Result.VType := vtAnsiString;
  SetLength(Result.FHoldText, 1);
  Result.FHoldText[0] := x;
  Result.VAnsiString := Pointer(Result.FHoldText[0]);
end;

function __VarRec(x: PChar): TVarRec;
begin
  Result.VType := vtPChar;
  Result.VPChar := x;
end;

function __VarRec(x: Pointer): TVarRec;
begin
  Result.VType := vtPointer;
  Result.VPointer := x;
end;

function __VarRec(x: TObject): TVarRec;
begin
  Result.VType := vtObject;
  Result.VObject := x;
end;

function __VarRec(x: TClass): TVarRec;
begin
  Result.VType := vtClass;
  Result.VClass := Pointer(x);
end;

function __VarRec(const x: Variant): TVarRec;
begin
  Result.VType := vtVariant;
  SetLength(Result.FHoldVar, 1);
  Result.FHoldVar[0] := x;
  Result.VPointer := Pointer(@Result.FHoldVar[0]);
end;

end.
