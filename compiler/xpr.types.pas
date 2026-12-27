unit xpr.Types;
{
  Copyright 2026 Jarl K. Holta

  Licensed under the Apache License, Version 2.0 (the "License");
  you may not use this file except in compliance with the License.
  You may obtain a copy of the License at

     http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS,
  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
  See the License for the specific language governing permissions and
  limitations under the License.
}
{$I header.inc}
{.$hints off}

interface

uses SysUtils, xpr.Tokenizer, xpr.Dictionary;

type
  UInt8  = Byte;      {■}   PUInt8  = ^UInt8;
  Int8   = ShortInt;  {■}   PInt8   = ^Int8;
  UInt16 = Word;      {■}   PUInt16 = ^UInt16;
  Int16  = SmallInt;  {■}   PInt16  = ^Int16;
  UInt32 = LongWord;  {■}   PUInt32 = ^UInt32;
  Int32  = LongInt;   {■}   PInt32  = ^Int32;
  UInt64 = QWord;     {■}   PUInt64 = ^UInt64;
 {Int64  = Int64;}    {■}   PInt64  = ^Int64;

  Float32 = Single;   {■}   PFloat32 = ^Single;
  Float64 = Double;   {■}   PFloat64 = ^Double;

  TBoolArray = array of Boolean;

  EExpressBaseType = (
    xtUnknown,
    xtBool,
    xtAnsiChar, xtUnicodeChar,
    xtInt8,  xtInt16,  xtInt32,  xtInt64,
    xtUInt8, xtUInt16, xtUInt32, xtUInt64, (* unsigned may be overkill *)
    xtSingle, xtDouble,
    xtAnsiString, xtUnicodeString,
    xtPointer,
    xtRecord,
    xtArray,
    xtMethod, xtExternalMethod,
    xtClass
  );

const
  // jit level of the compiler's own helpers (SetLength, collecting, ...): max
  // in a program that has code at max or full, else off (ResolveAutoJIT)
  JIT_AUTO = 4;

type
  // used in context, and interpreter (JIT)
  TCompilerSettings = record
    RangeChecks: Boolean; //
    CanInline: Boolean;   // {$inline on}: calls here may be inlined
    InlineMarked: Boolean; // @inline on this function: it may be inlined where that is allowed
    JIT: Int8;            // 0..3: off,low,max,full, or JIT_AUTO
    Optimizations: Int32; // maybe a set
    LoopDepth: Int32;     // later optimizations
    JITPenalty: Int32;    // usercontrol over JIT allocator
    Assertions: Boolean;
    NoHints: Boolean;     // {$hints off}: suppress compiler hints
    NoWarnings: Boolean;  // {$warnings off}: suppress compiler warnings
    OneBasedStrings: Boolean; // {$zerobasedstrings off}: s[1] is the first char (Pascal frontend)
    PascalInts: Boolean;      // Pascal source: a signed and an unsigned int compare as Int64
    NoCallbacks: Boolean;     // {$callbacks off}: a routine's calling convention is ignored
    UnscopedEnums: Boolean;   // {$scopedenums off}: the members of an Express enum are constants too
    LapeMode: Boolean;        // {$mode lape}: in this source, p[2]^ and 'a' * 3 are what Lape makes of them
  end;
  PCompilerSettings = ^TCompilerSettings;

  EOperator = (
    op_Unknown,

    op_AS, op_IS, op_ISNOT,

    // special operators
    op_ADDR, op_DEREF, op_If,

    // logical operators
    op_AND, op_EQ, op_GT,  op_GTE, op_IN, op_LT, op_LTE, op_NEQ, op_OR,

    // arithmetic operators
    op_ADD, op_BND, op_BOR, op_DIV, op_INV, op_MUL, op_MOD, op_POW, op_SAR,
    op_SHL, op_SHR, op_SUB, op_XOR,

    // unary operators
    op_NOT, op_USUB, op_INCREF, op_DECREF,

    // assignment operators
    op_Asgn,
    op_AsgnADD, op_AsgnBND, op_AsgnBOR, op_AsgnDIV,  op_AsgnMOD, op_AsgnMUL,
    op_AsgnSUB, op_AsgnXOR, op_AsgnSHL, op_AsgnSHR,

    // symbols
    op_Index, op_Dot, op_Invoke, op_Curly
  );

  // for parameter passing
  EPassBy = (pbRef, pbCopy);
  TPassArgsBy = array of EPassBy;

  ECompilerFlag = (cfNoCollect, cfNoRefcount, cfClassMethod, cfFunctionBody, cfRootBody);
  TCompilerFlags = set of ECompilerFlag;

  EMethodType = (mtMethod, mtRead, mtWrite);

  TFunctionEntry = record
    CodeLocation, DataLocation: PtrUInt;
    ClassID, VMTIndex: Int32;
  end;
  TFunctionTable = array of TFunctionEntry;

  EMemPos = (
    mpUnknown,
    mpGlobal, // mainly flag for compiletime, but a few opcodes use this
    mpLocal,  // StackPos + Offset
    mpImm,    // Immediate values that comes in the opcode - no values here!
    mpHeap,   // Does not exist at runtime - flag for compiletime .. ish.
    mpConst   // Constants in script refer to this - as an index in const-table.
  );

  // argument passing to external functions
  PParamArray = ^TParamArray;
  TParamArray = array [UInt16] of Pointer;

  // Compiled by Express the natives are Express routines, not C ones: there a
  // cdecl routine type is a C routine, called through the FFI
  TExternalProc = procedure(const Params: PParamArray){$IFNDEF EXPRESS}; cdecl{$ENDIF};
  TExternalFunc = procedure(const Params: PParamArray; const Result: Pointer){$IFNDEF EXPRESS}; cdecl{$ENDIF};

type
  TBaseTypeSet = set of EExpressBaseType;

const
  XprTypeSize : array[EExpressBaseType] of SizeInt = (
    -1 {unknown},
    SizeOf(Boolean),
    SizeOf(AnsiChar), SizeOf(WideChar),
    SizeOf(Int8),   SizeOf(Int16),  SizeOf(Int32),  SizeOf(Int64),
    SizeOf(UInt8),  SizeOf(UInt16), SizeOf(UInt32), SizeOf(UInt64),
    SizeOf(Single), SizeOf(Double),
    SizeOf(AnsiString), SizeOf(UnicodeString),
    SizeOf(Pointer),
    -1, (* record is unknown size *)
    SizeOf(Pointer),
    SizeOf(Pointer), SizeOf(Pointer),
    SizeOf(Pointer)
  );

  ArithOps      = [op_ADD..op_XOR];
  AssignOps     = [op_ASGN..op_AsgnSHR];
  CompoundOps   = [op_AsgnAdd..op_AsgnSHR];
  LogicalOps    = [op_AND, op_OR, op_EQ, op_GT, op_GTE, op_LT, op_LTE, op_NEQ];
  UnaryOps      = [op_NOT..op_USUB];
  ComparisonOps = [op_EQ, op_GT, op_GTE, op_LT, op_LTE, op_NEQ];

  XprBoolTypes    = [xtBool];
  XprCharTypes    = [xtAnsiChar..xtUnicodeChar];
  XprIntTypes     = [xtInt8..xtUInt64];
  XprSignedInts   = [xtInt8..xtInt64];
  XprUnsignedInts = [xtUInt8..xtUInt64];
  XprFloatTypes   = [xtSingle..xtDouble];
  XprStringTypes  = [xtAnsiString..xtUnicodeString];

  xtInt  = {$If SizeOf(PtrInt) = SizeOf(Int64)}xtInt64{$ELSE}xtInt32{$ENDIF};
  xtUInt = {$If SizeOf(PtrInt) = SizeOf(Int64)}xtUInt64{$ELSE}xtUInt32{$ENDIF};
  xtFloat = xtDouble;
  xtChar  = xtAnsiChar;
  xtString = xtAnsiString;


  XprPointerTypes    = [xtPointer, xtArray, xtString, xtClass, xtUnicodeString, xtMethod, xtExternalMethod];
  XprSimpleTypes     = XprBoolTypes + XprCharTypes + XprIntTypes + XprFloatTypes;
  XprOrdinalTypes    = XprBoolTypes + XprCharTypes + XprIntTypes;
  XprNumericTypes    = XprSignedInts + XprUnsignedInts + XprFloatTypes;
  XprRefcountedTypes = [xtArray, xtAnsiString, xtUnicodeString, xtClass];


const
  ARRAYLIST_MIN = 32;

  // What is kept in the three words before a static array variable:
  // [base][refcount][high]. Base is the address of item Lo (set where a local
  // is declared, so indexing loads it like a dynamic array's pointer); the
  // other two are a dynamic-array header, so the array intrinsics can read
  // the variable in place.
  XPR_STATIC_HEADER = 3 * SizeOf(SizeInt);

  // Static arrays live inline on the VM stack (16MB, globals included; 2MB in
  // a thread): a variable may not be larger than this
  MAX_STATIC_VAR_SIZE = 1024 * 1024;

  // what xpr_PoisonFrames (header.inc) fills a new frame with
  XPR_FRAME_POISON = $A5;

  // Offset of the AnsiString reference count before the first char, as the
  // RTL lays it out: [CodePage, ElementSize, (Dummy), Ref, Len]. FPC 3.3+
  // made Ref a Longint on 64-bit and dropped the padding.
  {$IF defined(CPU64) and (FPC_FULLVERSION >= 30300)}
  XPR_STRREF_SIZE = SizeOf(Longint);
  {$ELSE}
  XPR_STRREF_SIZE = SizeOf(SizeInt);
  {$ENDIF}
  XPR_STRREF_OFF = SizeOf(SizeInt) + XPR_STRREF_SIZE;
  // the 32 bits holding the sign of Ref (little endian: its top half)
  XPR_STRREF_SIGN_OFF = XPR_STRREF_OFF - (XPR_STRREF_SIZE - SizeOf(Longint));


type
  TIntArray    = array of Int32;
  TStringArray = array of string;
  PStringArray = ^TStringArray;

  generic TArrayList<T> = record
  public type
    _TArrayType = array of T;
  public
    FTop: Int32;
    Data: _TArrayType;

    procedure CheckResizeLow();  {$ifdef xinline}inline;{$endif}
    procedure CheckResizeHigh(); {$ifdef xinline}inline;{$endif}

    procedure Init(Items: array of T);
    procedure Free;

    function Size: Int32;
    function High: Int32;

    function Add(Value: T): Int32;
    procedure Delete(Index: Int32);
    function Pop(): T;
    function PopFast(defVar: T): T;
    function Pop(Index: Int32): T;
    procedure Insert(value: T; Position: Int32);
    function Raw(): _TArrayType;
    function RawOfManaged(): _TArrayType;
  end;
  XStringList = specialize TArrayList<string>;
  XIntList    = specialize TArrayList<Int64>;
  TTokenizerList = specialize TArrayList<TTokenizer>;

  TStringToVarDict = specialize TDictionary<string, Variant>;
  TStringToIntDict = specialize TDictionary<string, SizeInt>;
  TVarDeclDictionary = specialize TDictionary<string, XIntList>;
  TIntSet = specialize TDictionary<SizeInt, Boolean>;

  // A managed field of a class instance (offset from the first field), so the
  // runtime can finalize an object it frees natively.
  TManagedField = record
    Offset: PtrInt;
    BaseType: EExpressBaseType; // xtRecord: a static array, of Count items
    ClassID: Int32;          // declared class of an xtClass, else -1
    Count: SizeInt;
    ItemSize: SizeInt;       // arrays: bytes per item, and where in the same
    ItemFirst, ItemLast: Int32; // list the managed parts of an item are
  end;
  TManagedFields = array of TManagedField;

const
  // the last slots of a method table: `!init_defaults` (the initializers of
  // the fields), and from there down the methods of interfaces
  VMT_SLOTS     = 512;
  VMT_INIT_SLOT = VMT_SLOTS - 1;

type
  // What a class puts in a slot that belongs to a method of an interface:
  // what it has in another slot, or a function (its data location until
  // emitted, then its code)
  TIntfMethod = record
    Slot, FromSlot: Int32;
    Addr: PtrInt;
  end;
  TIntfMethods = array of TIntfMethod;

  TVirtualMethodTable = class(TObject)
    ParentID: Int32;
    SelfID: Int32;
    Name: string; // the class name as declared, for TObject.ClassName
    {nMethods: Int32}
    Methods: array [0..VMT_SLOTS-1] of PtrInt;
    ManagedFields: TManagedFields; // its own fields, then the parts of array items
    ManagedCount: Int32;           // how many are its own
    DeclType: TObject; // the XType_Class
    Cycles: TObject;   // the program's TCycleHeap if objects can form cycles, else nil
    ObjectSize: SizeInt;           // of an object, with its header
    Interfaces: TIntArray;    // those it implements, their parents included (class numbers)
    IntfMethods: TIntfMethods;
    GUID: string;      // of an interface
    FreeAddr: PtrInt;  // the class's Free: its data location until emitted, then its code; -1 none
    DestroyOnFree: Boolean; // Pascal: x.Free runs it at once, see XprMarkDestroyed

    constructor Create(ASelfID, AParentID: Int32);
  end;

  TVMTList = specialize TArrayList<TVirtualMethodTable>;
  PVMTList = ^TVMTList;

  // Who may use a field: anyone, the declaring type and its descendants, or
  // the declaring type alone. A field declared in Pascal is also visible to
  // the rest of its file (TFieldInfo.UnitDoc), unless it was `strict`, as in Delphi.
  EFieldVisibility = (fvPublic, fvProtected, fvPrivate);

  // The script classes a runtime error is raised as (see system/exception.xpr).
  // Each has a template object in a global of the name below, which the
  // interpreter learns of from bcSET_ERRHANDLER.
  ENativeErrorKind = (nekGeneric, nekDivByZero, nekAccessViolation, nekInvalidCast,
                      nekIntOverflow, nekStackOverflow, nekOutOfMemory, nekConvert,
                      nekAbstract, nekRange);

const
  NATIVE_ERROR_TEMPLATES: array[ENativeErrorKind] of string = (
    '__G_NativeExceptionTemplate',      // ENativeError
    '__G_DivByZeroTemplate',            // EDivByZero
    '__G_AccessViolationTemplate',      // EAccessViolation
    '__G_InvalidCastTemplate',          // EInvalidCast
    '__G_IntOverflowTemplate',          // EIntOverflow
    '__G_StackOverflowTemplate',        // EStackOverflow
    '__G_OutOfMemoryTemplate',          // EOutOfMemory
    '__G_ConvertErrorTemplate',         // EConvertError
    '__G_AbstractErrorTemplate',        // EAbstractError
    '__G_RangeExceptionTemplate'        // ERangeError
  );

var
  TokenToOperatorArr: array [ETokenKind] of EOperator;
  NULL_INT_LIST: XIntList = (FTop: 0; Data: nil);

function Xprcase(const s: string): string;
function SameXprName(const a, b: string): Boolean;
// {$I file}: what stands in an included file belongs to the unit that includes it
procedure NoteIncludes(const UnitFile: string; const Files: TStringArray);
function SameUnitFile(const a, b: string): Boolean;
function BaseTypeToStr(typ: EExpressBaseType): string; {$ifdef xinline}inline;{$endif}
function BT2S(typ: EExpressBaseType): string; {$ifdef xinline}inline;{$endif}
function BT2SM(typ: EExpressBaseType): string; {$ifdef xinline}inline;{$endif}
function ExpressInt(Size:Int32; Signed:Boolean = True): EExpressBaseType; {$ifdef xinline}inline;{$endif}
function ExpressFloat(Size: Int32): EExpressBaseType; {$ifdef xinline}inline;{$endif}
function SmallestIntSize(Value: Int64; minTyp:EExpressBaseType = xtInt8): EExpressBaseType; {$ifdef xinline}inline;{$endif}
function BaseIntType(BaseType: EExpressBaseType): EExpressBaseType; {$ifdef xinline}inline;{$endif}
function CommonArithmeticCast(Left, Right:EExpressBaseType): EExpressBaseType;

function AsOperator(typ: ETokenKind): EOperator; {$ifdef xinline}inline;{$endif}
function OperatorToStr(op: EOperator): string;

// Post-Increse and Post-Decrease but with a result (Similar to i++, and i-- in C)
function Asc(var i: Int32): Int32; inline; //i++
function Asc(var i: uInt32): uInt32; inline; //i++
function Asc(var i: Int64): Int64; inline; //i++
function Asc(var i: uInt64): uInt64; inline; //i++

function Desc(var i: Int32): Int32; inline; //i--
function Desc(var i: uInt32): uInt32; inline; //i--
function Desc(var i: Int64): Int64; inline; //i--
function Desc(var i: uInt64): uInt64; inline; //i--

operator + (left: TStringArray; Right: String): TStringArray;
operator + (left: TPassArgsBy; Right: EPassBy): TPassArgsBy;

var
  XprStrLayoutOK: Boolean = False;

function XprStrIsConst(S: Pointer): Boolean; inline;
procedure XprStrSetRef(S: Pointer; Ref: SizeInt);

// The native routines compiled code may call itself (see FindHostCalls in
// interpreter.jitcode.inc). They must not raise in ordinary use, must not
// run script code, and must not look at the interpreter: compiled code has
// no unwind tables on Win64, and does not keep the interpreter's state.
procedure XprSetJITCallable(const Funcs: array of Pointer);
function XprIsJITCallable(Func: Pointer): Boolean;

// The native routines that do what a cast to their result type does: Ord and
// Chr. A call of one is compiled as the cast (see XTree_Invoke.Compile).
procedure XprSetCasts(const Funcs: array of Pointer);
function XprIsCast(Func: Pointer): Boolean;

implementation

uses xpr.Errors, Math;

var
  JITCallable: array of Pointer;
  CastFuncs: array of Pointer;

procedure XprSetJITCallable(const Funcs: array of Pointer);
var i: Int32;
begin
  for i := 0 to High(Funcs) do
    if not XprIsJITCallable(Funcs[i]) then
    begin
      SetLength(JITCallable, Length(JITCallable) + 1);
      JITCallable[High(JITCallable)] := Funcs[i];
    end;
end;

function XprIsJITCallable(Func: Pointer): Boolean;
var i: Int32;
begin
  for i := 0 to High(JITCallable) do
    if JITCallable[i] = Func then Exit(True);
  Result := False;
end;

procedure XprSetCasts(const Funcs: array of Pointer);
var i: Int32;
begin
  SetLength(CastFuncs, Length(Funcs));
  for i := 0 to High(Funcs) do
    CastFuncs[i] := Funcs[i];
end;

function XprIsCast(Func: Pointer): Boolean;
var i: Int32;
begin
  for i := 0 to High(CastFuncs) do
    if CastFuncs[i] = Func then Exit(True);
  Result := False;
end;

constructor TVirtualMethodTable.Create(ASelfID, AParentID: Int32);
var i: Int32;
begin
  Self.SelfID   := ASelfID;
  Self.ParentID := AParentID;
  for i:=0 to High(Self.Methods) do
    Self.Methods[i] := -1;
end;

function Xprcase(const s: string): string;
var i, First: SizeInt;
begin
  Result := s;
  // most names are lowercase already: no new string for them
  First := 1;
  while (First <= Length(s)) and not ((s[First] >= 'A') and (s[First] <= 'Z')) do
    Inc(First);
  if First > Length(s) then Exit;

  UniqueString(Result); // (compiled by Express, a write is seen in s as well)
  for i := First to Length(s) do
    if (s[i] >= 'A') and (s[i] <= 'Z') then
      Result[i] := Chr(Ord(s[i]) + 32);
end;

// Xprcase(a) = Xprcase(b), without making either string
var
  IncludeUnits, IncludeFiles: TStringArray; // parallel: a file, and a unit that includes it

procedure NoteIncludes(const UnitFile: string; const Files: TStringArray);
var
  i, k: Int32;
  Known: Boolean;
begin
  for i := 0 to High(Files) do
  begin
    Known := False;
    for k := 0 to High(IncludeFiles) do
      if (IncludeFiles[k] = Files[i]) and (IncludeUnits[k] = UnitFile) then Known := True;
    if Known then Continue;
    SetLength(IncludeFiles, Length(IncludeFiles) + 1);
    SetLength(IncludeUnits, Length(IncludeUnits) + 1);
    IncludeFiles[High(IncludeFiles)] := Files[i];
    IncludeUnits[High(IncludeUnits)] := UnitFile;
  end;
end;

function SameUnitFile(const a, b: string): Boolean;
var i, k: Int32;
begin
  if a = b then Exit(True);
  for i := 0 to High(IncludeFiles) do
  begin
    if (IncludeFiles[i] = b) and (IncludeUnits[i] = a) then Exit(True);
    if IncludeFiles[i] <> a then Continue;
    if IncludeUnits[i] = b then Exit(True);
    for k := 0 to High(IncludeFiles) do
      if (IncludeFiles[k] = b) and (IncludeUnits[k] = IncludeUnits[i]) then Exit(True);
  end;
  Result := False;
end;

function SameXprName(const a, b: string): Boolean;
var
  i: SizeInt;
  x, y: Byte;
begin
  Result := False;
  if Length(a) <> Length(b) then Exit;
  for i := 1 to Length(a) do
  begin
    x := Ord(a[i]);
    y := Ord(b[i]);
    if x = y then Continue;
    if (x >= 65) and (x <= 90) then x := x + 32;
    if (y >= 65) and (y <= 90) then y := y + 32;
    if x <> y then Exit;
  end;
  Result := True;
end;

function BaseTypeToStr(typ:EExpressBaseType): string;
begin
  WriteStr(Result, typ);
  Result := Copy(Result, 3, Length(Result)-2);
end;

function BT2S(typ:EExpressBaseType): string;
begin
  WriteStr(Result, typ);
  Result := Copy(Result, 3, Length(Result)-2);
end;

function BT2SM(typ: EExpressBaseType): string;
begin
  case typ of
    xtUnknown:  Result := '---';
    xtBool:     Result := 'b';
    xtAnsiChar: Result := 'c';
    xtUnicodeChar: Result := 'uc';
    xtInt8:     Result := 'i8';  xtUInt8:  Result := 'u8';
    xtInt16:    Result := 'i16'; xtUInt16: Result := 'u16';
    xtInt32:    Result := 'i32'; xtUInt32: Result := 'u32';
    xtInt64:    Result := 'i64'; xtUInt64: Result := 'u64';
    xtSingle:   Result := 'f32';
    xtDouble:   Result := 'f64';
    xtAnsiString: Result := 'str';
    xtUnicodeString: Result := 'us';
    xtPointer: Result := 'ptr';
    xtRecord:  Result := 'rec';
    xtArray:   Result := 'arr';
    xtMethod:  Result := 'm';
    xtClass :  Result := 'cls';
    xtExternalMethod: Result := 'mx';
  else Result := '';
  end;
end;

//convert a token into an operator. This will error if given an invalid operator
function AsOperator(typ: ETokenKind): EOperator;
begin
  Result := TokenToOperatorArr[typ];
  if (Result = op_Unknown) and (typ <> tkUNKNOWN) then
    RaiseException('Invalid operator encountered: '+ TokenToString(typ));
end;

//used in error messages
function OperatorToStr(op: EOperator): string;
var i:ETokenKind;
begin
  Result := '<unknown>';
  for i:=tkUNKNOWN to High(TokenToOperatorArr) do
    if TokenToOperatorArr[i] = op then
      Exit(TokenString[i]);
end;

function ExpressInt(Size:Int32; Signed:Boolean = True): EExpressBaseType;
var
  i: EExpressBaseType;
begin
  Result := xtUnknown;
  if Signed then
  begin
    for i:=xtInt8 to xtInt64 do
      if XprTypeSize[i] >= Size then Exit(i);
    Result := xtInt64;
  end else
  begin
    for i:=xtUInt8 to xtUInt64 do
      if XprTypeSize[i] >= Size then Exit(i);
    Result := xtUInt64;
  end;
end;

function ExpressFloat(Size: Int32): EExpressBaseType;
var
  i: EExpressBaseType;
begin
  Result := xtUnknown;
  for i:=xtSingle to xtDouble do
    if XprTypeSize[i] >= Size then Exit(i);
end;

function SmallestIntSize(Value: Int64; minTyp:EExpressBaseType = xtInt8): EExpressBaseType;
begin
  Result := xtInt;
  if      ((Value >= Low(Int8 )) and (Value <= High(Int8 ))) and (xtInt8  >= minTyp) then
    Result := xtInt8
  else if ((Value >= Low(Int16)) and (Value <= High(Int16))) and (xtInt16 >= minTyp) then
    Result := xtInt16
  else if ((Value >= Low(Int32)) and (Value <= High(Int32))) and (xtInt32 >= minTyp) then
    Result := xtInt32
  else
    Result := xtInt64;
end;

function BaseIntType(BaseType: EExpressBaseType): EExpressBaseType;
begin
  Result := xtUnknown;
  case BaseType of
    xtInt8..xtInt64:   Result := BaseType;
    xtUInt8..xtUInt64: Result := BaseType;
    xtAnsiChar:        Result := xtInt8;
    xtUnicodeChar:     Result := xtInt16;
    xtBool:            Result := xtInt8;
    xtPointer,
    xtArray,  xtAnsiString, xtUnicodeString: Result := xtInt;
    xtClass, xtMethod, xtExternalMethod:     Result := xtInt;
  end;
end;

// this method is none restrictive - it lets us know **if** we can cast,
// not if we should, or if that is valid express level syntax
// for that we need another plan of attack.
function CommonArithmeticCast(Left, Right:EExpressBaseType): EExpressBaseType;
const
  UnsignedTypes = XprUnsignedInts + [xtBool, xtAnsiChar, xtUnicodeChar];
begin
  Result := xtUnknown;

  // maybe already equal
  if Left = Right then
    Exit(Left);

  if Left in XprOrdinalTypes+XprPointerTypes then
    Left := BaseIntType(Left);

  if Right in XprOrdinalTypes+XprPointerTypes then
    Right := BaseIntType(Right);

  // maybe cast was enough, then we can mix I think..
  if Left = Right then
    Exit(Left);

  if (Left In XprSimpleTypes) and (Right In XprSimpleTypes) then
  begin
    // if they are the same, no conversion is needed.
    if Left = Right then
      Exit(Left);

    // first if any operand is float, result a float equal to the largest operand.
    if (Left in XprFloatTypes) or (Right in XprFloatTypes) then
    begin
      if not(Right in XprFloatTypes) then Exit(left);
      if not(Left in XprFloatTypes)  then Exit(right);

      Exit(ExpressFloat(Max(XprTypeSize[left], XprTypeSize[right])));
    end;
    //-- both types are ordinal


    // if both operands are unsigned - then result is equal the larger operand
    if (Left in UnsignedTypes) and (Right in UnsignedTypes) then
       Exit(ExpressInt(Max(XprTypeSize[left], XprTypeSize[right]), False));

    // if both operands are signed - then result is equal the larger operand
    if (Left in XprSignedInts) and (Right in XprSignedInts) then
       Exit(ExpressInt(Max(XprTypeSize[left], XprTypeSize[right]), True));

    // if the operand that has unsigned int type has size greater or equal to
    // the size of the type of the other operand, then the operand with signed int
    // type is converted to the type of the operand with unsigned int type.
    if ((Left in XprSignedInts) and (Right in UnsignedTypes)) and (XprTypeSize[Left]  <= XprTypeSize[Right]) then
      Exit(Right);
    if ((Right in XprSignedInts) and (Left in UnsignedTypes)) and (XprTypeSize[Right] <= XprTypeSize[Left] ) then
      Exit(Left);

    // if the type of the operand with signed integer type can represent all of
    // the values of the type of the operand with unsigned integer type, then the
    // operand with unsigned integer type is converted to the type of the operand
    // with signed integer type.
    if ((Left in XprSignedInts) and (Right in UnsignedTypes)) and (XprTypeSize[Left]  > XprTypeSize[Right]) then
      Exit(Left);
    if ((Right in XprSignedInts) and (Left in UnsignedTypes)) and (XprTypeSize[Right] > XprTypeSize[Left] ) then
      Exit(Right);

     // both operands are converted to the unsigned integer type corresponding
     // to the type of the operand with signed integer type.
     if (Left in XprSignedInts) then
       Exit(ExpressInt(XprTypeSize[left], False))
     else
       Exit(ExpressInt(XprTypeSize[right], False));
  end
  else
    Result := xtUnknown;
end;

// ----------------------------------------------------------------------------
// Increase or decrease the value by 1, returning the current value
function Asc(var i: Int32):  Int32;  begin Result:=i; i+=1; end;
function Asc(var i: UInt32): UInt32; begin Result:=i; i+=1; end;
function Asc(var i: Int64):  Int64;  begin Result:=i; i+=1; end;
function Asc(var i: UInt64): UInt64; begin Result:=i; i+=1; end;

function Desc(var i: Int32):  Int32;  begin Result:=i; i-=1; end;
function Desc(var i: UInt32): UInt32; begin Result:=i; i-=1; end;
function Desc(var i: Int64):  Int64;  begin Result:=i; i-=1; end;
function Desc(var i: UInt64): UInt64; begin Result:=i; i-=1; end;


// ----------------------------------------------------------------------------
// It's often simpler to work with a type like this versus raw arrays, no manual
// resizing or anything. It also avoids allocating very often by overallocating when it does.

procedure TArrayList.Init(Items: array of T);
var i:Int32;
begin
  Self.FTop := -1;
  SetLength(Self.Data, ARRAYLIST_MIN);
  for i:=0 to Length(Items)-1 do
    Self.Add(Items[i]);
end;

procedure TArrayList.Free;
begin
  Self.FTop := -1;
  SetLength(Self.Data, 0);
end;

procedure TArrayList.CheckResizeHigh();
begin
  if (Self.FTop = Length(Self.Data)) then
    SetLength(Self.Data, Length(Self.Data) * 2);
end;

procedure TArrayList.CheckResizeLow();
begin
  if (Self.FTop < ARRAYLIST_MIN) then
  begin
    if (Length(Self.Data) >= ARRAYLIST_MIN) then
      SetLength(Data, ARRAYLIST_MIN);
  end
  else if (Length(Self.Data) div 2) > Self.FTop then
    SetLength(Self.Data, Length(Self.Data) div 2);
end;

function  TArrayList.Size: Int32;
begin
  Result := FTop+1;
end;

function  TArrayList.High: Int32;
begin
  Result := FTop;
end;

function TArrayList.Add(Value: T): Int32;
begin
  Inc(Self.FTop);
  CheckResizeHigh();
  Self.Data[Self.FTop] := Value;
  Result := Self.FTop;
end;

procedure TArrayList.Delete(Index: Int32);
var i, j: Int32;
begin
  if (FTop = -1) then Exit;
  if (Index > FTop) or (Index < 0) then Exit;
  j := 0;
  for i:=Index to FTop do
  begin
    if (i=Index) then
      j := i
    else
    begin
      Data[j] := Data[i];
      Inc(j);
    end;
  end;
  Dec(FTop);
  CheckResizeLow();
end;

// Creating exceptions quickly adds up, if possible by use PopFast instead
// I could probably create the exception on initalization tho..
function TArrayList.Pop(): T;
begin
  if Self.FTop > -1 then
  begin
    Result := Self.Data[Self.FTop];
    Dec(Self.FTop);
    CheckResizeLow();
  end else
    raise OutOfRangeError.Create('Index out of range: '+ IntToStr(Self.FTop));
end;

function TArrayList.PopFast(defVar: T): T;
begin
  if Self.FTop > -1 then
  begin
    Result := Self.Data[Self.FTop];
    Dec(Self.FTop);
    CheckResizeLow();
  end else
    Result := defVar;
end;

function TArrayList.Pop(Index: Int32): T;
begin
  if Index <= Self.FTop then
  begin
    Result := Self.Data[Index];
    Self.Delete(Index);
  end else
    raise OutOfRangeError.Create('Index out of range: '+ IntToStr(Self.FTop));
end;

procedure TArrayList.Insert(value: T; Position: Int32);
var
  i: Int32;
begin
  if (Position < 0) or (Position > FTop + 1) then
    raise OutOfRangeError.Create('Index out of range: ' + IntToStr(Position));

  Inc(Self.FTop);
  CheckResizeHigh();

  for i := FTop downto Position + 1 do
    Data[i] := Data[i - 1];

  Data[Position] := value;
end;

function TArrayList.Raw(): _TArrayType;
begin
  Result := nil;
  if Self.High >= 0 then
  begin
    SetLength(Result, Self.Size);
    Move(Self.Data[0], Result[0], Length(Result)*SizeOf(Result[0]));
  end;
end;

function TArrayList.RawOfManaged(): _TArrayType;
var i: Int32;
begin
  Result := nil;
  SetLength(Result, Self.Size);
  for i:=0 to Self.High do
    Result[i] := Self.Data[i];
end;

// ----------------------------------------------------------------------------
// Some other shit...

procedure DoInit();
begin
  TokenToOperatorArr[tkUNKNOWN] := op_Unknown;

  TokenToOperatorArr[tkKW_AS]  := op_AS;
  TokenToOperatorArr[tkKW_IS]  := op_IS;
  TokenToOperatorArr[tkKW_ISNOT]  := op_ISNOT;
  TokenToOperatorArr[tkPLUS]  := op_ADD;
  TokenToOperatorArr[tkAND]   := op_AND;
  TokenToOperatorArr[tkBND]   := op_BND;
  TokenToOperatorArr[tkBOR]   := op_BOR;
  TokenToOperatorArr[tkINV]   := op_INV;
  TokenToOperatorArr[tkDEREF] := op_Deref;
  TokenToOperatorArr[tkDIV]   := op_DIV;
  TokenToOperatorArr[tkEQ]    := op_EQ;
  TokenToOperatorArr[tkGT]    := op_GT;
  TokenToOperatorArr[tkGTE]   := op_GTE;
  TokenToOperatorArr[tkIN]    := op_IN;
  TokenToOperatorArr[tkKW_IN]    := op_IN;
  // `a not in b`: the parser wraps this as not (a in b); the mapping only has
  // to exist so AsOperator accepts the token.
  TokenToOperatorArr[tkKW_NOTIN] := op_IN;
  TokenToOperatorArr[tkKW_IF] := op_If;
  TokenToOperatorArr[tkLT]    := op_LT;
  TokenToOperatorArr[tkLTE]   := op_LTE;
  TokenToOperatorArr[tkMUL]   := op_MUL;
  TokenToOperatorArr[tkMOD]   := op_MOD;
  TokenToOperatorArr[tkNE]    := op_NEQ;
  TokenToOperatorArr[tkNOT]   := op_Not;
  TokenToOperatorArr[tkOR]    := op_OR;
  TokenToOperatorArr[tkPOW]   := op_POW;
  TokenToOperatorArr[tkSAR]   := op_SAR;
  TokenToOperatorArr[tkSHL]   := op_SHL;
  TokenToOperatorArr[tkSHR]   := op_SHR;
  TokenToOperatorArr[tkMINUS] := op_SUB;
  TokenToOperatorArr[tkXOR]   := op_XOR;
  TokenToOperatorArr[tkUMINUS]:= op_USUB;

  TokenToOperatorArr[tkASGN]      := op_Asgn;
  TokenToOperatorArr[tkPLUS_ASGN] := op_AsgnADD;
  TokenToOperatorArr[tkBND_ASGN]  := op_AsgnBND;
  TokenToOperatorArr[tkBOR_ASGN]  := op_AsgnBOR;
  TokenToOperatorArr[tkDIV_ASGN]  := op_AsgnDIV;
  TokenToOperatorArr[tkMOD_ASGN]  := op_AsgnMOD;
  TokenToOperatorArr[tkMUL_ASGN]  := op_AsgnMUL;
  TokenToOperatorArr[tkMINUS_ASGN]:= op_AsgnSUB;
  TokenToOperatorArr[tkXOR_ASGN]  := op_AsgnXOR;
  TokenToOperatorArr[tkSHL_ASGN]  := op_AsgnSHL;
  TokenToOperatorArr[tkSHR_ASGN]  := op_AsgnSHR;

  //TokenToOperatorArr[tkASGNMULADD] := op_AsgnMulAdd;
  TokenToOperatorArr[tkINDEX]          := op_Index;
  TokenToOperatorArr[tkDOT]            := op_Dot;
  TokenToOperatorArr[tkLPARENTHESES]   := op_Invoke;
end;

operator + (left: TStringArray; Right: String): TStringArray;
begin
  Result := Left;
  SetLength(Result, Length(Result)+1);
  Result[High(Result)] := Right;
end;

operator + (left: TPassArgsBy; Right: EPassBy): TPassArgsBy;
begin
  Result := left;
  SetLength(Result, Length(Result)+1);
  Result[High(Result)] := Right;
end;


// String-table literals are FPC constants (Ref < 0): never freed, never
// counted. Writing an element of one copies it first (see bcUNIQUE_LIT).
function XprStrIsConst(S: Pointer): Boolean; inline;
begin
  if XprStrLayoutOK then
    Result := PLongint(S - XPR_STRREF_SIGN_OFF)^ < 0
  else
    Result := False;
end;

procedure XprStrSetRef(S: Pointer; Ref: SizeInt);
begin
  {$IF defined(CPU64) and (FPC_FULLVERSION >= 30300)}
  PLongint(S - XPR_STRREF_OFF)^ := Ref;
  {$ELSE}
  PSizeInt(S - XPR_STRREF_OFF)^ := Ref;
  {$ENDIF}
end;

// Confirms at startup that the header matches the layout above; if it
// does not, literals stay ordinary strings (no copy-on-write).
procedure CheckStrLayout();
var
  S: AnsiString;
  P: Pointer;
begin
  S := 'layout';
  UniqueString(S);
  P := Pointer(S);
  XprStrLayoutOK :=
    (PSizeInt(P - SizeOf(SizeInt))^ = 6) and (StringRefCount(S) = 1) and
    {$IF defined(CPU64) and (FPC_FULLVERSION >= 30300)}(PLongint(P - XPR_STRREF_OFF)^ = 1){$ELSE}(PSizeInt(P - XPR_STRREF_OFF)^ = 1){$ENDIF};
end;

initialization
  DoInit();
  CheckStrLayout();


end.
