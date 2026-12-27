unit xpr.Vartypes;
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

uses
  SysUtils, xpr.Types, xpr.Tokenizer, xpr.CompilerContext, xpr.Intermediate, xpr.Dictionary;

type
  XTypeList = specialize TArrayList<XType>;

  TFieldInfo = record
    IsWritable: Boolean;
    IsPrivate: Boolean;
    Visibility: EFieldVisibility;
    UnitDoc: string;
  end;

  XFieldInfoList = specialize TArrayList<TFieldInfo>;

  // this is compile time helper
  TVMItem = record Index: Int32; MethodDef: XType; end;
  TVMList = specialize TArrayList<TVMItem>; // overload resolution
  TVMT     = specialize TDictionary<string, TVMList>;


  XType_Numeric = class(XType)
    function CanAssign(Other: XType): Boolean; override;
  end;

  XType_Ordinal = class(XType_Numeric)
    function BaseIntType: EExpressBaseType;
    function Equals(Other: XType): Boolean; override;
    function EvalCode(OP: EOperator; Other: XType): EIntermediate; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function ToString(): string; override;
    function CanAssign(Other: XType): Boolean; override;
  end;

  XType_Bool = class(XType_Ordinal);

  // Pascal's ByteBool, WordBool and LongBool: the integer of its size, where 0
  // is False and all else True (-1 when it comes from a Boolean). Used as a
  // value it is a Bool first (AsValue in xpr.tree).
  XType_WideBool = class(XType_Ordinal)
    function Equals(Other: XType): Boolean; override;
    function CanAssign(Other: XType): Boolean; override;
    function ToString(): string; override;
    function Hash(): string; override;
  end;

  XType_Char = class(XType_Ordinal)
    function CanAssign(Other: XType): Boolean; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
  end;

  XType_Integer = class(XType_Ordinal);

  XType_Float = class(XType_Numeric)
    function EvalCode(OP: EOperator; Other: XType): EIntermediate; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function ToString(): string; override;
  end;

  XType_Record = class(XType)
    FieldNames: XStringList;
    FieldTypes: XTypeList;
    Aligned: Boolean;
    // parallel to FieldNames, or empty when every field is public
    FieldVisibility: array of EFieldVisibility;
    UnitDoc: string; // see TFieldInfo
    // Pascal variant parts (`case Tag: T of 0: (a: X); 1: (b: Y)`), parallel to
    // FieldNames, or empty when there are none: 0 is the fixed part, k > 0 the
    // k-th arm. Every arm starts at the same offset, after the fixed part.
    FieldArm: array of Int32;

    constructor Create(AFieldNames: XStringList; AFieldTypes: XTypeList); reintroduce; virtual;
    function FieldOffsetAt(Index: Int32): PtrInt;
    function IsOverlaid(Index: Int32): Boolean;
    function VisibilityOf(FieldName: string): EFieldVisibility;
    function Size: SizeInt; override;
    procedure Assert(); override;
    function CanAssign(Other: XType): Boolean; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function FieldType(FieldName: string): XType;
    function FieldOffset(FieldName: string): PtrInt;
    function ToString(): string; override;
    function Equals(Other: XType): Boolean; override;
    function Hash(): string; override;
    function Alignment(): SizeInt; override;
  end;

  { array[Lo..Hi] of T: a fixed-size value, stored inline wherever it is
    declared (a frame, a record, globals, another static array). Storage is
    always 0-based; Lo only shifts a direct index a[i] and gives Low/High.
    A variable of this type also keeps a dynamic-array header in the two
    words before it (refcount -1 = not owned, High), so the read-only array
    intrinsics can take it as `array of T` without a copy. The header is not
    part of the type: Size and record layout are those of the items alone. }
  XType_StaticArray = class(XType)
    ItemType: XType;
    Lo, Count: Int64;
    FDynType: XType;
    // array[TEnum] of a TEnum the Pascal parser did not know yet: Lo and
    // Count are filled in from it by ResolveToFinalType
    IndexTypeName: string;
    // array[0..N - 1] of an N the Pascal parser did not know yet, such as a
    // constant of another unit: the bounds (XTree_Node), filled in there too
    LoExpr, HiExpr: Pointer;
    constructor Create(AItemType: XType; ALo, ACount: Int64); reintroduce; virtual;
    function Hi: Int64;
    function Size: SizeInt; override;
    function Alignment(): SizeInt; override;
    function CanAssign(Other: XType): Boolean; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function Equals(Other: XType): Boolean; override;
    function ToString(): string; override;
    function Hash(): string; override;
    procedure Assert(); override;
    // the `array of ItemType` this array is seen as by the array intrinsics
    function DynType(ctx: TCompilerContext): XType;
  end;

  // Pascal's string[N] and ShortString: its length in item 0, then room for N
  // characters. Used as a value it is a String first (AsValue in xpr.tree).
  XType_ShortString = class(XType_StaticArray)
    constructor Create(AChar: XType; AMax: Int64); reintroduce; virtual;
    function CanAssign(Other: XType): Boolean; override;
    function Equals(Other: XType): Boolean; override;
    function ToString(): string; override;
    function Hash(): string; override;
  end;

  // A set of ordinals 0..255 (`set of T`), a bit for each. It has the size it
  // has in FPC and Lape: one UInt32 word s0 when no element is above 31, else
  // four UInt64 words s0..s3. So it is stored, copied and compared like a record.
  // Its operations are type intrinsics (see TTypeIntrinsics.GenerateSetOp).
  // Made by TCompilerContext.NewSetType.
  XType_Set = class(XType_Record)
    ElemType: XType;
    Lo, Hi: Int64;   // the element range, for iterating and printing

    constructor Create(AElemType, AWordType: XType; AWords: Int32; ALo, AHi: Int64); reintroduce; virtual;
    function IsSmall: Boolean; // one word
    function MaxElem: Int32;   // the highest element there is a bit for
    // a set of the same elements, stored in another size
    function Converts(Other: XType): Boolean;
    function CanAssign(Other: XType): Boolean; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function ElemAccepts(Other: XType): Boolean;
    function ToString(): string; override;
    function Equals(Other: XType): Boolean; override;
    function Hash(): string; override;
  end;

  XType_Pointer = class(XType_Integer)
    ItemType: XType;
    constructor Create(APointsTo: XType); reintroduce; virtual;
    function Size: SizeInt; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function CanAssign(Other: XType): Boolean; override;
    function Equals(Other: XType): Boolean; override;
    function ToString(): string; override;
    function Hash(): string; override;
  end;

  XType_Array = class(XType_Pointer)
    constructor Create(AType: XType); reintroduce; virtual;
    // Pascal's `array of const`, an array of TVarRec: a list for it holds items
    // of any type, each turned into one with __VarRec (system/variant.pas)
    function TakesAny(): Boolean;
    function CanAssign(Other: XType): Boolean; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function Equals(Other: XType): Boolean; override;
    function EvalCode(OP: EOperator; Other: XType): EIntermediate; override;
    function ToString(): string; override;
    function Hash(): string; override;
  end;

  XType_String = class(XType_Array)
    constructor Create(AType: XType); reintroduce; virtual;
    function CanAssign(Other: XType): Boolean; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function Equals(Other: XType): Boolean; override;
    function EvalCode(OP: EOperator; Other: XType): EIntermediate; override;
    function ToString(): string; override;
    function Hash(): string; override;
  end;

  XType_Method = class(XType_Pointer)
    Params: XTypeArray;
    Passing: TPassArgsBy;
    ParamNames: TStringArray;
    HiddenBoxed: TBoolArray; // parallel to ParamNames: the captured variable is in a box
    ParamDefaults: array of TXprVar;  // parallel to Params; NullVar = required
    ReturnType: XType;
    TypeArgs: XTypeArray;  // of a specialized generic: Size<Int8>() is not Size<Int16>()
    Addr: SizeInt;
    TypeMethod, ClassMethod: Boolean;
    IsNested: Boolean;
    NestingLevel: Int32;
    RealParamcount: Int32;
    CallingConvention: string;
    AccessStyle: EMethodType;
    ReadsField: string;    // of a Pascal `property X: T read FX`: FX, whose address @X is
    IsAutocast: Boolean;
    Visibility: EFieldVisibility; // Pascal: who may use it,
    UnitDoc: string;              // and the file that always may
    IsCtor: Boolean;       // a constructor (Pascal's named ones: T.CreateFmt(..) makes a T)
    // a header without a body (Pascal `forward`, a unit interface header):
    // the routine with its body replaces it in name lookups
    IsForward: Boolean;
    // a text.Format(..) made for just these argument types, `%d` of the next
    // call is not for the one that has a Double there
    ExactArgs: Boolean;

    constructor Create(AName: string; AParams: XTypeArray; APassBy: TPassArgsBy; ARetType: XType; ATypeMethod: Boolean); reintroduce; virtual;
    function GetClassID(): Int32;
    function GetClass(): XType;
    function GetVMTIndex(): Int32;
    function CanAssign(Other: XType): Boolean; override;
    function PointerCompatible(Func: XType_Method): Boolean;
    function Equals(Other: XType): Boolean; override;
    function ToString(): string; override;
    function Hash(): string; override;
  end;


  XType_Lambda = class(XType_Record)
    constructor Create(AFieldNames: XStringList; AFieldTypes: XTypeList); reintroduce; virtual;
    function Equals(Other: XType): Boolean; override;
    function CanAssign(Other: XType): Boolean; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function ToString(): string; override;
  end;


  // Enumerated type: ordinal with compile time named members.
  // Access exclusively via EColor.Red - no global namespace pollution.
  XType_Enum = class(XType_Ordinal)
    MemberNames:  TStringArray;
    MemberValues: array of Int64;
    Scope:        string; // what ToStr has before the name of a member
    Invalid:      string; // and what for a value that has none: Invalid(7)

    constructor Create(const ANames:  TStringArray;
                       const AValues: array of Int64); reintroduce; virtual;

    function CanAssign(Other: XType): Boolean; override;
    function Equals(Other: XType): Boolean; override;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;

    function Hash(): string; override;
    function ToString(): string; override;
    function MemberValue(const AName: string; out AValue: Int64): Boolean;
    function MemberName(const AValue: Int64): string;
  end;


  XType_Class = class(XType_Pointer)
    Parent: XType_Class;
    ClassID: SizeInt;
    // names the class in Hash, the same in every compile (ClassID is not)
    UID: string;
    VMT: TVMT;

    FieldNames: XStringList;
    FieldTypes: XTypeList;
    FieldInfo:  XFieldInfoList;
    IsForwardShell: Boolean;
    // ResolveToFinalType walked this class and left nothing unresolved, with
    // FinalFieldCount-1 fields and FinalParent as parent: a new walk is a no-op
    FinalFieldCount: Int32;
    FinalParent: XType_Class;
    // a class declared in Pascal source, or a descendant of one: its Destroy
    // runs when the last reference goes, as the Free of an Express class does
    IsPascal: Boolean;
    // an interface: no object is made of it. Its methods have slots of their
    // own at the end of the method tables, and a class that has it in
    // Interfaces puts its methods there (see TCompilerContext.FinishClasses)
    IsInterface: Boolean;
    VirtualCount: Int32;               // the slots its virtual methods take
    GUID: string;                      // {XXXXXXXX-...}, or ''
    Interfaces: array of XType_Class;  // those this class itself names
    NestedNames: TStringArray;         // the types declared in its body
    NestedTypes: XTypeArray;
    DeclaredIn: string; // the file; its code may use what is protected in an ancestor
    IntfMethods: TIntfMethods;         // and what it has for their methods
    FClassRef: XType;                  // `class of` this, once made

    constructor Create(AParent: XType_Class; AFieldNames: XStringList; AFieldTypes: XTypeList;AFieldInfo: XFieldInfoList); reintroduce; virtual;
    destructor Destroy; override;
    function Size: SizeInt; override;

    function EvalCode(OP: EOperator; Other: XType): EIntermediate; override;
    function Equals(Other: XType): Boolean; override;
    function CanAssign(Other: XType): Boolean; override;
    function IsOrInherits(AClassID: SizeInt): Boolean;
    // is it, or does it descend from or implement, Other?
    function IsA(Other: XType_Class): Boolean;

    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function IsWritable(FieldName: string): Boolean;
    // the field's info and the class (self or an ancestor) declaring it
    function FieldInfoOf(FieldName: string; out Info: TFieldInfo; out Owner: XType_Class): Boolean;
    function FieldType(FieldName: string): XType;
    function FieldOffset(FieldName: string): PtrInt;
    function ToString(): string; override;
    function GetInstanceSize(): SizeInt;
    function Hash(): string; override;
  end;

  // `class of T`: a class as a value, T or a descendant of it. What is stored
  // is the class's number + 1, nil is no class. ItemType is T.
  XType_ClassRef = class(XType_Pointer)
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; override;
    function CanAssign(Other: XType): Boolean; override;
    function Equals(Other: XType): Boolean; override;
    function ToString(): string; override;
    function Hash(): string; override;
  end;


// The least and the greatest value of an ordinal type, as an index has them
function OrdinalBounds(T: XType; out Lo, Hi: Int64): Boolean;

// A new type for `type X = type T`: what T is, apart from it in methods and
// overloads. nil: there is none of a T like that.
function DistinctOf(T: XType): XType;

implementation

uses
  xpr.Langdef, xpr.Utils;

function OrdinalBounds(T: XType; out Lo, Hi: Int64): Boolean;
var i: Int32;
begin
  Lo := 0;
  Hi := -1;
  Result := T <> nil;
  if not Result then Exit;
  if T.SubOf <> nil then
  begin
    Lo := T.RangeLo;
    Hi := T.RangeHi;
  end
  else if T is XType_Enum then
  begin
    Lo := High(Int64);
    Hi := Low(Int64);
    for i := 0 to High(XType_Enum(T).MemberValues) do
    begin
      if XType_Enum(T).MemberValues[i] < Lo then Lo := XType_Enum(T).MemberValues[i];
      if XType_Enum(T).MemberValues[i] > Hi then Hi := XType_Enum(T).MemberValues[i];
    end;
  end
  else
    case T.BaseType of
      xtBool:       Hi := 1;
      xtInt8:       begin Lo := Low(Int8);  Hi := High(Int8);  end;
      xtInt16:      begin Lo := Low(Int16); Hi := High(Int16); end;
      xtUInt8, xtAnsiChar:     Hi := High(UInt8);
      xtUInt16, xtUnicodeChar: Hi := High(UInt16);
    else
      Result := False;
    end;
end;

function XType_Numeric.CanAssign(Other: XType): Boolean;
begin
  if (Other is XType_Pointer) then
    Exit((Self.BaseType in [xtInt, xtUInt]) and (Other.BaseType in [xtPointer, xtMethod]));
  Result := (Other is XType_Numeric) or (Other is XType_Char);;
  Result := Result and not(Other is XType_Array) and not(Other is XType_Class);
end;

// an enum is only ever equal to itself, also seen from a plain integer
// (Byte.Equals(TEnumOfByteSize) used to be True and mixed up their methods)
function XType_Ordinal.Equals(Other: XType): Boolean;
begin
  if (Other is XType_Enum) and not (Self is XType_Enum) then Exit(False);
  if (Other is XType_WideBool) and not (Self is XType_WideBool) then Exit(False);
  Result := inherited Equals(Other);
end;

function XType_Ordinal.BaseIntType: EExpressBaseType;
begin
  case BaseType of
    xtInt8..xtInt64: Result := BaseType;
    xtAnsiChar:      Result := xtInt8;
    xtUnicodeChar:   Result := xtInt16;
    xtBool:          Result := xtInt8;
    xtPointer, xtArray, xtString, xtUnicodeString:
                     Result := xtInt;
    else
                     Result := xtUnknown;
  end;
end;

function XType_Ordinal.EvalCode(OP: EOperator; Other: XType): EIntermediate;
begin
  if (Other = nil) then
  begin
    Result := OP2IC(OP);
    if (Result = icNOOP) then Result := OP2IC(OP);
    Exit;
  end;

  Result := OP2IC(OP);
  //if (Result = icNOOP) and (Other is XType_Ordinal) then
  //  Result := OP2IC(OP);
end;

function XType_Ordinal.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  if (Other = nil) then
  begin
    Result := ctx.GetType(GetEvalRes(OP, Self.BaseType, xtUnknown));
    if (Result = nil) then Result := ctx.GetType(GetEvalRes(OP, Self.BaseIntType, xtUnknown));
    Exit;
  end;

  Result := ctx.GetType(GetEvalRes(OP, Self.BaseType, Other.BaseType));
  // XType_Pointer (and so strings, arrays, classes) derives from XType_Ordinal,
  // but must not fall back to integer arithmetic on its address.
  if (Result = nil) and (Other is XType_Ordinal) and not (Other is XType_Pointer) then
    Result := ctx.GetType(GetEvalRes(OP, Self.BaseIntType, XType_Ordinal(Other).BaseIntType));
end;

function XType_Ordinal.CanAssign(Other: XType): Boolean;
begin
  if (Other is XType_Pointer) then
    Exit((Self.BaseType in [xtInt, xtUInt]) and (Other.BaseType in [xtPointer, xtMethod]));
  Result := (Other is XType_Ordinal) and not (Other is XType_WideBool);
  Result := Result and not(Other is XType_Array) and not(Other is XType_Class);
end;

function XType_WideBool.Equals(Other: XType): Boolean;
begin
  Result := (Other is XType_WideBool) and (Other.BaseType = Self.BaseType);
end;

function XType_WideBool.CanAssign(Other: XType): Boolean;
begin
  Result := Self.Equals(Other);
end;

function XType_WideBool.ToString(): string;
begin
  case Self.BaseType of
    xtInt8:  Result := 'ByteBool';
    xtInt16: Result := 'WordBool';
    xtInt32: Result := 'LongBool';
  else       Result := 'QWordBool';
  end;
end;

function XType_WideBool.Hash(): string;
begin
  Result := Self.ToString();
end;

function XType_Ordinal.ToString(): string;
begin
  case Self.BaseType of
    xtBool:        Result := 'Bool';
    xtAnsiChar:    Result := 'Char';
    xtUnicodeChar: Result := 'UnicodeChar';
    xtInt8:        Result := 'Int8';
    xtInt16:       Result := 'Int16';
    xtInt32:       Result := 'Int32';
    xtInt64:       Result := 'Int64';
    xtUInt8:       Result := 'UInt8';
    xtUInt16:      Result := 'UInt16';
    xtUInt32:      Result := 'UInt32';
    xtUInt64:      Result := 'UInt64';
  else
    if Self.Name <> '' then Result := Self.Name
    else                    Result := 'Ordinal';
  end;
end;

//--------------

function XType_Char.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  if (OP = op_ADD) and (other is XType_String) then
  begin
    if (XType_String(other).ItemType <> nil) and (XType_String(other).ItemType.Size <> Self.Size) then Exit(nil);
    Result := other;
  end
  // char + char concatenates (the code generator already builds a string)
  else if (OP = op_ADD) and (other is XType_Char) then
  begin
    if (Self.BaseType = xtUnicodeChar) or (Other.BaseType = xtUnicodeChar) then
      Result := ctx.GetType(xtUnicodeString)
    else
      Result := ctx.GetType(xtAnsiString);
  end
  else
    Result := inherited;
end;

function XType_Char.CanAssign(Other: XType): Boolean;
begin
  Result := inherited;
end;

//--------------

function XType_Float.EvalCode(OP: EOperator; Other: XType): EIntermediate;
begin
  if Other = nil then
  begin
    Result := OP2IC(OP);
    Exit;
  end;

  Result := OP2IC(OP);
end;

function XType_Float.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  if Other = nil then
    Exit(ctx.GetType(GetEvalRes(OP, Self.BaseType, xtUnknown)));

  Result := ctx.GetType(GetEvalRes(OP, Self.BaseType, Other.BaseType));
  if (Result = nil) and (Other is XType_Ordinal) and not (Other is XType_Pointer) then
    Result := ctx.GetType(GetEvalRes(OP, Self.BaseType, XType_Ordinal(Other).BaseIntType));
end;

function XType_Float.ToString(): string;
begin
  case Self.BaseType of
    xtSingle: Result := 'Single';
    xtDouble: Result := 'Double';
  else
    if Self.Name <> '' then Result := Self.Name
    else                     Result := 'Float';
  end;
end;

//--------------

function DistinctOf(T: XType): XType;
var R: XType_Record;
begin
  Result := nil;
  if T = nil then Exit;
  if (T is XType_String) and (T.BaseType in XprStringTypes) then
    Result := XType_String.Create(XType_String(T).ItemType)
  else if (T is XType_Array) and (T.BaseType = xtArray) then
    Result := XType_Array.Create(XType_Array(T).ItemType)
  else if (T is XType_Pointer) and (T.BaseType = xtPointer) and not (T is XType_ClassRef) then
    Result := XType_Pointer.Create(XType_Pointer(T).ItemType)
  else if (T.ClassType = XType_Integer) and (T.BaseType in XprIntTypes) then
    Result := XType_Integer.Create(T.BaseType)
  else if T.ClassType = XType_Char then
    Result := XType_Char.Create(T.BaseType)
  else if T is XType_Float then
    Result := XType_Float.Create(T.BaseType)
  else if (T.ClassType = XType_StaticArray) and (XType_StaticArray(T).IndexTypeName = '') and
          (XType_StaticArray(T).LoExpr = nil) and (XType_StaticArray(T).HiExpr = nil) then
    Result := XType_StaticArray.Create(XType_StaticArray(T).ItemType, XType_StaticArray(T).Lo, XType_StaticArray(T).Count)
  // (the compiler knows a Variant by its type)
  else if (T.ClassType = XType_Record) and (XprCase(T.Name) <> 'variant') and (XprCase(T.Name) <> 'tvarrec') then
  begin
    R := XType_Record.Create(XType_Record(T).FieldNames, XType_Record(T).FieldTypes);
    R.Aligned         := XType_Record(T).Aligned;
    R.FieldVisibility := XType_Record(T).FieldVisibility;
    R.UnitDoc         := XType_Record(T).UnitDoc;
    R.FieldArm        := XType_Record(T).FieldArm;
    Result := R;
  end;
  if Result = nil then Exit;
  Result.StrictOf := T;
  Result.SubOf    := T.SubOf;
  Result.RangeLo  := T.RangeLo;
  Result.RangeHi  := T.RangeHi;
end;

constructor XType_Record.Create(AFieldNames: XStringList; AFieldTypes: XTypeList);
begin
  Self.BaseType   := xtRecord;
  Self.FieldNames := AFieldNames;
  Self.FieldTypes := AFieldTypes;
  Self.Aligned    := True;
end;

function XType_Record.VisibilityOf(FieldName: string): EFieldVisibility;
var i: Int32;
begin
  Result := fvPublic;
  for i := 0 to FieldNames.High do
    if (i <= High(FieldVisibility)) and SameXprName(FieldNames.Data[i], FieldName) then
      Exit(FieldVisibility[i]);
end;

function XType_Record.Size: SizeInt;
var
  i: Int32;
  FieldEnd: SizeInt;
begin
  Result := 0;
  i := Self.FieldTypes.High;
  if (Length(Self.FieldArm) = 0) and (i >= 0) then
    // no variant part: the last field ends the record
    Result := Self.FieldOffsetAt(i) + Self.FieldTypes.Data[i].Size()
  else
    for i := 0 to Self.FieldTypes.High do
    begin
      FieldEnd := Self.FieldOffsetAt(i) + Self.FieldTypes.Data[i].Size();
      if FieldEnd > Result then Result := FieldEnd;
    end;

  if Self.Aligned then
    Result := AlignOffset(Result, Self.Alignment());
end;

// T holds references that are counted: it is one, or has one in it
function HoldsRefs(T: XType): Boolean;
var i: Int32;
begin
  if T = nil then Exit(False);
  if T is XType_StaticArray then Exit(HoldsRefs(XType_StaticArray(T).ItemType));
  Result := T.BaseType in [xtClass, xtArray, xtAnsiString, xtUnicodeString];
  if not Result and (T is XType_Record) then
    for i := 0 to XType_Record(T).FieldTypes.High do
      if HoldsRefs(XType_Record(T).FieldTypes.Data[i]) then Exit(True);
end;

// Offset of field Index. Without variant parts the fields follow each other;
// each arm of a variant part starts where the fixed part ends (aligned to the
// widest field of any arm), and the arm's fields follow each other from there.
//
// What is reference counted must not be written over by a number of another
// arm, so such fields come after the arms: the first object of every arm in
// one place, the second ones in the next, and anything else in a place of its own.
function XType_Record.FieldOffsetAt(Index: Int32): PtrInt;
var
  i, Arm, Slot, Slots, Want: Int32;
  Cur, ArmBase, ArmsEnd: PtrInt;
  VarAlign: SizeInt;
  T: XType;
begin
  Cur := 0;
  i   := 0;
  while (i < Self.FieldTypes.Size) and ((i > High(FieldArm)) or (FieldArm[i] = 0)) do
  begin
    T := Self.FieldTypes.Data[i];
    if Self.Aligned then Cur := AlignOffset(Cur, T.Alignment());
    if i = Index then Exit(Cur);
    Cur += T.Size();
    Inc(i);
  end;
  if i >= Self.FieldTypes.Size then Exit(Cur);

  // the variant part starts here, aligned for every arm
  Arm := i;
  VarAlign := 1;
  if Self.Aligned then
    for i := Arm to Self.FieldTypes.High do
      if Self.FieldTypes.Data[i].Alignment() > VarAlign then
        VarAlign := Self.FieldTypes.Data[i].Alignment();
  ArmBase := AlignOffset(Cur, VarAlign);
  ArmsEnd := ArmBase;
  Slot  := 0;
  Slots := 0;
  Want  := -1;
  for i := Arm to Self.FieldTypes.High do
  begin
    if (i = Arm) or (FieldArm[i] <> FieldArm[i - 1]) then
    begin
      Cur  := ArmBase;
      Slot := 0;
    end;
    T := Self.FieldTypes.Data[i];
    if HoldsRefs(T) then
    begin
      if i = Index then Want := Slot;
      if T is XType_Class then Inc(Slot);
      if Slot > Slots then Slots := Slot;
      Continue;
    end;
    if Self.Aligned then Cur := AlignOffset(Cur, T.Alignment());
    if i = Index then Exit(Cur);
    Cur += T.Size();
    if Cur > ArmsEnd then ArmsEnd := Cur;
  end;

  // the objects, then the rest
  if Self.Aligned then ArmsEnd := AlignOffset(ArmsEnd, SizeOf(Pointer));
  if (Index <= Self.FieldTypes.High) and (Self.FieldTypes.Data[Index] is XType_Class) then
    Exit(ArmsEnd + Want * SizeOf(Pointer));
  Cur := ArmsEnd + Slots * SizeOf(Pointer);
  for i := Arm to Self.FieldTypes.High do
  begin
    T := Self.FieldTypes.Data[i];
    if (T is XType_Class) or not HoldsRefs(T) then Continue;
    if Self.Aligned then Cur := AlignOffset(Cur, T.Alignment());
    if i = Index then Exit(Cur);
    Cur += T.Size();
  end;
  Result := Cur;
end;

// Field Index is an object in the place of one of an earlier arm: counting the
// references of the record, that one has it
function XType_Record.IsOverlaid(Index: Int32): Boolean;
var
  i: Int32;
  Offset: PtrInt;
begin
  Result := False;
  if (Index > High(FieldArm)) or (FieldArm[Index] < 2) or not (Self.FieldTypes.Data[Index] is XType_Class) then Exit;
  Offset := Self.FieldOffsetAt(Index);
  for i := 0 to Index - 1 do
    if (FieldArm[i] > 0) and (Self.FieldTypes.Data[i] is XType_Class) and (Self.FieldOffsetAt(i) = Offset) then
      Exit(True);
end;

var
  // The records that Hash, ToString and Equals are in now (with, for Equals,
  // what they are compared to): one that comes back to itself ends there
  RecordsOpen, RecordsWith: array of XType;
  RecordsOpenCount: Int32 = 0;

// How many records back, 0: it is not
function RecordOpen(T, Other: XType): Int32;
var i: Int32;
begin
  for i := RecordsOpenCount - 1 downto 0 do
    if (RecordsOpen[i] = T) and (RecordsWith[i] = Other) then Exit(RecordsOpenCount - i);
  Result := 0;
end;

procedure OpenRecord(T, Other: XType);
begin
  if RecordsOpenCount = Length(RecordsOpen) then
  begin
    SetLength(RecordsOpen, RecordsOpenCount * 2 + 16);
    SetLength(RecordsWith, RecordsOpenCount * 2 + 16);
  end;
  RecordsOpen[RecordsOpenCount] := T;
  RecordsWith[RecordsOpenCount] := Other;
  Inc(RecordsOpenCount);
end;

procedure XType_Record.Assert();
var
  i: Int32;
begin
  // (what is behind an array or a pointer is not looked at)
  for i := 0 to Self.FieldTypes.High do
  begin
    if (Self.FieldTypes.Data[i] = nil) then
      raise Exception.CreateFmt('Unrecognized type in record for field: %s', [Self.FieldNames.Data[i]])
    else if (Self.FieldTypes.Data[i].BaseType = xtUnknown) then
      raise Exception.CreateFmt('Cannot resolve type in record for field: %s: %s', [Self.FieldNames.Data[i], Self.FieldTypes.Data[i].Name]);

    Self.FieldTypes.Data[i].Assert();
  end;
end;

function XType_Record.CanAssign(Other: XType): Boolean;
var i: Int32;
begin
  if (not (Other is XType_Record)) or (XType_Record(Other).FieldTypes.Size <> Self.FieldTypes.Size) then
    Exit(False);
  if Other = Self then Exit(True);

  Result := True;
  for i:=0 to Self.FieldTypes.High do
  begin
    if not FieldTypes.Data[i].CanAssign(XType_Record(Other).FieldTypes.Data[i]) then
      Exit(False);
  end;

  Result := True;
end;

function XType_Record.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  // records have no built-in order: < > <= >= are the user's operators or nothing
  if OP in [op_ADD..op_XOR, op_GT, op_GTE, op_LT, op_LTE] then
    Exit(nil);
  Result := inherited;
end;

function XType_Record.FieldType(FieldName: string): XType;
var i:Int32;
begin
  Result := nil;
  for i:=0 to Self.FieldNames.High do
    if SameXprName(Self.FieldNames.Data[i], FieldName) then
      Exit(Self.FieldTypes.Data[i]);
end;

function XType_Record.FieldOffset(FieldName: string): PtrInt;
var
  i: Int32;
begin
  for i := 0 to Self.FieldNames.High do
    if SameXprName(Self.FieldNames.Data[i], FieldName) then
      Exit(Self.FieldOffsetAt(i));
  Result := -1;
end;


function XType_Record.ToString(): string;
var i: Int32;
begin
  Self.Assert();

  if Self.Name <> '' then
  begin
    Result := Self.Name;
    Exit;
  end;
  if RecordOpen(Self, nil) > 0 then Exit('record'); // refers to itself
  OpenRecord(Self, nil);
  Result := 'record(';
  for i:=0 to Self.FieldNames.High do
  begin
    Result += Self.FieldNames.Data[i]+': '+ Self.FieldTypes.Data[i].ToString();
    if i <> Self.FieldNames.High then Result += '; ';
  end;
  Dec(RecordsOpenCount);
  Result += ')';
end;

function XType_Record.Equals(Other: XType): Boolean;
var i: Int32;
begin
  if Other = Self then Exit(True);
  Result := (Other.BaseType = xtRecord) and (Other is XType_Record);

  if Result = True then
  begin
    // back at the two that are compared: equal, if the rest is
    if RecordOpen(Self, Other) > 0 then Exit(True);
    // even though packed can be equal to aligned record we simply say inequal
    if XType_Record(Other).Aligned <> Self.Aligned then
      Exit(False);

    if XType_Record(Other).FieldNames.Size <> XType_Record(Self).FieldNames.Size then
      Exit(False);

    OpenRecord(Self, Other);
    for i:=0 to Self.FieldNames.High do
      if Result and not Self.FieldTypes.Data[i].Equals(XType_Record(Other).FieldTypes.Data[i]) then
        Result := False;
    Dec(RecordsOpenCount);
  end;
end;

function XType_Record.Hash(): string;
var
  i, Back: Int32;
begin
  // A record's hash is its structure: R{field1:type1_hash;field2:type2_hash}
  Back := RecordOpen(Self, nil);
  if Back > 0 then Exit('rec{' + IntToStr(Back) + '}'); // refers to itself
  OpenRecord(Self, nil);
  Result := 'rec{';
  for i := 0 to Self.FieldNames.High do
  begin
    Result := Result + Self.FieldNames.Data[i] + ':' + Self.FieldTypes.Data[i].Hash();
    if (i <= High(Self.FieldArm)) and (Self.FieldArm[i] <> 0) then
      Result := Result + '@' + IntToStr(Self.FieldArm[i]);
    if i < Self.FieldNames.High then Result := Result + ';';
  end;
  Dec(RecordsOpenCount);
  Result := Result + '}';
end;

constructor XType_Set.Create(AElemType, AWordType: XType; AWords: Int32; ALo, AHi: Int64);
var N: XStringList; T: XTypeList; i: Int32;
begin
  N.Init([]);
  T.Init([]);
  for i := 0 to AWords - 1 do
  begin
    N.Add('s' + IntToStr(i));
    T.Add(AWordType);
  end;
  inherited Create(N, T);
  Self.ElemType := AElemType;
  Self.Lo := ALo;
  Self.Hi := AHi;
end;

function XType_Set.IsSmall: Boolean;
begin
  Result := FieldTypes.Size = 1;
end;

function XType_Set.MaxElem: Int32;
begin
  if IsSmall then Result := 31 else Result := 255;
end;

function XType_Set.Converts(Other: XType): Boolean;
begin
  Result := (Other is XType_Set) and ElemAccepts(XType_Set(Other).ElemType) and
            (IsSmall <> XType_Set(Other).IsSmall);
end;

// An element of the set can be one of Other: same ordinal family
function XType_Set.ElemAccepts(Other: XType): Boolean;
begin
  if (Other = nil) or (ElemType = nil) then Exit(False);
  if (ElemType is XType_Enum) or (Other is XType_Enum) then
    Exit((ElemType is XType_Enum) and (Other is XType_Enum) and ElemType.Equals(Other));
  if ElemType.Equals(Other) then Exit(True);
  if (ElemType.BaseType in XprCharTypes) or (Other.BaseType in XprCharTypes) then
    Exit((ElemType.BaseType in XprCharTypes) and (Other.BaseType in XprCharTypes));
  if ElemType.BaseType = xtBool then Exit(Other.BaseType = xtBool);
  Result := (ElemType.BaseType in XprIntTypes) and (Other.BaseType in XprIntTypes);
end;

function XType_Set.CanAssign(Other: XType): Boolean;
begin
  Result := (Other is XType_Set) and ElemAccepts(XType_Set(Other).ElemType) and
            (IsSmall = XType_Set(Other).IsSmall);
end;

function XType_Set.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  Result := nil;
  if Other is XType_Set then
  begin
    if not ElemAccepts(XType_Set(Other).ElemType) then Exit;
    case OP of
      op_ADD, op_SUB, op_MUL:
        // the larger of the two
        if IsSmall and not XType_Set(Other).IsSmall then Result := Other
        else                                             Result := Self;
      op_EQ, op_NEQ, op_LTE, op_GTE:   Result := ctx.GetType(xtBool);
    end;
  end
  else if (OP in [op_ADD, op_SUB]) and ElemAccepts(Other) then
    Result := Self;   // s + e, s - e
end;

function XType_Set.ToString(): string;
begin
  if Self.Name <> '' then Exit(Self.Name);
  Result := 'set of ' + ElemType.ToString();
end;

function XType_Set.Equals(Other: XType): Boolean;
begin
  Result := (Other is XType_Set) and ElemAccepts(XType_Set(Other).ElemType) and
            XType_Set(Other).ElemAccepts(ElemType) and (IsSmall = XType_Set(Other).IsSmall);
end;

function XType_Set.Hash(): string;
begin
  Result := 'set{' + ElemType.Hash();
  if not IsSmall then Result += ':256';
  Result += '}';
end;

function XType_Record.Alignment(): SizeInt;
var
  i: Int32;
  FieldAlign: SizeInt;
begin
  if not Self.Aligned then
    Exit(1); // Packed records have a 1-byte alignment

  Result := 1;
  for i := 0 to Self.FieldTypes.High do
  begin
    FieldAlign := Self.FieldTypes.Data[i].Alignment();
    if FieldAlign > Result then
      Result := FieldAlign;
  end;
end;


//--------------

constructor XType_StaticArray.Create(AItemType: XType; ALo, ACount: Int64);
begin
  Self.BaseType := xtRecord; // an inline aggregate, like a record
  Self.ItemType := AItemType;
  Self.Lo       := ALo;
  Self.Count    := ACount;
  Self.FDynType := nil;
end;

function XType_StaticArray.Hi: Int64;
begin
  Result := Lo + Count - 1;
end;

function XType_StaticArray.Size: SizeInt;
begin
  Result := Count * ItemType.Size();
end;

function XType_StaticArray.Alignment(): SizeInt;
begin
  Result := ItemType.Alignment();
end;

procedure XType_StaticArray.Assert();
begin
  if (ItemType = nil) or (ItemType.BaseType = xtUnknown) then
    raise Exception.Create('Cannot resolve the item type of a static array');
  ItemType.Assert();
end;

function XType_StaticArray.Equals(Other: XType): Boolean;
begin
  Result := (Other is XType_StaticArray) and not (Other is XType_ShortString) and
            (XType_StaticArray(Other).Count = Self.Count) and
            (XType_StaticArray(Other).Lo = Self.Lo) and
            XType_StaticArray(Other).ItemType.Equals(Self.ItemType);
end;

// array[1..3] := array[0..2]: same items and count, any low bound (as FPC)
function XType_StaticArray.CanAssign(Other: XType): Boolean;
begin
  Result := (Other is XType_StaticArray) and not (Other is XType_ShortString) and
            (XType_StaticArray(Other).Count = Self.Count) and
            XType_StaticArray(Other).ItemType.Equals(Self.ItemType);
end;

function XType_StaticArray.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  if (OP = op_Index) and (Other is XType_Ordinal) then Exit(Self.ItemType);
  if (OP = op_Asgn) and (Other <> nil) and Self.CanAssign(Other) then Exit(Self);
  Result := nil;
end;

function XType_StaticArray.ToString(): string;
begin
  if Self.Name <> '' then Exit(Self.Name);
  if Lo = 0 then
    Result := 'array[' + IntToStr(Count) + '] of '
  else
    Result := 'array[' + IntToStr(Lo) + '..' + IntToStr(Hi) + '] of ';
  if ItemType <> nil then Result += ItemType.ToString() else Result += '?';
end;

function XType_StaticArray.Hash(): string;
begin
  Result := 'sarr{' + IntToStr(Lo) + ',' + IntToStr(Count) + ',' + Self.ItemType.Hash() + '}';
end;

constructor XType_ShortString.Create(AChar: XType; AMax: Int64);
begin
  inherited Create(AChar, 0, AMax + 1);
end;

function XType_ShortString.CanAssign(Other: XType): Boolean;
begin
  Result := Self.Equals(Other);
end;

function XType_ShortString.Equals(Other: XType): Boolean;
begin
  Result := (Other is XType_ShortString) and (XType_ShortString(Other).Count = Self.Count);
end;

function XType_ShortString.ToString(): string;
begin
  if Count = 256 then Result := 'ShortString'
  else                Result := 'String[' + IntToStr(Hi) + ']';
end;

function XType_ShortString.Hash(): string;
begin
  Result := 'sstr{' + IntToStr(Hi) + '}';
end;

function XType_StaticArray.DynType(ctx: TCompilerContext): XType;
begin
  if FDynType = nil then
  begin
    FDynType := XType_Array.Create(ItemType);
    ctx.AddManagedType(FDynType);
  end;
  Result := FDynType;
end;

//--------------
var
  PointerDepth: Int32 = 0; // nesting of pointer Hash/Equals, for recursive types

constructor XType_Pointer.Create(APointsTo: XType);
begin
  Self.BaseType := xtPointer;
  Self.ItemType := APointsTo;
end;

function XType_Pointer.Size: SizeInt;
begin
  Result := SizeOf(Pointer); // The pointer itself is always pointer-sized.
end;

function XType_Pointer.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  System.Assert(Self  <> nil);

  // unary operators:
  if Other = nil then
    Exit(nil);

  // Add and sub
  if(OP in [op_ADD, op_SUB]) and (Other.BaseType in XprOrdinalTypes+[xtPointer]) then
    Exit(Self);

  // =, !=, <, .., >=
  if OP in ComparisonOps then
    Exit(Inherited);

  Result := nil;
end;

function XType_Pointer.CanAssign(Other: XType): Boolean;
begin
  System.Assert(Other <> nil, 'XType_Pointer.CanAssign: Other = nil, How can this be!?');

  // A pointer can be assigned 'nil' and untyped pointer. Only real pointers:
  // classes and methods also derive from XType_Pointer with no ItemType,
  // and ^Int32 := obj must not compile to a raw MOV.
  if (Other is XType_Pointer) and (Other.BaseType = xtPointer) and
     ((Other as XType_Pointer).ItemType = nil) then
    Exit(True);

  // A pointer can be assigned another pointer of the exact same type.
  if (Other is XType_Pointer) and (Self.Equals(Other)) then
    Exit(True);

  // An untyped pointer can be assigned from any other pointer type.
  if (Self.ItemType = nil) and (Other is XType_Pointer) then
    Exit(True);

  // Integers can be written to pointers if it's ptr sized.
  if (Other is XType_Integer) and (Other.BaseType = xtInt) then
    Exit(True);

  // ^T to ^array[n] of T: a pointer to the first item is one to the items
  if (Other.BaseType = xtPointer) and (Other is XType_Pointer) and
     not (Other is XType_Array) and (XType_Pointer(Other).ItemType <> nil) and
     (Self.ItemType is XType_StaticArray) and
     (XType_StaticArray(Self.ItemType).ItemType <> nil) and
     XType_StaticArray(Self.ItemType).ItemType.Equals(XType_Pointer(Other).ItemType) then
    Exit(True);

  Result := False;
end;

function XType_Pointer.Equals(Other: XType): Boolean;
begin
  if not (Other is XType_Pointer) or (Other is XType_ClassRef) then Exit(False);

  //  reject non-xtPointer types so ^T does not equal array of T and Pointer does not equal XType_Class
  if (Self.BaseType <> xtPointer) or (Other.BaseType <> xtPointer) then Exit(False);

  // Two pointer types are equal if they point to the same type.
  // nil PointsTo means it's a generic, untyped pointer.
  if (Self.ItemType = nil) or ((Other as XType_Pointer).ItemType = nil) or
     (Self.ItemType = (Other as XType_Pointer).ItemType) then
    Result := (Self.ItemType = (Other as XType_Pointer).ItemType)
  else if PointerDepth > 8 then
    // a recursive type (PNode = ^TNode, TNode has a PNode field): stop at identity
    Result := False
  else
  begin
    Inc(PointerDepth);
    try
      Result := Self.ItemType.Equals((Other as XType_Pointer).ItemType);
    finally
      Dec(PointerDepth);
    end;
  end;
end;

function XType_Pointer.Hash(): string;
begin
  if ItemType = nil then
    Exit('ptr'); // Untyped pointer
  if PointerDepth > 8 then
    Exit('ptr{' + ItemType.Name + '}'); // a recursive type: stop by name
  Inc(PointerDepth);
  try
    Result := 'ptr{' + ItemType.Hash() + '}'; // e.g., "P[I32]"
  finally
    Dec(PointerDepth);
  end;
end;

function XType_Pointer.ToString(): string;
begin
  if Self.Name <> '' then
    Result := Self.Name
  else if (ItemType <> nil) and (PointerDepth > 1) then
    Result := '^' + ItemType.Name // deep or recursive: stop by name
  else if ItemType <> nil then
  begin
    Inc(PointerDepth);
    try
      Result := '^' + ItemType.ToString();
    finally
      Dec(PointerDepth);
    end;
  end
  else
    Result := 'Pointer';
end;

//--------------

constructor XType_Array.Create(AType: XType);
begin
  Self.BaseType := xtArray;
  Self.ItemType := AType;
end;

function XType_Array.TakesAny(): Boolean;
begin
  Result := (ItemType is XType_Record) and (ItemType.Name = 'TVarRec');
end;

function XType_Array.CanAssign(Other: XType): Boolean;
begin
  Result := ((Other is XType_Array) and (XType_Array(Other).ItemType.Equals(Self.ItemType)))
         or (((Other.BaseType = xtPointer) and (XType_Pointer(Other).ItemType = nil)) and not (Other is XType_Array) and (XType_Pointer(Other).ItemType = nil));

  Result := Result and not(Other is XType_String);
end;

function XType_Array.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  if (OP = op_Index) and (Other is XType_Ordinal) then
    Exit(Self.ItemType); // common type?

  // we should compare to basetype - always, this allows tricks.
  // ... XXX
  if ((OP = op_EQ) or (OP = op_NEQ)) and (Other is XType_Array) then
    Exit(ctx.GetType(xtBool));
  if ((OP = op_EQ) or (OP = op_NEQ)) and (Other.BaseType = xtPointer) then
    Exit(ctx.GetType(xtBool));


  Result := nil; // strict type!
  //Result := inherited;
end;

function XType_Array.Equals(Other: XType): Boolean;
begin
  if (Other is XType_String) then Exit(False); //XXX
  Result := (Other is XType_Array) and (XType_Array(other).ItemType.Equals(XType_Array(self).ItemType));
end;

function XType_Array.EvalCode(OP: EOperator; Other: XType): EIntermediate;
begin
  if OP = op_Asgn then
  begin
    Result := icNOOP;

    if (Other is XType_Array) and (XType_Array(Other).ItemType.Size = Self.ItemType.Size) then
      Result := icMOV;

    if (Other is XType_Pointer) and not(Other is XType_Array) then
      Result := icMOV;

    Exit(Result);
  end;

  Result := inherited;
end;

function XType_Array.ToString(): string;
begin
  if Self.Name <> '' then
    Result := Self.Name
  else if ItemType <> nil then
    Result := 'array of ' + ItemType.ToString()
  else
    Result := 'array';
end;


function XType_Array.Hash(): string;
begin
  // An array's hash is structural and recursive: A[<item_type_hash>]
  Result := 'arr{' + Self.ItemType.Hash() + '}';
end;

//--------------

constructor XType_String.Create(AType: XType);
begin
  if AType.BaseType = xtAnsiChar then
    Self.BaseType := xtAnsiString
  else
    Self.BaseType := xtUnicodeString;
  Self.ItemType := AType;
end;

function XType_String.CanAssign(Other: XType): Boolean;
begin
  // we cannot safely cast to and from array!
  if (Other.BaseType = xtArray) then
    Exit(False);

  Result := (Other is XType_String) and (XType_String(Other).ItemType = Self.ItemType);
  Result := Result or ((Other.BaseType = xtPointer) and (XType_Pointer(Other).ItemType = nil));
  // we can assign char to string through dynamic cast
  Result := Result or ((Other is XType_Char) and ((Self.ItemType = nil) or (Other.Size = Self.ItemType.Size)));
end;

function XType_String.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  if (OP = op_Index) and (Other is XType_Ordinal) then
    Exit(Self.ItemType); // common type?

  // String and UnicodeString hold different characters: not without a conversion
  if ((Other is XType_String) or (Other is XType_Char)) and (Self.ItemType <> nil) then
  begin
    if (Other is XType_String) and (Other.BaseType <> Self.BaseType) then Exit(nil);
    if (Other is XType_Char) and (Other.Size <> Self.ItemType.Size) then Exit(nil);
  end;

  // we should compare to basetype - always, this allows tricks.
  // ... XXX
  if (OP = op_Add) and ((Other is XType_String) or (Other is XType_Char)) then
    Exit(Self);
  if ((OP = op_EQ) or (OP = op_NEQ)) and ((Other is XType_String) or (Other is XType_Char)) then
    Exit(ctx.GetType(xtBool));
  if ((OP = op_EQ) or (OP = op_NEQ)) and ((Other.BaseType = xtPointer)) then
    Exit(ctx.GetType(xtBool));


  Result := nil; // strict type!
  //Result := inherited;
end;

function XType_String.Equals(Other: XType): Boolean;
begin
  Result := (Other is XType_String) and (XType_String(other).ItemType.Equals(XType_String(self).ItemType));
end;

function XType_String.EvalCode(OP: EOperator; Other: XType): EIntermediate;
begin
  if (OP = op_Asgn) then
  begin
    Result := icNOOP;
    if Self.CanAssign(Other) then
      Result := icMOV;
  end else
    Result := inherited;
end;

function XType_String.ToString(): string;
begin
  // the two string kinds must read differently in messages
  // ("Cannot assign `String` to `String`" otherwise)
  if Self.BaseType = xtUnicodeString then
    Result := 'UnicodeString'
  else
    Result := 'String';
end;

function XType_String.Hash(): string;
begin
  // A string is a special, non-recursive type. A simple hash is best.
  Result := 'str{' + Self.ItemType.Hash() + '}';
end;


//--------------

constructor XType_Method.Create(AName: string; AParams: XTypeArray; APassBy: TPassArgsBy; ARetType: XType; ATypeMethod: Boolean);
begin
  Self.BaseType   := xtMethod;

  Self.Name       := AName;
  Self.Params     := AParams;
  Self.Passing    := APassBy;
  Self.ReturnType := ARetType;
  Self.TypeMethod := ATypeMethod;
  Self.IsNested   := False;
  Self.NestingLevel := 0;
  Self.AccessStyle := mtMethod;

  Self.RealParamcount := Length(Self.Params);
end;

function XType_Method.GetClassID(): Int32;
begin
  Result := -1;
  if Self.ClassMethod then
    Result := XType_Class(Self.Params[0]).ClassID;
end;

function XType_Method.GetClass(): XType;
begin
  Result := nil;
  if Self.ClassMethod then
    Result := XType_Class(Self.Params[0]);
end;

function XType_Method.GetVMTIndex(): Int32;
var
  i: Int32;
  list: TVMList;
begin
  Result := -1;
  if Self.ClassMethod then
  begin
    list := XType_Class(Self.Params[0]).VMT[XprCase(Self.Name)];

    for i:=0 to list.High do
    begin
      if Self.Equals(list.data[i].MethodDef) then
        Exit(list.data[i].Index);
    end;
  end;
end;


// A method variable takes nil, an untyped Pointer, or a method of the same
// signature. Inherited from XType_Pointer it took any pointer-like value,
// a function of another signature or an object, as a raw MOV.
function XType_Method.CanAssign(Other: XType): Boolean;
begin
  if (Other.BaseType = xtPointer) and (Other is XType_Pointer) and
     (XType_Pointer(Other).ItemType = nil) then
    Exit(True);
  if not (Other is XType_Method) then Exit(False);
  if Self.Equals(Other) then Exit(True);
  Result := Self.PointerCompatible(XType_Method(Other));
end;

// Same shape as Equals, but a parameter or result that is a raw pointer
// (^T or Pointer) on both sides matches any other raw pointer. The array
// intrinsics hand func(^T) to internals declared with func(Pointer).
function XType_Method.PointerCompatible(Func: XType_Method): Boolean;

  function Same(A, B: XType): Boolean;
  begin
    Result := A.Equals(B) or
      ((A.BaseType = xtPointer) and (B.BaseType = xtPointer) and
       (A is XType_Pointer) and (B is XType_Pointer));
  end;

var
  i, n: Int32;
begin
  Result := (Func.ClassMethod    = Self.ClassMethod)
        and (Func.RealParamcount = Self.RealParamcount)
        and (((Func.ReturnType = nil) and (Self.ReturnType = nil)) or
             ((Func.ReturnType <> nil) and (Self.ReturnType <> nil) and
              Same(Self.ReturnType, Func.ReturnType)));
  if not Result then Exit(False);
  if Length(Self.Params) <> Length(Func.Params) then Exit(False);

  n := High(Self.Params);
  if (n >= Length(Self.Passing)) or (n >= Length(Func.Passing)) then
    Exit(False);

  for i := 0 to n do
    if (Self.Passing[i] <> Func.Passing[i]) or
       (not Same(Self.Params[i], Func.Params[i])) then
      Exit(False);
end;

function XType_Method.Equals(Other: XType): Boolean;
var
  i, selfParam, n: Int32;
  func: XType_Method;
begin
  if not (Other is XType_Method) then Exit(False);
  Func := XType_Method(Other);

  Result := (Func.ClassMethod    = Self.ClassMethod)
        and (Func.RealParamcount = Self.RealParamcount)
        and (((Func.ReturnType = nil) and (Self.ReturnType = nil)) or
             ((Func.ReturnType <> nil) and (Self.ReturnType <> nil) and
              Self.ReturnType.Equals(Func.ReturnType)));
  if not Result then Exit(False);

  selfParam := 0;
  if Self.ClassMethod then
  begin
    selfParam := 1;
    if Self.Params[0].BaseType <> Func.Params[0].BaseType then
      Exit(False);
  end;

  // Guard: Passing arrays may be shorter than Params if implied args
  // were added to Params after Passing was set.
  n := High(Self.Params);
  if (n >= Length(Self.Passing)) or (n >= Length(Func.Passing)) then
    Exit(False);

  for i := selfParam to n do
    if (Self.Passing[i] <> Func.Passing[i]) or
       (not Self.Params[i].Equals(Func.Params[i])) then
      Exit(False);
end;


function XType_Method.Hash(): string;
var
  i,start: Int32;
begin
  start := 0;
  Result := 'func{';
  if Self.TypeMethod then
  begin
    Result += 'self='+ Params[0].Hash();
    start  += 1;
  end;

  if High(Params) >= start then
  begin
    Result += '(';
    for i:=start to High(Params) do
    begin
      if (i < Length(Passing)) and (Passing[i] = pbRef) then
        Result += 'ref ';
      Result += Params[i].Hash();
      if i < High(Params) then Result += ',';
    end;
    Result += ')';
  end;

  if ReturnType <> nil then
    Result := Result + ':' + ReturnType.Hash();

  if Self.ClassMethod then Result += '@CM'
  else if TypeMethod  then Result += '@TM';
  if IsNested         then Result += '@N';
  result += '}';
end;

function XType_Method.ToString(): string;
var
  i, start: Int32;
begin
  start := 0;
  if Self.Name <> '' then
    Result := Self.Name + ': '
  else
    Result := '';

  Result += 'func(';
  if Self.TypeMethod and (Length(Params) > 0) then
    start := 1;  // skip implicit self
  for i := start to High(Params) do
  begin
    if (i < Length(Passing)) and (Passing[i] = pbRef) then
      Result += 'ref ';
    Result += Params[i].ToString();
    if i < High(Params) then Result += ', ';
  end;
  Result += ')';
  if ReturnType <> nil then
    Result += ': ' + ReturnType.ToString();

  if Self.TypeMethod then Result += ' of ' + Params[0].ToString();
end;




constructor XType_Lambda.Create(AFieldNames: XStringList; AFieldTypes: XTypeList);
begin
  Self.BaseType   := xtRecord;
  Self.FieldNames := AFieldNames;
  Self.FieldTypes := AFieldTypes;
  Self.Aligned    := False;
end;

function XType_Lambda.ToString(): string;
var
  inner: XType_Method;
begin
  inner := Self.FieldType('method') as XType_Method;
  if inner <> nil then
    Result := inner.ToString()
  else
    Result := 'func(?)';
end;


function XType_Lambda.Equals(Other: XType): Boolean;
var
  i,selfParam,n: Int32;
  func, SelfMethod: XType_Method;
begin
  if not ((Other is XType_Method) or
          (Other is XType_Lambda) or
          (Other is XType_Record)) then Exit(False);

  if(Other is XType_Record) then
  begin
    Result := inherited;
    Exit;
  end;

  if Other is XType_Lambda then
    Func := XType_Lambda(Other).FieldTypes.Data[0] as XType_Method
  else
    Func := XType_Method(other);

  SelfMethod := Self.FieldTypes.Data[0] as XType_Method;

  Result := (Func.ClassMethod     = False)
        and (Func.RealParamcount  = SelfMethod.RealParamcount)
        and (((Func.ReturnType = nil) and (SelfMethod.ReturnType = nil)) or
             ((Func.ReturnType <> nil) and (SelfMethod.ReturnType <> nil) and
              SelfMethod.ReturnType.Equals(Func.ReturnType)));

  if not Result then Exit(False);

  for i:=0 to SelfMethod.RealParamcount-1 do
    if (SelfMethod.Passing[i] <> Func.Passing[i]) or (not SelfMethod.Params[i].Equals(Func.Params[i])) then
      Exit(False);
end;

function XType_Lambda.CanAssign(Other: XType): Boolean;
begin
  Result := inherited;
  // Also accept a plain func of this signature: it will be auto-wrapped at codegen time
  if not Result then
    Result := (Other is XType_Method) and Self.FieldTypes.Data[0].CanAssign(Other);
end;

function XType_Lambda.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  // Nil-check on a lambda: transparently forward to the method pointer field.
  if (OP in [op_EQ, op_NEQ]) and (Other <> nil) and
     (Other is XType_Pointer) and (XType_Pointer(Other).ItemType = nil) then
    Result := FieldTypes.Data[0].ResType(OP, Other, ctx)
  else
    Result := inherited;
end;

//--------------

constructor XType_Class.Create(AParent: XType_Class; AFieldNames: XStringList; AFieldTypes: XTypeList; AFieldInfo: XFieldInfoList);
begin
  // A class variable is always a pointer type. The actual object is on the heap.
  Self.BaseType   := xtClass;
  Self.Parent     := AParent;
  Self.FieldNames := AFieldNames;
  Self.FieldTypes := AFieldTypes;
  Self.FieldInfo  := AFieldInfo;
  Self.VMT        := TVMT.Create(@HashStr); // Initialize the VMT dictionary
end;

destructor XType_Class.Destroy();
begin
  Self.VMT.Free();
  inherited;
end;

(*
  The size of a class VARIABLE on the stack or in a record is always the
  size of a pointer. The size of the OBJECT on the heap is different and
  is handled by the memory allocator.
*)
function XType_Class.Size: SizeInt;
begin
  Result := SizeOf(Pointer);
end;

(*
  Determines if an object of another type can be assigned to a variable of this class type.
  This is the core of polymorphism.
*)
function XType_Class.EvalCode(OP: EOperator; Other: XType): EIntermediate;
begin
  if OP = op_Asgn then
  begin
    Result := icNOOP;

    if (Other is XType_Class) and (XType_Class(Self).CanAssign(Other)) then
      Result := icMOV;

    if (Other is XType_Pointer) then
      Result := icMOV;

    Exit(Result);
  end;

  Result := inherited;
end;

function XType_Class.Equals(Other: XType): Boolean;
begin
  Result := (Other is XType_Class) and (XType_Class(Other).ClassID = Self.ClassID);
end;

(*
  Determines if an object of another type can be assigned to a variable of this class type.
  This is the core of polymorphism.
*)
function XType_Class.CanAssign(Other: XType): Boolean;
var
  OtherClass: XType_Class;
begin
  // A class variable can be assigned 'nil' (a pointer).
  if (Other.BaseType = xtPointer) then
    Exit(not (Other is XType_ClassRef));

  // It can only be assigned from other class types.
  if not (Other is XType_Class) then
    Exit(False);

  OtherClass := Other as XType_Class;
  if Self.IsInterface or OtherClass.IsInterface then
    Exit(OtherClass.IsA(Self));

  // Walk up the inheritance chain of the 'Other' class. If we find 'Self'
  // anywhere in its ancestry, the assignment is valid.
  // Example: Can a TShape variable hold a TCircle?
  //          (Self = TShape, OtherClass = TCircle)
  //          Is TCircle the same as TShape? No.
  //          Is TCircle's parent (TShape) the same as TShape? Yes. -> Valid.
  while OtherClass <> nil do
  begin
    if OtherClass.Equals(Self) then
      Exit(True);
    OtherClass := OtherClass.Parent;
  end;

  Result := False;
end;


function XType_Class.IsOrInherits(AClassID: SizeInt): Boolean;
var C: XType_Class;
begin
  C := Self;
  while (C <> nil) and (C.ClassID <> AClassID) do C := C.Parent;
  Result := C <> nil;
end;

function XType_Class.IsA(Other: XType_Class): Boolean;
var
  C: XType_Class;
  i: Int32;
begin
  Result := True;
  C := Self;
  while C <> nil do
  begin
    if C.Equals(Other) then Exit;
    // what an interface refers to is an object: a TObject at least
    if C.IsInterface and (Other.Parent = nil) and not Other.IsInterface then Exit;
    for i := 0 to High(C.Interfaces) do
      if C.Interfaces[i].IsA(Other) then Exit;
    C := C.Parent;
  end;
  Result := False;
end;

function XType_Class.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  if op = op_IS then
    Exit(ctx.GetType(xtBool));

  // Classes don't support built-in arithmetic (XType_Pointer would allow
  // obj + 1); operator overloads are resolved by the caller when this is nil.
  if OP in ArithOps then
    Exit(nil);

  Result := inherited;
end;

(*
  Finds the type of a field by its name.
  This must search the current class and then all parent classes recursively.
*)
function XType_Class.FieldType(FieldName: string): XType;
var
  i: Int32;
  CurrentClass: XType_Class;
begin
  Result := nil;
  CurrentClass := Self;

  // Walk up the inheritance chain from self to the base class.
  while CurrentClass <> nil do
  begin
    // Search for the field in the current class's local fields.
    for i:=0 to CurrentClass.FieldNames.High do
      if SameXprName(CurrentClass.FieldNames.Data[i], FieldName) then
        Exit(CurrentClass.FieldTypes.Data[i]);

    // If not found, move to the parent class.
    CurrentClass := CurrentClass.Parent;
  end;
end;

function XType_Class.FieldInfoOf(FieldName: string; out Info: TFieldInfo; out Owner: XType_Class): Boolean;
var i: Int32;
begin
  Result := False;
  Info := Default(TFieldInfo);
  Owner := Self;
  while Owner <> nil do
  begin
    for i := 0 to Owner.FieldNames.High do
      if SameXprName(Owner.FieldNames.Data[i], FieldName) then
      begin
        if i <= Owner.FieldInfo.High then Info := Owner.FieldInfo.Data[i];
        Exit(True);
      end;
    Owner := Owner.Parent;
  end;
end;

function XType_Class.IsWritable(FieldName: string): Boolean;
var
  i: Int32;
  CurrentClass: XType_Class;
begin
  Result := True;
  CurrentClass := Self;

  // Walk up the inheritance chain from self to the base class.
  while CurrentClass <> nil do
  begin
    // Search for the field in the current class's local fields.
    for i:=0 to CurrentClass.FieldNames.High do
      if SameXprName(CurrentClass.FieldNames.Data[i], FieldName) then
        Exit(CurrentClass.FieldInfo.Data[i].IsWritable);

    // If not found, move to the parent class.
    CurrentClass := CurrentClass.Parent;
  end;
end;

(*
  Calculates the memory offset of a field within a class instance.
  The offset is the size of all parent classes plus the local offset.
*)
function XType_Class.FieldOffset(FieldName: string): PtrInt;
var
  i: Int32;
  CurrentClass: XType_Class;
  ParentSize: SizeInt;

  // Helper function to calculate the total size of all fields in a parent hierarchy.
  function GetTotalParentSize(AClass: XType_Class): SizeInt;
  var i: Int32;
  begin
    Result := 0;
    if AClass.Parent <> nil then
    begin
      // Recursively get the size of the grandparent...
      Result := GetTotalParentSize(AClass.Parent);
      // ...and add the size of the parent's local fields.
      for i := 0 to AClass.Parent.FieldTypes.High do
        Result += AClass.Parent.FieldTypes.data[i].Size();
    end;
  end;

begin
  Result := -1; // Return -1 if not found
  CurrentClass := Self;

  // Walk up the inheritance chain to find which class defines the field.
  while CurrentClass <> nil do
  begin
    // Search the local fields of this class.
    Result := 0;
    for i := 0 to CurrentClass.FieldNames.High do
    begin
      if SameXprName(CurrentClass.FieldNames.Data[i], FieldName) then
      begin
        // We found the field. Its final offset is the size of all parent classes
        // plus its local offset within this class definition.
        ParentSize := GetTotalParentSize(CurrentClass);
        Exit(Result + ParentSize);
      end;
      Result += CurrentClass.FieldTypes.data[i].Size();
    end;
    // If not found, move to the parent.
    CurrentClass := CurrentClass.Parent;
  end;

  Result := -1; // Field was not found in the entire hierarchy.
end;

function XType_Class.ToString(): string;
begin
  if Self.Name <> '' then
    Result := Self.Name
  else if Parent <> nil then
    Result := 'class(' + Parent.Name + ')'
  else
    Result := 'class';
end;

// VMT      @ -24  / -12
// Refcount @ -16  / -8
// Size     @ -8   / -4
function XType_Class.GetInstanceSize(): SizeInt;
var i: Int32; c: XType_Class;
begin
  Result := 3 * SizeOf(SizeInt); // header: VMT + refcount + size
  c := Self;
  while c <> nil do
  begin
    for i := 0 to c.FieldTypes.High do
      Result += c.FieldTypes.Data[i].Size();
    c := c.Parent;
  end;
end;

function XType_Class.Hash(): string;
begin
  if UID <> '' then
    Result := 'class{' + UID + '}'
  else
    Result := 'class{' + IntToStr(Self.ClassID) + '}';
end;

function XType_ClassRef.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  if (Other = nil) or (OP in ArithOps) then Exit(nil);
  Result := inherited;
end;

function XType_ClassRef.CanAssign(Other: XType): Boolean;
begin
  if Other is XType_ClassRef then
    Exit((XType_ClassRef(Other).ItemType is XType_Class) and (Self.ItemType is XType_Class) and
         XType_Class(XType_ClassRef(Other).ItemType).IsA(XType_Class(Self.ItemType)));
  // nil, or a plain pointer
  Result := (Other.BaseType = xtPointer) and (Other is XType_Pointer) and (XType_Pointer(Other).ItemType = nil);
end;

function XType_ClassRef.Equals(Other: XType): Boolean;
begin
  Result := (Other is XType_ClassRef) and (Self.ItemType <> nil) and (XType_ClassRef(Other).ItemType <> nil) and
            Self.ItemType.Equals(XType_ClassRef(Other).ItemType);
end;

function XType_ClassRef.ToString(): string;
begin
  if Self.Name <> '' then Result := Self.Name
  else if ItemType <> nil then Result := 'class of ' + ItemType.ToString()
  else Result := 'class of ?';
end;

function XType_ClassRef.Hash(): string;
begin
  if ItemType = nil then Result := 'classref' else Result := 'classref{' + ItemType.Hash() + '}';
end;


{ XType_Enum }

constructor XType_Enum.Create(const ANames: TStringArray;
  const AValues: array of Int64);
var i: Int32; MinV, MaxV: Int64;
begin
  inherited Create;

  Invalid := 'Invalid';
  SetLength(MemberNames,  Length(ANames));
  SetLength(MemberValues, Length(AValues));
  for i := 0 to High(ANames) do
  begin
    MemberNames[i]  := ANames[i];
    MemberValues[i] := AValues[i];
  end;

  // Choose the smallest integer type that covers the full declared value range.
  MinV := 0; MaxV := 0;
  for i := 0 to High(MemberValues) do
  begin
    if MemberValues[i] < MinV then MinV := MemberValues[i];
    if MemberValues[i] > MaxV then MaxV := MemberValues[i];
  end;

  if      (MinV >= 0)      and (MaxV <= $FF)   then Self.BaseType := xtUInt8
  else if (MinV >= -128)   and (MaxV <= 127)   then Self.BaseType := xtInt8
  else if (MinV >= 0)      and (MaxV <= $FFFF) then Self.BaseType := xtUInt16
  else if (MinV >= -32768) and (MaxV <= 32767) then Self.BaseType := xtInt16
  else if (MinV >= 0) and (MaxV <= $FFFFFFFF) then Self.BaseType := xtUInt32
  else if (MinV >= Low(Int32)) and (MaxV <= High(Int32)) then Self.BaseType := xtInt32
  else Self.BaseType := xtInt64;
end;

// Only same-enum-type assignment is implicit.
function XType_Enum.CanAssign(Other: XType): Boolean;
begin
  Result := Self.Equals(Other);//Other is XType_Ordinal;
end;

// Type identity only - two distinct enum declarations are never equal,
// even if they share the same member names and values.
// (a subrange of an enum has its values)
function XType_Enum.Equals(Other: XType): Boolean;
var Mine: XType;
begin
  Mine := Self;
  if Mine.SubOf <> nil then Mine := Mine.SubOf;
  if (Other <> nil) and (Other.SubOf <> nil) then Other := Other.SubOf;
  Result := Other = Mine;
end;

function XType_Enum.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  if(OP in ArithOps) and ((Other = Self) or (Other is XType_Integer)) then
    Result := Self
  else if ((Other = Self) or (Other is XType_Integer)) and (OP in LogicalOps) then
    Result := ctx.GetType(xtBool)
  else if (Other = Self) then
    Result := inherited
  else
    Result := nil;
end;

function XType_Enum.Hash(): string;
var
  i: Int32;
  H: UInt64;
  S: string;
begin
  if SubOf <> nil then Exit(SubOf.Hash());
  // the members too: units may have different enums of one name
  S := '';
  for i := 0 to High(MemberNames) do
    S += MemberNames[i] + '=' + IntToStr(MemberValues[i]) + ',';
  H := HashText(S);
  Result := 'enum:' + Self.Name + ':' + IntToStr(H and $FFFFFFFF);
end;

function XType_Enum.ToString(): string;
begin
  if Self.Name <> '' then Result := Self.Name
  else                    Result := 'enum';
end;

function XType_Enum.MemberValue(const AName: string; out AValue: Int64): Boolean;
var i: Int32;
begin
  for i := 0 to High(MemberNames) do
    if SameText(MemberNames[i], AName) then
    begin
      AValue := MemberValues[i];
      Exit(True);
    end;
  Result := False;
end;

function XType_Enum.MemberName(const AValue: Int64): string;
var i: Int32;
begin
  for i := 0 to High(MemberNames) do
    if (MemberValues[i] = AValue) then
      Exit(MemberNames[i]);

  Result := 'Invalid('+IntToStr(AValue)+')';
end;

end.
