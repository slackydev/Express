unit xpr.PascalParser;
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
{
  Full Recursive-Descent Pascal/Lape Parser for the Express VM
  Reusing the Express AST.
}
{$I header.inc}
{$hints off}

interface

uses
  SysUtils,
  xpr.Types,
  xpr.Tokenizer,
  xpr.Tree,
  xpr.CompilerContext,
  xpr.Langdef,
  xpr.Vartypes;

type
  TMethodStubInfo = record
    Name: string;
    Modifiers: string;
  end;

  { One bound of a Pascal static array, array[Lo..Hi]. Static arrays are
    lowered to dynamic arrays: sized where declared, indices shifted by Lo. }
  TStaticDim = record
    Lo, Hi: XTree_Node;   // Int64-valued expressions
    LoIsZero: Boolean;    // index needs no shift
    OrdIndex: Boolean;    // index is an enum (or other ordinal) and is cast to Int64
    LateBounds: Boolean;  // bounds the parser does not know: likewise
    IndexName: string;    // array[TEnum] of a type not known yet: resolved when compiled
  end;
  TStaticDims = array of TStaticDim;

  TNamedParseType = record
    Name: string;
    T: XType;
    Local: Boolean;    // a type of a routine
    Place: XTree_Node; // of a variable that is `absolute` another: that one
  end;

  TPascalParser = class(TObject)
  private
    FPos:       Int32;
    FTokenizer: TTokenizer;
    FContext:   TCompilerContext;
    FMethodStubs: array of TMethodStubInfo;
    FTempCounter: Int32; // unique names for parser-made temporaries
    FDefines: array of string; // {$DEFINE} names, lower case
    // in a unit's interface: routine headers there are forward declarations
    FInInterface: Boolean;
    FInPrivate: Boolean;      // in a unit, after its interface
    // the units this file uses (and its own name), in XprCase: `Unit.Name`
    // is that unit's Name
    FLape: Boolean;      // {$mode lape}
    FDistinct: Boolean;  // the type just parsed is `type T` of a T that is not known yet
    FRealDiv: Boolean;   // a {$mode} is set: `/` of two integers is a floating point number
    FElseTaken: Boolean; // an `else` after this statement is of an if, case or except around it
    FExplicitSelf: Boolean; // {$explicitself on}, of Lape
    FNoIOChecks: Boolean; // {$I-}
    FDelphi: Boolean;    // {$mode delphi}
    FFileTypes: array of record T, Item: XType; ItemName: string; end; // each `file of T`
    FNoSelf: Boolean;    // in a method of a type under it: only Self.X is Self's
    FClasses: TStringArray; // the classes of the program, not in Lape: that is not for them
    FScopedEnums: Boolean; // {$scopedenums on}
    FUsedUnits: array of string;

    // -- static-array lowering: what the parser knows about types and variables
    FStaticTypes: array of XType;        // array type objects made from array[..]
    FStaticDims:  array of TStaticDims;  // their bounds, outermost first
    FNamedTypes:  array of TNamedParseType; // type blocks, by name
    FIntConstNames: array of string;     // integer constants known while parsing, lower case
    FIntConstVals:  array of Int64;
    FVars:        array of TNamedParseType; // variables in scope, innermost last
    FSelfType:    string;                // type of the method being parsed
    FClassParent: string;                // parent of the class whose body is parsed (lower case)
    FExternalLib, FExternalName: string; // the last `external 'lib' name 'X'` ('' when none)
    FGenericRecords: array of XTree_TypeDecl;  // generic records of this file: their methods go into them
    FGenericClasses: array of XTree_ClassDecl; // generic classes of this file: their method bodies go into them
    FEnumMemberNames: array of string;   // enum members, and their enum (an untyped [a, b] const is a set of it)
    FEnumMemberTypes: array of XType;
    FNoArgFuncs:  array of string;       // routines without parameters: a bare name calls them
    FRoutineNames: TStringArray;         // every free routine so far: @Name is the routine itself
    FHeaderKeys, FHeaderConvs: TStringArray; // headers with a calling convention: name(types), convention
    FNoAutoCall:  Boolean;               // parsing the operand of @
    FRecordCtors: TStringArray;          // 'rec.name' of every record constructor
    FGenericStatics: TStringArray;       // and of those of the generic classes
    FClassStatics: TStringArray;         // 'class.name' of every class function / procedure
    FObjectMethods: TStringArray;        // 'class.name' of every other method declared in a class
    FStubParamNames: TStringArray;       // 'type.method' of a skipped header with defaults,
    FStubParamPos:   array of Int32;     // and the token of its '('
    FPostRoutines: XNodeArray;           // made by ParseRoutine, declared after its result
    // record constants (const X = 1 inside a record): lowered to globals named
    // '!Type.X'; FTypeConsts holds 'type.x' -> global name
    FPendingConsts: XNodeArray;          // decls of the record being parsed, named by member
    FPendingNames:  TStringArray;
    FTypeConstKeys, FTypeConstNames: TStringArray;
    FRecParentKeys, FRecParentVals: TStringArray; // child record -> parent, lower case
    FLastRecordParent: string;
    FRecordName: string;                 // the record whose body is being parsed
    FPendingTypes: XNodeArray;
    FPendingProps: XNodeArray;           // property routines of the record being parsed
    FTypeProps:   TStringArray;          // 'type.property' of every property           // type sections inside a record body, declared after it
    // `specialize G<T>` used as a type in place (a field, a var, a parameter):
    // a hidden type declaration '!spec.G<T>' is emitted before the declaration
    // that uses it, and the type is that name, resolved when compiled
    FPendingSpecs: XNodeArray;
    FSpecNames: TStringArray;
    FGenericParamNames: TStringArray;    // of the generic type being declared
    FWithTypes: TStringArray;            // type names of the enclosing with subjects
    // static type methods (procedure T.M; static;) are free routines '!T.M'
    FStaticKeys, FStaticNames: TStringArray;
    FStaticOwner: TStringArray;          // the type name of each, lower case
    FStaticSelf: string;                 // in a static method, Self names its type
    FTypeMethods: TStringArray;          // 'type.method' of every type method so far
    // Lape lets a routine that is not a class method be overridden;
    // `inherited` in the new one calls the one it shadows
    FInheritTarget: string;              // name of the overriding routine being parsed
    FInheritArgs:  TStringArray;
    FInheritSelf:  Boolean;
    FInheritParent: string;              // the parent record, when overriding a method of a child record
    // For a precompiled unit (TPascalSource): the tokens as they were before
    // the parser changed some, without what is no part of a generic
    FKept: TTokenArray;
    FFuncName: string;                   // of the function whose body is parsed: Name := x sets its result
    FRoutineDepth: Int32;                // > 0 in the body of a routine

    function TypeConstFor(const TypeName, Member: string): string;
    function TypeNameOf(Node: XTree_Node): string;
    function StaticMethodFor(Left: XTree_Node; const Member: string): string;
    function IsTypeMethod(const TypeName, Member: string): Boolean;
    function IsRoutineName(const LowerName: string): Boolean;
    function ResolveParseType(T: XType): XType;
    function StaticDimsOf(T: XType): TStaticDims;
    function StaticTypeOf(Node: XTree_Node): XType;
    procedure DeclareVar(const Name: string; T: XType);
    function IsNoArgFunc(const LowerName: string): Boolean;
    function ParseStaticArray(): XType;
    procedure AddIntConst(const Name: string; V: Int64);
    function MayBeUnits(const Name: string): Boolean;
    function MemberType(const Name: string): XType;
    function TryConstInt(N: XTree_Node; out V: Int64): Boolean;
    function StaticLen(const D: TStaticDim; Doc: TDocPos): XTree_Node;
    function StaticInit(Target: XTree_Node; T: XType; Doc: TDocPos): XNodeArray;
    function StaticIndex(Left: XTree_Node; const Indices: XNodeArray; Doc: TDocPos): XNodeArray;

    // -- token navigation --------------------------------------------------
    function DocPos: TDocPos; inline;
    function Current: TToken; inline;
    function Peek(n: Int32 = 1): TToken;
    function Next(): TToken;
    function NextIf(Token: ETokenKind): Boolean;
    function NextIfIdent(const IdentVal: string): Boolean;
    procedure Consume(Token: ETokenKind);
    procedure SkipNewlines;
    procedure SkipTrivia(Process: Boolean);
    function IsIncludeDirective(const Tok: TToken): Boolean;
    procedure HandleDirective(const Tok: TToken);

    // -- conditional compilation ({$IFDEF}, {$IF}, {$IFDECL} ...) ------------
    procedure Preprocess();
    procedure FreeNames();
    function PPDefined(const Name: string): Boolean;
    function PPDeclared(const Name: string; Before: Int32): Boolean;
    function PPEval(const Expr: string; Before: Int32): Boolean;

    // -- operator precedence (Pratt) ----------------------------------------
    function GetPascalPrecedence(Token: ETokenKind): Int8;
    function GetPascalAssoc(Token: ETokenKind): Int8;
    function IsPascalUnary(Token: ETokenKind): Boolean;

    // -- helpers -----------------------------------------------------------
    function IsVisibility: Boolean;
    // consumes a visibility section word (`strict private`, ...)
    procedure ParseVisibilitySection(var Vis: EFieldVisibility; var IsStrict: Boolean);
    // Skip a method stub in a class body (header only, no begin..end)
    procedure SkipMethodStub(const ClsName: string = '');
    function RecordCtorWrapper(const RecName: string): XTree_Node;
    // Collect one modifier token name; returns '' when no modifier found
    function ConsumeModifier(out IsForward: Boolean): string;

  public
    constructor Create(T: TTokenizer; ctx: TCompilerContext; NoParse: Boolean = False);

    // -- top-level ---------------------------------------------------------
    function ParseProgram(): XTree_Node;
    function UnitQualifier(): string;
    function SkipSystem(): Boolean;
    function SystemKey(const Name: string): string;
    function IsSectionWord(): Boolean;
    function ParseDeclarations(): XNodeArray;
    function ParseDirective(): XTree_Node;

    // -- type declarations -------------------------------------------------
    function ParseTypeBlock(): XNodeArray;
    function ParseTypeDefinition(): XType;
    function NamedPlaceholder(const Name: string): XType;
    function NamedType(const Name: string): XType;
    function AtSubrange(): Boolean;
    function ParseSubrange(): XType;
    function ParseSetOf(): XType;
    procedure ParsePassing(out IsRef, MayUntype: Boolean);
    function ParseParamType(var IsRef: Boolean; MayUntype: Boolean): XType;
    function SetConstType(Expr: XTree_Node): XType;
    function SpliceGenericMethod(const ClsName: string; Fn: XTree_Function): Boolean;
    function ParseClassProperty(const ClsName: string; const Known: XNodeArray): XNodeArray;
    function SameType(const TypeName: string; T: XType): XType;
    function IsOwnTypeName(const TypeName: string; Found: XType): Boolean;
    function IsDeclaredBelow(const TypeName: string): Boolean;
    function ParseEnum(const TypeName: string; Scoped: Boolean): XNodeArray;
    function ParseRecord(isPacked: Boolean; Parent: XType_Record = nil): XType_Record;
    procedure ParseRecordFields(var Fields: XStringList; var Types: XTypeList;
                                var Arms: TIntArray; Arm: Int32; InVariant: Boolean);
    procedure SkipProperty();
    function InlineSpecialize(): XType;
    function ArgCountAhead(): Int32;
    procedure AddStaticMethod(const TypeName, Method: string);
    function SpecializeNamed(const SourceName: string; Doc: TDocPos): XType;
    function ParseClassDecl(const ClsName, GenericParams: string): XTree_ClassDecl;

    // -- variable / constant declarations ----------------------------------
    function ParseVarBlock(IsConst: Boolean; InStatement: Boolean = False): XNodeArray;

    // -- routines ----------------------------------------------------------
    function ParseRoutine(IsFunction: Boolean; IsConstructor: Boolean = False;
                          ForceForward: Boolean = False;
                          ClsName: string = ''): XTree_Node;
    function ParseRoutineIn(IsFunction: Boolean; IsConstructor: Boolean;
                            ForceForward: Boolean; ClsName: string): XTree_Node;

    // -- statements --------------------------------------------------------
    procedure DropBody(First: Int32);
    procedure DropRest();
    procedure KeepSource(Parsed: XTree_Node; const Settings: TCompilerSettings);

    function AtAssembler(): Boolean;
    function ParseBlock(): XTree_ExprList;
    function ParseStatement(): XTree_Node;
    function ParseBeforeElse(): XTree_Node;
    function ParseListStatement(): XTree_Node;

    function ParseIf(): XTree_If;
    function ParseWhile(): XTree_Node;
    function ParseRepeat(): XTree_Repeat;
    function ParseFor(): XTree_Node;
    function ParseCase(): XTree_Node;
    function ParseTry(): XTree_Node;
    function ParseWith(): XTree_With;
    function ParseRaise(): XTree_Raise;
    function ParsePrint(): XTree_Print;

    // -- expressions -------------------------------------------------------
    function ParseExpression(): XTree_Node;
    function ParsePrimary(): XTree_Node;
    function IntTypeBound(T: XType; const TypeName: string; High_: Boolean; Doc: TDocPos): XTree_Node;
    function RHSExpr(Left: XTree_Node; leftPrecedence: Int8 = 0): XTree_Node;
    function ParseExpressionList(): XNodeArray;
  end;

function ParsePascal(Tokenizer: TTokenizer; ctx: TCompilerContext = nil): XTree_Node;
function UsedUnits(Tokenizer: TTokenizer; ctx: TCompilerContext): TStringArray;

implementation

uses xpr.Errors, xpr.Utils, xpr.PascalTokenizer, xpr.MagicIntrinsics, xpr.Intermediate;

// the routines of files whose error {$I+} raises
function IsIORoutine(const Name: string): Boolean;
begin
  case Name of
    'reset', 'rewrite', 'append', 'close', 'closefile', 'flush', 'erase', 'rename', 'seek', 'truncate',
    'blockread', 'blockwrite', 'read', 'readln', 'mkdir', 'rmdir', 'chdir':
      Result := True;
  else
    Result := False;
  end;
end;

function InStrArr(const S: string; const A: TStringArray): Boolean;
var k: Int32;
begin
  for k := 0 to High(A) do
    if A[k] = S then Exit(True);
  Result := False;
end;

// -----------------------------------------------------------------------------
//  Public entry point
// -----------------------------------------------------------------------------

function ParsePascal(Tokenizer: TTokenizer; ctx: TCompilerContext = nil): XTree_Node;
var
  Parser: TPascalParser;
  OldNoHints, OldPascalInts, OldLapeMode: Boolean;
  OldSettings: TCompilerSettings;
  PCharT: XType;

  // (one that system/pascal.xpr has stays that one, for all units to see)
  procedure Alias(const Name: string; T: XType);
  begin
    if ctx.GetType(Name) = nil then ctx.AddType(Name, T);
  end;

begin
  if ctx = nil then
    ctx := TCompilerContext.Create(Tokenizer.Data);

  // pascal without 100 type alias' for int's is not pascal at all
  Alias('ptrint',    ctx.GetType(xtInt));
  Alias('ptruint',   ctx.GetType(xtUInt));
  Alias('nativeint', ctx.GetType(xtInt));
  Alias('nativeuint',ctx.GetType(xtUInt));
  Alias('sizeint',   ctx.GetType(xtInt));
  Alias('sizeuint',  ctx.GetType(xtUInt));
  Alias('cardinal',  ctx.GetType(xtUInt32));
  Alias('integer',   ctx.GetType(xtInt32));
  Alias('longint',   ctx.GetType(xtInt32));
  Alias('smallint',  ctx.GetType(xtInt16));
  Alias('shortint',  ctx.GetType(xtInt8));
  Alias('longword',  ctx.GetType(xtUInt32));
  Alias('word',      ctx.GetType(xtUInt16));
  Alias('byte',      ctx.GetType(xtUInt8));
  Alias('boolean',   ctx.GetType(xtBool));
  Alias('dword',     ctx.GetType(xtUInt32));
  Alias('qword',     ctx.GetType(xtUInt64));
  Alias('extended',  ctx.GetType(xtDouble));
  Alias('real',      ctx.GetType(xtDouble));
  Alias('currency',  ctx.GetType(xtDouble));   // Lape: fixed point; close enough
  // Pascal strings here are UTF-8 AnsiStrings; the wide kinds name the same type
  Alias('widestring',    ctx.GetType(xtAnsiString));
  Alias('unicodestring', ctx.GetType(xtAnsiString));
  Alias('widechar',      ctx.GetType(xtUnicodeChar));
  PCharT := XType_Pointer.Create(ctx.GetType(xtAnsiChar));
  ctx.AddManagedType(PCharT);
  Alias('pchar',     PCharT);
  Alias('pansichar', PCharT);
  PCharT := XType_Pointer.Create(ctx.GetType(xtAnsiString));
  ctx.AddManagedType(PCharT);
  Alias('pansistring', PCharT);
  Alias('pstring',     PCharT);
  // the interpreter's own wide strings: Express's UnicodeString
  PCharT := XType_Pointer.Create(ctx.GetType(xtUnicodeString));
  ctx.AddManagedType(PCharT);
  Alias('punicodestring', PCharT);
  Alias('pwidestring',    PCharT);

  // Pascal reads globals from routines freely and Lape gives no such hints,
  // so Pascal source starts with hints off; {$hints on} turns them back on.
  OldSettings := ctx.FSettings;
  OldNoHints := ctx.FSettings.NoHints;
  ctx.FSettings.NoHints := True;
  OldPascalInts := ctx.FSettings.PascalInts;
  ctx.FSettings.PascalInts := True;
  OldLapeMode := ctx.FSettings.LapeMode;
  ctx.FSettings.LapeMode := False;
  Parser := TPascalParser.Create(Tokenizer, ctx);
  try
    // (TCompilerContext.ImplicitUnit)
    if ctx.ImplicitName() <> '' then
      Insert(ctx.ImplicitName(), Parser.FUsedUnits, Length(Parser.FUsedUnits));
    Result := Parser.ParseProgram();
    Parser.KeepSource(Result, OldSettings);
  finally
    ctx.FSettings.NoHints := OldNoHints;
    ctx.FSettings.PascalInts := OldPascalInts;
    ctx.FSettings.LapeMode := OldLapeMode;
    Parser.Free();
  end;
end;


// The names in the `uses` clauses of a file, which is not parsed
function UsedUnits(Tokenizer: TTokenizer; ctx: TCompilerContext): TStringArray;
var
  Parser: TPascalParser;
  Name: string;
begin
  Result := nil;
  Parser := TPascalParser.Create(Tokenizer, ctx, True);
  try
    Parser.SkipTrivia(False);
    while Parser.Current.Token <> tkUNKNOWN do
    begin
      if (Parser.Current.Token <> tkIDENT) or (XprCase(Parser.Current.Value) <> 'uses') then
      begin
        Inc(Parser.FPos);
        Parser.SkipTrivia(False);
        if Parser.Current.Token = tkDIRECTIVE then Inc(Parser.FPos); // an {$I}
        Continue;
      end;
      repeat
        Name := '';
        repeat
          Inc(Parser.FPos);
          Parser.SkipTrivia(False);
          if Parser.Current.Token in [tkIDENT, tkDOT] then
          begin
            if Name <> '' then
              if (Parser.Current.Token = tkIDENT) and (Name[Length(Name)] <> '.') then Break; // Foo in 'foo.pas'
            if Parser.Current.Token = tkDOT then Name += '.' else Name += Parser.Current.Value;
          end;
        until not (Parser.Current.Token in [tkIDENT, tkDOT]);
        if Name <> '' then Insert(Name, Result, Length(Result));
        while not (Parser.Current.Token in [tkCOMMA, tkSEMI, tkUNKNOWN]) do
        begin
          Inc(Parser.FPos);
          Parser.SkipTrivia(False);
        end;
      until Parser.Current.Token <> tkCOMMA;
    end;
  finally
    Parser.Free();
  end;
end;

function CompoundToBinaryOp(CompOp: EOperator): EOperator;
begin
  case CompOp of
    op_AsgnADD: Result := op_Add;
    op_AsgnSUB: Result := op_Sub;
    op_AsgnMUL: Result := op_Mul;
    op_AsgnDIV: Result := op_Div;
    op_AsgnMOD: Result := op_Mod;
    op_AsgnBND: Result := op_BND;
    op_AsgnBOR: Result := op_BOR;
    op_AsgnXOR: Result := op_XOR;
    op_AsgnSHL: Result := op_SHL;
    op_AsgnSHR: Result := op_SHR;
  else
    Result := op_Unknown;
  end;
end;

// -----------------------------------------------------------------------------
//  Constructor / basic navigation
// -----------------------------------------------------------------------------

// NoParse: only to look at the tokens
constructor TPascalParser.Create(T: TTokenizer; ctx: TCompilerContext; NoParse: Boolean = False);
var i: Int32;
begin
  FTokenizer := T;
  FContext   := ctx;
  FPos       := 0;
  FDefines   := nil;
  for i := 0 to High(PascalPlatformDefines()) do
    FDefines += XprCase(PascalPlatformDefines()[i]);
  Preprocess();
  FreeNames();
  if NoParse then Exit;
  if FContext.RecordUnits then FKept := Copy(FTokenizer.Tokens);
  SkipNewlines();
end;

(*
  `Break` and `Continue` are routines in Pascal, so they can be names too:
  procedure Next(const Key: string; var Continue: Boolean). They are the
  statements only where a statement starts, and is over after them.
*)
procedure TPascalParser.FreeNames();
const
  BEFORE = [tkSEMI, tkCOLON, tkKW_BEGIN, tkKW_THEN, tkKW_ELSE, tkKW_DO, tkKW_REPEAT, tkKW_TRY, tkKW_FINALLY, tkKW_EXCEPT];
  AFTER  = [tkSEMI, tkKW_END, tkKW_ELSE, tkKW_UNTIL, tkKW_FINALLY, tkKW_EXCEPT];
var
  i, k: Int32;
  Last: ETokenKind;
begin
  Last := tkSEMI;
  for i := 0 to High(FTokenizer.Tokens) do
  begin
    if FTokenizer.Tokens[i].Token in [tkNEWLINE, tkDIRECTIVE] then Continue;
    if FTokenizer.Tokens[i].Token in [tkKW_BREAK, tkKW_CONTINUE] then
    begin
      k := i + 1;
      while (k < High(FTokenizer.Tokens)) and (FTokenizer.Tokens[k].Token in [tkNEWLINE, tkDIRECTIVE]) do Inc(k);
      if (k <= High(FTokenizer.Tokens)) and (Last <> tkDOT) and
         not ((Last in BEFORE) and (FTokenizer.Tokens[k].Token in AFTER)) then
        FTokenizer.Tokens[i].Token := tkIDENT;
    end;
    Last := FTokenizer.Tokens[i].Token;
  end;
end;

// The body that starts at token First and ends before the current one becomes
// empty. Its directives stay, as they are in force after it too.
procedure TPascalParser.DropBody(First: Int32);
var i, n: Int32;
begin
  if FKept = nil then Exit;
  n := 0;
  for i := First to FPos - 1 do
  begin
    if (FKept[i].Token = tkDIRECTIVE) and not IsIncludeDirective(FKept[i]) then Continue;
    case n of
      0: FKept[i].Token := tkKW_BEGIN;
      1: FKept[i].Token := tkKW_END;
      2: FKept[i].Token := tkSEMI;
    else
      FKept[i].Token := tkNEWLINE;
    end;
    FKept[i].Value := '';
    Inc(n);
  end;
end;

// Nothing from the current token on declares anything
procedure TPascalParser.DropRest();
begin
  if FPos < Length(FKept) then SetLength(FKept, FPos);
end;

// Keeps the tokens if what was parsed from them declares generics
procedure TPascalParser.KeepSource(Parsed: XTree_Node; const Settings: TCompilerSettings);
var
  i, n: Int32;
  Generics: XNodeArray;
begin
  if FKept = nil then Exit;
  Generics := nil;
  ListGenerics(Parsed, Generics);
  if Generics = nil then Exit;

  n := 0;
  for i := 0 to High(FKept) do
  begin
    if FKept[i].Token = tkUNKNOWN then Break;
    if FKept[i].Token = tkNEWLINE then Continue;
    FKept[n] := FKept[i];
    Inc(n);
  end;
  SetLength(FKept, n);

  n := Length(FContext.PascalSources);
  SetLength(FContext.PascalSources, n + 1);
  FContext.PascalSources[n].UnitID   := FContext.CurrentUnit;
  FContext.PascalSources[n].Settings := Settings;
  FContext.PascalSources[n].Tokens   := FKept;
end;

// Strip the braces some tokenizer paths leave on, and split into the
// directive name (lower case) and its argument.
function JoinNames(const A, B: TStringArray): TStringArray;
var i: Int32;
begin
  Result := Copy(A);
  for i := 0 to High(B) do
    Insert(Trim(B[i]), Result, Length(Result));
end;

procedure SplitDirective(const Raw: string; out Cmd, Arg, Text: string);
var P: Int32;
begin
  Text := Trim(Raw);
  if (Length(Text) > 2) and (Text[1] = '{') and (Text[2] = '$') then
  begin
    Text := Copy(Text, 3, Length(Text) - 2);
    if (Length(Text) > 0) and (Text[Length(Text)] = '}') then
      SetLength(Text, Length(Text) - 1);
    Text := Trim(Text);
  end;

  P := Pos(' ', Text);
  if P > 0 then
  begin
    Cmd := XprCase(Trim(Copy(Text, 1, P - 1)));
    Arg := Trim(Copy(Text, P + 1, Length(Text)));
  end else
  begin
    Cmd := XprCase(Text);
    Arg := '';
  end;
end;

function TPascalParser.IsIncludeDirective(const Tok: TToken): Boolean;
var Cmd, Arg, Text: string;
begin
  SplitDirective(Tok.Value, Cmd, Arg, Text);
  Result := (Cmd = 'i') or (Cmd = 'include') or (Cmd = 'include_once') or (Cmd = PROGRAM_START);
end;

// -----------------------------------------------------------------------------
//  Conditional compilation. Runs once over the token stream before parsing:
//  tokens in a false branch, and the conditional directives themselves,
//  become newlines.
// -----------------------------------------------------------------------------

function TPascalParser.PPDefined(const Name: string): Boolean;
var i: Int32;
begin
  for i := 0 to High(FDefines) do
    if FDefines[i] = XprCase(Name) then Exit(True);
  Result := False;
end;

{ A name is declared when it is a known type, or when the source before this
  point declares it (a var/const/type entry or a routine name). }
function TPascalParser.PPDeclared(const Name: string; Before: Int32): Boolean;
var
  i, j, k: Int32;
  N: string;

  function Sig(Idx, Dir: Int32): Int32;
  begin
    Result := Idx + Dir;
    while (Result >= 0) and (Result < Before) and
          (FTokenizer.Tokens[Result].Token in [tkNEWLINE, tkDIRECTIVE]) do
      Result += Dir;
  end;

begin
  N := XprCase(Name);
  if FContext.GetType(N) <> nil then Exit(True);
  for i := 0 to Before - 1 do
    if (FTokenizer.Tokens[i].Token = tkIDENT) and (XprCase(FTokenizer.Tokens[i].Value) = N) then
    begin
      j := Sig(i, -1);
      k := Sig(i, 1);
      // `procedure Name`, not `procedure Name.Method`
      if (j >= 0) and (FTokenizer.Tokens[j].Token = tkKW_FUNC) and
         (k < Before) and (FTokenizer.Tokens[k].Token <> tkDOT) then
        Exit(True);
      if (j >= 0) and (FTokenizer.Tokens[j].Token in [tkKW_VAR, tkKW_CONST, tkKW_TYPE, tkSEMI, tkCOMMA]) and
         (k < Before) and (FTokenizer.Tokens[k].Token in [tkCOLON, tkEQ, tkCOMMA]) then
        Exit(True);
    end;
  Result := False;
end;

type
  TPPValue = record
    IsStr: Boolean;
    I: Int64;
    S: string;
  end;

function TPascalParser.PPEval(const Expr: string; Before: Int32): Boolean;
var
  T: TTokenizer;
  P: Int32;

  procedure Fail(const Msg: string);
  begin
    FContext.RaiseException(Msg + ' in a conditional directive', FTokenizer.Tokens[Before].DocPos);
  end;

  function Cur: TToken;
  begin
    while T.Tokens[P].Token = tkNEWLINE do Inc(P);
    Result := T.Tokens[P];
  end;

  procedure Adv;
  begin
    Cur;
    Inc(P);
  end;

  function IntV(V: Int64): TPPValue;
  begin
    Result.IsStr := False; Result.I := V; Result.S := '';
  end;

  function StrV(const V: string): TPPValue;
  begin
    Result.IsStr := True; Result.I := 0; Result.S := V;
  end;

  function ConstValue(const Name: string): TPPValue;
  var i, k: Int32;
  begin
    // version constants of other compilers: Express is neither FPC nor Delphi,
    // but a source that is told it is FPC is told which
    case XprCase(Name) of
      'fpc_fullversion': Exit(IntV(30204 * Ord(PPDefined('FPC'))));
      'fpc_version':     Exit(IntV(3 * Ord(PPDefined('FPC'))));
      'fpc_release':     Exit(IntV(2 * Ord(PPDefined('FPC'))));
      'fpc_patch':       Exit(IntV(4 * Ord(PPDefined('FPC'))));
      'compilerversion':
        Exit(IntV(0));
    end;
    // NAME = literal, declared earlier in the source
    for i := Before - 1 downto 0 do
      if (FTokenizer.Tokens[i].Token = tkIDENT) and (XprCase(FTokenizer.Tokens[i].Value) = XprCase(Name)) then
      begin
        k := i + 1;
        if FTokenizer.Tokens[k].Token <> tkEQ then Continue;
        Inc(k);
        case FTokenizer.Tokens[k].Token of
          tkINTEGER: Exit(IntV(StrToInt64Def(FTokenizer.Tokens[k].Value, 0)));
          tkSTRING, tkCHAR: Exit(StrV(FTokenizer.Tokens[k].Value));
          tkBOOL: Exit(IntV(Ord(XprCase(FTokenizer.Tokens[k].Value) = 'true')));
        end;
      end;
    Fail('Cannot evaluate `' + Name + '`');
  end;

  // A type by its name, also one that is another's name earlier in the source
  function TypeNamed(Name: string): XType;
  var i, Guard: Int32;
  begin
    for Guard := 0 to 15 do
    begin
      Result := FContext.GetType(Name);
      if Result <> nil then Exit;
      i := Before - 1;
      while i >= 0 do
      begin
        if (FTokenizer.Tokens[i].Token = tkIDENT) and (FTokenizer.Tokens[i + 1].Token = tkEQ) and
           (XprCase(FTokenizer.Tokens[i].Value) = XprCase(Name)) then Break;
        Dec(i);
      end;
      if i < 0 then Exit;
      if FTokenizer.Tokens[i + 2].Token = tkDEREF then Exit(FContext.GetType(xtPointer));
      if (FTokenizer.Tokens[i + 2].Token <> tkIDENT) or (FTokenizer.Tokens[i + 3].Token <> tkSEMI) then Exit;
      Name := FTokenizer.Tokens[i + 2].Value;
    end;
  end;

  function TypeBound(const Name: string; High_: Boolean): Int64;
  var Typ: XType;
  begin
    Result := 0;
    Typ := TypeNamed(Name);
    if (Typ = nil) or not (Typ.BaseType in XprIntTypes) then
      Fail('High/Low of `' + Name + '`');
    case Typ.BaseType of
      xtInt8:   if High_ then Result := High(Int8)   else Result := Low(Int8);
      xtInt16:  if High_ then Result := High(Int16)  else Result := Low(Int16);
      xtInt32:  if High_ then Result := High(Int32)  else Result := Low(Int32);
      xtInt64:  if High_ then Result := High(Int64)  else Result := Low(Int64);
      xtUInt8:  if High_ then Result := High(UInt8);
      xtUInt16: if High_ then Result := High(UInt16);
      xtUInt32: if High_ then Result := High(UInt32);
    else
      if High_ then Result := -1;
    end;
  end;

  function ParseOr: TPPValue; forward;

  function ParseAtom: TPPValue;
  var Tok: TToken; Name, Fn: string; V: TPPValue;
  begin
    Tok := Cur;
    case Tok.Token of
      tkINTEGER: begin Adv; Exit(IntV(StrToInt64Def(Tok.Value, 0))); end;
      tkFLOAT: begin Adv; Exit(IntV(Trunc(StrToFloatDef(Tok.Value, 0, FormatSettings)))); end;
      tkSTRING, tkCHAR: begin Adv; Exit(StrV(Tok.Value)); end;
      tkBOOL: begin Adv; Exit(IntV(Ord(XprCase(Tok.Value) = 'true'))); end;
      tkLPARENTHESES:
        begin
          Adv;
          Result := ParseOr;
          if Cur.Token = tkRPARENTHESES then Adv;
          Exit;
        end;
      tkNOT:   begin Adv; V := ParseAtom; Exit(IntV(Ord(V.I = 0))); end;
      tkMINUS: begin Adv; V := ParseAtom; Exit(IntV(-V.I)); end;
      tkIDENT:
        begin
          Fn := XprCase(Tok.Value);
          Adv;
          if Cur.Token = tkLPARENTHESES then
          begin
            Adv;
            Name := Cur.Value;
            Adv;
            if Cur.Token = tkRPARENTHESES then Adv;
            if Fn = 'defined'  then Exit(IntV(Ord(PPDefined(Name))));
            if Fn = 'declared' then Exit(IntV(Ord(PPDeclared(Name, Before))));
            if Fn = 'sizeof' then
            begin
              if TypeNamed(Name) = nil then Fail('SizeOf(`' + Name + '`)');
              Exit(IntV(TypeNamed(Name).Size()));
            end;
            if Fn = 'high' then Exit(IntV(TypeBound(Name, True)));
            if Fn = 'low'  then Exit(IntV(TypeBound(Name, False)));
            Fail('Unknown function `' + Fn + '`');
          end;
          Exit(ConstValue(Tok.Value));
        end;
    end;
    Fail('Cannot evaluate `' + Tok.Value + '`');
  end;

  function ParseMul: TPPValue;
  var R: TPPValue; Op: ETokenKind;
  begin
    Result := ParseAtom;
    while Cur.Token in [tkMUL, tkDIV, tkMOD] do
    begin
      Op := Cur.Token; Adv; R := ParseAtom;
      case Op of
        tkMUL: Result := IntV(Result.I * R.I);
        tkDIV: if R.I <> 0 then Result := IntV(Result.I div R.I);
        tkMOD: if R.I <> 0 then Result := IntV(Result.I mod R.I);
      end;
    end;
  end;

  function ParseAdd: TPPValue;
  var R: TPPValue; Op: ETokenKind;
  begin
    Result := ParseMul;
    while Cur.Token in [tkPLUS, tkMINUS] do
    begin
      Op := Cur.Token; Adv; R := ParseMul;
      if Result.IsStr and (Op = tkPLUS) then Result := StrV(Result.S + R.S)
      else if Op = tkPLUS then Result := IntV(Result.I + R.I)
      else Result := IntV(Result.I - R.I);
    end;
  end;

  function ParseCmp: TPPValue;
  var R: TPPValue; Op: ETokenKind; C: Int64;
  begin
    Result := ParseAdd;
    if Cur.Token in [tkEQ, tkNE, tkLT, tkGT, tkLTE, tkGTE] then
    begin
      Op := Cur.Token; Adv; R := ParseAdd;
      if Result.IsStr then C := CompareStr(Result.S, R.S)
      else if Result.I < R.I then C := -1
      else if Result.I > R.I then C := 1
      else C := 0;
      case Op of
        tkEQ:  Result := IntV(Ord(C = 0));
        tkNE:  Result := IntV(Ord(C <> 0));
        tkLT:  Result := IntV(Ord(C < 0));
        tkGT:  Result := IntV(Ord(C > 0));
        tkLTE: Result := IntV(Ord(C <= 0));
        tkGTE: Result := IntV(Ord(C >= 0));
      end;
    end;
  end;

  function ParseAnd: TPPValue;
  var R: TPPValue;
  begin
    Result := ParseCmp;
    while Cur.Token = tkAND do
    begin
      Adv; R := ParseCmp;
      Result := IntV(Ord((Result.I <> 0) and (R.I <> 0)));
    end;
  end;

  function ParseOr: TPPValue;
  var R: TPPValue;
  begin
    Result := ParseAnd;
    while Cur.Token = tkOR do
    begin
      Adv; R := ParseAnd;
      Result := IntV(Ord((Result.I <> 0) or (R.I <> 0)));
    end;
  end;

begin
  // Lape allows "double quoted" strings in directives
  T := TokenizePascal('__directive__', StringReplace(Expr, '"', '''', [rfReplaceAll]));
  P := 0;
  Result := ParseOr.I <> 0;
end;

procedure TPascalParser.Preprocess();
var
  i, k, Depth: Int32;
  Cmd, Arg, Text, Name: string;
  Active, Taken: array of Boolean;   // per open conditional: branch on, some branch taken
  IsOn, Cond: Boolean;

  function Outer: Boolean;
  var m: Int32;
  begin
    for m := 0 to Depth - 2 do
      if not Active[m] then Exit(False);
    Result := True;
  end;

begin
  Depth := 0;
  i := 0;
  while FTokenizer.Tokens[i].Token <> tkUNKNOWN do
  begin
    IsOn := (Depth = 0) or Active[Depth - 1];
    if FTokenizer.Tokens[i].Token <> tkDIRECTIVE then
    begin
      if not IsOn then FTokenizer.Tokens[i].Token := tkNEWLINE;
      Inc(i);
      Continue;
    end;

    SplitDirective(FTokenizer.Tokens[i].Value, Cmd, Arg, Text);
    Name := Arg;
    if Pos(' ', Name) > 0 then Name := Copy(Name, 1, Pos(' ', Name) - 1);
    if Pos(':', Name) > 0 then Name := Copy(Name, 1, Pos(':', Name) - 1);

    case Cmd of
      'ifdef', 'ifndef', 'ifdecl', 'ifndecl', 'if', 'ifopt':
        begin
          Cond := False;
          if IsOn then
            case Cmd of
              'ifdef':   Cond := PPDefined(Name);
              'ifndef':  Cond := not PPDefined(Name);
              'ifdecl':  Cond := PPDeclared(Name, i);
              'ifndecl': Cond := not PPDeclared(Name, i);
              'if':      Cond := PPEval(Arg, i);
            end;
          Inc(Depth);
          SetLength(Active, Depth);
          SetLength(Taken, Depth);
          Active[Depth - 1] := Outer() and Cond;
          Taken[Depth - 1]  := Cond;
        end;
      'elseif':
        if Depth > 0 then
        begin
          Cond := (not Taken[Depth - 1]) and Outer() and PPEval(Arg, i);
          Active[Depth - 1] := Cond;
          if Cond then Taken[Depth - 1] := True;
        end;
      'else':
        if Depth > 0 then
        begin
          Active[Depth - 1] := Outer() and not Taken[Depth - 1];
          Taken[Depth - 1] := True;
        end;
      'endif', 'ifend':
        if Depth > 0 then Dec(Depth);
      'define':
        if IsOn and not PPDefined(Name) then
        begin
          SetLength(FDefines, Length(FDefines) + 1);
          FDefines[High(FDefines)] := XprCase(Name);
        end;
      'undef':
        if IsOn then
          for k := 0 to High(FDefines) do
            if FDefines[k] = XprCase(Name) then FDefines[k] := '';
    else
      begin
        // any other directive: kept when active
        if not IsOn then FTokenizer.Tokens[i].Token := tkNEWLINE;
        Inc(i);
        Continue;
      end;
    end;
    FTokenizer.Tokens[i].Token := tkNEWLINE;
    Inc(i);
  end;
end;

{ Directives other than includes may appear anywhere in Pascal source,
  including inside statements and expressions. They are applied as soon as
  the parser moves past them, so nodes created afterwards snapshot the new
  settings. Lape and FPC switches that Express has no use for are accepted
  and ignored, so Lape scripts do not fail on them. }
procedure TPascalParser.HandleDirective(const Tok: TToken);
var Cmd, Arg, Text, Name: string;
begin
  SplitDirective(Tok.Value, Cmd, Arg, Text);
  Name := Cmd;
  if (Name <> '') and (Name[Length(Name)] in ['+', '-']) then
    SetLength(Name, Length(Name) - 1);

  case Name of
    // Lape switches
    'autoinvoke', 'coperators', 'booleval', 'b',
    'memoryinit', 'autoobjectify', 'constaddress',
    'loose', 'loosesemicolon', 'loosesyntax', 'x', 'extendedsyntax',
    // FPC / Delphi switches with no meaning here
    'modeswitch', 'h', 'longstrings', 'notes', 'warnings',
    'warn', 'codepage', 'smartlink', 'optimization', 'packrecords',
    'align', 'calling', 'typedaddress', 't', 'q', 'overflowchecks',
    'packenum', 'minenumsize', 'z1', 'z2', 'z4', 'codealign', 'macro',
    'goto', 'asmmode', 'implicitexceptions', 'pointermath', 'packset',
    'interfaces', 'stackframes', 'w', 'objectchecks', 'smartlinkrtti',
    'safefpuexceptions', 'fputype', 'linklib', 'l', 'link', 'push', 'pop':
      Exit;
    // {$mode lape}: what Lape reads differently. Strings count from 1, there is
    // `operator +=`, raise takes a text, a var parameter needs no type.
    // Every mode has FPC's and Lape's `/`: of two integers it is a floating
    // point number. With no mode it divides them as integers, as `div` does.
    'mode':
      begin
        FRealDiv := True;
        FDelphi := (Pos('delphi', XprCase(Arg)) = 1) or (XprCase(Arg) = 'tp');
        if XprCase(Arg) = 'lape' then
        begin
          FLape := True;
          FContext.FSettings.OneBasedStrings := True;
          FContext.FSettings.LapeMode := True;
          FContext.NominalMethods := True;
        end;
        Exit;
      end;
    // {$I-}: a file routine that fails says so in IOResult, and raises nothing
    'i', 'iochecks':
      begin
        FNoIOChecks := (Cmd[Length(Cmd)] = '-') or (XprCase(Arg) = 'off');
        Exit;
      end;
    // a method of a type reaches what Self has through Self alone: Max(a, b) is
    // the routine, whatever methods the type has
    'explicitself':
      begin
        FExplicitSelf := (Cmd[Length(Cmd)] <> '-') and (XprCase(Arg) <> 'off');
        Exit;
      end;
    'scopedenums':
      begin
        FScopedEnums := (Cmd[Length(Cmd)] = '+') or (XprCase(Arg) = 'on');
        Exit;
      end;
    'error', RAISE_ERROR:
      FContext.RaiseException(Arg, Tok.DocPos);
    'hint':
      begin
        FContext.Hint(Arg, Tok.DocPos);
        Exit;
      end;
  end;

  FContext.ProcessDirective(Text, Tok.DocPos);
end;

{ Move past newlines and non-include directives. With Process the directives
  are applied, otherwise they are only skipped (for look-ahead). }
procedure TPascalParser.SkipTrivia(Process: Boolean);
begin
  while True do
  begin
    case FTokenizer.Tokens[FPos].Token of
      tkNEWLINE: Inc(FPos);
      tkDIRECTIVE:
        begin
          if IsIncludeDirective(FTokenizer.Tokens[FPos]) then Exit;
          if Process then HandleDirective(FTokenizer.Tokens[FPos]);
          Inc(FPos);
        end;
    else
      Exit;
    end;
  end;
end;

procedure TPascalParser.SkipNewlines;
begin
  SkipTrivia(True);
end;

function TPascalParser.DocPos: TDocPos;
begin
  Result := FTokenizer.Tokens[FPos].DocPos;
end;

function TPascalParser.Current: TToken;
begin
  Result := FTokenizer.Tokens[FPos];
end;

function TPascalParser.Peek(n: Int32 = 1): TToken;
var i, steps: Int32;
begin
  i := FPos; steps := 0;
  while steps < n do
  begin
    Inc(i);
    if FTokenizer.Tokens[i].Token = tkNEWLINE then Continue;
    if (FTokenizer.Tokens[i].Token = tkDIRECTIVE) and
       (not IsIncludeDirective(FTokenizer.Tokens[i])) then Continue;
    Inc(steps);
  end;
  Result := FTokenizer.Tokens[i];
end;

function TPascalParser.Next(): TToken;
begin
  Inc(FPos);
  SkipTrivia(True);
  Result := FTokenizer.Tokens[FPos];
end;

function TPascalParser.NextIf(Token: ETokenKind): Boolean;
begin
  Result := Current.Token = Token;
  if Result then Next();
end;

function TPascalParser.NextIfIdent(const IdentVal: string): Boolean;
begin
  Result := (Current.Token = tkIDENT) and (XprCase(Current.Value) = IdentVal);
  if Result then Next();
end;

procedure TPascalParser.Consume(Token: ETokenKind);
var
  P: TDocPos;
  j: Int32;
begin
  if Current.Token <> Token then
  begin
    // a token missing at the end of a line (most often `;`) is reported
    // just after the last token of that line, not at the next line's start
    P := DocPos;
    j := FPos - 1;
    while (j >= 0) and (FTokenizer.Tokens[j].Token in [tkNEWLINE, tkDIRECTIVE]) do Dec(j);
    if (j >= 0) and ((Current.Token = tkUNKNOWN) or (Current.DocPos.Line > FTokenizer.Tokens[j].DocPos.Line)) then
    begin
      P := FTokenizer.Tokens[j].DocPos;
      Inc(P.Column, FTokenizer.Tokens[j].TextLength);
    end;
    FContext.RaiseExceptionFmt(eSyntaxError, 'Expected %s but found %s',
      [TokenDescr(Token), Current.Describe], P);
  end;
  Next();
end;

// -----------------------------------------------------------------------------
//  Pascal operator precedence (higher number = tighter binding)
// -----------------------------------------------------------------------------

function TPascalParser.GetPascalPrecedence(Token: ETokenKind): Int8;
begin
  case Token of
    tkDOT, tkLSQUARE, tkDEREF, tkLPARENTHESES: Result := 9;
    tkAT:                          Result := 8;
    tkNOT:                         Result := 7;
    tkPOW:                         Result := 6;
    tkMUL, tkDIV, tkMOD,
    tkAND, tkSHL, tkSHR, tkKW_AS:  Result := 5;
    tkPLUS, tkMINUS,
    tkOR, tkXOR:                   Result := 4;
    tkEQ, tkNE, tkLT, tkLTE,
    tkGT, tkGTE, tkIN, tkKW_IS:    Result := 3;
    tkASGN:                        Result := 2;
    tkPLUS_ASGN, tkMINUS_ASGN, tkMUL_ASGN, tkDIV_ASGN:
      Result := 2;
  else
    Result := -1;
  end;
end;

function TPascalParser.GetPascalAssoc(Token: ETokenKind): Int8;
begin
  case Token of
    tkASGN, tkPOW, tkNOT, tkAT: Result := 0; // right-associative
  else
    Result := 1;
  end;
end;

function TPascalParser.IsPascalUnary(Token: ETokenKind): Boolean;
begin
  Result := Token in [tkNOT, tkAT, tkMINUS, tkPLUS];
end;

// -----------------------------------------------------------------------------
//  Helpers
// -----------------------------------------------------------------------------

procedure TPascalParser.ParseVisibilitySection(var Vis: EFieldVisibility; var IsStrict: Boolean);
var S: string;
begin
  IsStrict := False;
  S := XprCase(Current.Value);
  if S = 'strict' then
  begin
    IsStrict := True;
    Next();
    S := XprCase(Current.Value);
    if not ((S = 'private') or (S = 'protected')) then Exit;
  end;
  if S = 'private' then Vis := fvPrivate
  else if S = 'protected' then Vis := fvProtected
  else Vis := fvPublic; // public, published
  Next();
end;

function TPascalParser.IsVisibility: Boolean;
var S: string;
begin
  if Current.Token <> tkIDENT then Exit(False);
  S := XprCase(Current.Value);
  Result := (S = 'private') or (S = 'public') or (S = 'protected') or
            (S = 'published') or (S = 'strict');
end;

{ Consume one Pascal routine modifier and return its lowercase name.
  Sets IsForward = True when the modifier is 'forward'.
  Returns '' and does not advance when no modifier is present. }
function TPascalParser.ConsumeModifier(out IsForward: Boolean): string;
var S: string; IsExternal: Boolean;
begin
  IsForward := False;
  Result := '';

  // Token-based modifiers
  if Current.Token = tkKW_OVERLOAD then begin Next(); NextIf(tkSEMI); Exit('overload'); end;
  if Current.Token = tkKW_OVERRIDE then begin Next(); NextIf(tkSEMI); Exit('override'); end;

  // FPC's [external name 'X'] / [public, alias: 'X']
  if Current.Token = tkLSQUARE then
  begin
    IsExternal := False;
    while not (Current.Token in [tkRSQUARE, tkUNKNOWN]) do
    begin
      if (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'external') then IsExternal := True;
      Next();
    end;
    Consume(tkRSQUARE);
    NextIf(tkSEMI);
    IsForward := IsExternal;
    if IsExternal then Exit('external');
    Exit('public');
  end;

  if Current.Token <> tkIDENT then Exit;
  S := XprCase(Current.Value);

  case S of
    // not reserved in Pascal: also names
    'overload', 'override':
      begin Next(); NextIf(tkSEMI); Result := S; end;
    'inline', 'jit', 'jitlow',
    'virtual', 'dynamic', 'abstract', 'reintroduce',
    'stdcall', 'cdecl', 'winapi', 'pascal', 'register', 'safecall',
    'static', 'deprecated', 'experimental', 'platform',
    'assembler', 'nostackframe', 'saveregisters', 'noreturn':
      begin Next(); NextIf(tkSEMI); Result := S; end;
    'forward':
      begin Next(); NextIf(tkSEMI); IsForward := True; Result := 'forward'; end;
    'external':
      begin
        Next();
        // optional library name string and optional 'name' clause:
        // `external 'lib'` calls the routine in that library (see ParseRoutine)
        FExternalLib := '';
        FExternalName := '';
        if Current.Token in [tkSTRING, tkCHAR] then
        begin
          FExternalLib := Current.Value;
          Next();
        end;
        if NextIfIdent('name') then
          if Current.Token in [tkSTRING, tkCHAR] then
          begin
            FExternalName := Current.Value;
            Next();
          end;
        NextIf(tkSEMI);
        // no body follows: a header, like a forward declaration
        IsForward := True;
        Result := 'external';
      end;
    'message', 'dispid', 'index':
      begin
        Next();
        if not (Current.Token in [tkSEMI, tkKW_END, tkUNKNOWN]) then
          ParseExpression(); // consume and discard argument
        NextIf(tkSEMI);
        Result := S;
      end;
  end;
end;

{ The record constructor whose header starts at Current (constructor Name(..)):
  the static function !TRec.Name(args): TRec that makes the record and calls
  its __ctor_Name(args) on it. Current is left where it was. }
function TPascalParser.RecordCtorWrapper(const RecName: string): XTree_Node;
var
  SavedPos, n, k: Int32;
  Doc: TDocPos;
  CtorName: string;
  Names: TStringArray;
  Pass: TPassArgsBy;
  Types: XTypeArray;
  Defs, CallArgs: XNodeArray;
  HasDefs, IsRef, MayUntype: Boolean;
  PT, RecT: XType;
  D: XTree_Node;
  Call: XTree_Invoke;
  Fn: XTree_Function;
begin
  SavedPos := FPos;
  Doc := DocPos;
  Names := nil; Pass := nil; Types := nil; Defs := nil; HasDefs := False;
  try
    Next(); // constructor
    CtorName := Current.Value;
    Next();
    if NextIf(tkLPARENTHESES) then
    begin
      while Current.Token <> tkRPARENTHESES do
      begin
        ParsePassing(IsRef, MayUntype);
        n := 0;
        repeat
          Names += Current.Value;
          Inc(n);
          Consume(tkIDENT);
        until not NextIf(tkCOMMA);
        PT := ParseParamType(IsRef, MayUntype);
        D := nil;
        if NextIf(tkEQ) or NextIf(tkASGN) then
        begin
          D := ParseExpression();
          HasDefs := True;
        end;
        for k := 1 to n do
        begin
          Types += PT;
          if IsRef then Pass += pbRef else Pass += pbCopy;
          Defs += D;
        end;
        if not NextIf(tkSEMI) then Break;
      end;
    end;
  finally
    FPos := SavedPos;
  end;

  RecT := XType.Create(xtUnknown);
  RecT.Name := RecName;
  FContext.AddManagedType(RecT);

  SetLength(CallArgs, Length(Names));
  for k := 0 to High(Names) do
    CallArgs[k] := XTree_Identifier.Create(Names[k], FContext, Doc);
  Call := XTree_Invoke.Create(XTree_Identifier.Create('__ctor_' + CtorName, FContext, Doc), CallArgs, FContext, Doc);
  Call.SelfExpr := XTree_Identifier.Create('Result', FContext, Doc);
  Fn := XTree_Function.Create('!' + RecName + '.' + CtorName, Names, Pass, Types, RecT,
                              XTree_ExprList.Create([Call], FContext, Doc), FContext, Doc);
  if HasDefs then Fn.ArgDefaults := Defs;
  Result := Fn;
end;

{ Skip a method stub in a class body - header only, no begin..end block.
  On entry Current points at the procedure/function/constructor/destructor token. }
procedure TPascalParser.SkipMethodStub(const ClsName: string = '');
var
  depth, ParamPos: Int32; IsForward, IsOp, IsCtor, HasDefault: Boolean; ModName: string;
  MName, Mods: string;
begin
  IsOp := Current.Token = tkKW_OPERATOR;
  IsCtor := Current.Token = tkKW_CONSTRUCTOR;
  Next(); // consume the method-kind token

  MName := '';
  // operator = (a, b: T): Boolean - the operator symbol
  if IsOp and not (Current.Token in [tkIDENT, tkLPARENTHESES]) then
    Next();
  // Optional qualified name: ClassName.MethodName
  if Current.Token = tkIDENT then
  begin
    MName := Current.Value;
    Next(); // method name
  end;

  if (Current.Token = tkDOT) and (Peek(1).Token = tkIDENT) then
  begin
    Next(); // consume dot
    MName := Current.Value;
    Next(); // consume method name after dot
  end;

  // Generic type params: <T, U>
  if Current.Token = tkLT then
  begin
    Next(); depth := 1;
    while (depth > 0) and (Current.Token <> tkUNKNOWN) do
    begin
      if Current.Token = tkLT then Inc(depth)
      else if Current.Token = tkGT then Dec(depth);
      if depth > 0 then Next();
    end;
    if Current.Token = tkGT then Next();
  end;

  // Parameter list
  if Current.Token = tkLPARENTHESES then
  begin
    ParamPos := FPos;
    HasDefault := False;
    Next(); depth := 1;
    while (depth > 0) and (Current.Token <> tkUNKNOWN) do
    begin
      if Current.Token = tkLPARENTHESES then Inc(depth)
      else if Current.Token = tkRPARENTHESES then Dec(depth)
      else if (depth = 1) and (Current.Token in [tkEQ, tkASGN]) then HasDefault := True;
      if depth > 0 then Next();
    end;
    // the body may leave the defaults out: it takes them from here
    if HasDefault and (ClsName <> '') and (MName <> '') then
    begin
      FStubParamNames += XprCase(ClsName + '.' + MName);
      SetLength(FStubParamPos, Length(FStubParamPos) + 1);
      FStubParamPos[High(FStubParamPos)] := ParamPos;
    end;
    if Current.Token = tkRPARENTHESES then Next();
  end;

  // Return type for functions
  if Current.Token = tkCOLON then
  begin
    Next();
    ParseTypeDefinition(); // consume & discard
  end;

  NextIf(tkSEMI);

  // Modifiers
  Mods := '';
  repeat
    ModName := ConsumeModifier(IsForward);
    if ModName <> '' then Mods := Mods + ModName + ';';
  until ModName = '';

  // a method of the type from here on, so a bare call of it in an earlier
  // body (y := Get, Get's body further down) is a call on Self
  if (ClsName <> '') and (MName <> '') and not (IsOp or IsCtor) then
    FTypeMethods += XprCase(ClsName + '.' + MName);

  // Store modifiers from the class stub to be applied later during implementation
  if (ClsName <> '') and (Mods <> '') and (MName <> '') then
  begin
    SetLength(FMethodStubs, Length(FMethodStubs) + 1);
    FMethodStubs[High(FMethodStubs)].Name := XprCase(ClsName + '.' + MName);
    FMethodStubs[High(FMethodStubs)].Modifiers := Mods;
  end;
end;

// -----------------------------------------------------------------------------
//  ParseProgram  –  handles program / unit / library preambles
// -----------------------------------------------------------------------------

// interface, implementation, initialization, finalization: end a declaration block
function TPascalParser.IsSectionWord(): Boolean;
var S: string;
begin
  if Current.Token <> tkIDENT then Exit(False);
  S := XprCase(Current.Value);
  Result := (S = 'interface') or (S = 'implementation') or
            (S = 'initialization') or (S = 'finalization');
end;

function TPascalParser.ParseProgram(): XTree_Node;
var
  RootNodes: XNodeArray;
  DeclNodes: XNodeArray;
  i, k: Int32;
  UName, S, UnitIdent: string;
  ImportNode: XTree_ImportUnit;
  IsUnit: Boolean;
  InHost: Boolean; // source of the host's is in front of the program, and this is it
  // a unit's sections: interface, implementation, initialization, finalization
  Sections: array[0..3] of XNodeArray;
  Section: Int32;
  Lists: array[0..3] of XTree_ExprList;

  procedure ParseProgramName();
  begin
    if (Current.Token in [tkKW_PROGRAM, tkKW_SPECIALIZE {reused}]) or
       NextIfIdent('library') then
    begin
      if Current.Token in [tkKW_PROGRAM] then Next();
      if Current.Token = tkIDENT then Next(); // name
      NextIf(tkSEMI);
    end;
  end;

  // a statement of the program, after the types that it specializes in place
  procedure AddStatement(Stmt: XTree_Node);
  var Spec: XTree_Node;
  begin
    for Spec in FPendingSpecs do RootNodes += Spec;
    FPendingSpecs := nil;
    RootNodes += Stmt;
  end;

  // statements up to `finalization`, `end.` or the end of the file
  procedure ParseSectionStatements();
  begin
    while not (Current.Token = tkUNKNOWN) do
    begin
      if (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'finalization') then Break;
      if Current.Token = tkKW_END then begin Next(); NextIf(tkDOT); Break; end;
      if Current.Token = tkSEMI then begin Next(); Continue; end;
      AddStatement(ParseListStatement());
      NextIf(tkSEMI);
    end;
  end;

  // moves what was parsed so far into the current section of a unit
  procedure FlushSection();
  var j: Int32;
  begin
    if not IsUnit then Exit;
    for j := 0 to High(RootNodes) do
      Sections[Section] += RootNodes[j];
    SetLength(RootNodes, 0);
  end;

  procedure EnterSection(Index: Int32);
  begin
    FlushSection();
    if IsUnit and (Index < Section) then
      FContext.RaiseExceptionFmt('`%s` cannot come here: the sections of a unit are interface, implementation, initialization and finalization, in that order',
        [Current.Value], DocPos);
    Section := Index;
    FInInterface := IsUnit and (Index = 0);
    FInPrivate   := IsUnit and (Index > 0);
    // the types declared while parsing (enums) are as private as the others
    if FInPrivate then
      FContext.PrivateNamespace := FContext.PrivateNamespaceOf(UnitIdent);
    FContext.DeclarePrivate := FInPrivate;
  end;

begin
  SetLength(RootNodes, 0);
  IsUnit := False;
  UnitIdent := '';
  Section := 0;
  for k := 0 to 3 do Sections[k] := nil;
  FInInterface := False;
  InHost := False;
  for i := 0 to High(FTokenizer.Tokens) do
    if (FTokenizer.Tokens[i].Token = tkDIRECTIVE) and (FTokenizer.Tokens[i].Value = PROGRAM_START) then
    begin
      InHost := True;
      Break;
    end;

  // program / unit / library Name;
  if (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'unit') then
  begin
    Next();
    IsUnit := True;
    UnitIdent := Current.Value;
    Consume(tkIDENT);
    while NextIf(tkDOT) do  // dotted unit names: Geometry.Shapes
    begin
      UnitIdent += '.' + Current.Value;
      Consume(tkIDENT);
    end;
    Insert(XprCase(UnitIdent), FUsedUnits, Length(FUsedUnits));
    NextIf(tkSEMI);
    // declarations before `interface` count as interface
    FInInterface := True;
  end
  else
    ParseProgramName();

  // Top-level parse loop - handles both flat programs and units with
  // interface / implementation sections.
  while not (Current.Token in [tkUNKNOWN]) do
  begin
    if Current.Token = tkDIRECTIVE then
    begin
      RootNodes += ParseDirective();
      // behind the host's source
      if RootNodes[High(RootNodes)] is XTree_ProgramStart then
      begin
        InHost := False;
        FClasses := nil;
        ParseProgramName();
      end;
      Continue;
    end;

    // behind an include or a plugin's declarations
    if FLape and (Current.Token = tkKW_PROGRAM) then
    begin
      ParseProgramName();
      Continue;
    end;

    // -- interface / implementation / initialization / finalization --
    if Current.Token = tkIDENT then
    begin
      S := XprCase(Current.Value);

      if S = 'interface' then begin EnterSection(0); Next(); Continue; end;
      if S = 'implementation' then begin EnterSection(1); Next(); Continue; end;

      if S = 'initialization' then
      begin
        DropRest();
        EnterSection(2);
        Next();
        ParseSectionStatements();
        Continue;
      end;

      if S = 'finalization' then
      begin
        DropRest();
        EnterSection(3);
        Next();
        ParseSectionStatements();
        Break;
      end;

      if S = 'uses' then
      begin
        Next(); // consume 'uses'
        repeat
          // Support dotted unit names: System.SysUtils
          UName := Current.Value;
          Consume(tkIDENT);
          while NextIf(tkDOT) do
          begin
            UName += '.' + Current.Value;
            Consume(tkIDENT);
          end;
          // Optional 'in <filename>'
          if NextIfIdent('in') then
          begin
            if Current.Token = tkSTRING then Next(); // skip filename
          end;
          // its names are both `UName.X` and, unless something hides them, `X`
          ImportNode := XTree_ImportUnit.Create(UName, UName, FContext, DocPos);
          ImportNode.UsesUnit := True;
          RootNodes += ImportNode;
          Insert(XprCase(UName), FUsedUnits, Length(FUsedUnits));
        until not NextIf(tkCOMMA);
        NextIf(tkSEMI);
        Continue;
      end;
    end;

    if Current.Token = tkKW_BEGIN then
    begin
      // in the host's source it is no more than statements
      if InHost then
      begin
        AddStatement(ParseBlock());
        NextIf(tkSEMI);
        Continue;
      end;

      DropRest();
      // a unit's `begin ... end.` is its initialization
      if IsUnit then EnterSection(2);
      AddStatement(ParseBlock());
      NextIf(tkDOT); // end.
      Break;
    end;

    // a unit without initialization ends with `end.`
    if IsUnit and (Current.Token = tkKW_END) then
    begin
      Next();
      NextIf(tkDOT);
      Break;
    end;

    if (Current.Token in [tkKW_TYPE, tkKW_VAR, tkKW_CONST,
                          tkKW_FUNC, tkKW_OPERATOR, tkKW_CONSTRUCTOR, tkKW_PROPERTY]) or
       ((Current.Token = tkKW_CLASS) and
        (Peek(1).Token in [tkKW_FUNC, tkKW_OPERATOR, tkKW_CONSTRUCTOR, tkKW_PROPERTY])) then
    begin
      DeclNodes := ParseDeclarations();
      for i := 0 to High(DeclNodes) do
        RootNodes += DeclNodes[i];
      Continue;
    end;

    // Explicit identifier checks for routine implementations parsed globally
    if Current.Token = tkIDENT then
    begin
      S := XprCase(Current.Value);
      if (S = 'procedure') or (S = 'function') or (S = 'constructor') or (S = 'destructor') then
      begin
        DeclNodes := ParseDeclarations();
        for i := 0 to High(DeclNodes) do
          RootNodes += DeclNodes[i];
        Continue;
      end;
    end;

    // label declarations at program level - silently skip
    if (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'label') then
    begin
      Next();
      while Current.Token in [tkIDENT, tkINTEGER] do
      begin
        Next();
        if not NextIf(tkCOMMA) then Break;
      end;
      NextIf(tkSEMI);
      Continue;
    end;

    // Anything else is unexpected - try to recover by skipping
    if Current.Token in [tkDOT, tkSEMI] then begin Next(); Continue; end;

    // Lape runs statements written between declarations, outside begin..end
    if Current.Token in [tkIDENT, tkKW_IF, tkKW_FOR, tkKW_WHILE, tkKW_REPEAT, tkKW_CASE, tkKW_TRY, tkKW_WITH] then
    begin
      AddStatement(ParseStatement());
      NextIf(tkSEMI);
      Continue;
    end;

    FContext.RaiseExceptionFmt(
      'Unexpected token in top-level: `%s`', [Current.ToString], DocPos);
  end;

  FInInterface := False;
  FInPrivate   := False;
  FContext.PrivateNamespace := '';
  FContext.DeclarePrivate   := False;
  if IsUnit then
    FlushSection();

  // Simba's TMap, THeap and so on are there without asking. In front of all
  // else, so what the program declares by those names hides them.
  if FLape then
  begin
    ImportNode := XTree_ImportUnit.Create('system/containers.pas', '', FContext, DocPos);
    ImportNode.UsesUnit := True;
    if IsUnit then Insert(XTree_Node(ImportNode), Sections[0], 0)
    else           Insert(XTree_Node(ImportNode), RootNodes, 0);
    ImportNode := XTree_ImportUnit.Create('system/lape.xpr', '', FContext, DocPos);
    ImportNode.UsesUnit := True;
    if IsUnit then Insert(XTree_Node(ImportNode), Sections[0], 0)
    else           Insert(XTree_Node(ImportNode), RootNodes, 0);
  end;

  if IsUnit then
  begin
    for k := 0 to 3 do
      if Sections[k] <> nil then
        Lists[k] := XTree_ExprList.Create(Sections[k], FContext, DocPos)
      else
        Lists[k] := nil;
    // the root is always a statement list (CompileAST relies on it)
    Exit(XTree_ExprList.Create([XTree_Unit.Create(UnitIdent, Lists[0], Lists[1], Lists[2], Lists[3], FContext, DocPos)], FContext, DocPos));
  end;

  Result := XTree_ExprList.Create(RootNodes, FContext, DocPos);
end;

// -----------------------------------------------------------------------------
//  ParseDeclarations
// -----------------------------------------------------------------------------

function TPascalParser.ParseDeclarations(): XNodeArray;
var
  FuncNode: XTree_Node;
  S: string;
begin
  Result := nil;

  // class function TFoo.Bar / class operator TRec.=: the implementation of a
  // method declared with `class`
  if (Current.Token = tkKW_CLASS) and
     (Peek(1).Token in [tkKW_FUNC, tkKW_OPERATOR, tkKW_CONSTRUCTOR, tkKW_PROPERTY]) then
    Next();

  if Current.Token = tkIDENT then
  begin
    S := XprCase(Current.Value);
    if (S = 'procedure') or (S = 'function') or (S = 'constructor') or (S = 'destructor') then
    begin
      FuncNode := ParseRoutine(S = 'function', S = 'constructor', FInInterface);
      if FuncNode <> nil then Result += FuncNode;
      Result := FPendingSpecs + Result + FPostRoutines;
      FPendingSpecs := nil;
      FPostRoutines := nil;
      Exit;
    end;
  end;

  case Current.Token of
    tkKW_TYPE:        Result := ParseTypeBlock();
    tkKW_VAR:         Result := ParseVarBlock(False);
    tkKW_CONST:       Result := ParseVarBlock(True);
    tkKW_FUNC, tkKW_OPERATOR, tkKW_PROPERTY:
      begin
        FuncNode := ParseRoutine(XprCase(Current.Value) = 'function', False, FInInterface);
        if FuncNode <> nil then Result += FuncNode;
      end;
    tkKW_CONSTRUCTOR:
      begin
        FuncNode := ParseRoutine(False, True);
        if FuncNode <> nil then Result += FuncNode;
        Result += FPostRoutines;
        FPostRoutines := nil;
      end;
  else
    FContext.RaiseExceptionFmt(
      'Unexpected token in declarations: `%s`', [Current.ToString], DocPos);
  end;

  // types specialized in place go before the declarations that use them
  if FPendingSpecs <> nil then
  begin
    Result := FPendingSpecs + Result;
    FPendingSpecs := nil;
  end;
end;

function TPascalParser.ParseDirective(): XTree_Node;
var
  DirText, Cmd, Arg: string;
  Tok: TToken;
begin
  Tok := Current;
  SplitDirective(Tok.Value, Cmd, Arg, DirText);

  // Only include directives stay in the token stream; Next() applies the rest.
  if (Cmd = 'i') or (Cmd = 'include') or (Cmd = 'include_once') then
  begin
    Next(); // consume tkDIRECTIVE
    // Strip quotes if they exist
    if (Length(Arg) >= 2) and ((Arg[1] = '''') or (Arg[1] = '"')) and (Arg[Length(Arg)] = Arg[1]) then
      Arg := Copy(Arg, 2, Length(Arg) - 2);

    // Alias '' natively forces Express to import it into the current scope (import as *)
    Result := XTree_ImportUnit.Create(Arg, '', FContext, Tok.DocPos);
  end
  else if Cmd = PROGRAM_START then
  begin
    Next();
    Result := XTree_ProgramStart.Create(FContext, Tok.DocPos);
  end
  else
  begin
    HandleDirective(Tok);
    Next();
    Result := XTree_Pass.Create(FContext, Tok.DocPos);
  end;
end;

// -----------------------------------------------------------------------------
//  Type declarations
// -----------------------------------------------------------------------------

function TPascalParser.ParseTypeBlock(): XNodeArray;
var
  TypeName, GenericParams, SourceName, MangledName: string;
  ExplicitTypes: XTypeArray;
  IsGeneric: Boolean;
  Doc: TDocPos;
  BaseType: XType;
  PtrType: XType_Pointer;
  GenericType, TypeDecl: XTree_TypeDecl;
  Nested: XNodeArray;
  ClassNode: XTree_Node;
  SetT: XType;
  Scoped: Boolean;
  i, j: Int32;
  OuterParams: TStringArray;
begin
  Result := nil;
  OuterParams := FGenericParamNames;
  Next(); // consume 'type'

  while ((Current.Token = tkIDENT) and not IsSectionWord() and not IsVisibility() and not AtAssembler()) or
        ((Current.Token = tkKW_GENERIC) and (Peek(1).Token = tkIDENT)) do
  begin
    // the calling convention of a procedure type: TF = function(..): T; cdecl;
    if (Current.Token = tkIDENT) and (Peek(1).Token in [tkSEMI, tkKW_END]) then
      case XprCase(Current.Value) of
        'cdecl', 'stdcall', 'register', 'pascal', 'safecall', 'winapi', 'mwpascal':
          begin
            Next(); NextIf(tkSEMI);
            Continue;
          end;
      end;
    NextIf(tkKW_GENERIC); // FPC: generic TFoo<T> = ...
    Doc := DocPos;
    TypeName := Current.Value;
    Next();

    // Generic parameter list:  TFoo<T, U> = ...
    GenericParams := '';
    IsGeneric := False;
    if Current.Token = tkLT then
    begin
      Next(); // consume '<'
      IsGeneric := True;
      while Current.Token in [tkIDENT, tkINTEGER] do
      begin
        if GenericParams <> '' then GenericParams += ',';
        GenericParams += Current.Value;
        Next();
        if not NextIf(tkCOMMA) then Break;
      end;
      if Current.Token = tkGT then Next(); // consume '>'
    end;

    Consume(tkEQ);
    FGenericParamNames := OuterParams;
    if IsGeneric then FGenericParamNames := JoinNames(OuterParams, GenericParams.Split(','));

    // specialize TList<Integer>
    if Current.Token = tkKW_SPECIALIZE then
    begin
      Next(); // consume 'specialize'
      SourceName := Current.Value;
      Consume(tkIDENT);
      // Handle dotted source names
      while NextIf(tkDOT) do
      begin
        SourceName += '.' + Current.Value;
        Consume(tkIDENT);
      end;
      SetLength(ExplicitTypes, 0);
      if Current.Token = tkLT then
      begin
        Next();
        repeat
          SetLength(ExplicitTypes, Length(ExplicitTypes) + 1);
          ExplicitTypes[High(ExplicitTypes)] := ParseTypeDefinition();
        until not NextIf(tkCOMMA);
        if Current.Token = tkGT then Next();
      end;
      Result += XTree_Specialize.CreateTypeSpec(TypeName, SourceName, ExplicitTypes, FContext, Doc);
      NextIf(tkSEMI);
      Continue;
    end;

    // class / object declaration, interface
    if ((Current.Token = tkKW_CLASS) and (Peek(1).Token <> tkKW_OF)) or
       ((Current.Token = tkIDENT) and (XprCase(Current.Value) = 'interface')) then
    begin
      ClassNode := ParseClassDecl(TypeName, GenericParams);
      Result += FPendingSpecs; FPendingSpecs := nil;
      Result += ClassNode;
      NextIf(tkSEMI);
      Continue;
    end;

    // set of (a, b = 5): the enum is declared in place, its members are global.
    // Lape's set of enum(a, b): they are members of the set's name.
    if (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'set') and (Peek(1).Token = tkKW_OF) and
       ((Peek(2).Token = tkLPARENTHESES) or
        ((Peek(2).Token = tkIDENT) and (XprCase(Peek(2).Value) = 'enum') and (Peek(3).Token = tkLPARENTHESES))) then
    begin
      Next(); Next();
      Scoped := NextIfIdent('enum');
      Result += ParseEnum('!' + TypeName + '.elem', Scoped);
      SetT := SameType(TypeName, FContext.NewSetType(FContext.GetType('!' + TypeName + '.elem'), 0, 255, DocPos));
      Result += XTree_TypeDecl.Create(TypeName, SetT, FContext, Doc);
      SetLength(FNamedTypes, Length(FNamedTypes) + 1);
      FNamedTypes[High(FNamedTypes)].Name := XprCase(TypeName);
      FNamedTypes[High(FNamedTypes)].Local := FRoutineDepth > 0;
      FNamedTypes[High(FNamedTypes)].T    := SetT;
      NextIf(tkSEMI);
      Continue;
    end;

    // enum:  (a, b)  or Lape's scoped  enum(a, b)
    if Current.Token = tkLPARENTHESES then
    begin
      Result += ParseEnum(TypeName, False);
      NextIf(tkSEMI);
      Continue;
    end;
    if (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'enum') and
       (Peek(1).Token = tkLPARENTHESES) then
    begin
      Next();
      Result += ParseEnum(TypeName, True);
      NextIf(tkSEMI);
      Continue;
    end;

    // pointer: PFoo = ^TFoo
    if Current.Token = tkDEREF then
    begin
      Next(); // consume '^'
      if (Current.Token = tkIDENT) and (Peek(1).Token = tkSEMI) and (FContext.GetType(Current.Value) <> nil) and
         IsDeclaredBelow(Current.Value) then
      begin
        BaseType      := XType.Create(xtUnknown);
        BaseType.Name := Current.Value;
        FContext.AddManagedType(BaseType);
        Next();
      end else
        BaseType := ParseTypeDefinition();
      PtrType := XType_Pointer.Create(BaseType);
      FContext.AddManagedType(PtrType);
      PtrType := SameType(TypeName, PtrType) as XType_Pointer;
      SetLength(FNamedTypes, Length(FNamedTypes) + 1);
      FNamedTypes[High(FNamedTypes)].Name := XprCase(TypeName);
      FNamedTypes[High(FNamedTypes)].Local := FRoutineDepth > 0;
      FNamedTypes[High(FNamedTypes)].T    := PtrType;
      Result += XTree_TypeDecl.Create(TypeName, PtrType, FContext, Doc);
      NextIf(tkSEMI);
      Continue;
    end;

    // Anything else: record, array, named type alias, …
    if IsGeneric then
    begin
      // We have a generic alias/type for other types.
      FRecordName := TypeName;
      BaseType := ParseTypeDefinition();
      FRecordName := '';
      // of its own types, those that depend on the parameters are declared by
      // each specialization only
      Nested := FContext.DependentTypes(FPendingTypes, GenericParams.Split(','));
      j := 0;
      for i := 0 to High(FPendingTypes) do
        if (j <= High(Nested)) and (Nested[j] = FPendingTypes[i]) then Inc(j)
        else Result += FPendingTypes[i];
      FPendingTypes := nil;
      Result += FPendingSpecs; FPendingSpecs := nil;
      GenericType := XTree_TypeDecl.Create(TypeName, BaseType, FContext, Doc);
      GenericType.TypeParams := GenericParams.Split(',');
      SetLength(GenericType.TypeConstraints, Length(GenericType.TypeParams));
      Result += GenericType;
      if BaseType is XType_Record then
      begin
        GenericType.OwnTypes := Nested;
        Insert(GenericType, FGenericRecords, Length(FGenericRecords));
        // its properties are specialized with it, like its methods
        GenericType.Methods += FPendingProps; FPendingProps := nil;
      end;
    end else
    begin
      FPendingConsts := nil;
      FPendingNames := nil;
      FLastRecordParent := '';
      FRecordName := TypeName;
      FDistinct := False;
      BaseType := SameType(TypeName, ParseTypeDefinition());
      FRecordName := '';
      Result += FPendingTypes; FPendingTypes := nil;
      if FLastRecordParent <> '' then
      begin
        FRecParentKeys += XprCase(TypeName);
        FRecParentVals += XprCase(FLastRecordParent);
      end;
      // record constants become globals '!Type.Name'; a child record sees its parent's
      for i := 0 to High(FPendingNames) do
      begin
        XTree_VarDecl(FPendingConsts[i]).Variables.Data[0].Name := '!' + TypeName + '.' + FPendingNames[i];
        Result += FPendingConsts[i];
        FTypeConstKeys += XprCase(TypeName + '.' + FPendingNames[i]);
        FTypeConstNames += '!' + TypeName + '.' + FPendingNames[i];
      end;
      FPendingConsts := nil;
      FPendingNames := nil;
      SetLength(FNamedTypes, Length(FNamedTypes) + 1);
      FNamedTypes[High(FNamedTypes)].Name := XprCase(TypeName);
      FNamedTypes[High(FNamedTypes)].Local := FRoutineDepth > 0;
      FNamedTypes[High(FNamedTypes)].T    := BaseType;
      // (it is not the type that it is made of)
      if FDistinct then FNamedTypes[High(FNamedTypes)].T := NamedPlaceholder(TypeName);
      Result += FPendingSpecs; FPendingSpecs := nil;
      // messages name it, instead of listing its fields
      if (BaseType is XType_Record) and (BaseType.Name = '') then BaseType.Name := TypeName;
      TypeDecl := XTree_TypeDecl.Create(TypeName, BaseType, FContext, Doc);
      TypeDecl.Distinct := FDistinct;
      FDistinct := False;
      Result += TypeDecl;
      Result += FPendingProps; FPendingProps := nil;
    end;

    NextIf(tkSEMI);
  end;

  FGenericParamNames := OuterParams;

  // PNode = ^TNode before TNode: point each such pointer at the type it names
  for i := 0 to High(FNamedTypes) do
    if (FNamedTypes[i].T is XType_Pointer) and not (FNamedTypes[i].T is XType_Array) and
       (XType_Pointer(FNamedTypes[i].T).ItemType <> nil) and
       (XType_Pointer(FNamedTypes[i].T).ItemType.BaseType = xtUnknown) then
      XType_Pointer(FNamedTypes[i].T).ItemType := ResolveParseType(XType_Pointer(FNamedTypes[i].T).ItemType);
  // and each record field typed by such a name before it was declared
  for i := 0 to High(FNamedTypes) do
    if (FNamedTypes[i].T is XType_Record) and not (FNamedTypes[i].T is XType_Set) then
      with XType_Record(FNamedTypes[i].T) do
        for j := 0 to FieldTypes.High do
          if (FieldTypes.Data[j] <> nil) and (FieldTypes.Data[j].BaseType = xtUnknown) then
            FieldTypes.Data[j] := ResolveParseType(FieldTypes.Data[j]);
end;

// `set of T`, after `set of`: T is a type, an integer or char subrange, or (in a
// type block) an enum written in place.
// In front of a parameter's name: var, out, const or constref
procedure TPascalParser.ParsePassing(out IsRef, MayUntype: Boolean);
begin
  IsRef     := NextIf(tkKW_VAR) or NextIf(tkKW_REF) or NextIfIdent('out');
  MayUntype := IsRef;
  // constref is read-only: passing it by value is the same, and lets calls convert
  if NextIf(tkKW_CONST) or NextIfIdent('constref') then
  begin
    IsRef     := False;
    MayUntype := True;
  end;
end;

// Behind it. One with such a word needs no type, and then it is the address of
// any variable.
function TPascalParser.ParseParamType(var IsRef: Boolean; MayUntype: Boolean): XType;
begin
  if MayUntype and (Current.Token in [tkSEMI, tkRPARENTHESES]) then
  begin
    IsRef := True;
    Exit(FContext.UntypedVar());
  end;
  Consume(tkCOLON);
  Result := ParseTypeDefinition();
end;

function TPascalParser.ParseSetOf(): XType;
begin
  // set of TEnum, set of 1..255, set of 'a'..'z'
  Result := FContext.NewSetType(ResolveParseType(ParseTypeDefinition()), 0, 255, DocPos);
end;

(*
  At `Unit.Name` (or `A.B.Name` for unit A.B) where Unit is a used unit:
  skips the unit's name and the dot, leaves Name current, and returns the
  unit's namespace prefix. Otherwise returns '' and moves nothing. The
  longest used name wins.
*)
function TPascalParser.UnitQualifier(): string;
var
  i, n, Best: Int32;
  Q: string;
begin
  Result := '';
  if (Length(FUsedUnits) = 0) or (Current.Token <> tkIDENT) or (Peek(1).Token <> tkDOT) then
    Exit;
  Best := 0;
  Q := XprCase(Current.Value);
  n := 0;
  while True do
  begin
    // Q is n+1 identifiers long; it is followed by `.`, then an identifier
    if Peek(2*n+1).Token <> tkDOT then Break;
    if Peek(2*n+2).Token <> tkIDENT then Break;
    for i := 0 to High(FUsedUnits) do
      if FUsedUnits[i] = Q then
      begin
        Best := n + 1;
      end;
    Q += '.' + XprCase(Peek(2*n+2).Value);
    Inc(n);
  end;
  if Best = 0 then Exit;
  Result := '';
  for i := 1 to Best do
  begin
    Result += XprCase(Current.Value);
    if i < Best then Result += '.';
    Next(); Next(); // the name and its dot
  end;
  Result += '::';
end;

// System.Copy, where System is no variable: skips the `System.`, that is True
function TPascalParser.SkipSystem(): Boolean;
begin
  Result := (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'system') and
            (Peek(1).Token = tkDOT) and (Peek(2).Token in [tkIDENT, tkKW_PRINT]) and (StaticTypeOf(
              XTree_Identifier.Create(Current.Value, FContext, DocPos)) = nil);
  if Result then
  begin
    Next(); Next();
  end;
end;

// The X of System.X: Express's own X (system::X), whatever the host or the
// program declares by that name. One that Express has not is a plain name.
function TPascalParser.SystemKey(const Name: string): string;
begin
  Result := Name;
  if FContext.HasSystemName(Name) or MagicMethods.Contains(XprCase(Name)) then
    Result := SYSTEM_NS + Name;
end;

// The type of that name, of this file or known to the compiler; else a type
// of which only the name is known
function TPascalParser.NamedType(const Name: string): XType;
begin
  Result := FContext.GetType(Name);
  if Result = nil then Result := ResolveParseType(NamedPlaceholder(Name));
end;

// Is there a `..` before the type expression that starts here ends?
function TPascalParser.AtSubrange(): Boolean;
var i, Depth: Int32;
begin
  Result := False;
  if not (Current.Token in [tkIDENT, tkINTEGER, tkCHAR, tkMINUS, tkLPARENTHESES]) then Exit;
  if (Current.Token = tkIDENT) and
     not (Peek(1).Token in [tkDOTDOT, tkLPARENTHESES, tkPLUS, tkMINUS, tkMUL, tkDOT]) then Exit;
  Depth := 0;
  i := 0;
  while True do
  begin
    case Peek(i).Token of
      tkDOTDOT: if Depth = 0 then Exit(True);
      tkLPARENTHESES: Inc(Depth);
      tkRPARENTHESES: begin Dec(Depth); if Depth < 0 then Exit; end;
      tkCOMMA: if Depth = 0 then Exit;
      tkSEMI, tkUNKNOWN, tkEQ, tkCOLON, tkASGN, tkKW_END, tkRSQUARE: Exit;
    end;
    Inc(i);
  end;
end;

// A..B, with bounds that are known here
function TPascalParser.ParseSubrange(): XType;
var
  LoNode, HiNode: XTree_Node;
  Lo, Hi: Int64;
  i: Int32;
begin
  LoNode := ParseExpression();
  Consume(tkDOTDOT);
  HiNode := ParseExpression();
  if not (TryConstInt(LoNode, Lo) and TryConstInt(HiNode, Hi)) then
  begin
    // constants of another unit, say: when it compiles
    Result := XType.Create(xtUnknown);
    Result.RangeLoExpr := Pointer(LoNode);
    Result.RangeHiExpr := Pointer(HiNode);
    FContext.AddManagedType(Result);
    Exit;
  end;

  Result := nil;
  if LoNode is XTree_Char then
    Result := FContext.GetType(xtAnsiChar)
  else if LoNode is XTree_Identifier then
  begin
    for i := High(FEnumMemberNames) downto 0 do
      if (Result = nil) and (FEnumMemberNames[i] = XprCase(XTree_Identifier(LoNode).Name)) then
        Result := FEnumMemberTypes[i];
    if Result = nil then
      Result := MemberType(XTree_Identifier(LoNode).Name);
  end;
  if Result = nil then
    if (Hi > High(Int32)) or (Lo < Low(Int32)) then
      Result := FContext.GetType(xtInt64)
    else
      Result := FContext.GetType(xtInt32);
  Result := FContext.SubrangeOf(Result, Lo, Hi);
end;

// A type of which only the name is known
function TPascalParser.NamedPlaceholder(const Name: string): XType;
begin
  Result := XType.Create(xtUnknown);
  Result.Name := Name;
  FContext.AddManagedType(Result);
end;

function TPascalParser.ParseTypeDefinition(): XType;
var
  ArgDefaults: array of TXprVar;
  DefaultVar: TXprVar;
  Inner: XType;
  MayUntype: Boolean;
  Room: XTree_Node;
  MaxLen: Int64;

  // The default of a procedure type's parameter: a constant, as there is no
  // routine it could be a variable of
  function TypeDefault(Expr: XTree_Node; T: XType): TXprVar;
  var V: Int64;
  begin
    Result := NullVar;
    if Expr is XTree_Pointer then
    begin
      Result := FContext.RegConst(Constant(0, xtPointer));
      Result.VarType := FContext.GetType(xtPointer);
    end
    else if (Expr is XTree_Bool) or (Expr is XTree_String) or (Expr is XTree_Char) or (Expr is XTree_Float) then
      Result := Expr.Compile(NullVar, [])
    else if TryConstInt(Expr, V) then
      Result := FContext.RegConst(V)
    else
      FContext.RaiseException('The default value of a parameter in a procedure type must be a constant', DocPos);
  end;

var
  TypeName, MangledName, CallConv: string;
  ExplicitTypes: XTypeArray;
  i: Int32;
  IsFunc, IsRef, OfObject: Boolean;
  ArgTypes: XTypeArray;
  ArgPass: TPassArgsBy;
  RetType, PType: XType;
  Idents: TStringArray;
  isPacked, IsSys: Boolean;
  ParentRec: XType_Record;
  RecNames: XStringList;
  RecTypes: XTypeList;
begin
  isPacked := False;

  // TFoo = type TBar is a type of its own: TBar's methods are its as well, not
  // the other way around, and not those of another `type TBar`.
  if NextIf(tkKW_TYPE) then
  begin
    Result := ResolveParseType(ParseTypeDefinition());
    if Result = nil then Exit;
    // of another unit, that is not compiled yet: XTree_TypeDecl makes it then
    if Result.BaseType = xtUnknown then
    begin
      FDistinct := True;
      Exit;
    end;
    PType  := Result;
    // (this parser knows its static arrays by their type)
    if not (PType is XType_StaticArray) then Result := DistinctOf(PType);
    if (Result = nil) or (Result = PType) then Exit(PType);
    FContext.AddManagedType(Result);
    Exit;
  end;

  // file, file of T
  if (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'file') and (FContext.GetType('file') = nil) then
  begin
    Next();
    Result := FContext.GetType('__File');
    if Current.Token <> tkKW_OF then Exit;
    Next();
    TypeName := '';
    if (Current.Token = tkIDENT) and not (Peek(1).Token in [tkDOT, tkLT]) then TypeName := Current.Value;
    PType  := ParseTypeDefinition();
    Result := XType_Record.Create(XType_Record(Result).FieldNames, XType_Record(Result).FieldTypes);
    Result.Name := 'file of ' + PType.ToString();
    FContext.AddManagedType(Result);
    SetLength(FFileTypes, Length(FFileTypes) + 1);
    FFileTypes[High(FFileTypes)].T    := Result;
    FFileTypes[High(FFileTypes)].Item := PType;
    FFileTypes[High(FFileTypes)].ItemName := TypeName;
    Exit;
  end;

  // Subrange:  0..64,  'a'..'z',  clRed..clBlue
  if AtSubrange() then Exit(ParseSubrange());

  // an enum in place: var State: (Off, On)
  if Current.Token = tkLPARENTHESES then
  begin
    Inc(FTempCounter);
    TypeName := '!enum.' + IntToStr(FTempCounter);
    FPendingSpecs += ParseEnum(TypeName, False);
    Exit(FContext.GetType(TypeName));
  end;

  // set of T
  if (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'set') and (Peek(1).Token = tkKW_OF) then
  begin
    Next(); Next();
    Exit(ParseSetOf());
  end;

  // class of TFoo
  if (Current.Token = tkKW_CLASS) and (Peek(1).Token = tkKW_OF) then
  begin
    Next(); Next();
    Exit(FContext.ClassRefOf(ParseTypeDefinition()));
  end;

  if NextIf(tkKW_PACKED) then
  begin
    if Current.Token <> tkKW_RECORD then
      FContext.RaiseException('Can only pack records', DocPos);
    isPacked := True;
  end;

  if Current.Token = tkKW_RECORD then
  begin
    Next();
    // Lape record inheritance: record(TParent) starts with the parent's fields
    ParentRec := nil;
    if NextIf(tkLPARENTHESES) then
    begin
      FLastRecordParent := Current.Value;
      PType := ResolveParseType(ParseTypeDefinition());
      Consume(tkRPARENTHESES);
      if PType is XType_Record then ParentRec := XType_Record(PType)
      else FContext.RaiseException('A record can only extend a record', DocPos);
      // record(TParent); without a body
      if Current.Token = tkSEMI then
      begin
        RecNames.Init([]); RecTypes.Init([]);
        for i := 0 to ParentRec.FieldNames.Size - 1 do
        begin
          RecNames.Add(ParentRec.FieldNames.Data[i]);
          RecTypes.Add(ParentRec.FieldTypes.Data[i]);
        end;
        Result := XType_Record.Create(RecNames, RecTypes);
        XType_Record(Result).Aligned := ParentRec.Aligned;
        FContext.AddManagedType(Result);
        Exit;
      end;
    end;
    Result := ParseRecord(isPacked, ParentRec);
    if not NextIf(tkKW_END) then
      FContext.RaiseException('Expected `end` to close record', DocPos);
  end
  else if Current.Token = tkKW_ARRAY then
  begin
    Next();
    // Static bounds: array[1..10] of ..., array[TEnum] of ..., array[a..b, c..d] of ...
    if Current.Token = tkLSQUARE then
      Exit(ParseStaticArray());

    Consume(tkKW_OF);
    // array of const: an array of TVarRec; a list passed to it may hold
    // anything (see XType_Array.AnyItems)
    if Current.Token = tkKW_CONST then
    begin
      Next();
      Result := XType_Array.Create(FContext.GetType('TVarRec'));
      FContext.AddManagedType(Result);
      Exit;
    end;
    Result := XType_Array.Create(ParseTypeDefinition());
    FContext.AddManagedType(Result);
  end
  else if Current.Token = tkDEREF then
  begin
    // ^T  inside a larger type expression
    Next();
    Result := XType_Pointer.Create(ParseTypeDefinition());
    FContext.AddManagedType(Result);
  end
  else if Current.Token = tkKW_SPECIALIZE then
  begin
    Result := InlineSpecialize();
    // a type that the generic declares
    while (Current.Token = tkDOT) and (Peek(1).Token = tkIDENT) do
    begin
      Next();
      Inner := XType.Create(xtUnknown);
      Inner.Name := Result.Name + '.' + Current.Value;
      FContext.AddManagedType(Inner);
      Result := Inner;
      Next();
    end;
  end
  else if (Current.Token = tkKW_FUNC) or
          ((Current.Token = tkIDENT) and
           ((XprCase(Current.Value) = 'function') or (XprCase(Current.Value) = 'procedure'))) then
  begin
    // Inline function pointer type: function(a, b: Int32): String;
    // `procedure` may come as tkKW_FUNC too: only the word says which it is
    IsFunc := XprCase(Current.Value) = 'function';
    Next(); // consume 'function' or 'procedure'

    SetLength(ArgTypes, 0);
    SetLength(ArgPass, 0);
    RetType := nil;

    if NextIf(tkLPARENTHESES) then
    begin
      while Current.Token <> tkRPARENTHESES do
      begin
        ParsePassing(IsRef, MayUntype);

        // Differentiate between named args "n: Int32" and unnamed args "Int32"
        // (`var Buf` alone is an untyped one, unless Buf is a type)
        if (Current.Token = tkIDENT) and ((Peek(1).Token in [tkCOMMA, tkCOLON]) or
           (MayUntype and (Peek(1).Token in [tkSEMI, tkRPARENTHESES]) and
            (FContext.GetType(Current.Value) = nil) and
            (ResolveParseType(NamedPlaceholder(Current.Value)).BaseType = xtUnknown))) then
        begin
          SetLength(Idents, 0);
          repeat
            Idents += Current.Value;
            Consume(tkIDENT);
          until not NextIf(tkCOMMA);

          PType := ParseParamType(IsRef, MayUntype);
          // AObjectType: T = nil: kept for calls through the type
          DefaultVar := NullVar;
          if NextIf(tkEQ) then DefaultVar := TypeDefault(ParseExpression(), PType);

          for i := 0 to High(Idents) do
          begin
            Insert(DefaultVar, ArgDefaults, Length(ArgDefaults));
            ArgTypes += PType;
            if IsRef then ArgPass += pbRef else ArgPass += pbCopy;
          end;
        end
        else
        begin
          PType := ParseTypeDefinition();
          ArgTypes += PType;
          Insert(NullVar, ArgDefaults, Length(ArgDefaults));
          if IsRef then ArgPass += pbRef else ArgPass += pbCopy;
        end;

        // Arguments can be separated by ';' or ',' in function signatures
        if not (NextIf(tkSEMI) or NextIf(tkCOMMA)) then Break;
      end;
      Consume(tkRPARENTHESES);
    end;

    if IsFunc then
    begin
      Consume(tkCOLON);
      RetType := ParseTypeDefinition();
    end;

    // `of object`: a method bound to its object (@obj.Method), which is a
    // closure; `is nested` is skipped
    OfObject := False;
    if NextIf(tkKW_OF) or NextIfIdent('of') then
    begin
      OfObject := True;
      Next();   // object (a keyword token here)
    end;
    if NextIfIdent('is') then Consume(tkIDENT);

    // `function(..): T; cdecl;`: a native routine, which Express calls
    // through the FFI (an external method, as Express's own `; cdecl` type)
    CallConv := '';
    if (not OfObject) and (Current.Token = tkSEMI) and (Peek(1).Token = tkIDENT) then
      case XprCase(Peek(1).Value) of
        'cdecl', 'stdcall', 'winapi':
          begin
            Next();
            CallConv := XprCase(Current.Value);
            if CallConv = 'winapi' then CallConv := 'stdcall';
            Next();
          end;
      end;

    Result := XType_Method.Create('', ArgTypes, ArgPass, RetType, False);
    XType_Method(Result).ParamDefaults := ArgDefaults;
    if CallConv <> '' then
    begin
      XType_Method(Result).CallingConvention := CallConv;
      Result.BaseType := xtExternalMethod;
    end;
    FContext.AddManagedType(Result);
    if OfObject then
      Result := FContext.NewLambdaType(Result);
  end
  else if Current.Token = tkIDENT then
  begin
    // a used unit's type: Shapes.TVec, or a class's: TFoo.TItem
    IsSys := SkipSystem();
    if IsSys and FContext.SystemTypes.Contains(XprCase(Current.Value)) then TypeName := SYSTEM_NS
    else if IsSys then TypeName := ''
    else TypeName := UnitQualifier();
    if TypeName <> '' then
    begin
      TypeName += Current.Value;
      Next();
    end else
    begin
      TypeName := Current.Value;
      Next();
      while NextIf(tkDOT) do
      begin
        TypeName += '.' + Current.Value;
        Next();
      end;
    end;

    // TList<Integer>: a specialization, as with `specialize`
    if (Current.Token = tkLT) or (FLape and (Current.Token = tkLPARENTHESES)) then
      Exit(SpecializeNamed(PlainName(TypeName), DocPos));

    // string[N], a short string
    if (XprCase(PlainName(TypeName)) = 'string') and NextIf(tkLSQUARE) then
    begin
      Room := ParseExpression();
      Consume(tkRSQUARE);
      MaxLen := 0;
      if TryConstInt(Room, MaxLen) and ((MaxLen < 1) or (MaxLen > 255)) then
        FContext.RaiseException('The length of a short string is 1 to 255', DocPos);
      Result := XType_ShortString.Create(FContext.GetType(xtAnsiChar), MaxLen);
      if MaxLen = 0 then
      begin
        // string[N] of another unit's N: the compiler fills it in
        XType_ShortString(Result).LoExpr := Pointer(XTree_Int.Create('0', FContext, DocPos));
        XType_ShortString(Result).HiExpr := Pointer(Room);
      end;
      FContext.AddManagedType(Result);
      Exit;
    end;

    Result := FContext.GetType(TypeName);
    // another unit's, while this one declares its own of that name
    if (Result <> nil) and (IsOwnTypeName(TypeName, Result)) then Result := nil;
    // delayed resolution, let tree handle
    if Result = nil then
    begin
      Result      := XType.Create(xtUnknown);
      Result.Name := TypeName;
      FContext.AddManagedType(Result);
    end;
  end
  else
    FContext.RaiseException(
      'Invalid type definition at `' + Current.Value + '`', DocPos);
end;

// This unit has declared a type of the name, and Found is not that one
function TPascalParser.IsOwnTypeName(const TypeName: string; Found: XType): Boolean;
var
  i: Int32;
  Name: string;
begin
  Name := XprCase(TypeName);
  for i := High(FNamedTypes) downto 0 do
    if (FNamedTypes[i].Name = Name) and not FNamedTypes[i].Local then
      Exit(FNamedTypes[i].T <> Found);
  Result := False;
end;

// The type section goes on to declare TypeName: PItem = ^TItem; TItem = ...
function TPascalParser.IsDeclaredBelow(const TypeName: string): Boolean;
var
  i: Int32;
  Name: string;
  Starts: Boolean;
begin
  Name   := XprCase(TypeName);
  Starts := False;
  for i := FPos to High(FTokenizer.Tokens) do
    case FTokenizer.Tokens[i].Token of
      tkNEWLINE: Continue;
      tkKW_BEGIN, tkUNKNOWN: Exit(False);
      tkSEMI: Starts := True;
      tkIDENT:
        begin
          if Starts and (XprCase(FTokenizer.Tokens[i].Value) = Name) and (i < High(FTokenizer.Tokens)) and
             (FTokenizer.Tokens[i + 1].Token = tkEQ) then Exit(True);
          Starts := False;
        end;
    else
      Starts := False;
    end;
  Result := False;
end;

{ When the generics of a unit file are parsed again, the unit's types are there
  already: the one that TypeName was declared as, for T. }
function TPascalParser.SameType(const TypeName: string; T: XType): XType;
var
  Dims: TStaticDims;
  n: Int32;
begin
  Result := T;
  if (FContext.FileTypes = nil) or FInPrivate or (FRoutineDepth > 0) or (T.BaseType = xtUnknown) then Exit;
  Result := FContext.FileTypes.GetDef(XprCase(FContext.DeclNamespace(TypeName, False) + TypeName), T);
  if (Result = T) or (Result.BaseType <> T.BaseType) then Exit(T);

  Dims := StaticDimsOf(T);
  if Dims = nil then Exit;
  n := Length(FStaticTypes);
  SetLength(FStaticTypes, n + 1);
  SetLength(FStaticDims, n + 1);
  FStaticTypes[n] := Result;
  FStaticDims[n]  := Dims;
end;

{ Enum with optional explicit ordinal values:
    type TColor = (clRed, clGreen = 5, clBlue, clNeg = -1);
  The type is an Express enum, so TColor.clRed works. Unless Scoped (Lape's
  enum(...) form) every member is also declared as a constant of the enum
  type, so the bare name works as in Pascal. }
function TPascalParser.ParseEnum(const TypeName: string; Scoped: Boolean): XNodeArray;
var
  EnumIdx: Int64;
  EnumName: string;
  Names:  TStringArray;
  Values: array of Int64;
  i: Int32;
  Doc: TDocPos;
  ET: XType_Enum;
  Neg: Boolean;
begin
  Result := nil;
  Doc := DocPos;
  Consume(tkLPARENTHESES);
  EnumIdx := 0;
  SetLength(Names, 0);
  SetLength(Values, 0);

  // enum(Off, On)
  while Current.Token in [tkIDENT, tkKW_ON, tkKW_BREAK, tkKW_CONTINUE] do
  begin
    EnumName := Current.Value;
    Next();

    // Optional explicit value:  clGreen = 5 / clNeg = -1
    if NextIf(tkEQ) or NextIf(tkASGN) then
    begin
      Neg := NextIf(tkMINUS);
      if Current.Token <> tkINTEGER then
        FContext.RaiseException('Enum values must be integer literals', DocPos);
      EnumIdx := StrToInt64(Current.Value);
      if Neg then EnumIdx := -EnumIdx;
      Next();
    end;

    SetLength(Names, Length(Names) + 1);   Names[High(Names)]   := EnumName;
    SetLength(Values, Length(Values) + 1); Values[High(Values)] := EnumIdx;
    Inc(EnumIdx);

    if not NextIf(tkCOMMA) then Break;
  end;
  Consume(tkRPARENTHESES);

  ET := XType_Enum.Create(Names, Values);
  // Lape: at least 4 bytes, as a host's functions expect
  if FLape and (XprTypeSize[ET.BaseType] < 4) then ET.BaseType := xtInt32;
  // and the text of a member is TColor.Red if that is how it has to be written
  if FLape then
  begin
    ET.Invalid := 'InvalidEnum';
    if (Scoped or FScopedEnums) and (TypeName <> '') then
      ET.Scope := TypeName + '.';
    // set of enum(a, b): members of the set's name
    if Pos('!', ET.Scope) = 1 then
      ET.Scope := StringReplace(System.Copy(ET.Scope, 2, Length(ET.Scope)), '.elem.', '.', []);
  end;
  FContext.AddManagedType(ET);
  if TypeName <> '' then ET := SameType(TypeName, ET) as XType_Enum;
  if not Scoped then
    for i := 0 to High(Names) do
    begin
      AddIntConst(Names[i], Values[i]);
      FEnumMemberNames += XprCase(Names[i]);
      FEnumMemberTypes += ET;
    end;
  if TypeName <> '' then
    FContext.AddType(TypeName, ET, False);

  if Scoped or (TypeName = '') then
  begin
    if TypeName = '' then
      // anonymous enum (var x: (a, b)): plain integer constants
      for i := 0 to High(Names) do
        Result += XTree_VarDecl.Create(Names[i],
          XTree_Int.Create(IntToStr(Values[i]), FContext, Doc),
          FContext.GetType(xtInt), True, FContext, Doc);
    Exit;
  end;

  for i := 0 to High(Names) do
    Result += XTree_VarDecl.Create(Names[i],
      XTree_Field.Create(
        XTree_Identifier.Create(TypeName, FContext, Doc),
        XTree_Identifier.Create(Names[i], FContext, Doc), FContext, Doc),
      ET, True, FContext, Doc);
end;

// At Name( ... ): how many arguments the call has (the first one counts
// when it starts, every comma at the top adds one), without moving
function TPascalParser.ArgCountAhead(): Int32;
var P, Depth: Int32;
begin
  P := FPos + 1;
  while FTokenizer.Tokens[P].Token in [tkNEWLINE, tkDIRECTIVE] do Inc(P);
  Inc(P); // past (
  Depth := 1;
  Result := 0;
  while (Depth > 0) and (FTokenizer.Tokens[P].Token <> tkUNKNOWN) do
  begin
    case FTokenizer.Tokens[P].Token of
      tkLPARENTHESES, tkLSQUARE: Inc(Depth);
      tkRPARENTHESES, tkRSQUARE: Dec(Depth);
      tkCOMMA: if Depth = 1 then Inc(Result);
      tkNEWLINE, tkDIRECTIVE: ;
    else
      if (Depth = 1) and (Result = 0) then Result := 1;
    end;
    Inc(P);
  end;
end;

// static type method T.M: a free routine '!T.M', reached through T.M or x.M
procedure TPascalParser.AddStaticMethod(const TypeName, Method: string);
var i: Int32;
begin
  for i := 0 to High(FStaticKeys) do
    if FStaticKeys[i] = XprCase(TypeName + '.' + Method) then Exit;
  FStaticKeys  += XprCase(TypeName + '.' + Method);
  FStaticNames += '!' + TypeName + '.' + Method;
  FStaticOwner += XprCase(TypeName);
end;

function TPascalParser.InlineSpecialize(): XType;
var
  SourceName: string;
  Doc: TDocPos;
begin
  Doc := DocPos;
  Consume(tkKW_SPECIALIZE);
  SourceName := Current.Value;
  Consume(tkIDENT);
  while NextIf(tkDOT) do
  begin
    SourceName += '.' + Current.Value;
    Consume(tkIDENT);
  end;
  Result := SpecializeNamed(SourceName, Doc);
end;

{ G<A, B> as a type, after G: a hidden declaration of the specialization
  (see FPendingSpecs). Inside the declaration of a generic type, where an
  argument is one of its own parameters (TSelf = TDict<K, V>), it is the
  generic type itself. }
function TPascalParser.SpecializeNamed(const SourceName: string; Doc: TDocPos): XType;
var
  Mangled, ArgName: string;
  ExplicitTypes: XTypeArray;
  i, j: Int32;
  Known, OwnParam, Parens: Boolean;
begin
  ExplicitTypes := nil;
  // Lape: TStringMap(Int32) too
  Parens := FLape and (Current.Token = tkLPARENTHESES);
  if Parens then Next() else Consume(tkLT);
  repeat
    SetLength(ExplicitTypes, Length(ExplicitTypes) + 1);
    ExplicitTypes[High(ExplicitTypes)] := ParseTypeDefinition();
  until not NextIf(tkCOMMA);
  if Parens then Consume(tkRPARENTHESES) else Consume(tkGT);

  Mangled := '!spec.' + SourceName + '<';
  for i := 0 to High(ExplicitTypes) do
  begin
    // (a built-in type can have the name of an alias: TThreadID = Int64)
    if (ExplicitTypes[i].Name <> '') and (ExplicitTypes[i] <> FContext.GetType(ExplicitTypes[i].BaseType)) then ArgName := ExplicitTypes[i].Name
    else ArgName := BaseTypeToStr(ExplicitTypes[i].BaseType);
    if i > 0 then Mangled += ',';
    Mangled += ArgName;
  end;
  Mangled += '>';

  OwnParam := False;
  for i := 0 to High(ExplicitTypes) do
    for j := 0 to High(FGenericParamNames) do
      if XprCase(ExplicitTypes[i].Name) = XprCase(FGenericParamNames[j]) then OwnParam := True;
  if OwnParam then
  begin
    Result := FContext.GetType(SourceName);
    if Result = nil then
    begin
      Result := XType.Create(xtUnknown);
      Result.Name := SourceName;
      FContext.AddManagedType(Result);
    end;
    Exit;
  end;

  Known := False;
  for i := 0 to High(FSpecNames) do
    if FSpecNames[i] = XprCase(Mangled) then Known := True;
  if not Known then
  begin
    FSpecNames += XprCase(Mangled);
    FPendingSpecs += XTree_Specialize.CreateTypeSpec(Mangled, SourceName, ExplicitTypes, FContext, Doc);
  end;

  Result := XType.Create(xtUnknown);
  Result.Name := Mangled;
  FContext.AddManagedType(Result);
end;

{ The fields of one variant arm, `(a, b: T; c: U)`, and any variant part
  nested in it, after the `(`. Arm numbers every field. A nested variant part
  is laid out after the arm's own fields: its arms do not overlap each other. }
procedure TPascalParser.ParseRecordFields(var Fields: XStringList; var Types: XTypeList;
                                          var Arms: TIntArray; Arm: Int32; InVariant: Boolean);
var
  Idents: TStringArray;
  FieldType: XType;
  i: Int32;
begin
  while not (Current.Token in [tkRPARENTHESES, tkKW_END, tkUNKNOWN]) do
  begin
    if Current.Token = tkSEMI then begin Next(); Continue; end;
    if Current.Token = tkKW_CASE then
    begin
      // nested variant part: its fields follow the arm's own
      Next();
      if (Current.Token = tkIDENT) and (Peek(1).Token = tkCOLON) then
      begin
        Fields.Add(Current.Value); Next(); Next();
        Types.Add(ParseTypeDefinition());
        Insert(Arm, Arms, Length(Arms));
      end else
        ParseTypeDefinition();
      Consume(tkKW_OF);
      while not (Current.Token in [tkRPARENTHESES, tkKW_END, tkUNKNOWN]) do
      begin
        if Current.Token = tkSEMI then begin Next(); Continue; end;
        while not (Current.Token in [tkLPARENTHESES, tkUNKNOWN]) do Next();
        Consume(tkLPARENTHESES);
        ParseRecordFields(Fields, Types, Arms, Arm, True);
        Consume(tkRPARENTHESES);
      end;
      Exit;
    end;
    SetLength(Idents, 0);
    repeat
      Idents += Current.Value;
      Consume(tkIDENT);
    until not NextIf(tkCOMMA);
    Consume(tkCOLON);
    FieldType := ParseTypeDefinition();
    for i := 0 to High(Idents) do
    begin
      Fields.Add(Idents[i]);
      Types.Add(FieldType);
      Insert(Arm, Arms, Length(Arms));
    end;
  end;
end;

// property Name[...]: T read X write Y [default]; - skipped, up to its `;`
procedure TPascalParser.SkipProperty();
var depth: Int32;
begin
  depth := 0;
  while not (Current.Token in [tkUNKNOWN]) do
  begin
    if Current.Token in [tkLPARENTHESES, tkLSQUARE] then Inc(depth)
    else if Current.Token in [tkRPARENTHESES, tkRSQUARE] then Dec(depth);
    if (Current.Token = tkSEMI) and (depth = 0) then
    begin
      Next();
      if NextIfIdent('default') then NextIf(tkSEMI);
      Break;
    end;
    if Current.Token = tkKW_END then Break;
    Next();
  end;
end;

function TPascalParser.ParseRecord(isPacked: Boolean; Parent: XType_Record = nil): XType_Record;
var
  Fields: XStringList; Types: XTypeList;
  Idents: TStringArray; FieldType: XType; i: Integer;
  ConstName: string; ConstType: XType; ConstExpr: XTree_Node; Doc: TDocPos;
  CurVis: EFieldVisibility; CurStrict, AnyHidden, UnitWide: Boolean;
  Vis: array of EFieldVisibility;
  RecDoc, RecName: string;
  Arms: TIntArray;
  ArmNo: Int32;
  HasVariant: Boolean;
  Nested: XNodeArray;
begin
  CurVis := fvPublic; CurStrict := False; AnyHidden := False; UnitWide := False;
  Vis := nil;
  Arms := nil;
  HasVariant := False;
  RecName := FRecordName;
  FRecordName := '';
  RecDoc := DocPos.Document;
  Fields.Init([]);
  Types.Init([]);
  if Parent <> nil then
    for i := 0 to Parent.FieldNames.Size - 1 do
    begin
      Fields.Add(Parent.FieldNames.Data[i]);
      Types.Add(Parent.FieldTypes.Data[i]);
    end;

  while not (Current.Token in [tkKW_END, tkUNKNOWN]) do
  begin
    // Variant part: case [Tag:] T of 0: (a: X); 1, 2: (b: Y); - always last
    if Current.Token = tkKW_CASE then
    begin
      Next();
      while Length(Arms) < Fields.Size do Insert(0, Arms, Length(Arms));
      if (Current.Token = tkIDENT) and (Peek(1).Token = tkCOLON) then
      begin
        // the tag is a field of the fixed part
        Fields.Add(Current.Value); Next(); Next();
        Types.Add(ParseTypeDefinition());
        Insert(0, Arms, Length(Arms));
      end else
        ParseTypeDefinition();
      Consume(tkKW_OF);
      ArmNo := 0;
      while not (Current.Token in [tkKW_END, tkUNKNOWN]) do
      begin
        if Current.Token = tkSEMI then begin Next(); Continue; end;
        // the arm's labels, up to `(`; they do not affect the layout
        while not (Current.Token in [tkLPARENTHESES, tkKW_END, tkUNKNOWN]) do Next();
        Consume(tkLPARENTHESES);
        Inc(ArmNo);
        ParseRecordFields(Fields, Types, Arms, ArmNo, True);
        Consume(tkRPARENTHESES);
      end;
      HasVariant := True;
      Break;
    end;

    // Visibility sections inside records (advanced records)
    if IsVisibility then begin ParseVisibilitySection(CurVis, CurStrict); Continue; end;

    // Methods declared in the body (advanced records): their bodies come later
    // as `function TRec.Name ...`; the header only keeps its modifiers.
    if (Current.Token = tkKW_CLASS) and
       (Peek(1).Token in [tkKW_FUNC, tkKW_CONSTRUCTOR, tkKW_OPERATOR, tkKW_PROPERTY]) then
      Next(); // class function / class operator: same as without `class`
    if Current.Token in [tkKW_FUNC, tkKW_CONSTRUCTOR, tkKW_OPERATOR] then
    begin
      // a record constructor is a static function that makes the record:
      // TRec.Create(...) is known from here on
      if (Current.Token = tkKW_CONSTRUCTOR) and (Peek(1).Token = tkIDENT) then
      begin
        FRecordCtors += XprCase(RecName + '.' + Peek(1).Value);
        AddStaticMethod(RecName, Peek(1).Value);
        // declared with the record, so other units reach it before the body
        FPendingProps += RecordCtorWrapper(RecName);
      end;
      i := Length(FMethodStubs);
      SkipMethodStub(RecName);
      // a static method is known from here on, before its body
      if (Length(FMethodStubs) > i) and (Pos('static;', FMethodStubs[i].Modifiers) > 0) then
        AddStaticMethod(RecName, Copy(FMethodStubs[i].Name, Length(RecName) + 2, MaxInt));
      Continue;
    end;
    // a property of the record: its routines are declared after the record
    if Current.Token = tkKW_PROPERTY then
    begin
      FPendingProps += ParseClassProperty(RecName, nil);
      Continue;
    end;
    if (Current.Token = tkKW_CLASS) and (Peek(1).Token = tkKW_VAR) then Next();
    if Current.Token = tkKW_VAR then begin Next(); Continue; end;

    // type sections inside the record: declared next to it
    if Current.Token = tkKW_TYPE then
    begin
      Nested := ParseTypeBlock();
      FPendingTypes += Nested;
      Continue;
    end;

    // const X [: T] = value;  - a constant of the record type, not a field
    if Current.Token = tkKW_CONST then
    begin
      Next();
      while (Current.Token = tkIDENT) and (Peek(1).Token in [tkEQ, tkCOLON]) do
      begin
        Doc := DocPos;
        ConstName := Current.Value; Next();
        ConstType := nil;
        if NextIf(tkCOLON) then ConstType := ParseTypeDefinition();
        if not (NextIf(tkEQ) or NextIf(tkASGN)) then
          FContext.RaiseException('Expected `=` in a record constant', DocPos);
        ConstExpr := ParseExpression();
        FPendingConsts += XTree_VarDecl.Create(ConstName, ConstExpr, ConstType, True, FContext, Doc);
        FPendingNames += ConstName;
        NextIf(tkSEMI);
      end;
      Continue;
    end;

    if Current.Token <> tkIDENT then begin Next(); Continue; end;

    SetLength(Idents, 0);
    repeat
      Idents += Current.Value; Next();
    until not NextIf(tkCOMMA);

    Consume(tkCOLON);
    FieldType := ParseTypeDefinition();

    for i := 0 to High(Idents) do
    begin
      Fields.Add(Idents[i]);
      Types.Add(FieldType);
      while Length(Vis) < Fields.Size - 1 do Insert(fvPublic, Vis, Length(Vis));
      Insert(CurVis, Vis, Length(Vis));
      if (CurVis <> fvPublic) then
      begin
        AnyHidden := True;
        if not CurStrict then UnitWide := True;
      end;
    end;
    NextIf(tkSEMI);
  end;

  Result := XType_Record.Create(Fields, Types);
  Result.Aligned := not isPacked;
  if HasVariant then
    Result.FieldArm := Arms;
  if AnyHidden then
  begin
    Result.FieldVisibility := Vis;
    if UnitWide then Result.UnitDoc := RecDoc;
  end;
  FContext.AddManagedType(Result);
end;

{ Parse a Pascal class / object declaration.
    TFoo = class(TParent)
    private
      FField: Integer;
    public
      constructor Create(AVal: Integer);
      procedure DoWork;
      property Val: Integer read FGetVal;
    end;

  Method stubs are silently skipped - their bodies arrive later as
  type-bound procedures (procedure TFoo.DoWork; begin ... end).
  Properties are silently skipped - not supported yet TODO.

  The resulting XTree_ClassDecl carries only field declarations and
  type-level declarations. Methods registered later via SelfType on
  XTree_Function are attached to the class VMT by the compiler. }
function TPascalParser.ParseClassDecl(const ClsName, GenericParams: string): XTree_ClassDecl;
var
  Param, ParentName: string;
  ParentTypes: XTypeArray;
  Fields, TypeDecls, Methods: XNodeArray;
  FuncNode: XTree_Node;
  IdentList: XIdentNodeList;
  FieldType: XType;
  Doc: TDocPos;
  TypeParams: TStringArray;
  SavePos, P, depth: Int32;
  S: string;
  CurVis: EFieldVisibility;
  CurStrict, IsIntf: Boolean;
  FieldDecl: XTree_VarDecl;
  Intfs: TStringArray;
  GUID: string;
  Marked: Int32;

  // the methods read since the last call are in the section that is open
  procedure MarkMethods();
  begin
    while Marked < Length(Methods) do
    begin
      if Methods[Marked] is XTree_Function then
        XTree_Function(Methods[Marked]).Visibility := CurVis;
      Inc(Marked);
    end;
  end;

begin
  Doc := DocPos;
  CurVis := fvPublic;
  CurStrict := False;
  IsIntf := Current.Token <> tkKW_CLASS;
  Next();

  // Optional parent: class(TParent), and the interfaces: class(TParent, IFoo)
  ParentName := '';
  ParentTypes := nil;
  Intfs := nil;
  GUID := '';
  if NextIf(tkLPARENTHESES) then
  begin
    repeat
      NextIf(tkKW_SPECIALIZE);
      S := Current.Value;
      Consume(tkIDENT);
      while NextIf(tkDOT) do
      begin
        S += '.' + Current.Value;
        Consume(tkIDENT);
      end;
      // class(specialize TFPGList<TItem>): the types are those of the parent
      if (Current.Token = tkLT) and (ParentName = '') then
      begin
        Next();
        repeat
          SetLength(ParentTypes, Length(ParentTypes) + 1);
          ParentTypes[High(ParentTypes)] := ParseTypeDefinition();
        until not NextIf(tkCOMMA);
        Consume(tkGT);
      end;
      if ParentName = '' then ParentName := S else Intfs += S;
    until not NextIf(tkCOMMA);
    Consume(tkRPARENTHESES);
  end;
  if IsIntf then
  begin
    if (ParentName = '') and (Current.Token <> tkSEMI) and (XprCase(ClsName) <> 'iinterface') then
      ParentName := 'IInterface';
    // ['{8F5D3C2A-...}']
    if NextIf(tkLSQUARE) then
    begin
      GUID := Current.Value;
      if not (Current.Token in [tkSTRING, tkCHAR]) then
        FContext.RaiseException('The GUID of an interface is a string: [''{...}'']', DocPos);
      Next();
      Consume(tkRSQUARE);
    end;
  end;
  FClassParent := XprCase(ParentName);
  FClasses += XprCase(ClsName);

  // Forward declaration: 'TFoo = class;'
  if Current.Token = tkSEMI then
  begin
    // Emit an empty class with no fields; implementations arrive later
    Result := XTree_ClassDecl.Create(ClsName, ParentName, nil, nil, nil, FContext, Doc);
    Result.IsForwardDecl := ParentName = '';
    Result.ParentExplicitTypes := ParentTypes;
    Result.IsInterface   := IsIntf;
    Result.Interfaces    := Intfs;
    if GenericParams <> '' then
    begin
      SetLength(TypeParams, 0);
      // parse comma-separated names from the already-captured string
      P := 1;
      Param := '';
      while P <= Length(GenericParams) do
      begin
        if GenericParams[P] = ',' then
        begin
          TypeParams += Trim(Param); Param := '';
        end else
          Param += GenericParams[P];
        Inc(P);
      end;
      if Param <> '' then TypeParams += Trim(Param);
      Result.TypeParams := TypeParams;
    end;
    Exit;
  end;

  SetLength(Fields, 0);
  SetLength(TypeDecls, 0);
  SetLength(Methods, 0);
  Marked := 0;

  // -- class body ------------------------------------------------------------
  while not (Current.Token in [tkKW_END, tkUNKNOWN]) do
  begin
    MarkMethods();
    // Visibility sections (private / public / protected / published / strict)
    if IsVisibility then begin ParseVisibilitySection(CurVis, CurStrict); Continue; end;

    // 'class var' / 'class procedure' / 'class function'
    if Current.Token = tkKW_CLASS then
    begin
      Next(); // consume 'class'
      if Current.Token = tkKW_OPERATOR then
      begin
        SkipMethodStub(ClsName);
        Continue;
      end;
      if Current.Token = tkKW_PROPERTY then
      begin
        SkipProperty();
        Continue;
      end;
      // class function / class procedure: a static method, !TFoo.Name, so
      // TFoo.Name(..) reaches it from any unit
      if (Current.Token in [tkKW_FUNC, tkIDENT]) and (Peek(1).Token = tkIDENT) and
         ((XprCase(Current.Value) = 'function') or (XprCase(Current.Value) = 'procedure')) then
      begin
        if GenericParams <> '' then
        begin
          FGenericStatics += XprCase(ClsName + '.' + Peek(1).Value);
          FuncNode := ParseRoutine(XprCase(Current.Value) = 'function', False, True, ClsName);
          if FuncNode <> nil then Methods += FuncNode;
          Continue;
        end;
        FClassStatics += XprCase(ClsName + '.' + Peek(1).Value);
        AddStaticMethod(ClsName, Peek(1).Value);
        SkipMethodStub(ClsName);
        Continue;
      end;
      if Current.Token in [tkKW_FUNC, tkKW_CONSTRUCTOR] then
      begin
        FuncNode := ParseRoutine(XprCase(Current.Value) = 'function', Current.Token = tkKW_CONSTRUCTOR, True, ClsName);
        if FuncNode <> nil then Methods += FuncNode;
      end
      else if Current.Token = tkIDENT then
      begin
        S := XprCase(Current.Value);
        if (S = 'procedure') or (S = 'function') or (S = 'constructor') or (S = 'destructor') then
        begin
          FuncNode := ParseRoutine(S = 'function', S = 'constructor', True, ClsName);
          if FuncNode <> nil then Methods += FuncNode;
        end
        else
        begin
          // XXX Todo
          // unknown class identifier (like 'class const'), skip to semicolon
          while not (Current.Token in [tkSEMI, tkKW_END, tkUNKNOWN]) do Next();
          NextIf(tkSEMI);
        end;
      end
      else if Current.Token = tkKW_VAR then
      begin
        Next(); // consume 'var' - fall through to field parsing below
        // don't Continue; let the field parsing handle the rest
      end
      else
      begin
        // XXX Todo
        // class const, class type, or unknown - skip to next semicolon
        while not (Current.Token in [tkSEMI, tkKW_END, tkUNKNOWN]) do Next();
        NextIf(tkSEMI);
      end;
      Continue;
    end;

    // Method stubs
    if Current.Token in [tkKW_FUNC, tkKW_CONSTRUCTOR] then
    begin
      FuncNode := ParseRoutine(XprCase(Current.Value) = 'function', Current.Token = tkKW_CONSTRUCTOR, True, ClsName);
      if FuncNode <> nil then Methods += FuncNode;
      Continue;
    end;

    if Current.Token = tkIDENT then
    begin
      S := XprCase(Current.Value);
      if (S = 'procedure') or (S = 'function') or (S = 'constructor') or (S = 'destructor') then
      begin
        FuncNode := ParseRoutine(S = 'function', S = 'constructor', True, ClsName);
        if FuncNode <> nil then Methods += FuncNode;
        Continue;
      end;
    end;

    // property Name[i: T]: T read GetX write SetX; default;
    // lowered to property routines (a getter and a setter) of the class
    if Current.Token = tkKW_PROPERTY then
    begin
      Methods += ParseClassProperty(ClsName, Methods);
      Continue;
    end;

    // Nested type block
    if Current.Token = tkKW_TYPE then
    begin
      TypeDecls += ParseTypeBlock();
      Continue;
    end;

    // Nested const block (class constants)
    if Current.Token = tkKW_CONST then
    begin
      Fields += ParseVarBlock(True);
      Continue;
    end;

    // var keyword inside class body (explicit field section)
    if Current.Token = tkKW_VAR then
    begin
      Next(); // consume 'var': fields follow, or another section
      Continue;
    end;

    // Field declaration:  FField [, FField2] : Type;
    if Current.Token = tkIDENT then
    begin
      // Peek ahead to see if this is truly a field (has a colon after idents)
      // rather than a stray keyword we missed.
      SavePos := FPos;
      IdentList.Init([]);
      repeat
        IdentList.Add(XTree_Identifier.Create(Current.Value, FContext, DocPos));
        Consume(tkIDENT);
      until not NextIf(tkCOMMA);

      if Current.Token = tkCOLON then
      begin
        Next(); // consume ':'
        FieldType := ParseTypeDefinition();
        FieldDecl := XTree_VarDecl.Create(IdentList, nil, FieldType, False, FContext, Doc);
        FieldDecl.Visibility := CurVis;
        FieldDecl.UnitWide   := not CurStrict;
        Fields += FieldDecl;
        NextIf(tkSEMI);
      end else
      begin
        // Not a field - restore and skip to next semicolon
        FPos := SavePos;
        SkipNewlines();
        while not (Current.Token in [tkSEMI, tkKW_END, tkUNKNOWN]) do Next();
        NextIf(tkSEMI);
      end;
      Continue;
    end;

    // Semi or other stray token
    if Current.Token = tkSEMI then begin Next(); Continue; end;
    Next(); // fallback: skip unknown
  end;

  MarkMethods();
  if Current.Token = tkKW_END then Next(); // consume 'end'

  // PASS Methods INSTEAD OF nil!
  Result := XTree_ClassDecl.Create(ClsName, ParentName, TypeDecls, Fields, Methods, FContext, Doc);
  Result.ParentExplicitTypes := ParentTypes;
  Result.IsInterface := IsIntf;
  Result.Interfaces  := Intfs;
  Result.GUID        := GUID;
  if IsIntf and (Length(Fields) > 0) then
    FContext.RaiseException('An interface has no fields', Doc);

  // Attach generic type parameter names
  if GenericParams <> '' then
  begin
    SetLength(TypeParams, 0);
    P := 1;
    Param := '';
    while P <= Length(GenericParams) do
    begin
      if GenericParams[P] = ',' then begin TypeParams += Trim(Param); Param := ''; end
      else Param += GenericParams[P];
      Inc(P);
    end;
    if Param <> '' then TypeParams += Trim(Param);
    Result.TypeParams := TypeParams;
    Insert(XTree_ClassDecl(Result), FGenericClasses, Length(FGenericClasses));
  end;
end;

// -----------------------------------------------------------------------------
//  Var / const blocks
// -----------------------------------------------------------------------------

// InStatement: one `var x := e` (Oxygene style) among statements; the caller takes the `;`
function TPascalParser.ParseVarBlock(IsConst: Boolean; InStatement: Boolean = False): XNodeArray;
var
  Idents: XIdentNodeList;
  VarType: XType;
  InitExpr: XTree_Node;
  i, First: Int32;
  CV: Int64;
  Doc: TDocPos;
  IsForward: Boolean;
begin
  Result := nil;
  Next(); // consume 'var' / 'const'

  while (Current.Token = tkIDENT) and not IsSectionWord() and not AtAssembler() and
        not ((XprCase(Current.Value) = 'label') and (Peek(1).Token in [tkIDENT, tkINTEGER])) do
  begin
    Idents.Init([]);
    repeat
      Idents.Add(XTree_Identifier.Create(Current.Value, FContext, DocPos));
      Next();
    until not NextIf(tkCOMMA);

    VarType  := nil;
    InitExpr := nil;

    if NextIf(tkCOLON) then VarType := ParseTypeDefinition();

    // X: T absolute Y: no variable, X is Y's memory seen as a T
    if (not IsConst) and (VarType <> nil) and (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'absolute') then
    begin
      Next();
      InitExpr := ParseExpression();
      for i := 0 to Idents.High do
      begin
        DeclareVar(Idents.Data[i].Name, VarType);
        FVars[High(FVars)].Place := InitExpr;
      end;
      Consume(tkSEMI);
      Continue;
    end;

    if NextIf(tkEQ) or NextIf(tkASGN) then InitExpr := ParseExpression();
    // const S = [a, b..c] of enum members: a set of that enum, as in Pascal
    if IsConst and (VarType = nil) and (InitExpr <> nil) then
      VarType := SetConstType(InitExpr);

    First := Length(Result);
    Result += XTree_VarDecl.Create(Idents, InitExpr, VarType, IsConst, FContext, DocPos);
    // const N = 10: known here, so array[0..N-1] can be a real static array
    if IsConst and (VarType = nil) and (InitExpr <> nil) and TryConstInt(InitExpr, CV) then
      for i := 0 to Idents.High do
        AddIntConst(Idents.Data[i].Name, CV);
    for i := 0 to Idents.High do
    begin
      if VarType <> nil then DeclareVar(Idents.Data[i].Name, VarType);
      // static arrays (also inside records) get their length here
      if (VarType <> nil) and (InitExpr = nil) then
        Result += StaticInit(XTree_Identifier.Create(Idents.Data[i].Name, FContext, DocPos), VarType, DocPos);
    end;
    if InStatement then Exit;
    Consume(tkSEMI);

    // var X: T; external '!host' name 'X': a variable of the host's
    if (not IsConst) and (InitExpr = nil) and (Current.Token = tkIDENT) and
       (XprCase(Current.Value) = 'external') and not (Peek(1).Token in [tkCOLON, tkCOMMA]) then
    begin
      Doc := DocPos;
      ConsumeModifier(IsForward);
      if FExternalLib <> HOST_LIBRARY then
        FContext.RaiseExceptionFmt('Only variables of the host can be external: `external ''%s'' name ''X''`', [HOST_LIBRARY], Doc);
      if FExternalName = '' then FExternalName := Idents.Data[0].Name;
      SetLength(Result, First + 1); // no StaticInit: it is the host's
      XTree_VarDecl(Result[First]).HostName := HOST_LIBRARY + '::' + FExternalName;
    end;
  end;
end;

// -----------------------------------------------------------------------------
//  Routine parsing  (function / procedure / constructor / destructor)
// -----------------------------------------------------------------------------

{ A `specialize G<T>` declared in a routine (a local variable's type) is
  declared in its scope: once the routine is parsed, a later use elsewhere
  declares it again. }
function TPascalParser.ParseRoutine(IsFunction: Boolean; IsConstructor: Boolean = False;
                      ForceForward: Boolean = False;
                      ClsName: string = ''): XTree_Node;
var SavedSpecNames: TStringArray;
begin
  SavedSpecNames := FSpecNames;
  try
    Result := ParseRoutineIn(IsFunction, IsConstructor, ForceForward, ClsName);
  finally
    FSpecNames := SavedSpecNames;
  end;
end;

function TPascalParser.ParseRoutineIn(IsFunction: Boolean; IsConstructor: Boolean;
                      ForceForward: Boolean; ClsName: string): XTree_Node;
var
  FuncName, TypePrefix: string;
  ArgsNames: TStringArray;
  ArgsPass:  TPassArgsBy;
  ArgsTypes: XTypeArray;
  ArgsDefaults: XNodeArray;
  DefaultExpr: XTree_Node;
  HasDefaults: Boolean;
  RetType:   XType;
  Body:      XTree_ExprList;
  LocalDecls:XNodeArray;
  i:         Int32;
  IsRef:     Boolean;
  ParamIdents: TStringArray;
  ParamType:   XType;
  Annotations: XTree_ExprList;
  AnnotNode:   XTree_Annotation;
  IsForward, isOperator, isProperty, AsgnOp, IsExtLib, NoCallbacks, OfGeneric: Boolean;
  CallConv, HeaderKey: string;
  ModName:     string;
  TypeParams:  TStringArray;
  Doc:         TDocPos;
  IsDestructor:Boolean;
  tkType:      TToken;


  procedure AddAnnot(const AName: string; AValue: XTree_Node = nil);
  var k: Int32; AN: XTree_Annotation;
  begin
    if Annotations = nil then
      Annotations := XTree_ExprList.Create([], FContext, DocPos);
    for k := 0 to High(Annotations.List) do
      if XprCase(XTree_Identifier(XTree_Annotation(Annotations.List[k]).Identifier).Name) = AName then Exit;
    AN := XTree_Annotation.Create(FContext, DocPos);
    AN.Identifier := XTree_Identifier.Create(AName, FContext, DocPos);
    AN.Value := AValue;
    Annotations.List += AN;
  end;
  function HasAnnot(const AName: string): Boolean;
  var k: Int32;
  begin
    Result := False;
    if Annotations = nil then Exit;
    for k := 0 to High(Annotations.List) do
      if XprCase(XTree_Identifier(XTree_Annotation(Annotations.List[k]).Identifier).Name) = AName then Exit(True);
  end;

  procedure DropAnnot(const AName: string);
  var k: Int32; Kept: XNodeArray;
  begin
    Kept := nil;
    for k := 0 to High(Annotations.List) do
      if XprCase(XTree_Identifier(XTree_Annotation(Annotations.List[k]).Identifier).Name) <> AName then
        Kept += Annotations.List[k];
    Annotations.List := Kept;
  end;

  // the defaults of the parameter list whose '(' is token Pos, one per name
  function StubDefaults(Pos: Int32): XNodeArray;
  var
    SavedPos, n, k: Int32;
    D: XTree_Node;
  begin
    Result := nil;
    SavedPos := FPos;
    FPos := Pos;
    try
      Next();
      while Current.Token <> tkRPARENTHESES do
      begin
        if not (NextIf(tkKW_VAR) or NextIf(tkKW_REF) or NextIfIdent('out') or NextIfIdent('constref')) then
          NextIf(tkKW_CONST);
        n := 0;
        repeat
          Inc(n);
          Consume(tkIDENT);
        until not NextIf(tkCOMMA);
        Consume(tkCOLON);
        ParseTypeDefinition();
        D := nil;
        if NextIf(tkEQ) or NextIf(tkASGN) then D := ParseExpression();
        for k := 1 to n do Result += D;
        if not NextIf(tkSEMI) then Break;
      end;
    finally
      FPos := SavedPos;
    end;
  end;

  function IsClassMethod(const TypeName, MethName: string): Boolean;
  var k: Int32; Full: string;
  begin
    Full := XprCase(TypeName + '.' + MethName);
    for k := 0 to High(FMethodStubs) do
      if FMethodStubs[k].Name = Full then Exit(True);
    Result := False;
  end;

  // a method of TypePrefix
  procedure BindToType(Fn: XTree_Function);
  begin
    Fn.SelfType := FContext.GetType(TypePrefix);
    // this unit's own type of the name comes before the RTL's
    if (Fn.SelfType <> nil) and IsOwnTypeName(TypePrefix, Fn.SelfType) then Fn.SelfType := nil;
    if Fn.SelfType = nil then
    begin
      Fn.SelfType      := XType.Create(xtUnknown);
      Fn.SelfType.Name := TypePrefix;
      FContext.AddManagedType(Fn.SelfType);
    end;
  end;

var
  FullMName, SavedMods, SavedSelf, SavedInherit, SavedInheritParent, SavedStaticSelf: string;
  NestedInMethod, MayUntype, SavedNoSelf: Boolean;
  SelfWith: XTree_With;
  j, SavedVars, BodyStart: Int32;
  SavedInheritArgs: TStringArray;
  SavedInheritSelf, LooseOverride, IsStatic, StubStatic, SaidClass, RecCtor: Boolean;
  CtorName: string;
  CallArgs: XNodeArray;
  CtorCall: XTree_Invoke;
  CtorFn: XTree_Function;
  StubDefs: XNodeArray;
  SavedGenParams: TStringArray;
  StaticOf, SavedFuncName: string;
  IsAsm: Boolean;
  SplitMods: TStringArray;
  S: string;
begin
  NoCallbacks := FContext.FSettings.NoCallbacks;
  Doc := DocPos;
  IsDestructor := (not IsConstructor) and
                  (XprCase(Current.Value) = 'destructor');
  isOperator := Current.Token = tkKW_OPERATOR;
  isProperty := Current.Token = tkKW_PROPERTY;
  SaidClass  := (FPos > 0) and (FTokenizer.Tokens[FPos - 1].Token = tkKW_CLASS); // class function T.Name
  if (ClsName <> '') and (Peek(1).Token = tkIDENT) then
    FObjectMethods += XprCase(ClsName + '.' + Peek(1).Value);
  Next(); // consume procedure / function / constructor / destructor / property

  if isOperator then
  begin
    // class operator TRec.=(...): a global operator, like a Lape one
    if (Current.Token = tkIDENT) and (Peek(1).Token = tkDOT) then
    begin
      Next(); Next();
    end;
    // operator += (var L: T; R: U): T;
    if FLape and (TokenToOperatorArr[Current.Token] in CompoundOps) then
      FuncName := AssignOperatorFuncName(CompoundToBinaryOp(TokenToOperatorArr[Current.Token]))
    else
      FuncName := OperatorFuncName(TokenToOperatorArr[Current.Token]);
    if (Current.Token = tkDIV) and (Current.Value <> '/') then FuncName := DIV_OPERATOR;
    if FuncName = '' then
      FContext.RaiseException('Invalid operator overload', Doc);
    Next;
  end else
  begin
    FuncName := Current.Value;
    // a method can have the name, a routine cannot: Write(x) is the statement
    if (ClsName = '') and (Peek(1).Token <> tkDOT) and
       ((XprCase(FuncName) = 'write') or (XprCase(FuncName) = 'writeln')) then
      FContext.RaiseExceptionFmt('`%s` can be the name of a method only', [FuncName], DocPos);
    Consume(tkIDENT);
  end;

  // Method of a generic type:  constructor TDict<K, V>.Create(...): the
  // type's parameters are the routine's
  SetLength(TypeParams, 0);
  if (Current.Token = tkLT) and not isOperator then
  begin
    i := FPos;
    Next();
    while Current.Token in [tkIDENT, tkINTEGER] do
    begin
      TypeParams += Current.Value;
      Next();
      if not NextIf(tkCOMMA) then Break;
    end;
    if (Current.Token = tkGT) and (Peek(1).Token = tkDOT) then
      Next()
    else
    begin
      FPos := i; // not before a dot: the routine's own, read below
      SetLength(TypeParams, 0);
    end;
  end;

  // Type-bound method:  procedure TFoo.DoWork;
  TypePrefix := '';
  if NextIf(tkDOT) then
  begin
    TypePrefix := FuncName;
    FuncName   := Current.Value;

    Consume(tkIDENT);
    // nested:  TFoo.TBar.Method  (uncommon but possible)
    while NextIf(tkDOT) do
    begin
      TypePrefix := FuncName;
      FuncName   := Current.Value;
      Consume(tkIDENT);
    end;
  end
  else if ClsName <> '' then
    TypePrefix := ClsName;


  // Generic type params on function:  procedure Sort<T>(...)
  if (Length(TypeParams) = 0) and (Current.Token = tkLT) then
  begin
    Next(); // '<'
    while Current.Token in [tkIDENT, tkINTEGER] do
    begin
      TypeParams += Current.Value;
      Next();
      if not NextIf(tkCOMMA) then Break;
    end;
    if Current.Token = tkGT then Next();
  end;

  // the routine's type parameters are not types to specialize with
  SavedGenParams := FGenericParamNames;
  FGenericParamNames := JoinNames(FGenericParamNames, TypeParams);

  SetLength(ArgsNames, 0);
  SetLength(ArgsPass,  0);
  SetLength(ArgsTypes, 0);
  ArgsDefaults := nil;
  HasDefaults := False;
  RetType := nil;

  // Parameter list
  if NextIf(tkLPARENTHESES) then
  begin
    while Current.Token <> tkRPARENTHESES do
    begin
      // Passing convention: var / out / constref by reference, const by value
      ParsePassing(IsRef, MayUntype);

      SetLength(ParamIdents, 0);
      repeat
        ParamIdents += Current.Value;
        Consume(tkIDENT);
      until not NextIf(tkCOMMA);

      ParamType := ParseParamType(IsRef, MayUntype);

      // Optional default value
      DefaultExpr := nil;
      if NextIf(tkEQ) or NextIf(tkASGN) then DefaultExpr := ParseExpression();

      for i := 0 to High(ParamIdents) do
      begin
        SetLength(ArgsDefaults, Length(ArgsDefaults) + 1);
        ArgsDefaults[High(ArgsDefaults)] := DefaultExpr;
        if DefaultExpr <> nil then HasDefaults := True;
        ArgsNames += ParamIdents[i];
        if IsRef then ArgsPass += pbRef else ArgsPass += pbCopy;
        ArgsTypes += ParamType;
      end;
      if not NextIf(tkSEMI) then Break;
    end;
    Consume(tkRPARENTHESES);
  end;

  // a method whose header in the type body had defaults the body leaves out
  if (TypePrefix <> '') and not HasDefaults then
    for i := 0 to High(FStubParamNames) do
      if FStubParamNames[i] = XprCase(TypePrefix + '.' + FuncName) then
      begin
        StubDefs := StubDefaults(FStubParamPos[i]);
        if Length(StubDefs) = Length(ArgsNames) then
        begin
          ArgsDefaults := StubDefs;
          HasDefaults := True;
          Break;
        end;
      end;

  // Return type for functions (not for constructor/destructor)
  if (isOperator or isProperty) and (Current.Token = tkCOLON) then IsFunction := True;

  if IsFunction and (not IsConstructor) and (not IsDestructor) then
  begin
    Consume(tkCOLON);
    RetType := ParseTypeDefinition();
  end;

  // FPC's implicit conversion `operator := (x: A): B` is Express's
  // `operator := (ref Result: B; x: A)` with @autocast
  AsgnOp := isOperator and (FuncName = OperatorFuncName(op_Asgn)) and
            (Length(ArgsNames) = 1) and (RetType <> nil);
  if AsgnOp then
  begin
    Insert('Result', ArgsNames, 0);
    Insert(RetType, ArgsTypes, 0);
    Insert(pbRef, ArgsPass, 0);
    if HasDefaults then Insert(nil, ArgsDefaults, 0);
    RetType := nil;
    IsFunction := False;
  end;

  Consume(tkSEMI);

  // -- Modifiers ------------------------------------------------------------
  Annotations := nil;
  IsForward   := False;
  IsStatic    := False;
  CallConv    := '';
  IsExtLib    := False;

  repeat
    ModName := ConsumeModifier(IsForward);
    if ModName = '' then Break;
    // `external 'lib' [name 'X']`: a native routine, as Express's
    // @native('lib::X'), called through the FFI. Without a library (FPC's
    // externals of its own runtime) it stays a header.
    if (ModName = 'external') and (FExternalLib <> '') then
    begin
      if FExternalName = '' then FExternalName := FuncName;
      AddAnnot('native', XTree_String.Create(FExternalLib + '::' + FExternalName, FContext, DocPos));
      IsExtLib := True;
      IsForward := False;
      Continue;
    end;
    if IsForward then Break; // forward decl - stop immediately

    if (ModName = 'cdecl') or (ModName = 'stdcall') or (ModName = 'pascal') or
       (ModName = 'register') or (ModName = 'safecall') then
      CallConv := ModName
    else if ModName = 'winapi' then
      CallConv := 'stdcall'
    else
    if (ModName = 'inline') or (ModName = 'jit') or (ModName = 'jitlow') then
    begin
      if ModName = 'jit' then AddAnnot(ModName, XTree_String.Create('max', FContext, DocPos))
      else if ModName = 'jitlow' then AddAnnot('jit', XTree_String.Create('low', FContext, DocPos))
      else AddAnnot(ModName, nil);
    end
    else if (ModName = 'virtual') or (ModName = 'overload') or (ModName = 'override') then
    begin
      AddAnnot(ModName, nil);
      // TObject's and Exception's virtuals (Destroy, ToString, ...) are not
      // all Express's: overriding one that is not there declares it
      if (ModName = 'override') and (ClsName <> '') and
         ((FClassParent = '') or (FClassParent = 'tobject') or (FClassParent = 'exception')) then
        AddAnnot('override_rtl', nil);
    end
    else if ModName = 'reintroduce' then
      AddAnnot(ModName, nil)
    else if ModName = 'static' then
      IsStatic := True;
  until False;
  if AsgnOp then AddAnnot('autocast', nil);

  if ForceForward then IsForward := True;

  // The convention of a routine with a body: native code calls it by its
  // address (EmitNativePointer). The others are as good as FPC's own `register`.
  // `cdecl` may stand in the header only: in the interface, a class, a `forward`.
  if not IsExtLib then
  begin
    if NoCallbacks or ((CallConv <> 'cdecl') and (CallConv <> 'stdcall')) then CallConv := '';
    HeaderKey := XprCase(TypePrefix + '.' + FuncName) + '(';
    for i := 0 to High(ArgsTypes) do
      if ArgsTypes[i] <> nil then HeaderKey += XprCase(ArgsTypes[i].ToString()) + ';';
    if IsForward and (CallConv <> '') then
    begin
      FHeaderKeys  += HeaderKey;
      FHeaderConvs += CallConv;
    end
    else if CallConv = '' then
      for i := 0 to High(FHeaderKeys) do
        if FHeaderKeys[i] = HeaderKey then CallConv := FHeaderConvs[i];
    if (CallConv = '') and (not NoCallbacks) and (TypePrefix <> '') and (ClsName = '') then
      for i := 0 to High(FMethodStubs) do
        if FMethodStubs[i].Name = XprCase(TypePrefix + '.' + FuncName) then
        begin
          if Pos('cdecl;', FMethodStubs[i].Modifiers) > 0 then
            CallConv := 'cdecl'
          else if (Pos('stdcall;', FMethodStubs[i].Modifiers) > 0) or (Pos('winapi;', FMethodStubs[i].Modifiers) > 0) then
            CallConv := 'stdcall';
        end;
  end;

  // `class function X: T; static;` declared in a record body: the stub said static
  StubStatic := False;
  if (TypePrefix <> '') and (ClsName = '') then
    for i := 0 to High(FMethodStubs) do
      if (FMethodStubs[i].Name = XprCase(TypePrefix + '.' + FuncName)) and
         (Pos('static;', FMethodStubs[i].Modifiers) > 0) then
      begin
        IsStatic := True;
        StubStatic := True;
      end;

  // a class's `class function`: static
  if (TypePrefix <> '') and InStrArr(XprCase(TypePrefix + '.' + FuncName), FClassStatics) and
     (SaidClass or not InStrArr(XprCase(TypePrefix + '.' + FuncName), FObjectMethods)) then
  begin
    IsStatic := True;
    StubStatic := True;
  end;

  // static type method: a free routine named '!T.M', reached through T.M or x.M
  StaticOf := '';
  OfGeneric := (TypePrefix <> '') and InStrArr(XprCase(TypePrefix + '.' + FuncName), FGenericStatics);
  if OfGeneric then
    StaticOf := TypePrefix
  else if IsStatic and (TypePrefix <> '') and (StubStatic or not IsClassMethod(TypePrefix, FuncName)) then
  begin
    StaticOf := TypePrefix;
    AddStaticMethod(TypePrefix, FuncName);
    FuncName := '!' + TypePrefix + '.' + FuncName;
    TypePrefix := '';
  end;

  // 2. Modifiers declared previously in the class stub header (e.g. `Speak; virtual;`)
  if TypePrefix <> '' then
  begin
    FullMName := XprCase(TypePrefix + '.' + FuncName);
    FTypeMethods += FullMName;

    for i := 0 to High(FMethodStubs) do
    begin
      if FMethodStubs[i].Name = FullMName then
      begin
        SavedMods := FMethodStubs[i].Modifiers;
        SplitMods := SavedMods.Split([';']);
        for j := 0 to High(SplitMods) do
        begin
          if SplitMods[j] = '' then Continue;
          ModName := SplitMods[j];
          if (ModName = 'virtual') or (ModName = 'overload') or (ModName = 'override') or
             (ModName = 'reintroduce') then
            AddAnnot(ModName, nil);
        end;
        Break;
      end;
    end;
  end;

  // a record constructor: the method __ctor_Name fills Self, and the static
  // function TRec.Name(args) makes a record and calls it on its Result
  RecCtor := IsConstructor and (TypePrefix <> '') and
             InStrArr(XprCase(TypePrefix + '.' + FuncName), FRecordCtors);
  if RecCtor then
  begin
    CtorName := FuncName;
    FuncName := '__ctor_' + FuncName;
    IsConstructor := False;
  end;

  // constructors are virtual here; one with an inherited signature replaces it
  if IsConstructor then
  begin
    AddAnnot('virtual', nil);
    AddAnnot('reintroduce', nil);
  end;

  // `override` on a routine that is not a class method (Lape): the earlier
  // routine with this name and arity is renamed, and `inherited` calls it.
  SavedInherit := FInheritTarget;
  SavedInheritArgs := FInheritArgs;
  SavedInheritSelf := FInheritSelf;
  FInheritTarget := '';
  FInheritArgs := ArgsNames; // a bare `inherited` passes this routine's parameters
  SavedInheritParent := FInheritParent;
  FInheritParent := '';
  LooseOverride := False;
  if (not IsForward) and (Annotations <> nil) and HasAnnot('override') and
     ((TypePrefix = '') or not IsClassMethod(TypePrefix, FuncName)) then
  begin
    DropAnnot('override');
    LooseOverride := True;
    FInheritTarget := FuncName;
    FInheritArgs := ArgsNames;
    FInheritSelf := TypePrefix <> '';
    for i := High(FRecParentKeys) downto 0 do
      if FRecParentKeys[i] = XprCase(TypePrefix) then
      begin
        FInheritParent := FRecParentVals[i];
        Break;
      end;
  end;

  if (TypePrefix = '') and not (isOperator or isProperty) then
    FRoutineNames += XprCase(FuncName);

  if ((Length(ArgsNames) = 0) or ((Length(ArgsDefaults) > 0) and (ArgsDefaults[0] <> nil))) and
     (TypePrefix = '') and not (isOperator or isProperty) and not IsNoArgFunc(XprCase(FuncName)) then
  begin
    SetLength(FNoArgFuncs, Length(FNoArgFuncs) + 1);
    FNoArgFuncs[High(FNoArgFuncs)] := XprCase(FuncName);
  end;

  // a routine of a library: no body, the FFI calls it
  if IsExtLib then
  begin
    Result := XTree_Function.Create(FuncName, ArgsNames, ArgsPass, ArgsTypes, RetType,
                                    XTree_ExprList.Create(FContext, DocPos), FContext, Doc);
    (Result as XTree_Function).Annotations       := Annotations;
    (Result as XTree_Function).CallingConvention := CallConv;
    (Result as XTree_Function).isProperty        := isProperty;
    if HasDefaults then (Result as XTree_Function).ArgDefaults := ArgsDefaults;
    if TypePrefix <> '' then BindToType(Result as XTree_Function);
    FGenericParamNames := SavedGenParams;
    Exit(Result);
  end;

  if IsForward then
  begin
    // the header of a generic function: its body is what declares it
    if (Length(TypeParams) > 0) and (TypePrefix = '') then
    begin
      FGenericParamNames := SavedGenParams;
      Exit(XTree_Pass.Create(FContext, Doc));
    end;
    Result := XTree_Function.Create(FuncName, ArgsNames, ArgsPass, ArgsTypes, RetType, nil, FContext, Doc);
    (Result as XTree_Function).isConstructor := IsConstructor;
    (Result as XTree_Function).TypeParams    := TypeParams;
    SetLength((Result as XTree_Function).TypeConstraints, Length((Result as XTree_Function).TypeParams));
    (Result as XTree_Function).Annotations   := Annotations;
    (Result as XTree_Function).IsForwardDecl := True;
    (Result as XTree_Function).isStatic      := OfGeneric;
    (Result as XTree_Function).CallingConvention := CallConv;
    (Result as XTree_Function).FSettings.NoCallbacks := NoCallbacks;
    FGenericParamNames := SavedGenParams;
    if HasDefaults then (Result as XTree_Function).ArgDefaults := ArgsDefaults;
    if TypePrefix <> '' then BindToType(Result as XTree_Function);
    Exit(Result);
  end;

  // -- Body -----------------------------------------------------------------
  Body := XTree_ExprList.Create(FContext, DocPos);
  BodyStart := FPos;
  Inc(FRoutineDepth);

  IsAsm := False;
  SavedFuncName := FFuncName;
  FFuncName := '';
  if (RetType <> nil) and not (isOperator or isProperty) then
  begin
    FFuncName := XprCase(FuncName);
    i := Pos('.', FFuncName);
    if i > 0 then FFuncName := Copy(FFuncName, i + 1, Length(FFuncName)); // !T.Name
  end;

  // What the body may index: parameters, Result and (in a method) Self's fields
  SavedVars := Length(FVars);
  SavedSelf := FSelfType;
  SavedStaticSelf := FStaticSelf;
  SavedNoSelf := FNoSelf;
  FSelfType := TypePrefix;
  FStaticSelf := '';
  // a routine nested in a method sees Self's fields too (Self is captured)
  NestedInMethod := (TypePrefix = '') and (StaticOf = '') and (SavedSelf <> '') and (SavedStaticSelf = '');
  if NestedInMethod then
    FSelfType := SavedSelf
  else
    FNoSelf := FLape and FExplicitSelf and (TypePrefix <> '') and not InStrArr(XprCase(TypePrefix), FClasses);
  if StaticOf <> '' then
  begin
    FSelfType := StaticOf;
    FStaticSelf := XprCase(StaticOf);
  end;
  for i := 0 to High(ArgsNames) do DeclareVar(ArgsNames[i], ArgsTypes[i]);
  if RetType <> nil then
  begin
    DeclareVar('Result', RetType);
    Body.List += StaticInit(XTree_Identifier.Create('Result', FContext, Doc), RetType, Doc);
  end;
  try

  // Local declarations (var / const / type / label / nested routines)
  while True do
  begin
    if Current.Token in [tkKW_VAR, tkKW_TYPE, tkKW_CONST, tkKW_FUNC] then
    begin
      LocalDecls := ParseDeclarations();
      for i := 0 to High(LocalDecls) do Body.List += LocalDecls[i];
    end
    else if Current.Token = tkIDENT then
    begin
      S := XprCase(Current.Value);
      if (S = 'procedure') or (S = 'function') or (S = 'constructor') or (S = 'destructor') then
      begin
        LocalDecls := ParseDeclarations();
        for i := 0 to High(LocalDecls) do Body.List += LocalDecls[i];
      end
      else if S = 'label' then
      begin
        Next();
        while Current.Token in [tkIDENT, tkINTEGER] do
        begin
          Next();
          if not NextIf(tkCOMMA) then Break;
        end;
        NextIf(tkSEMI);
      end
      else
      begin
        IsAsm := AtAssembler();
        Break; // Reached 'begin' or other statement, break out
      end
    end
    else
      Break;
  end;

  if ((TypePrefix <> '') or NestedInMethod) and not FNoSelf and not OfGeneric then
  begin
    SelfWith := XTree_With.Create(
                   [XTree_Identifier.Create('self', FContext, Doc)],
                   ParseBlock(),
                   FContext,
                   Doc
                 );
    SelfWith.ImplicitSelf := True;
    Body.List += SelfWith;
  end else
    Body.List += ParseBlock();
  Consume(tkSEMI);
  // FillChar and so on in assembler: the system's own does the same
  if IsAsm and (TypePrefix = '') and (StaticOf = '') and FContext.HasSystemName(FuncName) then
    Exit(XTree_Pass.Create(FContext, Doc));
  finally
    Dec(FRoutineDepth);
    FFuncName := SavedFuncName;
    SetLength(FVars, SavedVars);
    FSelfType := SavedSelf;
    FNoSelf := SavedNoSelf;
    FInheritTarget := SavedInherit;
    FInheritArgs := SavedInheritArgs;
    FInheritSelf := SavedInheritSelf;
    FInheritParent := SavedInheritParent;
    FStaticSelf := SavedStaticSelf;
    FGenericParamNames := SavedGenParams;
  end;

  // -- Assemble -------------------------------------------------------------
  Result := XTree_Function.Create(FuncName, ArgsNames, ArgsPass, ArgsTypes,
                                   RetType, Body, FContext, Doc);
  (Result as XTree_Function).isConstructor := IsConstructor;
  (Result as XTree_Function).TypeParams    := TypeParams;
  SetLength((Result as XTree_Function).TypeConstraints, Length((Result as XTree_Function).TypeParams));
  (Result as XTree_Function).Annotations := Annotations;
  (Result as XTree_Function).CallingConvention := CallConv;
  (Result as XTree_Function).FSettings.NoCallbacks := NoCallbacks; // not of a directive after the body
  (Result as XTree_Function).isProperty  := isProperty;
  if HasDefaults then (Result as XTree_Function).ArgDefaults := ArgsDefaults;

  if TypePrefix <> '' then
    BindToType(Result as XTree_Function);

  // If it's a method body bound to a class (and not ForceForward), it's the implementation!
  // (an override of a type method is a new definition that shadows the old one)
  if (TypePrefix <> '') and (not ForceForward) and not LooseOverride then
    (Result as XTree_Function).IsImplementation := True;

  // TBox<K>.Get: the body of a generic class's method goes into the class,
  // in place of its header, so that every specialization gets it
  if (TypePrefix <> '') and (not ForceForward) and (ClsName = '') and
     SpliceGenericMethod(TypePrefix, XTree_Function(Result)) then
    Exit(XTree_Pass.Create(FContext, Doc));

  if (Length(TypeParams) = 0) and (FRoutineDepth = 0) and (ClsName = '') then
    DropBody(BodyStart);

  if False then
  begin
    SetLength(CallArgs, Length(ArgsNames));
    for i := 0 to High(ArgsNames) do
      CallArgs[i] := XTree_Identifier.Create(ArgsNames[i], FContext, Doc);
    CtorCall := XTree_Invoke.Create(XTree_Identifier.Create(FuncName, FContext, Doc), CallArgs, FContext, Doc);
    CtorCall.SelfExpr := XTree_Identifier.Create('Result', FContext, Doc);
    CtorFn := XTree_Function.Create('!' + TypePrefix + '.' + CtorName, ArgsNames, ArgsPass, ArgsTypes,
                                    (Result as XTree_Function).SelfType,
                                    XTree_ExprList.Create([CtorCall], FContext, Doc), FContext, Doc);
    if HasDefaults then
    begin
      SetLength(CtorFn.ArgDefaults, Length(ArgsDefaults));
      for i := 0 to High(ArgsDefaults) do
        if ArgsDefaults[i] <> nil then CtorFn.ArgDefaults[i] := ArgsDefaults[i].Copy();
    end;
    FPostRoutines += CtorFn;
  end;

  // Wrap in XTree_GenericFunction when type params are declared
  if Length(TypeParams) > 0 then
    Result := XTree_GenericFunction.Create(Result, FContext, Doc);
end;

(*
  A class's `property Name[Index: T]: T read R write W; default;`. R and W
  are fields or methods of the class; an indexed property's are methods. The
  getter is a property routine Name(Index): T, the setter Name(Index; Value);
  a default property is also `__index__`, so obj[i] reaches it.
*)
function TPascalParser.ParseClassProperty(const ClsName: string; const Known: XNodeArray): XNodeArray;
var
  Doc: TDocPos;
  PropName, ReadName, WriteName: string;
  IdxNames: TStringArray;
  IdxTypes: XTypeArray;
  IdxPass: TPassArgsBy;
  PropType, SelfT: XType;
  IsDefault: Boolean;
  Names: TStringArray;
  Depth, i: Int32;

  function IsMethodName(const N: string): Boolean;
  var k: Int32;
  begin
    for k := 0 to High(Known) do
      if (Known[k] is XTree_Function) and (XprCase(XTree_Function(Known[k]).Name) = XprCase(N)) then
        Exit(True);
    // a record's methods are known by their headers
    Result := IsTypeMethod(ClsName, N);
  end;

  function SelfNode(): XTree_Node;
  begin
    Result := XTree_Identifier.Create('Self', FContext, Doc);
  end;

  function IndexArgs(): XNodeArray;
  var k: Int32;
  begin
    Result := nil;
    for k := 0 to High(IdxNames) do
      Result += XTree_Identifier.Create(IdxNames[k], FContext, Doc);
  end;

  function MakeRoutine(const Name: string; const ANames: TStringArray; const ATypes: XTypeArray;
                       const APass: TPassArgsBy; Ret: XType; Stmt: XTree_Node): XTree_Function;
  var Body: XTree_ExprList;
  begin
    Body := XTree_ExprList.Create(FContext, Doc);
    Body.List += Stmt;
    Result := XTree_Function.Create(Name, ANames, APass, ATypes, Ret, Body, FContext, Doc);
    Result.isProperty := True;
    Result.SelfType := SelfT;
  end;

  // Self.FRec.X
  function FieldNode(const Path: string): XTree_Node;
  var Part: string;
  begin
    Result := SelfNode();
    for Part in Path.Split(['.']) do
      Result := XTree_Field.Create(Result, XTree_Identifier.Create(Part, FContext, Doc), FContext, Doc);
  end;

  procedure Emit(const Name: string);
  var
    Fn: XTree_Function;
    Get: XTree_Node;
    Inv: XTree_Invoke;
    SetNames: TStringArray;
    SetTypes: XTypeArray;
    SetPass: TPassArgsBy;
  begin
    if ReadName <> '' then
    begin
      if (Length(IdxNames) > 0) or IsMethodName(ReadName) then
      begin
        Inv := XTree_Invoke.Create(XTree_Identifier.Create(ReadName, FContext, Doc), IndexArgs(), FContext, Doc);
        Inv.SelfExpr := SelfNode();
        Get := Inv;
      end else
        Get := FieldNode(ReadName);
      Fn := MakeRoutine(Name, IdxNames, IdxTypes, IdxPass, PropType,
        XTree_Assign.Create(op_Asgn, XTree_Identifier.Create('Result', FContext, Doc), Get, FContext, Doc));
      if Get is XTree_Field then Fn.ReadsField := ReadName;
      Result += Fn;
    end;
    if WriteName <> '' then
    begin
      SetNames := Copy(IdxNames); SetTypes := Copy(IdxTypes); SetPass := Copy(IdxPass);
      SetNames += 'Value'; SetTypes += PropType; SetPass += pbCopy;
      if (Length(IdxNames) > 0) or IsMethodName(WriteName) then
      begin
        Inv := XTree_Invoke.Create(XTree_Identifier.Create(WriteName, FContext, Doc),
                 IndexArgs() + XTree_Node(XTree_Identifier.Create('Value', FContext, Doc)), FContext, Doc);
        Inv.SelfExpr := SelfNode();
        Get := Inv;
      end else
        Get := XTree_Assign.Create(op_Asgn, FieldNode(WriteName), XTree_Identifier.Create('Value', FContext, Doc), FContext, Doc);
      Result += MakeRoutine(Name, SetNames, SetTypes, SetPass, nil, Get);
    end;
  end;

begin
  Result := nil;
  Doc := DocPos;
  Consume(tkKW_PROPERTY);
  PropName := Current.Value;
  Consume(tkIDENT);
  IdxNames := nil; IdxTypes := nil; IdxPass := nil;
  if NextIf(tkLSQUARE) then
  begin
    repeat
      NextIf(tkKW_CONST); NextIf(tkKW_VAR); NextIfIdent('constref');
      Names := nil;
      repeat
        Names += Current.Value;
        Consume(tkIDENT);
      until not NextIf(tkCOMMA);
      Consume(tkCOLON);
      PropType := ParseTypeDefinition();
      for i := 0 to High(Names) do
      begin
        IdxNames += Names[i]; IdxTypes += PropType; IdxPass += pbCopy;
      end;
    until not NextIf(tkSEMI);
    Consume(tkRSQUARE);
  end;

  // a redeclared property (property X; in a child) has no type: nothing to make
  if not NextIf(tkCOLON) then
  begin
    while not (Current.Token in [tkSEMI, tkKW_END, tkUNKNOWN]) do Next();
    NextIf(tkSEMI);
    Exit;
  end;
  PropType := ParseTypeDefinition();

  ReadName := ''; WriteName := '';
  Depth := 0;
  while not (Current.Token in [tkSEMI, tkKW_END, tkUNKNOWN]) do
  begin
    // (write is the print keyword's token)
    if XprCase(Current.Value) = 'read' then
    begin
      Next(); ReadName := Current.Value; Next();
      // read FEmitter.Bytecode: a field of a field
      while (Current.Token = tkDOT) and (Peek(1).Token = tkIDENT) do
      begin
        Next(); ReadName += '.' + Current.Value; Next();
      end;
    end
    else if XprCase(Current.Value) = 'write' then
    begin
      Next(); WriteName := Current.Value; Next();
      while (Current.Token = tkDOT) and (Peek(1).Token = tkIDENT) do
      begin
        Next(); WriteName += '.' + Current.Value; Next();
      end;
    end
    else
      Next(); // index N, stored, default V, implements I: not used
  end;
  NextIf(tkSEMI);
  IsDefault := False;
  if (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'default') and (Peek(1).Token = tkSEMI) then
  begin
    IsDefault := True;
    Next(); Next();
  end;

  SelfT := FContext.GetType(ClsName);
  if (SelfT <> nil) and IsOwnTypeName(ClsName, SelfT) then SelfT := nil;
  if SelfT = nil then
  begin
    SelfT := XType.Create(xtUnknown);
    SelfT.Name := ClsName;
    FContext.AddManagedType(SelfT);
  end;

  FTypeProps += XprCase(ClsName + '.' + PropName);
  Emit(PropName);
  if IsDefault then Emit('__index__');
end;

function TPascalParser.SpliceGenericMethod(const ClsName: string; Fn: XTree_Function): Boolean;
var
  Decl: XTree_ClassDecl;
  Header: XTree_Function;
  i, k, Found: Int32;
  Same: Boolean;
begin
  Result := False;
  // a generic record: the method is kept with it, specialized with the record
  for i := High(FGenericRecords) downto 0 do
    if XprCase(FGenericRecords[i].Name) = XprCase(ClsName) then
    begin
      Fn.TypeParams       := nil;
      Fn.TypeConstraints  := nil;
      Fn.IsImplementation := False;
      FGenericRecords[i].Methods += Fn;
      Exit(True);
    end;

  Decl := nil;
  for i := High(FGenericClasses) downto 0 do
    if XprCase(FGenericClasses[i].ClassDeclName) = XprCase(ClsName) then
    begin
      Decl := FGenericClasses[i];
      Break;
    end;
  if Decl = nil then Exit;

  // the header of the same name and parameters (the first of the name and
  // count when the types are spelled differently)
  Found := -1;
  for i := 0 to High(Decl.Methods) do
  begin
    if not (Decl.Methods[i] is XTree_Function) then Continue;
    Header := XTree_Function(Decl.Methods[i]);
    if (XprCase(Header.Name) <> XprCase(Fn.Name)) or
       (Length(Header.ArgTypes) <> Length(Fn.ArgTypes)) or
       (Header.ProgramBlock <> nil) and not Header.IsForwardDecl then Continue;
    Same := True;
    for k := 0 to High(Header.ArgTypes) do
      if (Header.ArgTypes[k] <> nil) and (Fn.ArgTypes[k] <> nil) and
         (XprCase(Header.ArgTypes[k].ToString()) <> XprCase(Fn.ArgTypes[k].ToString())) then
        Same := False;
    if Same then begin Found := i; Break; end;
    if Found < 0 then Found := i;
  end;
  if Found < 0 then Exit;

  Header := XTree_Function(Decl.Methods[Found]);
  Fn.SelfType         := Header.SelfType;
  Fn.TypeParams       := nil;
  Fn.TypeConstraints  := nil;
  Fn.IsImplementation := False;
  Fn.IsForwardDecl    := False;
  Fn.Annotations      := Header.Annotations;
  Fn.isConstructor    := Header.isConstructor;
  Fn.isStatic         := Header.isStatic;
  if Length(Fn.ArgDefaults) = 0 then Fn.ArgDefaults := Header.ArgDefaults;
  Decl.Methods[Found] := Fn;
  Result := True;
end;

// -----------------------------------------------------------------------------
//  Statements & blocks
// -----------------------------------------------------------------------------

// asm .. end: the tokenizer leaves out what is in it
function TPascalParser.AtAssembler(): Boolean;
begin
  Result := (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'asm') and (Peek(1).Token = tkKW_END);
end;

function TPascalParser.ParseBlock(): XTree_ExprList;
var Nodes: XNodeArray;
begin
  SetLength(Nodes, 0);
  if AtAssembler() then
    Exit(XTree_ExprList.Create([ParseStatement()], FContext, DocPos));
  Consume(tkKW_BEGIN);
  while not NextIf(tkKW_END) do
  begin
    if Current.Token = tkSEMI then begin Next(); Continue; end;
    Nodes += ParseListStatement();
    NextIf(tkSEMI);
  end;
  Result := XTree_ExprList.Create(Nodes, FContext, DocPos);
end;

function TPascalParser.ParseStatement(): XTree_Node;
var
  S:         string;
  LabelName: string;
  Doc:       TDocPos;
  inv:       XTree_Invoke;
  Args:      XNodeArray;
  HasParens: Boolean;
  WTarget:   XTree_Node;
begin
  Doc := DocPos;

  // Empty statement:  if x then ;   case 1: ;   begin end
  if Current.Token in [tkSEMI, tkKW_END, tkKW_ELSE, tkKW_UNTIL, tkKW_EXCEPT, tkKW_FINALLY] then
    Exit(XTree_Pass.Create(FContext, Doc));

  if Current.Token = tkKW_BEGIN then Exit(ParseBlock());

  // there is no assembler: it compiles, and says so when it is reached
  if AtAssembler() then
  begin
    Next(); Next();
    Exit(XTree_Raise.Create(XTree_ClassCreate.Create('Exception',
      [XTree_String.Create('Assembler code cannot be run', FContext, Doc)], FContext, Doc), FContext, Doc));
  end;

  // Oxygene style inline declaration:  var x := 1;  var y: Int32;
  if Current.Token in [tkKW_VAR, tkKW_CONST] then
  begin
    Args := ParseVarBlock(Current.Token = tkKW_CONST, True);
    if Length(Args) = 1 then Exit(Args[0]);
    Exit(XTree_ExprList.Create(Args, FContext, Doc));
  end;

  // System.WriteLn(..): the statement, as without the System
  if (Peek(1).Token = tkDOT) and (Peek(2).Token = tkIDENT) then
    case XprCase(Peek(2).Value) of
      'write', 'writeln':
        if SkipSystem() then FTokenizer.Tokens[FPos].Token := tkKW_PRINT;
      'writestr':
        SkipSystem();
    end;

  // -- Check for goto / label placement before the expression parser ---------
  if Current.Token = tkIDENT then
  begin
    S := XprCase(Current.Value);

    // WriteStr(s, a, b): s := the text Write(a, b) would print
    if (S = 'writestr') and (Peek(1).Token = tkLPARENTHESES) then
    begin
      Next(); Consume(tkLPARENTHESES);
      Args := nil;
      WTarget := ParseExpression();
      while NextIf(tkCOMMA) do Args += ParseExpression();
      Consume(tkRPARENTHESES);
      Result := XTree_Write.Create(Args, False, FContext, Doc);
      if FLape then XTree_Write(Result).ToText := '__lapestr__';
      XTree_Write(Result).Target := WTarget;
      Exit;
    end;

    // Str(x:w:d, s): s := the text Write(x:w:d) would print
    if (S = 'str') and (Peek(1).Token = tkLPARENTHESES) and not IsRoutineName(S) and
       ((FSelfType = '') or not IsTypeMethod(FSelfType, S)) then
    begin
      Next(); Next();
      Result := XTree_Write.Create([ParseExpression()], False, FContext, Doc);
      if NextIf(tkCOLON) then
      begin
        XTree_Write(Result).Widths := [ParseExpression()];
        if NextIf(tkCOLON) then XTree_Write(Result).Decimals := [ParseExpression()];
      end;
      Consume(tkCOMMA);
      XTree_Write(Result).Target := ParseExpression();
      Consume(tkRPARENTHESES);
      Exit;
    end;

    // New(p): a word of Express's own, so the routine has another name
    if (S = 'new') and (Peek(1).Token = tkLPARENTHESES) and not IsRoutineName(S) and
       ((FSelfType = '') or not IsTypeMethod(FSelfType, S)) then
      FTokenizer.Tokens[FPos].Value := '__New';

    // WriteLn / Write -> ParsePrint
    if (S = 'writeln') or (S = 'write') then
    begin
      Next(); // consume WriteLn/Write
      SetLength(Args, 0);
      HasParens := NextIf(tkLPARENTHESES);
      if HasParens then
      begin
        if Current.Token <> tkRPARENTHESES then
          Args := ParseExpressionList();
        Consume(tkRPARENTHESES);
      end;
      Exit(XTree_Print.Create(Args, FContext, Doc));
    end;

    // goto LabelName
    if S = 'goto' then
    begin
      Next(); // consume 'goto'
      LabelName := Current.Value;
      if not NextIf(tkINTEGER) then Consume(tkIDENT);
      Exit(XTree_Goto.Create(LabelName, FContext, Doc));
    end;

    // LabelName:   (label placement - ident followed by bare colon, not :=)
    if (Peek(1).Token = tkCOLON) then
    begin
      LabelName := Current.Value;
      Next(); // consume ident
      Next(); // consume ':'
      Exit(XTree_Label.Create(LabelName, FContext, Doc));
    end;
  end;

  // `label 10;` has numbers for names too
  if (Current.Token = tkINTEGER) and (Peek(1).Token = tkCOLON) then
  begin
    LabelName := Current.Value;
    Next(); Next();
    Exit(XTree_Label.Create(LabelName, FContext, Doc));
  end;

  case Current.Token of
    tkKW_IF:       Result := ParseIf();
    tkKW_WHILE:    Result := ParseWhile();
    tkKW_REPEAT:   Result := ParseRepeat();
    tkKW_FOR:      Result := ParseFor();
    tkKW_CASE:     Result := ParseCase();
    tkKW_TRY:      Result := ParseTry();
    tkKW_WITH:     Result := ParseWith();
    tkKW_RAISE:    Result := ParseRaise();
    tkKW_PRINT:    Result := ParsePrint();
    tkKW_BREAK:    begin Result := XTree_Break.Create(FContext, Doc);    Next(); end;
    tkKW_CONTINUE: begin Result := XTree_Continue.Create(FContext, Doc); Next(); end;
    // 'pass' is an Express no-op - treat as empty statement
    tkKW_PASS:     begin Result := XTree_Pass.Create(FContext, Doc);     Next(); end;
  else
    begin
      Result := ParseExpression();
      // In Pascal, a standalone identifier or field access used as a statement
      // is a parameterless procedure call (e.g. `MyGreeter.SayHello;`).
      if Result is XTree_Identifier then
      begin
        Result := XTree_Invoke.Create(Result, nil, FContext, Result.FDocPos);
      end
      else if Result is XTree_Field then
      begin
        inv := XTree_Invoke.Create(XTree_Field(Result).Right, nil, FContext, Result.FDocPos);
        inv.SelfExpr := XTree_Field(Result).Left;
        Result := inv;
      end
      else if Result is XTree_Invoke then
      begin
        inv := XTree_Invoke(Result);
        if (inv.Method is XTree_Identifier) and (inv.SelfExpr = nil) and not FNoIOChecks and
           not IsRoutineName(XprCase(XTree_Identifier(inv.Method).Name)) and
           IsIORoutine(XprCase(PlainName(XTree_Identifier(inv.Method).Name))) then
          Exit(XTree_ExprList.Create([Result,
            XTree_Invoke.Create(XTree_Identifier.Create('__iocheck', FContext, Doc), nil, FContext, Doc)], FContext, Doc));
        // FillMem(buf, ...) on a static array fills its items, not the array's handle
        if (inv.Method is XTree_Identifier) and (inv.SelfExpr = nil) and
           ((XprCase(PlainName(XTree_Identifier(inv.Method).Name)) = 'fillmem') or
            (XprCase(PlainName(XTree_Identifier(inv.Method).Name)) = 'fillchar')) and
           (Length(inv.Args) > 0) and (Length(StaticDimsOf(StaticTypeOf(inv.Args[0]))) > 0) then
          inv.Args[0] := XTree_Index.Create(inv.Args[0], XTree_Int.Create('0', FContext, Doc), FContext, Doc);
      end;
    end;
  end;
end;

{ The statement of a then, a case branch or an exception handler }
function TPascalParser.ParseBeforeElse(): XTree_Node;
var Outer: Boolean;
begin
  Outer := FElseTaken;
  FElseTaken := True;
  Result := ParseStatement();
  FElseTaken := Outer;
end;

{ A statement inside a statement sequence. An empty statement is fine, but a
  token that ends no sequence here (a stray `else`, say) must not loop. }
function TPascalParser.ParseListStatement(): XTree_Node;
var Start: Int32; Outer: Boolean;
begin
  Start := FPos;
  Outer := FElseTaken;
  FElseTaken := False;
  Result := ParseStatement();
  FElseTaken := Outer;
  if (FPos = Start) and not (Current.Token in [tkSEMI]) then
    FContext.RaiseExceptionFmt('Unexpected `%s`', [Current.Value], DocPos);
end;

// -----------------------------------------------------------------------------
//  Individual statement parsers
// -----------------------------------------------------------------------------

{ Write(a, b:w, x:w:d) / WriteLn(...)  ->  XTree_Write
  Arguments are joined without a separator; WriteLn adds the line break. }
function TPascalParser.ParsePrint(): XTree_Print;
var
  Args, Widths, Decs: XNodeArray;
  Doc: TDocPos;
  IsLn: Boolean;
  W: XTree_Write;
begin
  Doc := DocPos;
  IsLn := XprCase(Current.Value) <> 'write';
  Consume(tkKW_PRINT);
  Args := nil; Widths := nil; Decs := nil;
  if NextIf(tkLPARENTHESES) then
  begin
    if Current.Token <> tkRPARENTHESES then
      repeat
        Args += ParseExpression();
        // `+= nil` would append nothing, so grow the arrays explicitly
        SetLength(Widths, Length(Args));
        SetLength(Decs,   Length(Args));
        if NextIf(tkCOLON) then
        begin
          Widths[High(Widths)] := ParseExpression();
          if NextIf(tkCOLON) then Decs[High(Decs)] := ParseExpression();
        end;
      until not NextIf(tkCOMMA);
    Consume(tkRPARENTHESES);
  end;
  // WriteLn(Output, ..)
  if (Length(Args) > 0) and (Args[0] is XTree_Identifier) and
     ((XprCase(XTree_Identifier(Args[0]).Name) = 'stdout') or
      (XprCase(XTree_Identifier(Args[0]).Name) = 'output')) and
     (StaticTypeOf(Args[0]) = nil) then
  begin
    Delete(Args, 0, 1); Delete(Widths, 0, 1); Delete(Decs, 0, 1);
  end;
  W := XTree_Write.Create(Args, IsLn, FContext, Doc);
  W.NoCheck  := FNoIOChecks;
  W.Widths   := Widths;
  W.Decimals := Decs;
  if FLape then W.ToText := '__lapestr__';
  Result := W;
end;

function TPascalParser.ParseIf(): XTree_If;
var Cond, ThenBody: XTree_Node; ElseBody: XTree_ExprList; Doc: TDocPos;
begin
  Doc := DocPos;
  Consume(tkKW_IF);
  Cond := XTree_Truthy.Create(ParseExpression(), FContext, Doc);
  Consume(tkKW_THEN);
  ThenBody := ParseBeforeElse();
  ElseBody := nil;
  if NextIf(tkKW_ELSE) then
    ElseBody := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);
  Result := XTree_If.Create([Cond], [ThenBody], ElseBody, FContext, Doc);
end;

{ while c do stmt [else stmt]
  Lape's else runs when the body never runs (outside Lape mode an `else`
  that an if around the loop can take is that if's); that form is lowered to
  if c then repeat stmt until not c else stmt, which tests c as often. }
function TPascalParser.ParseWhile(): XTree_Node;
var Cond: XTree_Node; Body, ElseBody: XTree_ExprList; Doc: TDocPos;
begin
  Doc := DocPos;
  Consume(tkKW_WHILE);
  Cond := XTree_Truthy.Create(ParseExpression(), FContext, Doc);
  Consume(tkKW_DO);
  Body := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);
  if (Current.Token <> tkKW_ELSE) or (FElseTaken and not FLape) then
    Exit(XTree_While.Create(Cond, Body, FContext, Doc));

  Next(); // else
  ElseBody := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);
  Result := XTree_If.Create(
    [Cond],
    [XTree_Repeat.Create(XTree_DualNot.Create(Cond.Copy(), FContext, Doc), Body, FContext, Doc)],
    ElseBody, FContext, Doc);
end;

function TPascalParser.ParseRepeat(): XTree_Repeat;
var Nodes: XNodeArray; Doc: TDocPos;
begin
  Doc := DocPos;
  Consume(tkKW_REPEAT);
  SetLength(Nodes, 0);
  while Current.Token <> tkKW_UNTIL do
  begin
    if Current.Token = tkSEMI then begin Next(); Continue; end;
    Nodes += ParseListStatement();
    NextIf(tkSEMI);
  end;
  Consume(tkKW_UNTIL);
  Result := XTree_Repeat.Create(
    XTree_Truthy.Create(ParseExpression(), FContext, Doc),
    XTree_ExprList.Create(Nodes, FContext, Doc),
    FContext, Doc
  );
end;

{ Handles both for..to/downto (-> XTree_ForTo) and for..in (-> XTree_ForIn).
  Also supports
    for var i := lo to hi do        (declares i)
    for i := lo to hi with step do  (Lape step; `step` is accepted too)
    for lo to hi do                 (Lape: no counter variable)
    for ... do stmt else stmt       (Lape: else runs when the loop body never does)
  The else form is lowered to cached bounds and an if around the loop. }
function TPascalParser.ParseFor(): XTree_Node;
var
  IterIdent:   XTree_Identifier;
  StartExpr, EndExpr, StepExpr, Collection: XTree_Node;
  DeclareIdent, IsDownTo: Boolean;
  Body, ElseBody, Lowered: XTree_ExprList;
  Doc:  TDocPos;
  LoName, HiName: string;
  CmpOp: EOperator;
begin
  Doc := DocPos;
  Consume(tkKW_FOR);

  // Optional 'var' before the loop variable
  DeclareIdent := NextIf(tkKW_VAR);

  if (Current.Token = tkIDENT) and (Peek(1).Token in [tkASGN, tkIN, tkCOLON]) then
  begin
    IterIdent := XTree_Identifier.Create(Current.Value, FContext, DocPos);
    Consume(tkIDENT);
    // for var i: Int32 := ...  (type is inferred; skip the annotation)
    if NextIf(tkCOLON) then ParseTypeDefinition();
  end else
  begin
    // Lape: for lo to hi do  - count without a visible variable
    Inc(FTempCounter);
    IterIdent := XTree_Identifier.Create('!for' + IntToStr(FTempCounter), FContext, DocPos);
    DeclareIdent := True;
  end;

  // for x in collection do  ->  XTree_ForIn
  if (not DeclareIdent or (Current.Token = tkIN)) and (Current.Token = tkIN) then
  begin
    Next(); // consume 'in'
    Collection := ParseExpression();
    Consume(tkKW_DO);
    Body := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);
    // DeclareIdent=0 means use existing var; 1 means declare it
    Result := XTree_ForIn.Create(IterIdent, Collection,
                                  Byte(DeclareIdent), Body, FContext, Doc);
    Exit;
  end;

  // for i := lo to/downto hi do  ->  XTree_ForTo
  if IterIdent.Name[1] <> '!' then Consume(tkASGN);
  StartExpr := ParseExpression();

  if NextIf(tkKW_TO) then IsDownTo := False
  else if NextIf(tkKW_DOWNTO) then IsDownTo := True
  else FContext.RaiseException('Expected "to" or "downto"', DocPos);

  EndExpr := ParseExpression();

  StepExpr := nil;
  if NextIf(tkKW_WITH) or NextIfIdent('step') then
    StepExpr := ParseExpression();

  Consume(tkKW_DO);
  Body := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);

  ElseBody := nil;
  if (Current.Token = tkKW_ELSE) and (FLape or not FElseTaken) then
  begin
    Next();
    ElseBody := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);
  end;

  if ElseBody = nil then
    Exit(XTree_ForTo.Create(IterIdent, StartExpr, EndExpr, StepExpr,
                            IsDownTo, DeclareIdent, Body, FContext, Doc));

  // var !lo := Start; var !hi := End;
  // if !lo <= !hi then for i := !lo to !hi do Body else ElseBody
  Inc(FTempCounter);
  LoName := '!forlo' + IntToStr(FTempCounter);
  HiName := '!forhi' + IntToStr(FTempCounter);
  Lowered := XTree_ExprList.Create(FContext, Doc);
  Lowered.List += XTree_VarDecl.Create(LoName, StartExpr, nil, False, FContext, Doc);
  Lowered.List += XTree_VarDecl.Create(HiName, EndExpr,   nil, False, FContext, Doc);
  if IsDownTo then CmpOp := op_GTE else CmpOp := op_LTE;
  Lowered.List += XTree_If.Create(
    [XTree_BinaryOp.Create(CmpOp,
       XTree_Identifier.Create(LoName, FContext, Doc),
       XTree_Identifier.Create(HiName, FContext, Doc), FContext, Doc)],
    [XTree_ForTo.Create(IterIdent,
       XTree_Identifier.Create(LoName, FContext, Doc),
       XTree_Identifier.Create(HiName, FContext, Doc),
       StepExpr, IsDownTo, DeclareIdent, Body, FContext, Doc)],
    ElseBody, FContext, Doc);
  Result := Lowered;
end;

{ case expr of labels: stmt; ... [else|otherwise stmts] end

  Labels may be values or ranges (lo..hi): a range is an XTree_InRanges with
  no subject, which XTree_Case reads as a range label (and puts in its jump
  table, when the labels are constant). }
function TPascalParser.ParseCase(): XTree_Node;
var
  Expr, Lbl, Hi: XTree_Node;
  Branches:      specialize TArrayList<TCaseBranch>;
  ElseBody:      XTree_Node;
  Cur:           TCaseBranch;
  Doc:           TDocPos;
  ElseNodes:     XNodeArray;
begin
  Doc := DocPos;
  Consume(tkKW_CASE);
  Expr := ParseExpression();
  Consume(tkKW_OF);
  Branches.Init([]);
  ElseBody := nil;

  while not (Current.Token in [tkKW_END, tkKW_ELSE, tkUNKNOWN]) and
        not ((Current.Token = tkIDENT) and (XprCase(Current.Value) = 'otherwise')) do
  begin
    if Current.Token = tkSEMI then begin Next(); Continue; end;
    Cur.Labels.Init([]);
    repeat
      Lbl := ParseExpression();
      Hi := nil;
      if NextIf(tkDOTDOT) then
      begin
        Hi := ParseExpression();
        Lbl := XTree_InRanges.Create(nil, [Lbl], [Hi], FContext, Lbl.FDocPos);
      end;
      Cur.Labels.Add(Lbl);
    until not NextIf(tkCOMMA);
    Consume(tkCOLON);
    Cur.Body := XTree_ExprList.Create(ParseBeforeElse(), FContext, DocPos);
    Branches.Add(Cur);
    NextIf(tkSEMI);
  end;

  if NextIf(tkKW_ELSE) or NextIfIdent('otherwise') then
  begin
    SetLength(ElseNodes, 0);
    while not NextIf(tkKW_END) do
    begin
      if Current.Token = tkSEMI then begin Next(); Continue; end;
      ElseNodes += ParseListStatement();
      NextIf(tkSEMI);
    end;
    ElseBody := XTree_ExprList.Create(ElseNodes, FContext, DocPos);
  end else
    Consume(tkKW_END);

  Result := XTree_Case.Create(Expr, Branches.RawOfManaged(), ElseBody, FContext, Doc);
end;

{ try..except [on E: EType do / catch-all]  →  XTree_Try
  try..finally                               →  XTree_TryFinally
  Note: Pascal does not allow mixing except and finally in one try block. }
function TPascalParser.ParseTry(): XTree_Node;
var
  TryBody:     XTree_ExprList;
  FinallyBody: XTree_ExprList;
  Handlers:    specialize TArrayList<TExceptionHandler>;
  CurHandler:  TExceptionHandler;
  ElseBody:    XTree_Node;
  TryNodes, FinNodes, ElseNodes: XNodeArray;
  Doc:         TDocPos;
  ExcTypeName: string;
begin
  Doc := DocPos;
  Consume(tkKW_TRY);

  // Collect try body
  SetLength(TryNodes, 0);
  while not (Current.Token in [tkKW_EXCEPT, tkKW_FINALLY, tkUNKNOWN]) do
  begin
    if Current.Token = tkSEMI then begin Next(); Continue; end;
    TryNodes += ParseListStatement();
    NextIf(tkSEMI);
  end;
  TryBody := XTree_ExprList.Create(TryNodes, FContext, DocPos);

  // -- finally ---------------------------------------------------------------
  if NextIf(tkKW_FINALLY) then
  begin
    SetLength(FinNodes, 0);
    while not (Current.Token in [tkKW_END, tkUNKNOWN]) do
    begin
      if Current.Token = tkSEMI then begin Next(); Continue; end;
      FinNodes += ParseListStatement();
      NextIf(tkSEMI);
    end;
    Consume(tkKW_END);
    FinallyBody := XTree_ExprList.Create(FinNodes, FContext, DocPos);
    Exit(XTree_TryFinally.Create(TryBody, FinallyBody, FContext, Doc));
  end;

  // -- except ----------------------------------------------------------------
  Consume(tkKW_EXCEPT);
  Handlers.Init([]);
  ElseBody := nil;

  if Current.Token = tkKW_ON then
  begin
    // Typed handlers:  on E: EType do stmt
    while NextIf(tkKW_ON) do
    begin
      // Optional var name before colon: on E: EMyException do
      if (Current.Token = tkIDENT) and (Peek(1).Token = tkCOLON) then
      begin
        CurHandler.VarName := Current.Value;
        Consume(tkIDENT);
        Consume(tkCOLON);
      end else
        CurHandler.VarName := '_e';

      // Exception type: may be dotted (SysUtils.Exception)
      ExcTypeName := Current.Value;
      Consume(tkIDENT);
      while NextIf(tkDOT) do
      begin
        ExcTypeName += '.' + Current.Value;
        Consume(tkIDENT);
      end;
      // Classes declared in this program are only registered at compile
      // time, so leave an unresolved placeholder for the tree to resolve.
      CurHandler.ExceptionType := FContext.GetType(ExcTypeName);
      if CurHandler.ExceptionType = nil then
      begin
        CurHandler.ExceptionType := XType.Create(xtUnknown);
        CurHandler.ExceptionType.Name := ExcTypeName;
        FContext.AddManagedType(CurHandler.ExceptionType);
      end;
      Consume(tkKW_DO);
      // The tree expects a statement list as the handler body
      CurHandler.Body := XTree_ExprList.Create(ParseBeforeElse(), FContext, DocPos);
      Handlers.Add(CurHandler);
      NextIf(tkSEMI);
    end;

    // Optional catch-all after typed handlers (`else` is optional)
    NextIf(tkKW_ELSE);
    if not (Current.Token in [tkKW_END, tkKW_FINALLY, tkUNKNOWN]) then
    begin
      SetLength(ElseNodes, 0);
      while not (Current.Token in [tkKW_END, tkKW_FINALLY, tkUNKNOWN]) do
      begin
        if Current.Token = tkSEMI then begin Next(); Continue; end;
        ElseNodes += ParseListStatement();
        NextIf(tkSEMI);
      end;
      ElseBody := XTree_ExprList.Create(ElseNodes, FContext, DocPos);
    end;
  end else
  begin
    // Pure catch-all except block (no 'on' handlers)
    SetLength(ElseNodes, 0);
    // Lape has no exception objects, only GetExceptionMessage() (containers.pas)
    if FLape then
      ElseNodes += XTree_Assign.Create(op_Asgn,
        XTree_Identifier.Create('__ExceptionMessage', FContext, DocPos),
        XTree_Field.Create(XTree_Identifier.Create('_e', FContext, DocPos),
                           XTree_Identifier.Create('Message', FContext, DocPos), FContext, DocPos),
        FContext, DocPos);
    while not (Current.Token in [tkKW_END, tkKW_FINALLY, tkUNKNOWN]) do
    begin
      if Current.Token = tkSEMI then begin Next(); Continue; end;
      ElseNodes += ParseListStatement();
      NextIf(tkSEMI);
    end;
    ElseBody := XTree_ExprList.Create(ElseNodes, FContext, DocPos);
    if FLape then
    begin
      CurHandler.VarName := '_e';
      CurHandler.ExceptionType := XType.Create(xtUnknown);
      CurHandler.ExceptionType.Name := 'Exception';
      FContext.AddManagedType(CurHandler.ExceptionType);
      CurHandler.Body := ElseBody;
      Handlers.Add(CurHandler);
      ElseBody := nil;
    end;
  end;

  // try .. except .. finally .. end (Lape) = try-finally around try-except
  if NextIf(tkKW_FINALLY) then
  begin
    SetLength(FinNodes, 0);
    while not (Current.Token in [tkKW_END, tkUNKNOWN]) do
    begin
      if Current.Token = tkSEMI then begin Next(); Continue; end;
      FinNodes += ParseListStatement();
      NextIf(tkSEMI);
    end;
    Consume(tkKW_END);
    Exit(XTree_TryFinally.Create(
      XTree_ExprList.Create(XTree_Try.Create(TryBody, Handlers.RawOfManaged(), ElseBody, FContext, Doc), FContext, Doc),
      XTree_ExprList.Create(FinNodes, FContext, DocPos), FContext, Doc));
  end;

  Consume(tkKW_END);
  Result := XTree_Try.Create(TryBody, Handlers.RawOfManaged(), ElseBody, FContext, Doc);
end;

{ with obj [, obj2 ...] do stmt }
function TPascalParser.ParseWith(): XTree_With;
var Subjects: XNodeArray; Body: XTree_ExprList; Doc: TDocPos; Saved, i: Int32;
begin
  Doc := DocPos;
  Consume(tkKW_WITH);
  SetLength(Subjects, 0);
  repeat
    Subjects += ParseExpression();
  until not NextIf(tkCOMMA);
  Consume(tkKW_DO);
  // record constants of the subjects' types are visible by bare name inside
  Saved := Length(FWithTypes);
  for i := 0 to High(Subjects) do
    FWithTypes += TypeNameOf(Subjects[i]);
  try
    Body := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);
  finally
    SetLength(FWithTypes, Saved);
  end;
  Result := XTree_With.Create(Subjects, Body, FContext, Doc);
end;

{ raise Expr       - raise a new or existing exception object
  raise            - re-raise the current exception (bare raise) }
function TPascalParser.ParseRaise(): XTree_Raise;
var Doc: TDocPos; ExcExpr: XTree_Node;
begin
  Doc := DocPos;
  Consume(tkKW_RAISE);
  if Current.Token in [tkSEMI, tkKW_END, tkKW_ELSE, tkKW_EXCEPT,
                        tkKW_FINALLY, tkUNKNOWN] then
    ExcExpr := nil   // bare raise = re-raise
  else
    ExcExpr := ParseExpression();
  // raise E at Addr: the address only sets where the exception says it came from
  if (ExcExpr <> nil) and ((Current.Token = tkKW_AT) or
     ((Current.Token = tkIDENT) and (XprCase(Current.Value) = 'at'))) then
  begin
    Next();
    ParseExpression();
  end;
  Result := XTree_Raise.Create(ExcExpr, FContext, Doc);
  Result.AllowText := FLape;
end;

// -----------------------------------------------------------------------------
//  Expression parser  (Pratt style)
// -----------------------------------------------------------------------------

// -----------------------------------------------------------------------------
//  Static arrays, lowered to dynamic arrays
// -----------------------------------------------------------------------------

function TPascalParser.ResolveParseType(T: XType): XType;
var i, Guard: Int32; Name: string; Found: Boolean;
begin
  Result := T;
  for Guard := 0 to 15 do
  begin
    // a placeholder for a type named in a type block resolves to what was parsed there
    if (Result = nil) or (Result.BaseType <> xtUnknown) then Exit;
    Name := XprCase(Result.Name);
    Found := False;
    for i := High(FNamedTypes) downto 0 do
      if (FNamedTypes[i].Name = Name) and (FNamedTypes[i].T <> Result) then
      begin
        Result := FNamedTypes[i].T;
        Found := True;
        Break;
      end;
    if not Found then Exit;
  end;
end;

function TPascalParser.StaticDimsOf(T: XType): TStaticDims;
var i: Int32;
begin
  Result := nil;
  T := ResolveParseType(T);
  if T = nil then Exit;
  for i := 0 to High(FStaticTypes) do
    if FStaticTypes[i] = T then Exit(FStaticDims[i]);
end;

function TPascalParser.TypeConstFor(const TypeName, Member: string): string;
var i, Guard: Int32; T, Key: string;
begin
  Result := '';
  T := XprCase(TypeName);
  for Guard := 0 to 15 do
  begin
    Key := T + '.' + XprCase(Member);
    for i := High(FTypeConstKeys) downto 0 do
      if FTypeConstKeys[i] = Key then Exit(FTypeConstNames[i]);
    // try the parent record
    Key := '';
    for i := High(FRecParentKeys) downto 0 do
      if FRecParentKeys[i] = T then begin Key := FRecParentVals[i]; Break; end;
    if Key = '' then Exit;
    T := Key;
  end;
end;

// The name of the type a node denotes (a type name) or has (a variable), or ''.
function TPascalParser.TypeNameOf(Node: XTree_Node): string;
var i: Int32; T: XType; N: string;
begin
  Result := '';
  if Node is XTree_Identifier then
  begin
    N := XprCase(XTree_Identifier(Node).Name);
    if (N = 'self') and (FStaticSelf <> '') then Exit(FStaticSelf);
    if StaticTypeOf(Node) = nil then
      for i := High(FNamedTypes) downto 0 do
        if FNamedTypes[i].Name = N then Exit(N);
  end;
  // a cast TName(x)
  if (Node is XTree_Invoke) and (XTree_Invoke(Node).Method is XTree_Identifier) and
     (Length(XTree_Invoke(Node).Args) = 1) and (XTree_Invoke(Node).SelfExpr = nil) then
  begin
    N := XprCase(PlainName(XTree_Identifier(XTree_Invoke(Node).Method).Name));
    for i := High(FNamedTypes) downto 0 do
      if FNamedTypes[i].Name = N then Exit(N);
  end;
  T := ResolveParseType(StaticTypeOf(Node));
  if T = nil then Exit;
  for i := High(FNamedTypes) downto 0 do
    if FNamedTypes[i].T = T then Exit(FNamedTypes[i].Name);
end;

// The '!T.M' routine for a static method M of the type Left names or has, or ''.
function TPascalParser.StaticMethodFor(Left: XTree_Node; const Member: string): string;
var i: Int32; N: string; T: XType;
begin
  Result := '';
  if Length(FStaticKeys) = 0 then Exit;
  N := TypeNameOf(Left);
  if (N = '') and (Left is XTree_Identifier) and (StaticTypeOf(Left) = nil) and
     (FContext.GetType(XTree_Identifier(Left).Name) <> nil) then
    N := XprCase(XTree_Identifier(Left).Name);      // a built-in type name: Int32.M
  if N <> '' then
  begin
    for i := High(FStaticKeys) downto 0 do
      if FStaticKeys[i] = N + '.' + XprCase(Member) then Exit(FStaticNames[i]);
    // the same built-in type under another name (Integer / Int32)
    T := FContext.GetType(N);
    if T <> nil then
      for i := High(FStaticKeys) downto 0 do
        if (FContext.GetType(FStaticOwner[i]) = T) and
           (FStaticKeys[i] = FStaticOwner[i] + '.' + XprCase(Member)) then Exit(FStaticNames[i]);
  end;
  // an instance of a built-in type
  T := ResolveParseType(StaticTypeOf(Left));
  if T <> nil then
    for i := High(FStaticKeys) downto 0 do
      if (FContext.GetType(FStaticOwner[i]) = T) and
         (FStaticKeys[i] = FStaticOwner[i] + '.' + XprCase(Member)) then Exit(FStaticNames[i]);
end;

function TPascalParser.IsRoutineName(const LowerName: string): Boolean;
var i: Int32;
begin
  for i := 0 to High(FRoutineNames) do
    if FRoutineNames[i] = LowerName then Exit(True);
  Result := False;
end;

function TPascalParser.IsTypeMethod(const TypeName, Member: string): Boolean;
var i: Int32; Key: string;
begin
  Key := XprCase(TypeName + '.' + Member);
  for i := 0 to High(FTypeMethods) do
    if FTypeMethods[i] = Key then Exit(True);
  Result := False;
end;

function TPascalParser.IsNoArgFunc(const LowerName: string): Boolean;
var i: Int32;
begin
  for i := 0 to High(FNoArgFuncs) do
    if FNoArgFuncs[i] = LowerName then Exit(True);
  Result := False;
end;

procedure TPascalParser.DeclareVar(const Name: string; T: XType);
begin
  SetLength(FVars, Length(FVars) + 1);
  FVars[High(FVars)].Name := XprCase(Name);
  FVars[High(FVars)].T    := T;
  FVars[High(FVars)].Place := nil;
end;

// The type the parser knows for a variable, field or element expression, or nil.
function TPascalParser.StaticTypeOf(Node: XTree_Node): XType;
var
  i: Int32; Name: string; T: XType;
begin
  Result := nil;
  if Node is XTree_Identifier then
  begin
    Name := XprCase(XTree_Identifier(Node).Name);
    for i := High(FVars) downto 0 do
      if FVars[i].Name = Name then Exit(FVars[i].T);
    // a field of Self inside a method, or Self itself
    if (FSelfType <> '') and ((Name = 'self') or not FNoSelf) then
    begin
      T := ResolveParseType(FContext.GetType(FSelfType));
      if T = nil then
        for i := High(FNamedTypes) downto 0 do
          if FNamedTypes[i].Name = XprCase(FSelfType) then begin T := FNamedTypes[i].T; Break; end;
      if (Name = 'self') and (FStaticSelf = '') then Exit(T);
      if T is XType_Record then
        Exit(XType_Record(T).FieldType(Name));
    end;
  end
  else if Node is XTree_Index then
  begin
    T := StaticTypeOf(XTree_Index(Node).Expr);
    for i := 0 to High(XTree_Index(Node).Indices) do
    begin
      T := ResolveParseType(T);
      if not (T is XType_Array) then Exit(nil);
      T := XType_Array(T).ItemType;
    end;
    Result := T;
  end
  else if (Node is XTree_Field) and (XTree_Field(Node).Right is XTree_Identifier) then
  begin
    T := ResolveParseType(StaticTypeOf(XTree_Field(Node).Left));
    if T is XType_Record then
      Result := XType_Record(T).FieldType(XTree_Identifier(XTree_Field(Node).Right).Name);
  end;
end;

function AsInt64(N: XTree_Node; ctx: TCompilerContext; Doc: TDocPos): XTree_Node;
begin
  if N is XTree_Int then Exit(N);
  Result := XTree_Invoke.Create(XTree_Identifier.Create('Int64', ctx, Doc), [N], ctx, Doc);
end;

function TPascalParser.SetConstType(Expr: XTree_Node): XType;
var
  T: XType;
  First: XTree_Node;
  i: Int32;
  N: string;
begin
  Result := nil;
  First := nil;
  if (Expr is XTree_InitializerList) and (Length(XTree_InitializerList(Expr).Items) > 0) then
    First := XTree_InitializerList(Expr).Items[0]
  else if (Expr is XTree_RangeList) and (Length(XTree_RangeList(Expr).Lo) > 0) then
    First := XTree_RangeList(Expr).Lo[0];
  if not (First is XTree_Identifier) then Exit;
  N := XprCase(XTree_Identifier(First).Name);
  for i := High(FEnumMemberNames) downto 0 do
    if FEnumMemberNames[i] = N then
      Exit(FContext.NewSetType(FEnumMemberTypes[i], 0, 0, DocPos));
  // a member of an enum from a used unit
  T := MemberType(XTree_Identifier(First).Name);
  if T <> nil then
    Exit(FContext.NewSetType(T, 0, 0, DocPos));
end;

procedure TPascalParser.AddIntConst(const Name: string; V: Int64);
begin
  SetLength(FIntConstNames, Length(FIntConstNames) + 1);
  SetLength(FIntConstVals, Length(FIntConstVals) + 1);
  FIntConstNames[High(FIntConstNames)] := XprCase(Name);
  FIntConstVals[High(FIntConstVals)] := V;
end;

// The value of a constant integer expression known at parse time
{ Express's own Name, where a used unit may have one that hides it: units are
  imported when this compiles, so what it is is not known yet }
function TPascalParser.MayBeUnits(const Name: string): Boolean;
begin
  Result := (Length(FUsedUnits) > 0) and FContext.IsSystemGlobal(Name);
end;

{ The enum Name is a member of, as far as known by now, or nil }
function TPascalParser.MemberType(const Name: string): XType;
begin
  Result := FContext.TryGetVar(Name).VarType;
  if not (Result is XType_Enum) or MayBeUnits(Name) then Result := nil;
end;

function TPascalParser.TryConstInt(N: XTree_Node; out V: Int64): Boolean;
var
  A, B: Int64;
  i: Int32;
  Name: string;
  T: XType;
begin
  Result := False;
  V := 0;
  if N = nil then Exit;
  if N is XTree_Int then
  begin
    V := XTree_Int(N).Value;
    Exit(True);
  end;
  if (N is XTree_Char) and (Length(XTree_Char(N).StrValue) = 1) then
  begin
    V := Ord(XTree_Char(N).StrValue[1]);
    Exit(True);
  end;
  if (N is XTree_Bool) then
  begin
    V := Ord(XprCase(XTree_Bool(N).StrValue) = 'true');
    Exit(True);
  end;
  if N is XTree_Identifier then
  begin
    Name := XprCase(XTree_Identifier(N).Name);
    for i := High(FIntConstNames) downto 0 do
      if FIntConstNames[i] = Name then
      begin
        V := FIntConstVals[i];
        Exit(True);
      end;
    // a member of another unit's enum
    if MayBeUnits(Name) then Exit;
    T := MemberType(Name);
    if T <> nil then
      Result := XType_Enum(T).MemberValue(Name, V)
    else // a constant of another unit, or of System (MaxInt)
      Result := FContext.TryGetConstOrdinal(Name, V);
    Exit;
  end;
  // TEnum.Member, Unit.Const
  if (N is XTree_Field) and (XTree_Field(N).Left is XTree_Identifier) and (XTree_Field(N).Right is XTree_Identifier) then
  begin
    T := FContext.GetType(XTree_Identifier(XTree_Field(N).Left).Name);
    if T is XType_Enum then
      Result := XType_Enum(T).MemberValue(XTree_Identifier(XTree_Field(N).Right).Name, V)
    else if T = nil then
      Result := FContext.TryGetConstOrdinal(XTree_Identifier(XTree_Field(N).Left).Name + '::' + XTree_Identifier(XTree_Field(N).Right).Name, V);
    Exit;
  end;
  // Low(T), High(T) of a type
  if (N is XTree_Invoke) and (XTree_Invoke(N).SelfExpr = nil) and (Length(XTree_Invoke(N).Args) = 1) and
     (XTree_Invoke(N).Method is XTree_Identifier) and (XTree_Invoke(N).Args[0] is XTree_Identifier) then
  begin
    Name := XprCase(PlainName(XTree_Identifier(XTree_Invoke(N).Method).Name));
    if (Name = 'low') or (Name = 'high') then
    begin
      Result := OrdinalBounds(ResolveParseType(NamedType(XTree_Identifier(XTree_Invoke(N).Args[0]).Name)), A, B);
      if Name = 'low' then V := A else V := B;
      Exit;
    end;
  end;
  // Ord(x), Int64(x), Integer(x) ...: the value of x
  if (N is XTree_Invoke) and (XTree_Invoke(N).SelfExpr = nil) and (Length(XTree_Invoke(N).Args) = 1) and
     (XTree_Invoke(N).Method is XTree_Identifier) then
  begin
    Name := XprCase(PlainName(XTree_Identifier(XTree_Invoke(N).Method).Name));
    T := FContext.GetType(Name);
    if (Name = 'ord') or ((T <> nil) and (T.BaseType in XprOrdinalTypes)) then
      Exit(TryConstInt(XTree_Invoke(N).Args[0], V));
    Exit;
  end;
  if (N is XTree_UnaryOp) and (XTree_UnaryOp(N).OP in [op_SUB, op_ADD]) then
  begin
    if not TryConstInt(XTree_UnaryOp(N).Left, A) then Exit;
    if XTree_UnaryOp(N).OP = op_SUB then V := -A else V := A;
    Exit(True);
  end;
  if (N is XTree_BinaryOp) and not (N is XTree_Assign) then
  begin
    if XTree_BinaryOp(N).RealDiv then Exit; // a floating point number
    if not (TryConstInt(XTree_BinaryOp(N).Left, A) and TryConstInt(XTree_BinaryOp(N).Right, B)) then Exit;
    Result := True;
    case XTree_BinaryOp(N).OP of
      op_ADD: V := A + B;
      op_SUB: V := A - B;
      op_MUL: V := A * B;
      op_DIV: if B <> 0 then V := A div B else Result := False;
      op_MOD: if B <> 0 then V := A mod B else Result := False;
      op_SHL: V := A shl B;
      op_SHR: V := A shr B;
    else
      Result := False;
    end;
  end;
end;

{ array[lo..hi, ...] of T  |  array[TEnum] of T  |  array[Byte] of T
  With constant bounds this is a real static array (XType_StaticArray): a
  value, stored inline, 0-based inside, Lo only shifting a direct index.
  Otherwise (bounds not known here, or refcounted items too many for the
  stack) it is lowered to nested dynamic arrays, and every level is remembered
  with its bounds. }
function TPascalParser.ParseStaticArray(): XType;
var
  Dims, ElemDims, LevelDims: TStaticDims;
  D: TStaticDim;
  Elem, T, Named: XType;
  Lo, Hi: XTree_Node;
  k, j: Int32;
  Doc: TDocPos;
  MinV, MaxV: Int64;
  RawLo, RawHi: XNodeArray;
  Los, His: array of Int64;
  Total: Int64;
  Real, Trusted, Late: Boolean;
begin
  Doc := DocPos;
  Consume(tkLSQUARE);
  Dims := nil;
  RawLo := nil; RawHi := nil;
  repeat
    D.LoIsZero := False;
    D.OrdIndex := False;
    D.LateBounds := False;
    D.IndexName := '';
    if (Current.Token = tkIDENT) and (Peek(1).Token in [tkRSQUARE, tkCOMMA]) then
    begin
      // index type: an enum or a small ordinal type
      Named := FContext.GetType(Current.Value);
      if OrdinalBounds(Named, MinV, MaxV) then
      begin
        // its bounds are known
      end else if Named = nil then
      begin
        // a type not known here (from another unit): bounds Low(T)..High(T),
        // found when compiled. With a plain item type it stays a static
        // array whose bounds the compiler fills in (IndexTypeName), else it
        // is lowered to a dynamic one
        D.IndexName := Current.Value;
        Lo := XTree_Invoke.Create(XTree_Identifier.Create('Low', FContext, Doc),
                [XTree_Identifier.Create(Current.Value, FContext, Doc)], FContext, Doc);
        Hi := XTree_Invoke.Create(XTree_Identifier.Create('High', FContext, Doc),
                [XTree_Identifier.Create(Current.Value, FContext, Doc)], FContext, Doc);
        Next();
        RawLo += [Lo];
        RawHi += [Hi];
        D.Lo := AsInt64(Lo, FContext, Doc);
        D.Hi := AsInt64(Hi, FContext, Doc);
        D.OrdIndex := True;
        SetLength(Dims, Length(Dims) + 1);
        Dims[High(Dims)] := D;
        Continue;
      end else
        FContext.RaiseException('Static array index type `' + Current.Value + '` is not supported', DocPos);
      Next();
      D.Lo := XTree_Int.Create(IntToStr(MinV), FContext, Doc);
      D.Hi := XTree_Int.Create(IntToStr(MaxV), FContext, Doc);
      RawLo += [D.Lo];
      RawHi += [D.Hi];
      D.LoIsZero := MinV = 0;
      D.OrdIndex := True;
    end else
    begin
      Lo := ParseExpression();
      Consume(tkDOTDOT);
      Hi := ParseExpression();
      RawLo += [Lo];
      RawHi += [Hi];
      D.LoIsZero := (Lo is XTree_Int) and (XTree_Int(Lo).Value = 0);
      // a non-literal bound may be an enum member: index and bounds go through Int64
      D.OrdIndex := not (Lo is XTree_Int);
      D.Lo := AsInt64(Lo, FContext, Doc);
      D.Hi := AsInt64(Hi, FContext, Doc);
    end;
    SetLength(Dims, Length(Dims) + 1);
    Dims[High(Dims)] := D;
  until not NextIf(tkCOMMA);
  Consume(tkRSQUARE);
  Consume(tkKW_OF);

  Elem := ParseTypeDefinition();
  ElemDims := StaticDimsOf(Elem);

  // a real static array, when everything about it is known
  Named := ResolveParseType(Elem);
  // array[TEnumOfAnotherUnit] of PByte, array[0..64] of TFoo from another
  // unit: what is not known here is when it compiles
  Trusted := (Length(ElemDims) = 0) and (Elem <> nil) and
             ((Named = nil) or (Named.BaseType = xtUnknown));
  if Trusted then
    Named := Elem;
  if (Length(ElemDims) = 0) and (Named <> nil) and
     ((Named.BaseType <> xtUnknown) or Trusted) then
  begin
    SetLength(Los, Length(Dims)); SetLength(His, Length(Dims));
    Real := True;
    Late := False;
    for k := 0 to High(Dims) do
      if Dims[k].IndexName <> '' then
      begin
        Los[k] := 0; His[k] := 0;
      end
      else if not (TryConstInt(RawLo[k], Los[k]) and TryConstInt(RawHi[k], His[k])) then
      begin
        // array[0..N - 1] with a constant of another unit, SizeOf(T): the
        // compiler fills in the bounds
        Los[k] := 0; His[k] := 0;
        Late := True;
        Dims[k].LateBounds := True;
      end
      else if His[k] < Los[k] then
        Real := False;
    if Real and not Trusted and not Late and Named.IsManagedType(FContext) then
    begin
      Total := Named.Size();
      for k := 0 to High(Dims) do
        if Total <= MAX_STATIC_VAR_SIZE then Total := Total * (His[k] - Los[k] + 1);
      Real := Total <= MAX_STATIC_VAR_SIZE;
    end;
    if Real then
    begin
      T := Named;
      for k := High(Dims) downto 0 do
      begin
        T := XType_StaticArray.Create(T, Los[k], His[k] - Los[k] + 1);
        XType_StaticArray(T).IndexTypeName := Dims[k].IndexName;
        if Dims[k].LateBounds then
        begin
          XType_StaticArray(T).LoExpr := Pointer(RawLo[k]);
          XType_StaticArray(T).HiExpr := Pointer(RawHi[k]);
        end;
        FContext.AddManagedType(T);
      end;
      Exit(T);
    end;
  end;

  T := Elem;
  for k := High(Dims) downto 0 do
  begin
    T := XType_Array.Create(T);
    FContext.AddManagedType(T);
    LevelDims := nil;
    for j := k to High(Dims) do begin SetLength(LevelDims, Length(LevelDims) + 1); LevelDims[High(LevelDims)] := Dims[j]; end;
    for j := 0 to High(ElemDims) do begin SetLength(LevelDims, Length(LevelDims) + 1); LevelDims[High(LevelDims)] := ElemDims[j]; end;
    SetLength(FStaticTypes, Length(FStaticTypes) + 1);
    SetLength(FStaticDims, Length(FStaticDims) + 1);
    FStaticTypes[High(FStaticTypes)] := T;
    FStaticDims[High(FStaticDims)] := LevelDims;
  end;
  Result := T;
end;

function TPascalParser.StaticLen(const D: TStaticDim; Doc: TDocPos): XTree_Node;
begin
  if D.LoIsZero then
    Result := XTree_BinaryOp.Create(op_ADD, D.Hi.Copy(), XTree_Int.Create('1', FContext, Doc), FContext, Doc)
  else
    Result := XTree_BinaryOp.Create(op_ADD,
      XTree_BinaryOp.Create(op_SUB, D.Hi.Copy(), D.Lo.Copy(), FContext, Doc),
      XTree_Int.Create('1', FContext, Doc), FContext, Doc);
end;

{ Statements that give Target (of type T) its static lengths: SetLength for a
  static array, a loop over its elements when they need sizing too, and the
  same for every field of a record. }
function TPascalParser.StaticInit(Target: XTree_Node; T: XType; Doc: TDocPos): XNodeArray;
var
  Dims: TStaticDims;
  Inner: XNodeArray;
  Rec: XType_Record;
  i: Int32;
  IterName: string;
  Item: XTree_Node;
  Body: XTree_ExprList;
begin
  Result := nil;
  T := ResolveParseType(T);
  if T = nil then Exit;

  // a file of T knows how big a T is
  for i := 0 to High(FFileTypes) do
    if FFileTypes[i].T = T then
    begin
      Item := XTree_Int.Create(IntToStr(FFileTypes[i].Item.Size()), FContext, Doc);
      if FFileTypes[i].ItemName <> '' then
        Item := XTree_Invoke.Create(XTree_Identifier.Create('SizeOf', FContext, Doc),
          [XTree_Identifier.Create(FFileTypes[i].ItemName, FContext, Doc)], FContext, Doc);
      Exit([XTree_Assign.Create(op_Asgn,
        XTree_Field.Create(Target.Copy(), XTree_Identifier.Create('RecSize', FContext, Doc), FContext, Doc),
        Item, FContext, Doc)]);
    end;

  Dims := StaticDimsOf(T);
  if Length(Dims) > 0 then
  begin
    Result += XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'SetLength', FContext, Doc),
                [Target.Copy(), StaticLen(Dims[0], Doc)], FContext, Doc);
    Inc(FTempCounter);
    IterName := '!si' + IntToStr(FTempCounter);
    Inner := StaticInit(XTree_Index.Create(Target.Copy(), XTree_Identifier.Create(IterName, FContext, Doc), FContext, Doc),
                        XType_Array(T).ItemType, Doc);
    if Length(Inner) > 0 then
    begin
      Body := XTree_ExprList.Create(FContext, Doc);
      Body.List := Inner;
      Result += XTree_ForTo.Create(XTree_Identifier.Create(IterName, FContext, Doc),
        XTree_Int.Create('0', FContext, Doc),
        XTree_BinaryOp.Create(op_SUB, StaticLen(Dims[0], Doc), XTree_Int.Create('1', FContext, Doc), FContext, Doc),
        nil, False, True, Body, FContext, Doc);
    end;
  end
  else if T is XType_Record then
  begin
    Rec := XType_Record(T);
    for i := 0 to Rec.FieldNames.Size - 1 do
      Result += StaticInit(XTree_Field.Create(Target.Copy(),
                  XTree_Identifier.Create(Rec.FieldNames.Data[i], FContext, Doc), FContext, Doc),
                  Rec.FieldTypes.Data[i], Doc);
  end;
end;

// Shift indices of a static array by its low bounds: a[i] -> a[i - lo].
function TPascalParser.StaticIndex(Left: XTree_Node; const Indices: XNodeArray; Doc: TDocPos): XNodeArray;
var
  Dims: TStaticDims;
  k: Int32;
  Idx: XTree_Node;
begin
  Result := Indices;
  Dims := StaticDimsOf(StaticTypeOf(Left));
  for k := 0 to High(Result) do
  begin
    if k > High(Dims) then Break;
    Idx := Result[k];
    if Dims[k].OrdIndex then Idx := AsInt64(Idx, FContext, Doc);
    if not Dims[k].LoIsZero then
      Idx := XTree_BinaryOp.Create(op_SUB, Idx, Dims[k].Lo.Copy(), FContext, Doc);
    Result[k] := Idx;
  end;
end;

function TPascalParser.ParseExpressionList(): XNodeArray;
begin
  SetLength(Result, 0);
  if Current.Token = tkRPARENTHESES then Exit;
  repeat
    Result += ParseExpression();
  until not NextIf(tkCOMMA);
end;

{ The lowest or highest value of a built-in integer type, cast to that type.
  Int64's low bound and UInt64's high bound cannot be written as Int64 literals. }
function TPascalParser.IntTypeBound(T: XType; const TypeName: string; High_: Boolean; Doc: TDocPos): XTree_Node;
var V: string;
begin
  case T.BaseType of
    xtInt8:   if High_ then V := '127' else V := '-128';
    xtInt16:  if High_ then V := '32767' else V := '-32768';
    xtInt32:  if High_ then V := '2147483647' else V := '-2147483648';
    xtInt64:  if High_ then V := '9223372036854775807' else V := '';
    xtUInt8:  if High_ then V := '255' else V := '0';
    xtUInt16: if High_ then V := '65535' else V := '0';
    xtUInt32: if High_ then V := '4294967295' else V := '0';
    xtUInt64: if High_ then V := '18446744073709551615' else V := '0';
  end;
  if V = '' then
    Result := XTree_BinaryOp.Create(op_SUB,
      XTree_Int.Create('-9223372036854775807', FContext, Doc),
      XTree_Int.Create('1', FContext, Doc), FContext, Doc)
  else
    Result := XTree_Int.Create(V, FContext, Doc);
  Result := XTree_Invoke.Create(XTree_Identifier.Create(TypeName, FContext, Doc), [Result], FContext, Doc);
end;

function InStrList(const S: string; const A: TStringArray): Boolean;
var k: Int32;
begin
  for k := 0 to High(A) do
    if A[k] = S then Exit(True);
  Result := False;
end;

function TPascalParser.ParsePrimary(): XTree_Node;
var
  Doc:     TDocPos;
  op:      TToken;
  Args:    XNodeArray;
  Names:   TStringArray;
  RetExpr: XTree_Node;
  LValue, Step: XTree_Node;
  IsInc, IsSys: Boolean;
  S, S2, InhName: string;
  HadParens: Boolean;
  RangeHi: XNodeArray;
  HasRange: Boolean;
  PType:   XType;
  Dims:    TStaticDims;
  i:       Int32;
  StepOp:  EOperator;
begin
  Doc := DocPos;
  IsSys := SkipSystem();

  // -- Identifier-keyed special forms ----------------------------------------
  if Current.Token = tkIDENT then
  begin
    S := XprCase(Current.Value);

    // Exit([expr])  →  XTree_Return
    if S = 'exit' then
    begin
      Next(); RetExpr := nil;
      if NextIf(tkLPARENTHESES) then
      begin
        if Current.Token <> tkRPARENTHESES then RetExpr := ParseExpression();
        Consume(tkRPARENTHESES);
      end;
      Exit(XTree_Return.Create(RetExpr, FContext, Doc));
    end;

    // new T(args), new T: as T.Create(args). Lape's way to make an object
    if (S = 'new') and (Peek(1).Token = tkIDENT) then
    begin
      Next();
      S2 := Current.Value;
      Next();
      if Current.Token = tkLT then
        S2 := SpecializeNamed(S2, Doc).Name
      else
        while NextIf(tkDOT) do
        begin
          S2 += '.' + Current.Value;
          Consume(tkIDENT);
        end;
      Args := nil;
      if NextIf(tkLPARENTHESES) then
      begin
        if Current.Token <> tkRPARENTHESES then Args := ParseExpressionList();
        Consume(tkRPARENTHESES);
      end;
      Exit(XTree_ClassCreate.Create(S2, Args, FContext, Doc));
    end;

    // Inc(x[, n])  →  x := x + n
    // Dec(x[, n])  →  x := x - n
    if ((S = 'inc') or (S = 'dec')) and (Peek(1).Token = tkLPARENTHESES) and
       (Peek(2).Token <> tkRPARENTHESES) and
       (IsSys or not ((FSelfType <> '') and (FStaticSelf = '') and not FNoSelf and IsTypeMethod(FSelfType, S))) then
    begin
      IsInc := (S = 'inc');
      Next(); Consume(tkLPARENTHESES);
      LValue := ParseExpression();
      Step   := nil;
      if NextIf(tkCOMMA) then Step := ParseExpression()
      else Step := XTree_Int.Create('1', FContext, Doc);
      Consume(tkRPARENTHESES);
      // a typed pointer steps by its element size: XTree_BinaryOp scales
      // p + n and p - n of a typed pointer in Pascal mode (see its Compile)
      StepOp := op_ADD;
      if not IsInc then StepOp := op_SUB;
      Exit(XTree_Assign.Create(op_Asgn, LValue,
        XTree_BinaryOp.Create(StepOp, LValue, Step, FContext, Doc),
        FContext, Doc));
    end;

    // Low(a) / High(a) of a static array: its declared bounds
    if ((S = 'high') or (S = 'low')) and (Peek(1).Token = tkLPARENTHESES) and
       (Peek(2).Token = tkIDENT) and (Length(StaticDimsOf(StaticTypeOf(
         XTree_Identifier.Create(Peek(2).Value, FContext, Doc)))) > 0) then
    begin
      Next(); Consume(tkLPARENTHESES);
      LValue := ParseExpression();
      Consume(tkRPARENTHESES);
      Dims := StaticDimsOf(StaticTypeOf(LValue));
      if Length(Dims) > 0 then
      begin
        if S = 'high' then Exit(Dims[0].Hi.Copy()) else Exit(Dims[0].Lo.Copy());
      end;
      Exit(XTree_Invoke.Create(XTree_Identifier.Create(S, FContext, Doc), [LValue], FContext, Doc));
    end;

    // High(Int32), Low(UInt8): bounds of a built-in integer type, as a typed constant
    if ((S = 'high') or (S = 'low')) and (Peek(1).Token = tkLPARENTHESES) and
       (Peek(2).Token = tkIDENT) and (Peek(3).Token = tkRPARENTHESES) then
    begin
      PType := FContext.GetType(Peek(2).Value);
      if (PType <> nil) and (PType.BaseType in XprIntTypes) and not (PType is XType_Enum) then
      begin
        LValue := IntTypeBound(PType, Peek(2).Value, S = 'high', Doc);
        Next(); Next(); Next(); Next();
        Exit(LValue);
      end;
    end;

    // {$zerobasedstrings off}: Copy/Delete/Insert count string positions
    // from 1 (Copy1 & co in system/pascal.xpr; arrays are 0-based either way)
    if FContext.FSettings.OneBasedStrings and (Peek(1).Token = tkLPARENTHESES) then
    begin
      i := ArgCountAhead();
      if ((S = 'copy') and (i in [2, 3])) or (((S = 'delete') or (S = 'insert')) and (i = 3)) then
        FTokenizer.Tokens[FPos].Value := Current.Value + '1';
    end;

    // FillByte(var x; count, value) fills x itself, as FillChar does (and
    // System.FillByte(@x, count, value) takes the address)
    if (S = 'fillbyte') and not IsSys and (Peek(1).Token = tkLPARENTHESES) and (ArgCountAhead() = 3) then
    begin
      FTokenizer.Tokens[FPos].Value := 'FillChar';
      S := 'fillchar';
    end;

    // Lape writes values its own way (GenerateLapeStr)
    if FLape and ((S = 'tostring') or (S = 'tostr')) and (Peek(1).Token = tkLPARENTHESES) and (ArgCountAhead() = 1) then
    begin
      Next(); Consume(tkLPARENTHESES);
      LValue := ParseExpression();
      Consume(tkRPARENTHESES);
      Exit(XTree_LapeStr.Create(LValue, FContext, Doc));
    end;

    // Ord(x)  ->  Int64(x): any ordinal (the system Ord only takes a Char)
    if (S = 'ord') and (Peek(1).Token = tkLPARENTHESES) then
    begin
      Next(); Consume(tkLPARENTHESES);
      LValue := ParseExpression();
      Consume(tkRPARENTHESES);
      Exit(XTree_Invoke.Create(XTree_Identifier.Create('Int64', FContext, Doc), [LValue], FContext, Doc));
    end;

    // Assigned(p)  →  p <> nil
    if S = 'assigned' then
    begin
      Next(); Consume(tkLPARENTHESES);
      LValue := ParseExpression();
      Consume(tkRPARENTHESES);
      Exit(XTree_BinaryOp.Create(op_NEQ, LValue,
             XTree_Pointer.Create('nil', FContext, Doc),
             FContext, Doc));
    end;
  end;

  // -- inherited -------------------------------------------------------------
  if Current.Token = tkKW_INHERITED then
  begin
    Next(); // consume 'inherited'
    SetLength(Args, 0);
    // inherited Name(args) / inherited Name: the parent's method by name
    InhName := '';
    if (Current.Token = tkIDENT) and not (Peek(1).Token in [tkASGN, tkDOT]) then
    begin
      InhName := Current.Value;
      Next();
    end;
    HadParens := NextIf(tkLPARENTHESES);
    if HadParens then
    begin
      if Current.Token <> tkRPARENTHESES then Args := ParseExpressionList();
      Consume(tkRPARENTHESES);
    end;
    if (InhName <> '') and (FInheritParent = '') and
       ((FInheritTarget = '') or (XprCase(InhName) <> XprCase(FInheritTarget))) then
    begin
      Result := XTree_InheritedCall.Create(Args, FContext, Doc);
      XTree_InheritedCall(Result).InhMethod := InhName;
      Exit;
    end;
    if FInheritParent <> '' then
    begin
      // a child record's method: call the parent's method on Self seen as the parent,
      // (^TParent(@Self))^.Method(args)
      if Length(Args) = 0 then
        for i := 0 to High(FInheritArgs) do
          Args += XTree_Identifier.Create(FInheritArgs[i], FContext, Doc);
      PType := nil;
      for i := High(FNamedTypes) downto 0 do
        if FNamedTypes[i].Name = FInheritParent then begin PType := FNamedTypes[i].T; Break; end;
      PType := XType_Pointer.Create(ResolveParseType(PType));
      FContext.AddManagedType(PType);
      Result := XTree_Invoke.Create(XTree_Identifier.Create(FInheritTarget, FContext, Doc), Args, FContext, Doc);
      XTree_Invoke(Result).SelfExpr := XTree_UnaryOp.Create(op_DEREF,
        XTree_TypeCast.Create(PType,
          XTree_UnaryOp.Create(op_Addr, XTree_Identifier.Create('Self', FContext, Doc), FContext, Doc),
          FContext, Doc), FContext, Doc);
      Exit;
    end;
    if FInheritTarget <> '' then
    begin
      // inherited / inherited() passes this routine's own parameters
      if Length(Args) = 0 then
        for i := 0 to High(FInheritArgs) do
          Args += XTree_Identifier.Create(FInheritArgs[i], FContext, Doc);
      if FInheritSelf then
        Exit(XTree_ShadowedCall.Create(FInheritTarget, Args, XTree_Identifier.Create('Self', FContext, Doc), FContext, Doc));
      Exit(XTree_ShadowedCall.Create(FInheritTarget, Args, nil, FContext, Doc));
    end;
    // a bare `inherited` passes this routine's own parameters
    if (InhName = '') and (Length(Args) = 0) and not HadParens then
      for i := 0 to High(FInheritArgs) do
        Args += XTree_Identifier.Create(FInheritArgs[i], FContext, Doc);
    Exit(XTree_InheritedCall.Create(Args, FContext, Doc));
  end;

  // -- Atoms -----------------------------------------------------------------
  case Current.Token of
    tkINTEGER: begin Result := XTree_Int.Create(Current.Value, FContext, Doc);     Next(); end;
    tkFLOAT:   begin Result := XTree_Float.Create(Current.Value, FContext, Doc);   Next(); end;
    tkSTRING:  begin Result := XTree_String.Create(Current.Value, FContext, Doc);  Next(); end;
    tkCHAR:    begin Result := XTree_Char.Create(Current.Value, FContext, Doc);    Next(); end;
    tkBOOL:    begin Result := XTree_Bool.Create(Current.Value, FContext, Doc);    Next(); end;
    tkKW_NIL:  begin Result := XTree_Pointer.Create('nil', FContext, Doc);         Next(); end;
    tkIDENT:
      begin
        // a used unit's name: Shapes.LenSq(V) is LenSq of that unit, even
        // where something else hides LenSq
        if IsSys then
        begin
          Result := XTree_Identifier.Create(SystemKey(Current.Value), FContext, Doc);
          Next();
          // System.Now without parentheses is a call
          if (not FNoAutoCall) and not (Current.Token in [tkLPARENTHESES, tkASGN]) then
            Result := XTree_AutoCallIdent.Create(XTree_Identifier(Result).Name, FContext, Doc);
          Exit;
        end;
        S2 := UnitQualifier();
        if S2 <> '' then
        begin
          S := XprCase(Current.Value);
          Result := XTree_Identifier.Create(S2 + Current.Value, FContext, Doc);
          Next();
          if (not FNoAutoCall) and not (Current.Token in [tkLPARENTHESES, tkASGN]) and IsNoArgFunc(S) then
            Result := XTree_Invoke.Create(Result, nil, FContext, Doc);
          Exit;
        end;
        S := XprCase(Current.Value);
        if (FFuncName = S) and (Peek(1).Token = tkASGN) then
        begin
          Next();
          Exit(XTree_Identifier.Create('Result', FContext, Doc));
        end;
        for i := High(FVars) downto 0 do
          if FVars[i].Name = S then
          begin
            if FVars[i].Place = nil then Break;
            // declared `absolute`: (^T(@Y))^
            Next();
            PType := XType_Pointer.Create(FVars[i].T);
            FContext.AddManagedType(PType);
            Exit(XTree_UnaryOp.Create(op_DEREF, XTree_TypeCast.Create(PType,
              XTree_UnaryOp.Create(op_Addr, FVars[i].Place.Copy(), FContext, Doc), FContext, Doc), FContext, Doc));
          end;
        Result := XTree_Identifier.Create(Current.Value, FContext, Doc);
        Next();
        // a constant of the record whose method this is, or of a with subject
        if StaticTypeOf(Result) = nil then
        begin
          for i := High(FWithTypes) downto 0 do
            if (FWithTypes[i] <> '') and (TypeConstFor(FWithTypes[i], S) <> '') then
              Exit(XTree_Identifier.Create(TypeConstFor(FWithTypes[i], S), FContext, Doc));
          if (FSelfType <> '') and (TypeConstFor(FSelfType, S) <> '') then
            Exit(XTree_Identifier.Create(TypeConstFor(FSelfType, S), FContext, Doc));
          // a property of the same type, bare: Self's (inside a with the subject
          // may have one of that name: the with stack decides)
          if (Length(FWithTypes) = 0) and (FSelfType <> '') and (FStaticSelf = '') and not FNoSelf and (Current.Token <> tkLPARENTHESES) and
             InStrList(XprCase(FSelfType + '.' + S), FTypeProps) then
            Exit(XTree_Field.Create(XTree_Identifier.Create('Self', FContext, Doc), Result, FContext, Doc));
          // a method of the same type, called bare: it shadows a free routine (Inc()).
          // Inside a with the subject may have one of that name too: there
          // the with stack decides when it compiles (the subject, then Self)
          if (FSelfType <> '') and (FStaticSelf = '') and not FNoSelf and (Current.Token <> tkASGN) and
             IsTypeMethod(FSelfType, S) and (Length(FWithTypes) = 0) then
          begin
            // bare and without parentheses it may be a call (Current, Peek)
            if (Current.Token <> tkLPARENTHESES) and not FNoAutoCall then
              Exit(XTree_FieldOrCall.Create(XTree_Identifier.Create('Self', FContext, Doc), Result, FContext, Doc));
            Exit(XTree_Field.Create(XTree_Identifier.Create('Self', FContext, Doc), Result, FContext, Doc));
          end;
          // a static method of the same type, called bare
          if FSelfType <> '' then
          begin
            if InStrArr(XprCase(FSelfType + '.' + S), FGenericStatics) then
            begin
              Result := XTree_Field.Create(XTree_Identifier.Create(FSelfType, FContext, Doc), Result, FContext, Doc);
              if not (Current.Token in [tkLPARENTHESES, tkASGN]) then
                Result := XTree_Invoke.Create(Result, nil, FContext, Doc);
              Exit;
            end;
            S2 := StaticMethodFor(XTree_Identifier.Create(FSelfType, FContext, Doc), S);
            if S2 <> '' then
            begin
              Result := XTree_Identifier.Create(S2, FContext, Doc);
              if not (Current.Token in [tkLPARENTHESES, tkASGN]) then
                Result := XTree_Invoke.Create(Result, nil, FContext, Doc);
              Exit;
            end;
          end;
        end;
        // Lape auto-invoke: a bare parameterless routine name is a call (WriteLn(Random32))
        if (not FNoAutoCall) and not (Current.Token in [tkLPARENTHESES, tkASGN]) and
           IsNoArgFunc(S) and (StaticTypeOf(Result) = nil) then
          Result := XTree_Invoke.Create(Result, nil, FContext, Doc)
        // a name this unit does not declare (another unit's routine, a
        // system function): the compiler calls it if it is a function
        // without arguments
        else if (not FNoAutoCall) and not (Current.Token in [tkLPARENTHESES, tkASGN]) and
           (StaticTypeOf(Result) = nil) and not IsRoutineName(S) then
          Result := XTree_AutoCallIdent.Create(XTree_Identifier(Result).Name, FContext, Doc);
      end;

    // Array literal  [a, b, c]
    tkLSQUARE:
      begin
        Next(); SetLength(Args, 0); SetLength(RangeHi, 0); HasRange := False;
        if Current.Token <> tkRSQUARE then
          repeat
            Args += ParseExpression();
            SetLength(RangeHi, Length(Args));
            RangeHi[High(RangeHi)] := nil;
            if NextIf(tkDOTDOT) then
            begin
              RangeHi[High(RangeHi)] := ParseExpression();
              HasRange := True;
            end;
          until not NextIf(tkCOMMA);
        Consume(tkRSQUARE);
        // [a, b..c] is only meaningful as the right side of `in`, which fills in Left
        if HasRange then
          Result := XTree_RangeList.Create(Args, RangeHi, FContext, Doc)
        else begin
          Result := XTree_InitializerList.Create(Args, FContext, Doc);
          XTree_InitializerList(Result).MayBeShort := FLape;
        end;
      end;

    // specialize TDict<string, Int32>.Create(...): the specialized type by name
    tkKW_SPECIALIZE:
      Result := XTree_Identifier.Create(InlineSpecialize().Name, FContext, Doc);

    // Grouped expression  (expr); in a typed constant also a record
    // (A: 1; B: 'x') or an array (1, 2, 3), both lowered to a list [..]
    tkLPARENTHESES:
      begin
        Next();
        if (Current.Token = tkIDENT) and (Peek(1).Token = tkCOLON) then
        begin
          Args := nil;
          Names := nil;
          while Current.Token in [tkIDENT, tkINTEGER] do
          begin
            Names += Current.Value;
            Next(); Consume(tkCOLON);
            Args += ParseExpression();
            if not NextIf(tkSEMI) then Break;
          end;
          Consume(tkRPARENTHESES);
          Result := XTree_InitializerList.Create(Args, FContext, Doc);
          XTree_InitializerList(Result).Names := Names;
        end else
        begin
          Result := ParseExpression();
          if Current.Token = tkCOMMA then
          begin
            Args := nil;
            Args += Result;
            while NextIf(tkCOMMA) do
              Args += ParseExpression();
            Result := XTree_InitializerList.Create(Args, FContext, Doc);
          end;
          Consume(tkRPARENTHESES);
        end;
      end;

  else
    if IsPascalUnary(Current.Token) then
    begin
      op := Current; Next();

      // Low(Int64): the number after the minus does not fit by itself
      if (op.Token = tkMINUS) and (Current.Token = tkINTEGER) and (Current.Value = '9223372036854775808') then
      begin
        Next();
        Exit(XTree_Int.Create('-9223372036854775808', FContext, Doc));
      end;

      // Manually map Pascal unary operators to Express AST operators
      // to bypass AsOperator raising an exception for unmapped tokens like tkAT.
      if op.Token = tkAT then StepOp := op_Addr
      else if op.Token = tkNOT then StepOp := op_NOT
      else if op.Token = tkMINUS then StepOp := op_Sub
      else if op.Token = tkPLUS then StepOp := op_Add
      else StepOp := AsOperator(op.Token);

      // Pascal's `not` is logical on booleans and bitwise on integers
      if StepOp = op_Addr then
      begin
        IsInc := FNoAutoCall;
        FNoAutoCall := True;
        LValue := ParsePrimary();
        FNoAutoCall := IsInc;
        LValue := RHSExpr(LValue, 8);
        // @Routine: a routine is already its own address (f := @P)
        if (LValue is XTree_Identifier) and (StaticTypeOf(LValue) = nil) and
           IsRoutineName(XprCase(XTree_Identifier(LValue).Name)) then
          Exit(LValue);
        // @TRec.Routine: a static one, not a call of it
        if (LValue is XTree_Invoke) and (Length(XTree_Invoke(LValue).Args) = 0) and
           (XTree_Invoke(LValue).Method is XTree_Identifier) and (Peek(-1).Token <> tkRPARENTHESES) and
           (Copy(XTree_Identifier(XTree_Invoke(LValue).Method).Name, 1, 1) = '!') then
          Exit(XTree_Invoke(LValue).Method);
        Result := XTree_UnaryOp.Create(op_Addr, LValue, FContext, Doc);
        // another unit's routine, or a procedure variable: decided when compiled
        XTree_UnaryOp(Result).RoutineIsAddr := True;
        XTree_UnaryOp(Result).ProcVarIsAddr := FDelphi or FLape;
      end
      else if StepOp = op_NOT then
        Result := XTree_DualNot.Create(RHSExpr(ParsePrimary(), 8), FContext, Doc)
      else
        Result := XTree_UnaryOp.Create(
          StepOp,
          RHSExpr(ParsePrimary(), 8),
          FContext, Doc);
    end else
      FContext.RaiseExceptionFmt(
        'Unexpected token in expression: `%s`', [Current.ToString], Doc);
  end;
end;

function TPascalParser.RHSExpr(Left: XTree_Node;
                                 leftPrecedence: Int8 = 0): XTree_Node;
var
  precedence, nextPrecedence: Int8;
  Right: XTree_Node;
  op:    TToken;
  binOp, CurrentOP: EOperator;
  Doc:   TDocPos;
  clsName, S: string;
  cArgs: XNodeArray;
begin
  while True do
  begin
    precedence := GetPascalPrecedence(Current.Token);
    if precedence < leftPrecedence then Exit(Left);

    op := Current; Doc := DocPos; Next();

    // Pointer dereference  x^
    if AsOperator(op.Token) = op_DEREF then
    begin
      Left := XTree_UnaryOp.Create(op_DEREF, Left, FContext, Doc);
      Continue;
    end;

    // Function / method call  f(...)
    if op.Token = tkLPARENTHESES then
    begin
      if Left is XTree_Field then
      begin
        Result := XTree_Invoke.Create(
          XTree_Field(Left).Right, ParseExpressionList(), FContext, Left.FDocPos);
        XTree_Invoke(Result).SelfExpr := XTree_Field(Left).Left;
      end else
        Result := XTree_Invoke.Create(Left, ParseExpressionList(), FContext, Left.FDocPos);
      Consume(tkRPARENTHESES);
      Left := Result;
      Continue;
    end;

    // Array indexing  a[i] / a[i, j]
    if op.Token = tkLSQUARE then
    begin
      // a[i, j] is one index node with two indices, as in Express, so
      // indexed properties see all their arguments
      cArgs := nil;
      repeat
        cArgs += ParseExpression();
      until not NextIf(tkCOMMA);
      cArgs := StaticIndex(Left, cArgs, Doc);
      Left := XTree_Index.Create(Left, cArgs, FContext, Doc);
      XTree_Index(Left).SourceIndex := True;
      Consume(tkRSQUARE);
      Continue;
    end;

    // After a dot comes a member name, never a builtin form (r.Inc(), x.Exit)
    if (op.Token = tkDOT) and (Current.Token = tkIDENT) then
    begin
      Right := XTree_Identifier.Create(Current.Value, FContext, DocPos);
      Next();
    end else
    // Enum.Continue: no keywords in Pascal
    if (op.Token = tkDOT) and (Current.Token in [tkKW_BREAK, tkKW_CONTINUE]) then
    begin
      Right := XTree_Identifier.Create(Current.Value, FContext, DocPos);
      Next();
    end else
    // All other binary operators
    Right := ParsePrimary();
    if Right = nil then
      FContext.RaiseException('Invalid expression', DocPos);

    if AsOperator(op.Token) <> op_Dot then
    begin
      nextPrecedence := GetPascalPrecedence(Current.Token);
      if precedence < nextPrecedence then
        Right := RHSExpr(Right, precedence + 1)
      else if precedence = nextPrecedence then
        Right := RHSExpr(Right, precedence + GetPascalAssoc(op.Token));
    end;

    CurrentOP := AsOperator(op.Token);
    case CurrentOP of
      op_Dot:
        begin
          // T.M / x.M for a static type method
          if Right is XTree_Identifier then
          begin
            S := StaticMethodFor(Left, XTree_Identifier(Right).Name);
            if S <> '' then
            begin
              Left := XTree_Identifier.Create(S, FContext, Doc);
              if (Current.Token <> tkLPARENTHESES) and (Current.Token <> tkASGN) then
                Left := XTree_Invoke.Create(Left, nil, FContext, Doc);
              Continue;
            end;
          end;
          // E.CreateFmt(fmt, [args]): E.Create(Format(fmt, [args]))
          if (Right is XTree_Identifier) and (XprCase(XTree_Identifier(Right).Name) = 'createfmt') and
             (Left is XTree_Identifier) and (Current.Token = tkLPARENTHESES) then
          begin
            Next();
            cArgs := ParseExpressionList();
            Consume(tkRPARENTHESES);
            if Length(cArgs) <> 2 then
              FContext.RaiseException('CreateFmt takes a format and its arguments', Doc);
            Right := XTree_Invoke.Create(XTree_Identifier.Create('Format', FContext, Doc), cArgs, FContext, Doc);
            Left := XTree_ClassCreate.Create(XTree_Identifier(Left).Name, [Right], FContext, Doc);
            Continue;
          end;
          if (Right is XTree_Identifier) and (XprCase(XTree_Identifier(Right).Name) = 'create') then
          begin
            clsName := '';
            if Left is XTree_Identifier then
              clsName := XTree_Identifier(Left).Name
            else if (Left is XTree_Field) and (XTree_Field(Left).Right is XTree_Identifier) and (XTree_Field(Left).Left is XTree_Identifier) then
              clsName := XTree_Identifier(XTree_Field(Left).Left).Name + '.' + XTree_Identifier(XTree_Field(Left).Right).Name;

            if clsName <> '' then
            begin
              SetLength(cArgs, 0);
              if Current.Token = tkLPARENTHESES then
              begin
                Next();
                if Current.Token <> tkRPARENTHESES then cArgs := ParseExpressionList();
                Consume(tkRPARENTHESES);
              end;
              Left := XTree_ClassCreate.Create(clsName, cArgs, FContext, Doc);
              Continue;
            end;
          end;
          // TRec.X / r.X for a record constant
          if Right is XTree_Identifier then
          begin
            S := TypeNameOf(Left);
            if S <> '' then S := TypeConstFor(S, XTree_Identifier(Right).Name);
            if S <> '' then
            begin
              Left := XTree_Identifier.Create(S, FContext, Doc);
              Continue;
            end;
          end;
          // Lape auto-invoke: x.M without parentheses may be a method call
          if (Right is XTree_Identifier) and not (Current.Token in [tkLPARENTHESES, tkASGN]) and not FNoAutoCall then
            Left := XTree_FieldOrCall.Create(Left, Right, FContext, Doc)
          else
            Left := XTree_Field.Create(Left, Right, FContext, Doc);
        end;
      op_Asgn:
        begin
          // a static array is a value: a := b copies b
          if (Length(StaticDimsOf(StaticTypeOf(Left))) > 0) and
             not (Right is XTree_InitializerList) and
             ((Right is XTree_Identifier) or (Right is XTree_Field) or (Right is XTree_Index)) then
            Right := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Copy', FContext, Doc), [Right], FContext, Doc);
          Left := XTree_Assign.Create(op_Asgn, Left, Right, FContext, Doc);
        end;
      op_AsgnAdd..op_AsgnSHR:
        begin
          binOp := CompoundToBinaryOp(CurrentOP);
          if binOp = op_Unknown then
            FContext.RaiseExceptionFmt('Unsupported compound assignment operator: %s',
              [OperatorToStr(CurrentOP)], DocPos);
          if FLape then
            Left := XTree_OpAssign.Create(binOp, Left, Right, FContext, Doc)
          else if CurrentOP = op_AsgnADD then
            Left := XTree_AddAssign.Create(Left, Right, FContext, Doc)
          else
            Left := XTree_Assign.Create(
              op_Asgn, Left,
              XTree_BinaryOp.Create(binOp, Left, Right, FContext, Doc),
              FContext, Doc);
        end
    else
      if (op.Token = tkIN) and (Right is XTree_RangeList) then
        // x in [a, b..c]: test the ranges directly, no set needed
        Left := XTree_InRanges.Create(Left, XTree_RangeList(Right).Lo, XTree_RangeList(Right).Hi, FContext, Doc)
      // x is TFoo, x as TFoo: class tests, as in the Express parser
      else if (op.Token = tkKW_IS) and (Right is XTree_Identifier) then
        Left := XTree_TypeIs.Create(Left, Right, FContext, Doc)
      else if (op.Token = tkKW_AS) and (Right is XTree_Identifier) then
        Left := XTree_DynCast.Create(Left, Right, FContext, Doc)
      else
      begin
        Left := XTree_BinaryOp.Create(AsOperator(op.Token), Left, Right, FContext, Doc);
        XTree_BinaryOp(Left).RealDiv := FRealDiv and (op.Token = tkDIV) and (op.Value = '/');
        XTree_BinaryOp(Left).WordDiv := (op.Token = tkDIV) and (op.Value <> '/');
      end;
    end;
  end;
  Result := Left;
end;

function TPascalParser.ParseExpression(): XTree_Node;
begin
  Result := ParsePrimary();
  if Result <> nil then Result := RHSExpr(Result);
end;

end.
