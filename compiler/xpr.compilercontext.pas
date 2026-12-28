unit xpr.CompilerContext;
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
{.$hints OFF}
interface

uses
  SysUtils,
  xpr.Dictionary,
  xpr.Types,
  xpr.Tokenizer,
  xpr.Intermediate,
  xpr.Errors;

const
  // each element in stack takes up 8 bytes no matter - no option.
  // structs is **one element**.
  STACK_ITEM_ALIGN = 8;

  // the library name of what the host itself gives (see THostNatives)
  HOST_LIBRARY = '!host';
  // The namespace of all that Express itself provides: `system::X` is its X,
  // whatever a host or a script declares by that name
  SYSTEM_NS = 'system::';
  // Pascal's `operator div`, where `operator /` is another
  DIV_OPERATOR = '__IDIV__';
  // the same, for a routine that is called through the FFI. Its name is
  // `X:abi:consts`: see HostImport
  HOST_FFI_LIBRARY = '!hostffi';
  UNTYPED_NAME = '!untyped'; // see TCompilerContext.UntypedVar

type
  EInstructionArg = (ia1, ia2, ia3, ia4, ia5, ia6);

  TIntrinsics = class(TObject)
  end;

  TCompilerContext = class;

  // the rest of a unit after its interface (XTree_Unit.CompileRest)
  TUnitRestProc = procedure(Flags: TCompilerFlags; const Names: XStringList) of object;
  EAppType = (atAuto, atConsole, atGUI);

  TUnitSet = array of Boolean; // by the number of the unit

  TDeferredUnits = array of record
    Rest: TUnitRestProc;
    Flags: TCompilerFlags;
    Names: XStringList;
    Path, NS: string;
    UnitID: Int32;
  end;

  XType = class(TObject)
    BaseType: EExpressBaseType;
    Name: string;
    TypeOfExpr: Pointer; {XTree_Node}
    // Lo..Hi of constants the Pascal parser did not know yet, such as another
    // unit's: this one stands for the subrange until ResolveToFinalType
    RangeLoExpr, RangeHiExpr: Pointer; {XTree_Node}
    DeclAs: string;      // the name of a distinct type, and in Lape the first name of any array or record
    StrictOf: XType;     // type TCanvas = type TBase: TBase, whose methods it has too
    // Pascal's subrange A..B: a type of the same values as SubOf, of which
    // Low and High are RangeLo and RangeHi
    SubOf: XType;
    RangeLo, RangeHi: Int64;
    // the unit that declares it, 0 if not known, -1 if all units see it
    DeclUnit: Int32;

    constructor Create(ABaseType: EExpressBaseType=xtUnknown);
    destructor Destroy; override;
    function Size(): SizeInt; virtual;
    function Alignment(): SizeInt; virtual;
    procedure Assert(); virtual;
    function Hash(): string; virtual;
    function EvalCode(OP: EOperator; Other: XType): EIntermediate; virtual;
    function CanAssign(Other: XType): Boolean; virtual;
    function ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType; virtual;
    function Equals(Other: XType): Boolean;  virtual; reintroduce;
    function ToString(): string; override;
    function IsManagedType(ctx: TCompilerContext): Boolean;
  end;
  XTypeArray = array of XType;

  TXprVar = record // might be best to make this a class, records are clumpsy here
    VarType: XType;
    Addr: Int64;
    MemPos: EMemPos;

    Reference: Boolean;    // ref arguments for example
    IsGlobal: Boolean;     // scope = zero

    IsTemporary: Boolean;   // Difference is that temp vars are **unmanaged**
    NestingLevel: Int32;  // scope = nonlocal
    NonWriteable: Boolean;  // constant
    KnownValue: Boolean;    // an ordinal or pointer constant, whose value is ConstValue
    ConstValue: Int64;
    IsBorrowedRef: Boolean; // temp holds a borrowed pointer, does not own the allocation
    Boxed: Boolean;         // a reference to the Item of a TClosureBox: lambdas share it

    constructor Create(AType: XType; AAddr: PtrInt=0; AMemPos: EMemPos=mpLocal);
    function IfRefDeref(ctx: TCompilerContext): TXprVar;
    function DerefToTemp(ctx: TCompilerContext): TXprVar;
    function Deref(ctx: TCompilerContext; Dest: TXprVar): TXprVar;
    function IsManaged(ctx: TCompilerContext): Boolean;
    function InCurrentScope(ctx: TCompilerContext): Boolean;
  end;

  TNamedVar = record
    Name: string;
    XprVar: TXprVar;
  end;

  TNameScopeTrack = record
    VarScope: Int32;
    Name: string;
  end;
  TNameScopeTrackList = specialize TArrayList<TNameScopeTrack>;

  TXprVarList = specialize TArrayList<TXprVar>;
  TVarList    = specialize TArrayList<TNamedVar>;
  TStringToObject = specialize TDictionary<string, XType>;

  // Source the host gives, by the name positions in it have
  THostSource  = record Name, Text: string; end;
  THostSources = array of THostSource;
  // Native routines and variables of the host, by the name source asks for:
  // `external '!host' name 'X'`, or in Express @native('!host::X')
  THostNatives = specialize TDictionary<string, Pointer>;
  TNameSpelling = specialize TDictionary<string, string>;
  TXprTypeList = specialize TArrayList<XType>;

  { XTree_Node }
  XTree_Node = class(TObject)
    FDocPos:  TDocPos;
    FContext: TCompilerContext;
    FResType: XType;
    FResTypeHint: XType;
    FSettings: TCompilerSettings;
    FManagedIndex: Int32; // where the context's ManagedNodes holds it

    constructor Create(ACTX: TCompilerContext; DocPos: TDocPos); virtual;
    destructor Destroy; override;
    function Emit(instr: EIntermediate; args: array of TXprVar; Doc: TDocPos): SizeInt;
    function Emit(instr: EIntermediate; Doc: TDocPos): SizeInt; overload;
    function Emit(Opcode: TInstruction; Doc: TDocPos): SizeInt;

    function ToString(offset:string=''): string; virtual; reintroduce;

    function ResType(): XType; virtual;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; virtual;
    function CompileLValue(Dest: TXprVar): TXprVar; virtual;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags=[]): TXprVar; virtual;
    procedure SetResTypeHint(AHintType: XType); virtual;
    function Copy(): XTree_Node; virtual;

    // a hint or warning at this node, unless its own settings turn them off
    procedure Hint(Msg: string); overload;
    procedure Hint(Msg: string; ADocPos: TDocPos); overload;
    procedure Warning(Msg: string); overload;
    procedure Warning(Msg: string; ADocPos: TDocPos); overload;

    property ctx: TCompilerContext read FContext write FContext;
  end;
  XNodeList  = specialize TArrayList<XTree_Node>;
  XNodeArray = array of XTree_Node;
  XTypeList  = specialize TArrayList<XType>;

  TGenericMethods = specialize TDictionary<string, XTree_Node>;
  TTypeMemManagement = specialize TDictionary<PtrUInt, XType>;


  TNativeBinding = record
    Name: string;
    Ptr:  Pointer;
    IsOverload: Boolean;
    ParamTypes: array of XType;
  end;


  // A name declared at global scope, in the order they came: what a unit's
  // file says it declares (xpr.unitfile)
  TDeclared = record
    Key: string;
    Index: Int32;       // in Variables, or -1 for a type
    Typ: XType;
    UnitID: Int32;      // compiled as part of this unit
    Generated: Boolean;
    Owner: Int32;       // of a generated type, see UnitOfTypeArgs
  end;

  // The tokens a generic was parsed from
  TTemplateSource = record
    Node: XTree_Node;
    UnitID: Int32;      // that declares it, 0 until it is compiled
    Tokens: TTokenArray;
  end;

  // A Pascal unit that declares generics: its tokens, without what only its
  // other routines need. A generic's methods are apart from it in Pascal, and
  // read what is declared between them (the constants, the static arrays).
  TPascalSource = record
    UnitID: Int32;
    Settings: TCompilerSettings; // in force where it starts
    Tokens: TTokenArray;
  end;

  // What a TXprNativeImport was made from (Lib and Sym '': a call by pointer)
  TNativeCall = record
    Import: Pointer;
    Lib, Sym: string;
    Typ: XType;
  end;

  // Puts the unit into the context from a file. Returns its number, or 0 to
  // have it compiled from source.
  TLoadUnitEvent = function(ctx: TCompilerContext; const Import: TUnitImport; const DocPos: TDocPos): Int32 of object;

  // What a list in VarDecl holds: the namespace depth, and index in Variables
  TEncodedVar = record
    Depth: Int32;
    Index: Int32;
  end;

  // === Compiler context ======================================================
  TCompiledFile = specialize TDictionary<string, XTree_Node>;

  TScopedVars  = array of TVarDeclDictionary;
  TScopedTypes = array of TStringToObject;

  TMiniContext = class(TObject)
  public
    Vars:  TScopedVars;
    Types: TScopedTypes;
    Stack: array of Int64;
    NameScopeDepth: Int32;

    CompilingStack: XStringList;
    NamespaceStack: XStringList;
    PrivateNamespace: string;
    GenericNS: string;
    GenericUnit: Int32;
    FunctionChain: array of Int32;

    destructor Destroy; override;
  end;

  TExceptionHandler = record
    VarName: string;
    ExceptionType: XType;
    Body: XTree_Node;
  end;
  TExceptionHandlerArray = array of TExceptionHandler;


  TCaseBranch = record
    Labels: specialize TArrayList<XTree_Node>; // Using a list to support `1, 2, 3: ...`
    Body: XTree_Node;
  end;
  TCaseBranchArray = array of TCaseBranch;


  // Unwinding finally
  EUnwindKind = (ukFinally, ukExcept, ukHandler, ukLoop, ukFunction);
  TUnwindInfo = record
    Kind: EUnwindKind;
    FinallyBody: XTree_Node; // Assigned only for ukFinally
    ExceptionVar: TXprVar;   // ukHandler: the exception being handled
    FirstVar: Int32;         // ukLoop, ukFunction: variables made inside start here
    WithDepth: Int32;        // the size of WithStack around it
  end;
  TUnwindList = specialize TArrayList<TUnwindInfo>;

  // A label that a goto can reach: one of a list of statements being compiled
  TLabelInfo = record
    Name: string;
    UnwindSize: Int32;       // of UnwindStack, where the label is
    FirstVar: Int32;         // variables of the list's current statement start here
    Address: PtrInt;         // -1 until the label is compiled
    Jumps: array of PtrInt;  // to patch when it is
  end;

  // with Foo,Bar do, leave as record in case expension is needed
  TWithRecord = record
    ObjVar: TXprVar;
    Implicit: Boolean; // a Pascal method's Self: its locals and parameters come first
  end;
  TWithStack = specialize TArrayList<TWithRecord>;


  TCompilerContext = class(TObject)
  public
    MainFileContents: string;
    MainFileName: string;
    HostSources: THostSources;   // compiled before the program (TExpress.AddSource)
    HostNatives: THostNatives;   // (TExpress.AddNative)

    // hints and warnings so far, and where they go as they come
    Diagnostics: TDiagnosticArray;
    OnDiagnostic: TDiagnosticEvent;
    FSourceCacheName, FSourceCacheText: string;
    // names are looked up lower case: how each was written, for suggestions
    NameSpelling: TNameSpelling;

    FSettings: TCompilerSettings;
    FResolvingTypes: array of XType; // types ResolveToFinalType is inside, for recursive types
    FResolvingCount: Int32;          // how many of FResolvingTypes are in use (it only grows)
    FWaitingMethods: array of XType; // see NoteMethod
    FUnresolvedSeen: Int64;          // counts placeholders ResolveToFinalType could not resolve
    FCompilingStack: XStringList;
    FInAutocast: Boolean; // GetConversionCost is looking for an autocast
    FNamespaceStack: XStringList;
    FCurrentMethodStack: XTypeList;
    FUnitASTCache: TCompiledFile;
    FUnitDelayedDone: TCompiledFile;  // keys whose delayed compile has run
    // the same keys (see UnitKey), to the index in Units; and the key of an
    // import without its file, to the first unit with it
    UnitIDs: TStringToIntDict;
    FSettingOverride: specialize TArrayList<TCompilerSettings>;
    FReturnPatchList: array of PtrInt;
    AppType: EAppType;           // what the program says that it is
    AppIcon: string;             // .. and the .ico file of its executable

    LibrarySearchPaths: XStringList;
    // {$unitpath}: a file, and a folder that the units it names are looked for in
    UnitPaths: array of record
      Source, Folder: string;
    end;

    // A unit of the host's that every source file the program imports has as if
    // its first line was `uses ImplicitUnit`, in either language. The program
    // does not get it, nor do the unit itself, all that it imports, and Express's
    // own units. '': none. It is changed while units are compiled.
    ImplicitUnit: string;

    // The section being compiled, with the tables of its unit; the whole
    // program's code once it is linked. The others wait in Sections and Units.
    Intermediate: TIntermediateCode;
    Units: TCodeUnitArray;       // from 1: 1 is the program itself
    Sections: TCodeSectionArray; // in the order they were started
    CurrentUnit, CurrentSection: Int32;
    KeepUnits: Boolean;          // do not drop Units and Sections when linked
    FOpenSections: array of Int32;
    FClosedCode: SizeInt;        // instructions in the other sections
    FEmptySectionPos: TDocPos;   // CurrentDocPos() while a section is empty
    UnitBase: array of Int64;    // where each unit's globals are, once placed

    // A unit sees the names of its imports, and theirs, not its importer's
    // (UnitInSight). In sight of all: what is there before the program (the
    // host's names, the system library), and what is generated for a type or
    // from a generic, which belongs to no one unit.
    FirstOwnVar: Int32;          // Variables from here on are the program's
    FOwnFrom, FOwnTo: XTypeArray; // the own types of the generic record specialized now
    Generating: Int32;           // > 0 while something is generated
    GeneratingFor: Int32;        // the unit that a type made from a generic belongs to
    // Express's own names, those of `system::`. They are declared by their plain
    // names, where a host's or a script's may hide them, and marked here.
    SystemDecl: Boolean;              // what is declared now is Express's own
    SystemVars: array of Boolean;     // by index in Variables
    SystemTypes: TStringToObject;     // by plain name (lowercase)
    GeneratedVars: array of Boolean;  // by index in Variables
    // Nested routines are in the global scope like all routines, but only what
    // is in the same function sees them. The functions being compiled, the
    // innermost last, by a number of their own; and by index in Variables the
    // number of the function that a nested routine is in, else 0
    // The temps of this function that a statement releases at its end (by index
    // in Variables): when it raises, the handler does
    StatementTemps: array of Int32;
    // names of the routine being compiled that a lambda in it uses: variables
    // declared by them live in a box on the heap (DeclareVar)
    LambdaNames: TStringArray;
    HasLambdas: Boolean; // the source read so far has one
    // Result, where a lambda uses it: its box, and the caller's place for it
    ResultBox, ResultSlot: TXprVar;
    FunctionChain: array of Int32;
    FunctionCount: Int32;
    NestedVars: array of Int32;
    TypeUnits: TStringToIntDict;      // key in TypeDecl to unit, 0 for all
    OlderTypes: TStringToObject;      // see SetGlobalType
    GenericTypeUnits: TStringToIntDict; // the same for GenericTypeMap
    // Precompiled units (xpr.unitfile)
    OnLoadUnit: TLoadUnitEvent;
    WritesProperty: Boolean; // a property's write is looked for: ResolveMethod passes its reads over
    HasPascal: Boolean;  // what all Pascal source has is there already (a Pascal program)
    FRealDirs: array of record   // see RealPath
      Path, Real: string;
    end;
    ExportsUnit: Boolean;        // the file is for others
    PreludeUnits: Int32;         // units up to here were there before the program
    LinkedUnits: TUnitImportArray; // the group compiled now for its files, or nil
    RecordUnits: Boolean;        // keep Declared and Templates, to write a file
    Declared: array of TDeclared;
    DeclaredCount, PreludeDeclared: Int32;
    Templates: array of TTemplateSource;
    PascalSources: array of TPascalSource; // likewise
    LoadingImports: Int32;       // > 0: an import runs no code here, it leaves..
    ImportedInit: Int32;         // ..the section to run in this one, or -1
    UnitTypes: array of XTypeArray; // by unit: the types its file has, by number
    FileTypes: TStringToObject;  // by key: those of the unit whose generics are parsed again, else nil
    ClassUIDs: TStringToIntDict;
    NativeCalls: array of TNativeCall;

    FSightOf: Int32;             // the unit FSight is for, 0: none
    FSight: array of Boolean;
    FReachOf, FReachGeneric: Int32; // the same for FReach (UnitInReach)
    FReach: TUnitSet;
    VarUnits: array of Int32;    // by index in Variables: who declared a global, 0 if it is for all

    Variables: TXprVarList;
    Constants: TXprVarList;

    StringConstMap: TStringToIntDict;

    Scope: SizeInt;
    NameScopeDepth: Int32;
    NameScopeStack: array of TNameScopeTrackList;
    // >0 while an intrinsic or generic instance is compiled at global scope
    // from some call site: the call site's blocks are not its enclosing scope
    DetachedCompile: Int32;
    InterfaceSlots: Int32;   // how many slots of the method tables interfaces have

    // these relate to current scope
    VarDecl:  TScopedVars;
    TypeDecl: TScopedTypes;
    // Every name VarDecl and TypeDecl ever had (without its namespace), and
    // whether at global scope (1), in a routine (2) or both (3). Most lookups
    // are for names of neither (a field, tried as a routine first): one look
    // here saves one in each scope and in each used unit.
    DeclaredVars, DeclaredTypes: TStringToIntDict;
    StackPosArr: array of Int64;

    // unwind and withstack
    UnwindStack: TUnwindList;
    Labels: array of TLabelInfo;

    // The caught exception of each except handler being compiled, innermost
    // last: what a bare `raise` re-raises.
    HandlerExceptionVars: TXprVarList;

    // Units. Names declared in a unit's implementation (and initialization,
    // finalization) section (DeclarePrivate) get PrivateNamespace as their
    // prefix instead of the current namespace, so only code of that unit
    // finds them: lookups in the unit try it first. While a unit's interface
    // is compiled, the names it declares are kept in InterfaceNames, so that
    // a routine whose header the interface declared stays public when its
    // body comes in the implementation.
    PrivateNamespace: string;
    GenericNS: string;       // set while a generic declared in that namespace is specialized
    DelayedUnit, DelayedFrom: Int32; // see AskingUnit
    GenericUnit: Int32;      // and the unit it was declared in, else 0
    DeclarePrivate: Boolean;
    RecordInterface: Boolean;
    InterfaceNames: XStringList;
    // finalization sections still to emit at program exit, in import order
    UnitFinalizers: array of XTree_Node;
    // Pascal `uses`: each used unit lives in its own namespace (`unit::`),
    // and the importer's lookups fall back to it, the last used unit first.
    // UsesOwner[i] (a namespace, '' for the program) uses UsesNS[i].
    // UsesBy[i] is the unit that said so first
    UsesOwner, UsesNS: array of string;
    UsesBy: array of Int32;
    // UsedNamespaces() for the last (CurrentNamespace, GenericNS) asked, while
    // UsesOwner has not grown since; NS keys already in XprCase
    FUsedNSOwner, FUsedNSGeneric: string;
    FUsedNSCount, FUsedNSUnit: Int32;
    FUsedNS, FUsedNSLower: TStringArray;
    // units (by path) whose interface is compiled: their implementation may
    // be used by a unit that uses them back (a cycle Pascal allows)
    UnitsPastInterface: array of string;
    // units (by path) whose interface is being compiled
    UnitsInInterface: array of string;
    // implementations waiting until no unit is in its interface (see XTree_Unit)
    DeferredUnits: TDeferredUnits;

    // Per function being compiled (innermost last): where its returns emitted
    // the DecTry that closes the function's own try frame. If the function
    // turns out to need no cleanup handler, the frame and these are removed.
    FunctionDecTrys: array of array of SizeInt;
    WithStack: TWithStack;

    // needed for break/continue finalization
    LoopScopeStack: specialize TArrayList<SizeInt>;

    //
    GenericMap:     TGenericMethods;
    NominalMethods: Boolean;          // Lape: methods go by the name of an array or record type first
    DistinctTypes: Boolean;           // there is a type with DeclAs: methods and overloads go by it
    NotIntrinsic:   TStringToIntDict; // names GenerateIntrinsics was asked for in vain (lowercase)
    GenericTypeMap: TGenericMethods;  // template storage for generic types/classes
    OlderTemplates: TGenericMethods;  // see SetGenericType
    //
    TypeIntrinsics: TIntrinsics;
    DelayedNodes: XNodeArray;
    // routines of the prelude that are compiled if the program refers to them
    SpareNodes: XNodeArray;
    SpareFrom, SpareTo: Int32; // of these units
    //
    PatchPositions: specialize TArrayList<PtrInt>;
    BasicBlockID: SizeInt;
    // static array locals whose base word is set (see XPR_STATIC_HEADER)
    StaticSlots: array of record
      Method: Pointer;
      Addr: Int64;
    end;
    // addresses of static array variables already taken in this basic block
    StaticAddrCache: array of record
      Block, Scope: SizeInt;
      Addr: Int64;
      MemPos: EMemPos;
      IsGlobal: Boolean;
      Ptr: TXprVar;
    end;

    // auto managed memory
    ManagedTypes: TTypeMemManagement;
    ManagedNodes: XNodeArray;    // every live node, freed with the context
    ManagedNodeCount: Int32;     // how many of ManagedNodes are in use

  {methods}
    constructor Create(FileContents: string='');
    destructor Destroy; override;

    procedure PushNameScope();
    procedure PopNameScope();
    procedure TrackNameScope(AVarScope: Int32; const AName: string);
    procedure SetVarSight(const Name: string; Index: Int32; InSight: Boolean);

    procedure PushLoopScope();
    procedure PopLoopScope();

    // the code of units, see xpr.linker
    function NewUnit(const Name: string): Int32;
    procedure OpenSection(Kind: ESectionKind; UnitID: Int32);
    procedure CloseSection();
    procedure RunSection(Kind: ESectionKind; UnitID: Int32);
    procedure SwapUnit(UnitID: Int32);
    procedure SwapSection(Index: Int32);
    procedure StoreSection();
    procedure DropUnits();
    function CodeTotal(): SizeInt;
    procedure PlaceUnits();
    function LinkedAddr(Addr: Int64): Int64;
    function LocalConst(const Arg: TInstructionData): Int64;
    function GetConst(Addr: Int64; out Value: TConstant): Boolean;
    function TryGetConstOrdinal(const Name: string; out V: Int64): Boolean;

    function IsPastInterface(Path: string): Boolean;
    procedure EnterUnitInterface();
    procedure MarkInterfaceDone();
    procedure MarkSection(Target: Int32);
    procedure OpenRest(UnitID: Int32);
    procedure NoteUsedNS(const UnitAlias: string);
    function UnitInInterface(): Boolean;
    procedure DeferUnitRest(Rest: TUnitRestProc; Flags: TCompilerFlags; const Names: XStringList);
    function ImportUnit(UnitPath, UnitAlias: string; DocPos: TDocPos; UsesUnit: Boolean = False; ResolvedPath: string = ''; ForItself: Boolean = False): string;
    function UnitKey(const Key, Path: string): string;
    procedure NoteUnitKey(UnitID: Int32; const Key: string);
    procedure NoteUses(UnitID: Int32; const Alias: string; Plain: Boolean; ForItself: Boolean = False);
    procedure StartProgram();
    function HostNative(const Name: string; DocPos: TDocPos): Pointer;
    function HostImport(const Name: string; DocPos: TDocPos; out ABI: Int32; out Consts: string): Pointer;
    function UnitInSight(UnitID: Int32): Boolean;
    function InFunction(Number: Int32): Boolean;
    function AskingUnit(): Int32;
    procedure MarkReach(UnitID: Int32; var Reach: TUnitSet; Itself: Boolean = False);
    procedure NoteNested(Index: Int32);
    function UnitInReach(UnitID: Int32): Boolean;
    function SplitAlias(const Key: string; out Bare: string; out Named: TUnitSet): Boolean;
    function VarInSight(Index: Int32): Boolean;
    procedure NoteVarUnit(Index, UnitID: Int32);
    function VarUnit(Index: Int32): Int32;
    function VarOfUnits(Index: Int32; const Named: TUnitSet): Boolean;
    procedure SetGenericType(const Name: string; Template: XTree_Node);
    function GetGenericType(const Name: string): XTree_Node;
    function IsMethodAside(Index: Int32): Boolean;
    function TypeInSight(const Key: string): Boolean;
    procedure SetGlobalType(const Key: string; Typ: XType; Owner: Int32);
    function GetGlobalType(const Key: string): XType;
    function GetTypeOfUnits(const Key: string; const Named: TUnitSet): XType;
    function TypeOfUnit(const Key: string; UnitID: Int32): XType;
    function DeclaringUnit(): Int32;
    function UnitOfTypeArgs(const Args: XTypeArray): Int32;
    procedure NoteSystemVar(Index: Int32);
    function IsSystemVar(Index: Int32): Boolean;
    function IsSystemGlobal(const Name: string): Boolean;
    function SystemGeneric(const Name: string): XTree_Node;
    function HasSystemName(const Name: string): Boolean;
    function UnseenNote(const Name: string): string;
    function RealPath(const Path: string): string;
    function FindUnitFile(const UnitPath, ImportingFileDir: string; UsesUnit: Boolean; Source: string = ''): string;
    procedure NoteDecl(const Key: string; Index: Int32; Typ: XType);
    procedure NoteTemplate(Node: XTree_Node);
    procedure NoteNativeImport(Import: Pointer; const Lib, Sym: string; Typ: XType);
    function MakeClassUID(const Name: string): string;
    procedure AddClassTable(Typ: XType; const Name: string);
    function ImplicitFor(const Path: string): string;
    function ImplicitName(): string;
    procedure DelayedImportUnit(const Key: string; DocPos: TDocPos);
    function IsSharedSource(const Path: string): Boolean;
    function HasOwnNamespace(UsesUnit: Boolean; const Path: string): Boolean;
    function UnitNamespace(UsesUnit: Boolean; const Alias, Path: string): string;
    function UsedNamespaces(): TStringArray;
    function UsedNamespacesLower(): TStringArray;
    // LibrarySearchPaths as a plain array, for a Pascal {$I file}
    function IncludeSearchPaths(): TStringArray;

    function GetMiniContext(): TMiniContext;
    procedure SetMiniContext(MCTX: TMiniContext);


    // stack
    function FrameSize(): SizeInt;
    procedure IncScope();
    procedure DecScope(RestoreStack: Boolean = False);

    procedure SyncStackPosMax(Into, From: Int32);
    function IsInsideFunction(AltScope: Int32 = -1): Boolean;
    function FunctionNestingDepth(): Int32;
    function FunctionScopeLevel(): Int32;

    function  GetStackPos(): Int64;    {$ifdef xinline}inline;{$endif}
    procedure IncStackPos(Size:Int32=STACK_ITEM_ALIGN); {$ifdef xinline}inline;{$endif}
    procedure DecStackPos(Size:Int32=STACK_ITEM_ALIGN); {$ifdef xinline}inline;{$endif}

    // namespace
    function GetCurrentNamespace: string;
    function InMethodOf(T: XType; Descendants: Boolean): Boolean;
    function DeclNamespace(const Name: string; IsRoutine: Boolean): string;
    function IsForeignPrivate(const Key: string): Boolean;
    function PrivateNote(const Name: string): string;

    procedure PushCurrentMethod(Method: XType);
    function PopCurrentMethod(): XType;
    function GetCurrentMethod(): XType;

    // ir code generation
    function CodeSize(): SizeInt;     {$ifdef xinline}inline;{$endif}

    function  Emit(const Opcode: TInstruction; const Pos: TDocPos; const Setting: TCompilerSettings): PtrInt;
    procedure PatchArg(Pos: SizeInt; ArgID:EInstructionArg; NewArg: PtrInt);
    procedure PatchJump(Addr: PtrInt; NewAddr: PtrInt=0);
    function  RelAddr(Addr: PtrInt): TXprVar;
    procedure SetFunction(VarAddr: Int64; ClassID: Int32 = -1; VMTIndex: Int32 = -1);

    procedure PreparePatch;
    procedure PopPatch;
    procedure RunPatch(PlaceholderOp: EIntermediate; TargetAddr: PtrInt);

    procedure EmitReturnJump(DocPos: TDocPos);
    procedure PatchReturnJumps();
    procedure EmitFinalizeScope(Flags: TCompilerFlags);
    procedure EmitScopeCleanupTo(StopAtScope: SizeInt);

    { Returns the current count of allocated compiler variables.
      Call this immediately before compiling each statement to establish
      a high-water mark. }
    function TempHighWater(): Int32;
    procedure NoteFrameVars(NewFrame: PtrInt; HighWater: Int32);

    { Emits Collect calls for every temporary managed variable allocated
      since the given high-water mark that has not been claimed by an
      assignment (i.e. IsTemporary is still True).
      Call this immediately after compiling each statement. }
    procedure EmitAbandonedTempCleanup(HighWater: Int32);
    procedure EmitRaisedTempCleanup(HighWater: Int32);
    procedure EmitLeaveCleanup(Kind: EUnwindKind);
    procedure EmitTempCleanup(FirstVar: Int32);
    procedure CompileFinally(const Item: TUnwindInfo; Flags: TCompilerFlags);
    procedure EmitHandlerDone(const ExceptionVar: TXprVar);

    // docpos
    function CurrentDocPos(): TDocPos;

    // memory management
    procedure AddManagedType(Typ: XType);
    function NewLambdaType(Method: XType): XType;
    // `set of Elem`. Lo and Hi count for integers and chars, an enum has its
    // own. An Elem that is not declared yet is filled in by ResolveToFinalType.
    function SubrangeOf(Base: XType; Lo, Hi: Int64): XType;
    function NewSetType(Elem: XType; Lo, Hi: Int64; DocPos: TDocPos): XType;
    // The type of a parameter without one (`var Buffer`, in {$mode lape}): any
    // variable's address is passed. A record without fields, so that nothing
    // but @Buffer can be done with it.
    function UntypedVar(): XType;
    function IsUntyped(T: XType): Boolean;
    // The enum whose members `Name.Member` gives: Name is it, or a set of it
    function EnumOf(const Name: string): XType;
    procedure AddManagedNode(Node: XTree_Node);
    procedure RemoveManagedNode(Node: XTree_Node);

    // ------------------------------------------------------
    procedure NoteDeclared(Names: TStringToIntDict; const Key: string; AScope: SizeInt);
    function WhereDeclared(Names: TStringToIntDict; const Key: string): SizeInt;
    function TryGetLocalVar(Name: string): TXprVar;
    function FindNamed(const Key: string; out V: TXprVar): Boolean;
    function TryGetGlobalVar(Name: string): TXprVar;

    function GetVar(Name: string; Pos:TDocPos; PastTypes: Boolean = False): TXprVar;
    function TryGetVar(Name: string): TXprVar;
    function IsBlockScopedGlobal(Name: string): Boolean;

    function GetVarList(Name: string; ForCall: Boolean = False; HasSelf: Boolean = False; First: XType = nil; ArgCount: Int32 = 0): TXprVarList;
    function CanBeCalled(T: XType; HasSelf: Boolean; First: XType; ArgCount: Int32): Boolean;
    function GetTempVar(Typ: XType): TXprVar;

    // ------------------------------------------------------
    function GetType(Name: string; Pos: TDocPos): XType;
    function GetType(BaseType: EExpressBaseType; Pos: TDocPos): XType;
    function GetType(Name: string): XType;
    function GetNestedType(const LName: string): XType;
    function GetType(BaseType: EExpressBaseType): XType;

    // ------------------------------------------------------

    function AddClass(Name: string; Typ: XType): TVirtualMethodTable;
    function ClassRefOf(Typ: XType): XType;
    function NewInterfaceSlot(DocPos: TDocPos): Int32;
    procedure FinishClasses();
    procedure AddType(Name: string; Typ:XType; Manage:Boolean=False);
    function PrivateNamespaceOf(const UnitIdent: string): string;
    function StaticName(const TypeName, Name: string): string;
    function FindStatic(TypeName: string; const Name: string; T: XType = nil): string;

    function RegConst(Value: TXprVar): Int32; overload;
    function RegConst(constref Value: TConstant): TXprVar;
    function RegConst(Value: Boolean):  TXprVar; overload;
    function RegConst(Value: Int64):  TXprVar; overload;
    function RegConst(Value: Double): TXprVar; overload;
    function RegConst(Value: Pointer): TXprVar; overload;
    function RegConst(const Value: string): TXprVar;

    function ManageTempVar(var Value: TXprVar; DocPos: TDocPos): Int32;
    function RegVar(Name: string; var Value: TXprVar; DocPos: TDocPos; GlobalInLocal: Boolean = False): Int32; overload;
    function RegVar(Name: string; VarType: XType; DocPos: TDocPos; out Index: Int32): TXprVar; overload;
    function RegVar(Name: string; VarType: XType; DocPos: TDocPos): TXprVar; overload;

    function RegGlobalVar(Name: string; var Value: TXprVar; DocPos: TDocPos): Int32;
    function RegMethod(Name: string; var Value: TXprVar; DocPos: TDocPos): Int32;

    // value addition
    function AddVar(Value: Variant; Name: string; VarType:XType): TXprVar;
    function AddExternalVar(Addr: Pointer; Name: string; VarType:XType): TXprVar;
    function AddExternalFunc(Addr: TExternalProc; Name: string; const Params: array of XType; const PassBy: array of EPassBy; ResType: XType): TXprVar;
    function AddExternalFunc(Addr: TExternalFunc; Name: string; const Params: array of XType; const PassBy: array of EPassBy; ResType: XType): TXprVar; overload;
    function AddExternalMethod(Addr: TExternalProc; Name: string; SelfType: XType; const Params: array of XType; const PassBy: array of EPassBy; ResType: XType): TXprVar;
    function AddExternalMethod(Addr: TExternalFunc; Name: string; SelfType: XType; const Params: array of XType; const PassBy: array of EPassBy; ResType: XType): TXprVar;
    procedure ParseNativeDecls(const Source: string; const Bindings: array of TNativeBinding);

    // helper
    function IsManagedRecord(ARec: XType): Boolean;
    procedure EmitFinalizeVar(VarToFinalize: TXprVar; ForceGlobal:Boolean=False);
    procedure EmitCollect(VarToFinalize: TXprVar);
    procedure EmitDecref(VarToDecref: TXprVar);
    procedure EmitIncref(VarToIncref: TXprVar);
    procedure EmitStaticRefs(Arr: TXprVar; Inc: Boolean);
    function NewCallbackInfo(Sig: XType; ABI: Int32): Pointer{PXprCallbackTypeInfo};
    function EmitNativePointer(Func: TXprVar; TargetType: XType; DocPos: TDocPos): TXprVar;
    function NativePointerType(Routine: XType): XType;
    function EmitUpcastIfNeeded(VarToCast: TXprVar; TargetType: XType; DerefIfUpcast:Boolean): TXprVar;
    procedure VarToDefault(TargetVar: TXprVar);
    procedure EmitRangeCheck(ArrVar, IndexVar, ExceptionVar: TXprVar; DocPos: TDocPos);

    function GetManagedDeclarations(): TXprVarList;
    function GetGlobalManagedDeclarations(UnitID: Int32): TXprVarList;
    function GetClosureVariables(): TVarList;

    function GetConversionCost(FromType, ToType: XType): Int32;
    function GenerateIntrinsics(Name: string; Arguments: array of XType; SelfType: XType; CompileAs: string = ''): XTree_Node;
    function ResolveMethod(Name: string; Arguments: XTypeArray; SelfType, RetType: XType;
                           ExplicitTypeParams: XTypeArray; DocPos:TDocPos;
                           ArgNames: TStringArray = nil; SkipFreeGenerics: Boolean = False; ConcreteOnly: Boolean = False): TXprVar;
    function SpecializeType(SourceName, ConcreteTypeName: string;
                            ExplicitParams: XTypeArray; DocPos: TDocPos): XType;
    // Recursively substitute type params in a type structure, creating new objects.
    // Avoids mutating shared type references between specializations.
    function NamesTypeParam(T: XType; const Params: TStringArray): Boolean;
    function DependentTypes(const Decls: XNodeArray; const Params: TStringArray): XNodeArray;
    function SubstTypeParams(T: XType; const Params: TStringArray;
                             const Concretes: XTypeArray): XType;
    procedure ResolveToFinalType(var PseudoType: XType);
    procedure NoteMethod(Method: XType);
    procedure CompleteMethods();
    procedure TieType(T: XType; const Name: string; Before, Now: XType);
    procedure AssertType(T: XType; Docpos: TDocPos);

    // Extending exceptions
    function GetSourceText(const Document: string): string;
    function GetLineString(DocPos: TDocPos): string;
    function MakeError(Typ: EExceptionType; Msg: string; DocPos: TDocPos): ExpressError;
    function VisibleNames(): TStringArray;
    function VisibleTypeNames(): TStringArray;

    // Hints and warnings: reported once per position, compiling goes on
    procedure AddDiagnostic(Kind: EDiagnosticKind; Msg: string; DocPos: TDocPos);
    procedure Hint(Msg: string; DocPos: TDocPos);
    procedure Warning(Msg: string; DocPos: TDocPos);
    procedure NoteSpelling(const Name: string);
    function Spelled(const Key: string): string;
    procedure RaiseException(Msg:string);
    procedure RaiseException(Msg:string; DocPos: TDocPos);
    procedure RaiseExceptionFmt(Msg:string; Args: array of const; DocPos: TDocPos);
    procedure RaiseException(Typ:EExceptionType; Msg:string; DocPos: TDocPos);
    procedure RaiseExceptionFmt(Typ:EExceptionType; Msg:string; Args: array of const; DocPos: TDocPos);

    // ------------------------------------------------------
    procedure RegisterInternals;
    procedure AddUnitPath(const Source, Folder: string);
    procedure AddUnitPaths(const Folders: string; const DocPos: TDocPos);
    procedure ProcessDirective(const Directive: string); overload;
    procedure ProcessDirective(const Directive: string; const DocPos: TDocPos); overload;
    procedure PushSettingOverride(setting: TCompilerSettings);
    function PopSettingOverride(): TCompilerSettings;
    function CurrentSetting(Default: TCompilerSettings): TCompilerSettings;

    // --- with X,Y,Z do ------------------------------------
    function WriteOnlyType(const Name: string; Owner: XType): XType;
    function HasOwnDescendant(T: XType; Owner: XType; const Document: string): Boolean;
    function TryResolveWith(const Name: string; DocPos: TDocPos; out FieldNode: XTree_Node): Boolean;
    function TryResolveWithIndexed(const Name: string; const Indices: XTypeArray; DocPos: TDocPos; out FieldNode: XTree_Node): Boolean;

    // ------------------------------------------------------
    property StackPos: Int64 read GetStackPos;
    property CurrentNamespace: string read GetCurrentNamespace;
  end;


const
  NullVar:    TXprVar = (VarType:nil; Addr:0; MemPos:mpImm; Reference:False; IsGlobal:False; IsTemporary: False; NestingLevel: 0; NonWriteable:False; KnownValue:False; ConstValue:0; IsBorrowedRef:False; Boxed:False);
  NullResVar: TXprVar = (VarType:nil; Addr:0; MemPos:mpImm; Reference:False; IsGlobal:False; IsTemporary: False; NestingLevel: 0; NonWriteable:False; KnownValue:False; ConstValue:0; IsBorrowedRef:False; Boxed:False);

  GLOBAL_SCOPE = 0;

function OperatorFuncName(OP: EOperator): string;
// `operator +=` and its like, for the binary operator: Pascal's {$mode lape}
function AssignOperatorFuncName(OP: EOperator): string;

// `system::X`, a name of Express's own whatever else is called X: see SYSTEM_NS.
// PlainName is X, both of X and of system::X
function IsSystemName(const Name: string; out Bare: string): Boolean;
function IsSystemName(const Name: string): Boolean; overload;
function PlainName(const Name: string): string;

function Bind(const Name: string; Ptr: Pointer): TNativeBinding;
function BindOverload(const Name: string; Ptr: Pointer; const Params: array of XType): TNativeBinding;

function GetInstr(OP: EIntermediate; args: array of TXprVar): TInstruction;
function GetInstr(OP: EIntermediate): TInstruction;
function STORE_FAST(Left, Right: TXprVar; Heap: Boolean): TInstruction; {$ifdef xinline}inline;{$endif}

function External(v: PtrInt; Typ: XType = nil): TXprVar;
function Immediate(v: PtrInt; Typ: XType = nil): TXprVar;
function OpAddr(v: PtrInt; loc:EMemPos=mpHeap): TXprVar;

operator =  (L,R: TXprVar): Boolean;
operator <> (L,R: TXprVar): Boolean;
operator + (left: XNodeArray; Right: XNodeArray): XNodeArray;
procedure OpenNodes(var Arr: XNodeArray; At, Count: Int32);
operator + (left: XTypeArray; Right: XType): XTypeArray;

var
  // imports what ForUnit needs: see ImportPascalCompatModules
  OnNeedPascal: procedure(ctx: TCompilerContext; const ForUnit: string);

function EncodeVarIndex(Depth: Int32; Index: Int32): Int64; inline;
function DecodeVarIndex(Encoded: Int64): TEncodedVar; inline;
function InternLiteral(const Value: string): string;
function ExportedFile(const Path: string): string;
function BareName(const Key: string): string;
function TypeArgKey(T: XType): string;
function DistinctName(T: XType): string;
function KeyWithoutPath(const Key: string): string;

function ConstantOrdinal(const C: TConstant; out V: Int64): Boolean;

implementation

uses
  Math,LazFileUtils,
  xpr.Vartypes,
  xpr.FFI,
  xpr.libFFI,
  xpr.Cycles,
  xpr.Langdef,
  xpr.Tree,
  xpr.TypeIntrinsics,
  xpr.Utils,
  xpr.Parser,
  xpr.MagicIntrinsics,
  {IFDEF -> ??}
  xpr.PascalParser,
  xpr.PascalTokenizer
  {ENDIF?};

// ----------------------------------------------------------------------------
// Literal pool: every string-table literal is one shared FPC constant string
// (Ref = -1), so it is never counted or freed while scripts use it, and an
// element write copies it first. Each distinct literal is kept once for the
// life of the process; recompiling the same script adds nothing.
var
  LiteralPoolLock: TRTLCriticalSection;
  LiteralPoolMap: TStringToIntDict = nil;
  LiteralPool: array of Pointer;

function InternLiteral(const Value: string): string;
var
  Index: SizeInt;
  S: string;
begin
  Result := Value;
  if (Value = '') or not XprStrLayoutOK then Exit;

  EnterCriticalSection(LiteralPoolLock);
  try
    if LiteralPoolMap = nil then
      LiteralPoolMap := TStringToIntDict.Create(@HashStr);
    if not LiteralPoolMap.Get(Value, Index) then
    begin
      S := Value;
      UniqueString(S);
      Index := Length(LiteralPool);
      SetLength(LiteralPool, Index + 1);
      LiteralPool[Index] := Pointer(S);
      Pointer(S) := nil;                 // the pool owns that reference now
      XprStrSetRef(LiteralPool[Index], -1);
      LiteralPoolMap[Value] := Index;
    end;
    Result := '';
    Pointer(Result) := LiteralPool[Index]; // a constant: no count to take
  finally
    LeaveCriticalSection(LiteralPoolLock);
  end;
end;

procedure FreeLiteralPool();
var
  i: SizeInt;
  S: string;
begin
  for i := 0 to High(LiteralPool) do
  begin
    XprStrSetRef(LiteralPool[i], 1);
    Pointer(S) := LiteralPool[i];
    S := '';
  end;
  LiteralPool := nil;
  LiteralPoolMap.Free;
  LiteralPoolMap := nil;
end;

function EncodeVarIndex(Depth: Int32; Index: Int32): Int64; inline;
begin
  Result := (Int64(Depth) shl 32) or UInt32(Index);
end;

function DecodeVarIndex(Encoded: Int64): TEncodedVar; inline;
begin
  Result.Depth := Int32(Encoded shr 32);
  Result.Index := Int32(Encoded and $FFFFFFFF);
end;

function AssignOperatorFuncName(OP: EOperator): string;
begin
  Result := OperatorFuncName(OP);
  if Result <> '' then Result := '__ASGN' + Copy(Result, 2, Length(Result));
end;

function OperatorFuncName(OP: EOperator): string;
begin
  case OP of
    op_ADD:  Result := '__ADD__';
    op_SUB:  Result := '__SUB__';
    op_MUL:  Result := '__MUL__';
    op_DIV:  Result := '__DIV__';   // `/`: see DIV_OPERATOR
    op_MOD:  Result := '__MOD__';
    op_POW:  Result := '__POW__';
    op_EQ:   Result := '__EQ__';
    op_NEQ:  Result := '__NEQ__';
    op_LT:   Result := '__LT__';
    op_GT:   Result := '__GT__';
    op_LTE:  Result := '__LTE__';
    op_GTE:  Result := '__GTE__';
    op_AND:  Result := '__AND__';
    op_OR:   Result := '__OR__';
    op_BND:  Result := '__BND__';
    op_BOR:  Result := '__BOR__';
    op_INV:  Result := '__INV__';
    op_NOT:  Result := '__NOT__';
    op_XOR:  Result := '__XOR__';
    op_SHL:  Result := '__SHL__';
    op_SHR:  Result := '__SHR__';
    op_SAR:  Result := '__SAR__';
    op_IN :  Result := '__IN__';
    op_Asgn: Result := '__ASGN__';
    else     Result := '';
  end;
end;

destructor TMiniContext.Destroy;
var i: Int32;
begin
  // Scope 0 (global) is shared with the context - never free it here
  for i := 1 to High(Vars) do
    Vars[i].Free;
  for i := 1 to High(Types) do
    Types[i].Free;
  inherited;
end;

// The exported file that a source is in, or that is imported itself. '': it is
// a source file.
function ExportedFile(const Path: string): string;
var i: Int32;
begin
  if LowerCase(ExtractFileExt(Path)) = '.xpu' then Exit(Path);
  i := Pos('.xpu:', LowerCase(Path));
  if i = 0 then Exit('');
  Result := Copy(Path, 1, i + Length('.xpu') - 1);
end;

// What the key of an import has besides the path as it is spelled there: the
// namespace and alias. (Of a used unit, all of it.)
function KeyWithoutPath(const Key: string): string;
var i: Int32;
begin
  if Key.StartsWith('#uses:') then Exit(Key);
  i := Length(Key);
  while (i > 0) and not (Key[i] in ['/', '\']) do Dec(i);
  Result := Copy(Key, Pos(':', Key, i + 1), Length(Key));
end;

const
  LAPE_STR = '__lapestr__'; // see TTypeIntrinsics.GenerateLapeStr
  UNIT_EXTENSIONS: array[0..2] of string = ('.xpr', '.pas', '.pp');

(*
  Tries to find a unit file on disk using a prioritized search path.
  Returns the canonical, absolute path if found, or an empty string otherwise.
*)
function ResolveUnitPath(const UnitPath: string; const ImportingFileDir: string;
                         const LibraryPaths: XStringList): string;
var
  TestPath: string;
  i: Int32;
begin
  // Check if the path is already absolute.
  if FilenameIsAbsolute(UnitPath) then
  begin
    if FileExists(UnitPath) then
      Exit(ExpandFileName(UnitPath));
    Exit('');
  end;

  // Check relative to the directory of the file that is importing it.
  TestPath := CreateAbsoluteSearchPath(UnitPath, ImportingFileDir);
  if FileExists(TestPath) then
    Exit(ExpandFileName(TestPath));

  // Check in each of the registered library search paths.
  for i := 0 to LibraryPaths.High do
  begin
    TestPath := CreateAbsoluteSearchPath(UnitPath, LibraryPaths.Data[i]);
    if FileExists(TestPath) then
      Exit(ExpandFileName(TestPath));
  end;

  // Check relative to the current working directory.
  TestPath := CreateAbsoluteSearchPath(UnitPath, GetCurrentDir());
  if FileExists(TestPath) then
    Exit(ExpandFileName(TestPath));

  // Err Not found
  Result := '';
end;


(*~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~*)

function TCompilerContext.IncludeSearchPaths(): TStringArray;
var
  i: Int32;
begin
  Result := nil;
  SetLength(Result, LibrarySearchPaths.Size);
  for i := 0 to LibrarySearchPaths.High do
    Result[i] := LibrarySearchPaths.Data[i];
end;

constructor TCompilerContext.Create(FileContents: string='');
begin
  Self.MainFileContents := FileContents;

  Intermediate.Init();
  Constants.Init([]);
  Variables.Init([]);
  PatchPositions.Init([]);
  LibrarySearchPaths.Init([]);
  FSettingOverride.Init([]);
  LoopScopeStack.Init([]);
  UnwindStack.Init([]);
  HandlerExceptionVars.Init([]);
  InterfaceNames.Init([]);
  UnitFinalizers := nil;
  WithStack.Init([]);
  DelayedNodes :=[];
  SpareNodes := nil;
  SpareFrom := 0;
  SpareTo := -1;

  ManagedNodes := nil;
  ManagedNodeCount := 0;
  NameSpelling := TNameSpelling.Create(@HashStr);
  ManagedTypes := TTypeMemManagement.Create(@HashPointer);

  DeclaredVars  := TStringToIntDict.Create(@HashStr);
  DeclaredTypes := TStringToIntDict.Create(@HashStr);

  Self.TypeIntrinsics := TTypeIntrinsics.Create(Self, NoDocPos);
  Self.GenericMap     := TGenericMethods.Create(@HashStr);
  Self.NotIntrinsic   := TStringToIntDict.Create(@HashStr);
  Self.GenericTypeMap := TGenericMethods.Create(@HashStr);
  Self.OlderTemplates := TGenericMethods.Create(@HashStr);

  FNamespaceStack.Init([]);
  FCompilingStack.Init([]);
  FCurrentMethodStack.Init([]);

  FUnitASTCache   := TCompiledFile.Create(@HashStr);
  FUnitDelayedDone := TCompiledFile.Create(@HashStr);
  UnitIDs := TStringToIntDict.Create(@HashStr);
  FirstOwnVar := High(Int32);
  TypeUnits   := TStringToIntDict.Create(@HashStr);
  OlderTypes  := TStringToObject.Create(@HashStr);
  SystemTypes := TStringToObject.Create(@HashStr);
  GenericTypeUnits := TStringToIntDict.Create(@HashStr);
  ClassUIDs   := TStringToIntDict.Create(@HashStr);

  NameScopeDepth := 0;
  DetachedCompile := 0;
  Scope := -1;
  IncScope();

  // the program itself: its top-level code is the first section
  Units    := nil;
  Sections := nil;
  FOpenSections := nil;
  CurrentUnit := 0;
  CurrentSection := -1;
  FClosedCode := 0;
  FEmptySectionPos := NoDocPos;
  SetLength(Units, 1);
  OpenSection(skInit, NewUnit('__main__'));
  SystemDecl := True;
  Self.RegisterInternals;
  SystemDecl := False;
end;

destructor TCompilerContext.Destroy;
var
  i, j: Int32;
  node: XTree_Node;
begin
  DecScope();
  GenericMap.Free;
  NotIntrinsic.Free;
  NameSpelling.Free;
  GenericTypeMap.Free;
  OlderTemplates.Free;
  TypeIntrinsics.Free;
  StringConstMap.Free; // the current unit's, whose own is nil
  DropUnits();
  DeclaredVars.Free;
  DeclaredTypes.Free;
  FUnitASTCache.Free;
  FUnitDelayedDone.Free;
  UnitIDs.Free;
  TypeUnits.Free;
  OlderTypes.Free;
  SystemTypes.Free;
  GenericTypeUnits.Free;
  ClassUIDs.Free;

  for i := 0 to Intermediate.ClassVMTs.High do
    Intermediate.ClassVMTs.Data[i].Free;
  Intermediate.CycleHeap.Free;

  for i := 0 to ManagedTypes.RealSize - 1 do
    for j := 0 to High(ManagedTypes.Items[i]) do
    begin
      ManagedTypes.Items[i][j].val.Free;
    end;
  ManagedTypes.Free;

  DelayedNodes :=[];
  SpareNodes := nil;
  SpareFrom := 0;
  SpareTo := -1;

  // from the end: a node that frees others takes them off the list itself
  while ManagedNodeCount > 0 do
  begin
    Dec(ManagedNodeCount);
    node := ManagedNodes[ManagedNodeCount];
    node.FContext := nil;  // off the list already
    node.Free;
  end;
  ManagedNodes := nil;
end;

procedure TCompilerContext.PushNameScope();
begin
  Inc(NameScopeDepth);
  if NameScopeDepth >= Length(NameScopeStack) then
    SetLength(NameScopeStack, NameScopeDepth + 16);
  NameScopeStack[NameScopeDepth].Init([]);
end;

procedure TCompilerContext.PopNameScope();
var
  i, j: Int32;
  Track: TNameScopeTrack;
  declList: XIntList;
  Decoded: TEncodedVar;
begin
  if NameScopeDepth <= 0 then Exit;

  for i := 0 to NameScopeStack[NameScopeDepth].High do
  begin
    Track := NameScopeStack[NameScopeDepth].Data[i];
    if VarDecl[Track.VarScope].Get(Track.Name, declList) then
    begin
      for j := 0 to declList.High do
      begin
        Decoded := DecodeVarIndex(declList.Data[j]);
        if Decoded.Depth = NameScopeDepth then
        begin
          declList.Data[j] := EncodeVarIndex(MaxInt, Decoded.Index);
        end;
      end;
      VarDecl[Track.VarScope][Track.Name] := declList;
    end;
  end;

  NameScopeStack[NameScopeDepth].Init([]);
  Dec(NameScopeDepth);
end;

// Takes a variable just registered out of sight, and brings it back
procedure TCompilerContext.SetVarSight(const Name: string; Index: Int32; InSight: Boolean);
var
  List: ^XIntList;
  LName: string;

  procedure SetDepth();
  var k, Depth: Int32;
  begin
    if List = nil then Exit;
    if InSight then Depth := NameScopeDepth else Depth := MaxInt;
    for k := 0 to List^.High do
      if DecodeVarIndex(List^.Data[k]).Index = Index then
        List^.Data[k] := EncodeVarIndex(Depth, Index);
  end;

begin
  LName := XprCase(Name);
  List := Self.VarDecl[Scope].GetRef(LName);
  SetDepth();
  if PrivateNamespace <> '' then
  begin
    List := Self.VarDecl[Scope].GetRef(XprCase(PrivateNamespace) + LName);
    SetDepth();
  end;
  if CurrentNamespace <> '' then
  begin
    List := Self.VarDecl[Scope].GetRef(XprCase(CurrentNamespace) + LName);
    SetDepth();
  end;
end;

procedure TCompilerContext.TrackNameScope(AVarScope: Int32; const AName: string);
var
  Track: TNameScopeTrack;
begin
  if NameScopeDepth > 0 then
  begin
    Track.VarScope := AVarScope;
    Track.Name := AName;
    NameScopeStack[NameScopeDepth].Add(Track);
  end;
end;

procedure TCompilerContext.PushLoopScope();
var Unwind: TUnwindInfo;
begin
  Unwind.Kind := ukLoop;
  Unwind.FinallyBody := nil;
  Unwind.FirstVar := TempHighWater();
  Unwind.WithDepth := WithStack.Size;
  UnwindStack.Add(Unwind);

  LoopScopeStack.Add(NameScopeDepth);
  Inc(FSettings.LoopDepth);
end;

procedure TCompilerContext.PopLoopScope();
begin
  LoopScopeStack.Pop();
  Dec(FSettings.LoopDepth);

  UnwindStack.Pop();
end;

(*
  The prefix a global declared now gets: the current namespace, or in a unit's
  private sections the unit's private namespace. A routine stays public there
  when the unit's interface declared its header. While the interface is
  compiled, its names are noted for that.
*)
function TCompilerContext.DeclNamespace(const Name: string; IsRoutine: Boolean): string;
var
  i: Int32;
  Key: string;
begin
  Key := XprCase(CurrentNamespace + Name);
  if RecordInterface then
    InterfaceNames.Add(Key);

  if (PrivateNamespace = '') or not DeclarePrivate then
    Exit(CurrentNamespace);

  // !TRec.Make: a static method (or record constructor) is as public as its
  // type, whose header in the interface declared it
  if IsRoutine and (Name <> '') and (Name[1] = '!') then
    Exit(CurrentNamespace);

  if IsRoutine then
    for i := 0 to InterfaceNames.High do
      if InterfaceNames.Data[i] = Key then
        Exit(CurrentNamespace);

  Result := PrivateNamespace;
end;

function TCompilerContext.GetCurrentNamespace: string;
begin
  if FNamespaceStack.High >= 0 then
    Result := FNamespaceStack.Data[FNamespaceStack.High]
  else
    Result := '';
end;

procedure TCompilerContext.PushCurrentMethod(Method: XType);
var Unwind: TUnwindInfo;
begin
  Unwind.Kind := ukFunction;
  Unwind.FinallyBody := nil;
  Unwind.FirstVar := TempHighWater();
  Unwind.WithDepth := WithStack.Size;
  Self.UnwindStack.Add(Unwind);

  Self.FCurrentMethodStack.Add(Method);
end;

function TCompilerContext.PopCurrentMethod(): XType;
begin
  Result := Self.FCurrentMethodStack.Pop();
  UnwindStack.Pop();
end;

(*
  True inside a method (or a lambda in one) whose self is T, or with
  Descendants also a class derived from T: who may use T's private and
  protected fields.
*)
function TCompilerContext.InMethodOf(T: XType; Descendants: Boolean): Boolean;
var
  i: Int32;
  M: XType_Method;
  S: XType;
begin
  Result := False;
  for i := FCurrentMethodStack.High downto 0 do
  begin
    if not (FCurrentMethodStack.Data[i] is XType_Method) then Continue;
    M := XType_Method(FCurrentMethodStack.Data[i]);
    if not (M.ClassMethod or M.TypeMethod) or (Length(M.Params) = 0) then Continue;
    S := M.Params[0];
    while S <> nil do
    begin
      if (S = T) or S.Equals(T) then Exit(True);
      if Descendants and (S is XType_Class) then
        S := XType_Class(S).Parent
      else
        S := nil;
    end;
  end;
end;

function TCompilerContext.GetCurrentMethod: XType;
begin
  if Self.FCurrentMethodStack.High >= 0 then
    Result := Self.FCurrentMethodStack.Data[Self.FCurrentMethodStack.High]
  else
    Result := nil;
end;


// This is the new, simplified import logic.
(*
  The namespaces of the units the current namespace `uses`, the last used
  first: where a name that is not found as such is looked up next.
*)
function TCompilerContext.UsedNamespaces(): TStringArray;
var
  i: Int32;
  Owner: string;

  function Has(const List: TStringArray; const NS: string): Boolean;
  var k: Int32;
  begin
    for k := 0 to High(List) do
      if List[k] = NS then Exit(True);
    Result := False;
  end;

begin
  Owner := CurrentNamespace;
  // the same as last time: unchanged while no `uses` was added
  if (FUsedNSCount = Length(UsesOwner) + 1) and (FUsedNSOwner = Owner) and
     (FUsedNSGeneric = GenericNS) and (FUsedNSUnit = CurrentUnit) then
    Exit(FUsedNS);

  // the unit's own `uses` before those of others in the same namespace
  Result := nil;
  for i := High(UsesOwner) downto 0 do
    if (UsesOwner[i] = Owner) and (UsesBy[i] = CurrentUnit) then
      Insert(UsesNS[i], Result, Length(Result));
  for i := High(UsesOwner) downto 0 do
    if (UsesOwner[i] = Owner) and (UsesBy[i] <> CurrentUnit) and not Has(Result, UsesNS[i]) then
      Insert(UsesNS[i], Result, Length(Result));
  // a generic's body also sees the unit it was declared in, and what that unit uses
  if (GenericNS <> '') and (GenericNS <> Owner) then
  begin
    Insert(GenericNS, Result, Length(Result));
    for i := High(UsesOwner) downto 0 do
      if UsesOwner[i] = GenericNS then
        Insert(UsesNS[i], Result, Length(Result));
  end;

  FUsedNSOwner   := Owner;
  FUsedNSGeneric := GenericNS;
  FUsedNSUnit    := CurrentUnit;
  FUsedNSCount   := Length(UsesOwner) + 1;
  FUsedNS        := Result;
  SetLength(FUsedNSLower, Length(Result));
  for i := 0 to High(Result) do
    FUsedNSLower[i] := XprCase(Result[i]);
end;

// ----------------------------------------------------------------------------
// Units and sections of code (see xpr.linker)

function TCompilerContext.NewUnit(const Name: string): Int32;
begin
  Result := Length(Units);
  SetLength(Units, Result + 1);
  Units[Result].Name      := Name;
  Units[Result].FrameTop  := UnitAddr(Result, 0);
  Units[Result].StringMap := TStringToIntDict.Create(@HashStr);
  Units[Result].Constants.Init([]);
  Units[Result].ReleaseSection := -1;
  Units[Result].IfaceImports   := -1;
  Units[Result].RestSection    := -1;
end;

// The unit being compiled imports this one. Plain: its names are there without
// the alias too. ForItself: but not for who imports the unit being compiled
procedure TCompilerContext.NoteUses(UnitID: Int32; const Alias: string; Plain: Boolean; ForItself: Boolean);

  procedure Link(const By: string);
  var i: Int32;
  begin
    with Units[CurrentUnit] do
    begin
      for i := 0 to High(Links) do
        if (Links[i].UnitID = UnitID) and (Links[i].Alias = By) then
        begin
          if not ForItself then Links[i].ForItself := False;
          FReachOf := 0;
          Exit;
        end;
      SetLength(Links, Length(Links) + 1);
      Links[High(Links)].Alias  := By;
      Links[High(Links)].UnitID := UnitID;
      Links[High(Links)].ForItself := ForItself;
    end;
    FReachOf := 0;
  end;

var i: Int32;
begin
  Link(Alias);
  // (names with a namespace in front are not in the way of others)
  if Plain then Link('');
  for i := 0 to High(Units[CurrentUnit].UsesUnits) do
    if Units[CurrentUnit].UsesUnits[i] = UnitID then Exit;
  Insert(UnitID, Units[CurrentUnit].UsesUnits, Length(Units[CurrentUnit].UsesUnits));
  FSightOf := 0;
end;

// Called when the host's names and the system library are in: they are in
// sight everywhere, what is declared from here on is not.
procedure TCompilerContext.StartProgram();
begin
  FirstOwnVar  := Variables.Size;
  PreludeUnits := High(Units);
  PreludeDeclared := DeclaredCount;
end;

// The address of the host's X for '!host::X', nil for a name of another library
function TCompilerContext.HostNative(const Name: string; DocPos: TDocPos): Pointer;
begin
  Result := nil;
  if Pos(HOST_LIBRARY + '::', Name) <> 1 then Exit;
  if not HostNatives.Get(Copy(Name, Length(HOST_LIBRARY) + 3, Length(Name)), Result) then
    RaiseExceptionFmt('The host has no native `%s`', [Copy(Name, Length(HOST_LIBRARY) + 3, Length(Name))], DocPos);
end;

// `X:abi:consts` of HOST_FFI_LIBRARY: the address of the host's X, the calling
// convention by its number, and a 1 for each parameter that is const, else 0
function TCompilerContext.HostImport(const Name: string; DocPos: TDocPos; out ABI: Int32; out Consts: string): Pointer;
var Parts: TStringArray;
begin
  Parts := Name.Split([':']);
  SetLength(Parts, 3);
  ABI    := StrToIntDef(Parts[1], 0);
  Consts := Parts[2];
  Result := HostNative(HOST_LIBRARY + '::' + Parts[0], DocPos);
end;

// Does nothing unless a unit is compiled to be written to a file, or for what
// is there before the program (a file refers to that too).
procedure TCompilerContext.NoteDecl(const Key: string; Index: Int32; Typ: XType);
begin
  if (not RecordUnits) and (FirstOwnVar <> High(Int32)) then Exit;
  if DeclaredCount = Length(Declared) then
    SetLength(Declared, DeclaredCount * 2 + 256);
  Declared[DeclaredCount].Key       := Key;
  Declared[DeclaredCount].Index     := Index;
  Declared[DeclaredCount].Typ       := Typ;
  Declared[DeclaredCount].UnitID    := CurrentUnit;
  Declared[DeclaredCount].Generated := Generating > 0;
  Declared[DeclaredCount].Owner     := 0;
  if Generating > 0 then Declared[DeclaredCount].Owner := GeneratingFor;
  Inc(DeclaredCount);
end;

// A generic is declared now, in the current unit
procedure TCompilerContext.NoteTemplate(Node: XTree_Node);
var i: Int32;
begin
  for i := High(Templates) downto 0 do
    if Templates[i].Node = Node then
    begin
      Templates[i].UnitID := CurrentUnit;
      Exit;
    end;
  if RecordUnits then
  begin
    // from a parser that kept no tokens: the unit cannot be written
    i := Length(Templates);
    SetLength(Templates, i + 1);
    Templates[i].Node   := Node;
    Templates[i].UnitID := CurrentUnit;
    Templates[i].Tokens := nil;
  end;
end;

procedure TCompilerContext.NoteNativeImport(Import: Pointer; const Lib, Sym: string; Typ: XType);
var n: Int32;

  // freed with the import
  function Keep(const Text: string): PAnsiChar;
  begin
    Result := AllocMem(Length(Text) + 1);
    if Text <> '' then Move(Text[1], Result^, Length(Text));
    Intermediate.AddNativeImport(Result);
  end;

begin
  PXprNativeImport(Import)^.Lib := Keep(Lib);
  PXprNativeImport(Import)^.Sym := Keep(Sym);
  if not RecordUnits then Exit;
  n := Length(NativeCalls);
  SetLength(NativeCalls, n + 1);
  NativeCalls[n].Import := Import;
  NativeCalls[n].Lib    := Lib;
  NativeCalls[n].Sym    := Sym;
  NativeCalls[n].Typ    := Typ;
end;

function TCompilerContext.MakeClassUID(const Name: string): string;
var n: SizeInt;
begin
  Result := Name;
  if ExportsUnit and (CurrentUnit > 1) and (Generating = 0) then
    // (there is no path in what is exported)
    Result += '@' + Units[CurrentUnit].Key
  // (the program's own are never in a file: no need to say whose they are)
  else if (CurrentUnit > 1) and (Generating = 0) then
    Result += '@' + IntToStr(HashText(Units[CurrentUnit].Name + '|' + KeyWithoutPath(Units[CurrentUnit].Key)) and $FFFFFFFF);
  n := ClassUIDs.GetDef(Result, 0) + 1;
  ClassUIDs[Result] := n;
  if n > 1 then Result += '#' + IntToStr(n);
end;

// The unit a name declared now belongs to, 0 if all may see it
function TCompilerContext.DeclaringUnit(): Int32;
begin
  if (FirstOwnVar = High(Int32)) or (Generating > 0) then
    Result := 0
  else
    Result := CurrentUnit;
end;

// Who may see what a generic makes of Args. TList<Int> is one type for all. Of
// a class TItem it is one for those that see that TItem: another file can have
// a TItem of its own, or a second copy of the same unit.
function TCompilerContext.UnitOfTypeArgs(const Args: XTypeArray): Int32;

  procedure Look(T: XType; Depth: Int32);
  var i: Int32;
  begin
    if (T = nil) or (Depth > 4) then Exit;
    if T is XType_Class then
      Result := Max(Result, T.DeclUnit)
    else if T is XType_Record then
      for i := 0 to XType_Record(T).FieldTypes.High do
        Look(XType_Record(T).FieldTypes.Data[i], Depth + 1)
    else if T is XType_Pointer then
      Look(XType_Pointer(T).ItemType, Depth + 1)
    else if (T.BaseType = xtUnknown) and (T.Name <> '') then
      if GetType(T.Name) <> nil then
        Look(GetType(T.Name), Depth + 1)
      else
        Result := Max(Result, CurrentUnit); // declared further down
  end;

var i: Int32;
begin
  Result := 0;
  if FirstOwnVar = High(Int32) then Exit;
  for i := 0 to High(Args) do Look(Args[i], 0);
  if (Result > 1) and (Result <= PreludeUnits) then Result := 0;
end;

// Whether the unit being compiled imports this one, directly or through
// another. The program itself (1) has imported them all.
function TCompilerContext.UnitInSight(UnitID: Int32): Boolean;

  procedure Mark(U: Int32);
  var i: Int32;
  begin
    if FSight[U] then Exit;
    FSight[U] := True;
    for i := 0 to High(Units[U].UsesUnits) do
      Mark(Units[U].UsesUnits[i]);
  end;

begin
  if (UnitID < 1) or (UnitID = CurrentUnit) or (CurrentUnit <= 1) then Exit(True);
  if FSightOf <> CurrentUnit then
  begin
    FSight := nil;
    SetLength(FSight, Length(Units));
    Mark(CurrentUnit);
    FSightOf := CurrentUnit;
  end;
  Result := (UnitID <= High(FSight)) and FSight[UnitID];
end;

// The unit whose code it is that is being compiled: CurrentUnit, unless that is
// where the bodies of an import are compiled from (DelayedImportUnit).
// Afterwards a host asks for names of the program (1).
function TCompilerContext.AskingUnit(): Int32;
begin
  if (DelayedUnit <> 0) and (CurrentUnit = DelayedFrom) then
    Result := DelayedUnit
  else
    Result := Max(CurrentUnit, 1);
end;

// UnitID, and what it imports `as *`. Itself: it is that unit that asks
procedure TCompilerContext.MarkReach(UnitID: Int32; var Reach: TUnitSet; Itself: Boolean);
var i: Int32;
begin
  if Length(Reach) < Length(Units) then SetLength(Reach, Length(Units));
  if Reach[UnitID] and not Itself then Exit;
  Reach[UnitID] := True;
  for i := 0 to High(Units[UnitID].Links) do
    if (Units[UnitID].Links[i].Alias = '') and (Itself or not Units[UnitID].Links[i].ForItself) then
      MarkReach(Units[UnitID].Links[i].UnitID, Reach);
end;

// Whether the plain names of this unit are those of the unit being compiled:
// it imports it `as *`, directly or through others that do. Those of an import
// `as M` are not, they are written M::Name (SplitAlias). A generic also has
// the names of the unit it was declared in.
function TCompilerContext.UnitInReach(UnitID: Int32): Boolean;
begin
  if (UnitID < 1) or (UnitID = AskingUnit()) then Exit(True);
  if (FReachOf <> AskingUnit()) or (FReachGeneric <> GenericUnit) then
  begin
    FReach := nil;
    MarkReach(AskingUnit(), FReach, True);
    if GenericUnit > 0 then MarkReach(GenericUnit, FReach, True);
    FReachOf      := AskingUnit();
    FReachGeneric := GenericUnit;
  end;
  Result := (UnitID <= High(FReach)) and FReach[UnitID];
end;

// `m::name`, or `!m::type.name` of a static routine: the name without the m::,
// and the units that have it by that name here. A file is one unit, whatever
// it is imported as, so its names are declared without a namespace.
function TCompilerContext.SplitAlias(const Key: string; out Bare: string; out Named: TUnitSet): Boolean;
var
  Seen, From, Next: TUnitSet;
  Alias: string;
  p, First, i, U: Int32;
  Found: Boolean;

  // the imports by that name in From
  function Follow(): Boolean;
  var U, i: Int32;
  begin
    Result := False;
    for U := 1 to High(From) do
      if From[U] then
        for i := 0 to High(Units[U].Links) do
          if Units[U].Links[i].Alias = Alias then
          begin
            MarkReach(Units[U].Links[i].UnitID, Named);
            Result := True;
          end;
  end;

begin
  Result := False;
  Named  := nil;
  Bare   := Key;
  First  := 1;
  if (Key <> '') and (Key[1] = '!') then First := 2;
  p := Pos('::', Key, First);
  if p <= First then Exit;

  From := nil;
  Seen := nil;
  MarkReach(AskingUnit(), From, True);
  if GenericUnit > 0 then MarkReach(GenericUnit, From, True);
  while p > 0 do
  begin
    Alias := Copy(Bare, First, p - First);
    Bare  := Copy(Bare, 1, First - 1) + Copy(Bare, p + 2, Length(Bare));
    Named := nil;
    Found := Follow();
    // else a name that a file it imports has given to one of its own
    while not Found do
    begin
      if Length(Seen) < Length(Units) then SetLength(Seen, Length(Units));
      Next := nil;
      for U := 1 to High(From) do
        if From[U] and not Seen[U] then
        begin
          Seen[U] := True;
          for i := 0 to High(Units[U].UsesUnits) do
            if not Seen[Units[U].UsesUnits[i]] then
              MarkReach(Units[U].UsesUnits[i], Next);
        end;
      if Next = nil then Exit;
      From  := Next;
      Found := Follow();
    end;
    From := Named;
    Seen := nil;
    p := Pos('::', Bare, First);
  end;
  Result := True;
end;

procedure TCompilerContext.NoteVarUnit(Index, UnitID: Int32);
begin
  if UnitID = 0 then Exit;
  if Index > High(VarUnits) then SetLength(VarUnits, Index * 2 + 64);
  VarUnits[Index] := UnitID;
end;

function TCompilerContext.VarUnit(Index: Int32): Int32;
begin
  if Index <= High(VarUnits) then Result := VarUnits[Index] else Result := 0;
end;

// By index in Variables: is it declared by one of these units?
function TCompilerContext.VarOfUnits(Index: Int32; const Named: TUnitSet): Boolean;
var U: Int32;
begin
  if (Index <= High(NestedVars)) and (NestedVars[Index] <> 0) then Exit(False);
  U := VarUnit(Index);
  Result := (U >= 1) and (U <= High(Named)) and Named[U];
end;

// Is it one of the functions that are compiled now, one in the other?
function TCompilerContext.InFunction(Number: Int32): Boolean;
var i: Int32;
begin
  for i := High(FunctionChain) downto 0 do
    if FunctionChain[i] = Number then Exit(True);
  Result := False;
end;

procedure TCompilerContext.NoteNested(Index: Int32);
begin
  if Length(FunctionChain) = 0 then Exit;
  if Index > High(NestedVars) then SetLength(NestedVars, Index * 2 + 64);
  NestedVars[Index] := FunctionChain[High(FunctionChain)];
end;

// By index in Variables
function TCompilerContext.VarInSight(Index: Int32): Boolean;
begin
  if (Index <= High(NestedVars)) and (NestedVars[Index] <> 0) and not InFunction(NestedVars[Index]) then
    Exit(False);
  Result := (CurrentUnit <= 1) or (Index < FirstOwnVar) or
            not (Variables.Data[Index].MemPos in [mpLocal, mpGlobal]) or
            ((Index <= High(GeneratedVars)) and GeneratedVars[Index]) or
            UnitInSight(UnitOfAddr(Variables.Data[Index].Addr));
  // the methods of a type go with it, however it got here
  if Result and not UnitInReach(VarUnit(Index)) then
    Result := (Variables.Data[Index].VarType is XType_Method) and
              (XType_Method(Variables.Data[Index].VarType).TypeMethod or
               XType_Method(Variables.Data[Index].VarType).ClassMethod);
end;

// A method is declared by its bare name as well. As a value (`ThreadSpawn(Start)`)
// that name means a routine or a variable first, in whatever order they were
// declared, except in the methods of the class.
function TCompilerContext.IsMethodAside(Index: Int32): Boolean;
var T: XType;
begin
  T := Variables.Data[Index].VarType;
  Result := (T is XType_Method) and (XType_Method(T).ClassMethod or XType_Method(T).TypeMethod) and
            ((Length(XType_Method(T).Params) = 0) or not InMethodOf(XType_Method(T).Params[0], True));
end;

// By key in TypeDecl[GLOBAL_SCOPE]
function TCompilerContext.TypeInSight(const Key: string): Boolean;
begin
  Result := UnitInReach(TypeUnits.GetDef(Key, 0));
end;

// Two units that do not see each other can have a type of one name: TypeDecl
// has the newest, and OlderTypes the other units' by their number (0: Express's
// own, or the host's).
procedure TCompilerContext.SetGlobalType(const Key: string; Typ: XType; Owner: Int32);
var
  Older: XType;
  Known: SizeInt;
begin
  Older := TypeDecl[GLOBAL_SCOPE].GetDef(Key, nil);
  if Older <> nil then
  begin
    Known := TypeUnits.GetDef(Key, 0);
    if Known <> Owner then
      OlderTypes[Key + '@' + IntToStr(Known)] := Older;
  end;
  TypeDecl[GLOBAL_SCOPE][Key] := Typ;
  TypeUnits[Key] := Owner;
  if (Typ <> nil) and (Typ.DeclUnit = 0) then
    if Owner = 0 then Typ.DeclUnit := -1 else Typ.DeclUnit := Owner;
end;

function TCompilerContext.TypeOfUnit(const Key: string; UnitID: Int32): XType;
begin
  if (TypeUnits.GetDef(Key, 0) = 0) or (TypeUnits.GetDef(Key, 0) = UnitID) then
    Result := TypeDecl[GLOBAL_SCOPE].GetDef(Key, nil)
  else
    Result := OlderTypes.GetDef(Key + '@' + IntToStr(UnitID), nil);
end;

// The newest that is in sight, or nil
function TCompilerContext.GetGlobalType(const Key: string): XType;
var i: Int32;
begin
  Result := TypeDecl[GLOBAL_SCOPE].GetDef(Key, nil);
  if (Result = nil) or TypeInSight(Key) then Exit;
  Result := OlderTypes.GetDef(Key + '@' + IntToStr(AskingUnit()), nil);
  if Result <> nil then Exit;
  for i := High(Units) downto 0 do
    if UnitInReach(i) then
    begin
      Result := OlderTypes.GetDef(Key + '@' + IntToStr(i), nil);
      if Result <> nil then Exit;
    end;
  Result := nil;
end;

// The newest that one of these units has, or nil
function TCompilerContext.GetTypeOfUnits(const Key: string; const Named: TUnitSet): XType;
var i: Int32;
begin
  Result := nil;
  if TypeDecl[GLOBAL_SCOPE].GetDef(Key, nil) = nil then Exit;
  for i := High(Named) downto 1 do
    if Named[i] and ((TypeUnits.GetDef(Key, 0) = i) or OlderTypes.Contains(Key + '@' + IntToStr(i))) then
    begin
      Result := TypeOfUnit(Key, i);
      if Result <> nil then Exit;
    end;
end;

// A generic type goes by its bare name, so two files that import one unit
// `as *` have two of that name: as in SetGlobalType, GenericTypeMap has the
// newest, and OlderTemplates the other units'.
procedure TCompilerContext.SetGenericType(const Name: string; Template: XTree_Node);
var
  Key: string;
  Older: XTree_Node;
begin
  Key := XprCase(Name);
  if GenericTypeMap.Get(Key, Older) then
    OlderTemplates[Key + '@' + IntToStr(GenericTypeUnits.GetDef(Key, 0))] := Older;
  GenericTypeMap[Key]   := Template;
  GenericTypeUnits[Key] := DeclaringUnit();
end;

// The newest that is in sight, or nil
function TCompilerContext.GetGenericType(const Name: string): XTree_Node;
var
  Key: string;
  i: Int32;
begin
  Key := XprCase(Name);
  if not GenericTypeMap.Get(Key, Result) then Exit(nil);
  if UnitInSight(GenericTypeUnits.GetDef(Key, 0)) then Exit;
  for i := High(Units) downto 0 do
    if UnitInSight(i) and OlderTemplates.Get(Key + '@' + IntToStr(i), Result) then Exit;
  Result := nil;
end;

(*
  When `Name` is not found but a unit that this one does not import declares
  it, says which: the importer's names are not in sight.
*)
function TCompilerContext.UnseenNote(const Name: string): string;
var
  List: XIntList;
  Key: string;
  k, Owner: Int32;
  Named: TUnitSet;
  Template: XTree_Node;
begin
  Result := '';
  Key   := XprCase(Name);
  Owner := 0;
  List  := VarDecl[GLOBAL_SCOPE].GetDef(Key, NULL_INT_LIST);
  if List.Data <> nil then
    for k := 0 to List.High do
      if not UnitInReach(VarUnit(DecodeVarIndex(List.Data[k]).Index)) then
        Owner := VarUnit(DecodeVarIndex(List.Data[k]).Index);
  if (Owner = 0) and not TypeInSight(Key) then
    Owner := TypeUnits.GetDef(Key, 0);
  if (Owner = 0) and not UnitInSight(GenericTypeUnits.GetDef(Key, 0)) then
    Owner := GenericTypeUnits.GetDef(Key, 0);
  if (Owner = 0) and GenericMap.Get(Key, Template) and
     not UnitInSight(XTree_GenericFunction(Template).UnitID) then
    Owner := XTree_GenericFunction(Template).UnitID;

  if Owner > 1 then
    for k := 0 to High(Units[AskingUnit()].Links) do
      with Units[AskingUnit()].Links[k] do
      begin
        if Alias = '' then Continue;
        Named := nil;
        MarkReach(UnitID, Named);
        if Named[Owner] then
          Exit(Format(': it is `%s::%s` here', [Spelled(Alias), Name]));
      end;

  if Owner = 1 then
    Result := ': the program declares it, but an imported file only sees what it imports itself'
  else if Owner > 1 then
    Result := Format(': `%s` declares it, but this file does not import that', [ExtractFileName(Units[Owner].Name)]);
end;

procedure TCompilerContext.SwapUnit(UnitID: Int32);
begin
  if UnitID = CurrentUnit then Exit;

  Units[CurrentUnit].FrameTop    := StackPosArr[GLOBAL_SCOPE];
  Units[CurrentUnit].Constants   := Intermediate.Constants;
  Units[CurrentUnit].StringTable := Intermediate.StringTable;
  Units[CurrentUnit].FrameVars   := Intermediate.FrameVars;
  Units[CurrentUnit].StringMap   := StringConstMap;

  CurrentUnit := UnitID;
  StackPosArr[GLOBAL_SCOPE] := Units[UnitID].FrameTop;
  Intermediate.Constants    := Units[UnitID].Constants;
  Intermediate.StringTable  := Units[UnitID].StringTable;
  Intermediate.FrameVars    := Units[UnitID].FrameVars;
  StringConstMap            := Units[UnitID].StringMap;

  // one owner each: a shared array is copied when it grows
  Units[UnitID].Constants   := Default(TConstantList);
  Units[UnitID].StringTable := nil;
  Units[UnitID].FrameVars   := nil;
  Units[UnitID].StringMap   := nil;
end;

procedure TCompilerContext.SwapSection(Index: Int32);
begin
  Inc(BasicBlockID); // nothing is kept from the code before
  if CurrentSection >= 0 then
  begin
    FEmptySectionPos := CurrentDocPos();
    Inc(FClosedCode, CodeSize());
    Sections[CurrentSection].Code     := Intermediate.Code;
    Sections[CurrentSection].DocPos   := Intermediate.DocPos;
    Sections[CurrentSection].Settings := Intermediate.Settings;
  end;

  CurrentSection := Index;
  Intermediate.Code     := Sections[Index].Code;
  Intermediate.DocPos   := Sections[Index].DocPos;
  Intermediate.Settings := Sections[Index].Settings;
  Sections[Index].Code     := Default(TInstructionList);
  Sections[Index].DocPos   := Default(TDocPosList);
  Sections[Index].Settings := Default(TSettingsList);
  Dec(FClosedCode, CodeSize());

  SwapUnit(Sections[Index].UnitID);
end;

// From here to CloseSection code goes to a new section of the given unit, and
// so do the globals, constants and strings it needs.
procedure TCompilerContext.OpenSection(Kind: ESectionKind; UnitID: Int32);
var n: Int32;
begin
  n := Length(Sections);
  SetLength(Sections, n + 1);
  Sections[n].Kind     := Kind;
  Sections[n].UnitID   := UnitID;
  Sections[n].ClassID  := -1;
  Sections[n].VMTIndex := -1;
  Sections[n].Code.Init([]);
  Sections[n].DocPos.Init([]);
  Sections[n].Settings.Init([]);
  Insert(CurrentSection, FOpenSections, Length(FOpenSections));
  SwapSection(n);
end;

procedure TCompilerContext.CloseSection();
var Previous: Int32;
begin
  Previous := FOpenSections[High(FOpenSections)];
  SetLength(FOpenSections, Length(FOpenSections) - 1);
  SwapSection(Previous);
end;

// Opens a section that is run at this point of the current one
procedure TCompilerContext.RunSection(Kind: ESectionKind; UnitID: Int32);
begin
  Emit(GetInstr(icSECTION, [Immediate(Length(Sections))]), CurrentDocPos(), FSettings);
  OpenSection(Kind, UnitID);
end;

// Puts the open section and its unit back with the others, for the linker, and
// leaves Intermediate with empty lists.
procedure TCompilerContext.StoreSection();
begin
  Sections[CurrentSection].Code     := Intermediate.Code;
  Sections[CurrentSection].DocPos   := Intermediate.DocPos;
  Sections[CurrentSection].Settings := Intermediate.Settings;
  Intermediate.Code.Init([]);
  Intermediate.DocPos.Init([]);
  Intermediate.Settings.Init([]);
  CurrentSection := -1;
  SwapUnit(0);
  Intermediate.Constants.Init([]);
end;

// Who imports whom stays: a host can still ask for a name of the program
procedure TCompilerContext.DropUnits();
var
  i: Int32;
  Kept: TCodeUnit;
begin
  for i := 0 to High(Units) do
  begin
    Units[i].StringMap.Free;
    Kept := Default(TCodeUnit);
    Kept.Name      := Units[i].Name;
    Kept.UsesUnits := Units[i].UsesUnits;
    Kept.Links     := Units[i].Links;
    Units[i] := Kept;
  end;
  Sections := nil;
end;

// The size of all code so far. Unlike CodeSize, no two places share it, so
// names are made from it.
function TCompilerContext.CodeTotal(): SizeInt;
begin
  Result := FClosedCode + CodeSize();
end;

// Gives each unit's globals their place, one unit after the other. Nothing may
// declare a global after this.
procedure TCompilerContext.PlaceUnits();
var
  i: Int32;
  Top: Int64;
begin
  Units[CurrentUnit].FrameTop := StackPosArr[GLOBAL_SCOPE];
  SetLength(UnitBase, Length(Units));
  Top := 0;
  for i := 1 to High(Units) do
  begin
    UnitBase[i] := Top;
    Inc(Top, OffsetOfAddr(Units[i].FrameTop));
  end;
  UnitBase[0] := Top; // no unit has number 0: the size of them all
end;

// The offset of a global in the linked program
function TCompilerContext.LinkedAddr(Addr: Int64): Int64;
var UnitID: Int32;
begin
  UnitID := UnitOfAddr(Addr);
  if (UnitID < 1) or (UnitID > High(UnitBase)) then Exit(Addr);
  Result := UnitBase[UnitID] + OffsetOfAddr(Addr);
end;

// Reads a constant that is not a string, of any unit
function TCompilerContext.GetConst(Addr: Int64; out Value: TConstant): Boolean;
var
  UnitID: Int32;
  Index: Int64;
begin
  UnitID := UnitOfAddr(Addr);
  Index  := OffsetOfAddr(Addr);
  Result := (Index >= 0) and (UnitID >= 1) and (UnitID <= High(Units));
  if not Result then Exit;
  if UnitID = CurrentUnit then
  begin
    Result := Index <= Intermediate.Constants.High;
    if Result then Value := Intermediate.Constants.Data[Index];
  end else
  begin
    Result := Index <= Units[UnitID].Constants.High;
    if Result then Value := Units[UnitID].Constants.Data[Index];
  end;
end;

// The value of a constant of an ordinal type; False for any other
function ConstantOrdinal(const C: TConstant; out V: Int64): Boolean;
begin
  Result := True;
  V := 0;
  case C.typ of
    xtBool:        V := Ord(C.val_b);
    xtAnsiChar:    V := Ord(C.val_c);
    xtUnicodeChar: V := Ord(C.val_uc);
    xtInt8:        V := C.val_i8;
    xtInt16:       V := C.val_i16;
    xtInt32:       V := C.val_i32;
    xtInt64:       V := C.val_i64;
    xtUInt8:       V := C.val_u8;
    xtUInt16:      V := C.val_u16;
    xtUInt32:      V := C.val_u32;
    xtUInt64:      if C.val_u64 > UInt64(High(Int64)) then Result := False else V := Int64(C.val_u64);
  else
    Result := False;
  end;
end;

// The value of the named constant, when it is an ordinal one known by now
function TCompilerContext.TryGetConstOrdinal(const Name: string; out V: Int64): Boolean;
var
  X: TXprVar;
  C: TConstant;
begin
  V := 0;
  X := GetVar(Name, NoDocPos);
  if X.KnownValue and (X.VarType.BaseType <> xtPointer) then
  begin
    V := X.ConstValue;
    Exit(True);
  end;
  Result := (X.MemPos = mpConst) and (X.VarType <> nil) and (X.VarType.BaseType in XprOrdinalTypes) and
            GetConst(X.Addr, C) and ConstantOrdinal(C, V);
end;

// The current unit's own copy of a constant or string of another unit
function TCompilerContext.LocalConst(const Arg: TInstructionData): Int64;
var C: TConstant;
begin
  if Arg.BaseType in XprStringTypes then
    Exit(RegConst(Units[UnitOfAddr(Arg.Arg)].StringTable[OffsetOfAddr(Arg.Arg)]).Addr);
  if not GetConst(Arg.Arg, C) then
    RaiseException('Internal compiler error: a constant of no unit', CurrentDocPos());
  Result := UnitAddr(CurrentUnit, Intermediate.Constants.Add(C));
end;

// UsedNamespaces() in XprCase, for dictionary keys
function TCompilerContext.UsedNamespacesLower(): TStringArray;
begin
  UsedNamespaces();
  Result := FUsedNSLower;
end;

function TCompilerContext.IsPastInterface(Path: string): Boolean;
var i: Int32;
begin
  for i := 0 to High(UnitsPastInterface) do
    if UnitsPastInterface[i] = Path then Exit(True);
  Result := False;
end;

procedure TCompilerContext.EnterUnitInterface();
begin
  if FCompilingStack.High >= 0 then
    Insert(FCompilingStack.Data[FCompilingStack.High], UnitsInInterface, Length(UnitsInInterface));
end;

function TCompilerContext.UnitInInterface(): Boolean;
begin
  Result := Length(UnitsInInterface) > 0;
end;

procedure TCompilerContext.DeferUnitRest(Rest: TUnitRestProc; Flags: TCompilerFlags; const Names: XStringList);
var n: Int32;
begin
  n := Length(DeferredUnits);
  SetLength(DeferredUnits, n + 1);
  DeferredUnits[n].Rest  := Rest;
  DeferredUnits[n].Flags := Flags;
  DeferredUnits[n].Names := Names;
  DeferredUnits[n].Path  := '';
  if FCompilingStack.High >= 0 then
    DeferredUnits[n].Path := FCompilingStack.Data[FCompilingStack.High];
  DeferredUnits[n].NS := CurrentNamespace;
  DeferredUnits[n].UnitID := CurrentUnit;
end;

// In a unit of a group: here something runs that is not known yet
procedure TCompilerContext.MarkSection(Target: Int32);
begin
  if Units[CurrentUnit].Linked then
    Emit(GetInstr(icSECTION, [Immediate(Target)]), CurrentDocPos(), FSettings);
end;

// The rest of a unit after its interface, in a group
procedure TCompilerContext.OpenRest(UnitID: Int32);
begin
  Units[UnitID].RestSection := Length(Sections);
  OpenSection(skInit, UnitID);
end;

// The names of a used unit are in reach of the current namespace
procedure TCompilerContext.NoteUsedNS(const UnitAlias: string);
var i: Int32;
begin
  i := 0;
  while (i <= High(UsesOwner)) and not ((UsesOwner[i] = CurrentNamespace) and
        (UsesBy[i] = CurrentUnit) and (UsesNS[i] = UnitAlias + '::')) do
    Inc(i);
  if i > High(UsesOwner) then
  begin
    Insert(CurrentNamespace, UsesOwner, Length(UsesOwner));
    Insert(UnitAlias + '::', UsesNS, Length(UsesNS));
    Insert(CurrentUnit, UsesBy, Length(UsesBy));
  end;
end;

procedure TCompilerContext.MarkInterfaceDone();
var
  i: Int32;
  Path: string;
  Waiting: TDeferredUnits;
begin
  if FCompilingStack.High < 0 then Exit;
  Path := FCompilingStack.Data[FCompilingStack.High];
  Insert(Path, UnitsPastInterface, Length(UnitsPastInterface));
  Units[CurrentUnit].IfaceImports := Length(Units[CurrentUnit].Imports);
  MarkSection(SECTION_WAITING);
  for i := High(UnitsInInterface) downto 0 do
    if UnitsInInterface[i] = Path then
    begin
      Delete(UnitsInInterface, i, 1);
      Break;
    end;

  // no unit is in its interface any more: the waiting implementations go now,
  // each in its own file and namespace. Not from inside another of them: a
  // unit that it imports is finished before the next.
  if Length(UnitsInInterface) > 0 then Exit;
  Waiting       := DeferredUnits;
  DeferredUnits := nil;
  for i := 0 to High(Waiting) do
  begin
    FCompilingStack.Add(Waiting[i].Path);
    FNamespaceStack.Add(Waiting[i].NS);
    if Units[Waiting[i].UnitID].Linked then
      OpenRest(Waiting[i].UnitID)
    else
      RunSection(skInit, Waiting[i].UnitID);
    try
      Waiting[i].Rest(Waiting[i].Flags, Waiting[i].Names);
    finally
      CloseSection();
      FNamespaceStack.Pop();
      FCompilingStack.Pop();
    end;
  end;
end;

// Path in the letter case that the disk has it in. Where a file is found by
// any (Windows, macOS), each unit can spell the name of another in its own way,
// and they still mean one file.
function TCompilerContext.RealPath(const Path: string): string;
{$IF (Defined(WINDOWS) or Defined(DARWIN)) and not Defined(EXPRESS)}
var
  Dir, Name: string;
  Info: TSearchRec;
  i: Int32;
begin
  Dir  := ExtractFileDir(Path);
  Name := ExtractFileName(Path);
  if (Name = '') or (Dir = '') or (Dir = Path) then
    Exit(UpperCase(Path)); // the drive

  Result := '';
  for i := 0 to High(FRealDirs) do
    if FRealDirs[i].Path = Dir then Result := FRealDirs[i].Real;
  if Result = '' then
  begin
    Result := IncludeTrailingPathDelimiter(RealPath(Dir));
    i := Length(FRealDirs);
    SetLength(FRealDirs, i + 1);
    FRealDirs[i].Path := Dir;
    FRealDirs[i].Real := Result;
  end;

  if FindFirst(Path, faAnyFile, Info) = 0 then
  begin
    if SameText(Info.Name, Name) then Name := Info.Name; // (not of a short name)
    FindClose(Info);
  end;
  Result += Name;
end;
{$ELSE}
begin
  Result := Path;
end;
{$ENDIF}

// The file an import names, '' if there is none. A unit that a `uses` names is
// one of the program's own first, then one of FPC's by that name (system/rtl),
// then one of Express's (system).
function TCompilerContext.FindUnitFile(const UnitPath, ImportingFileDir: string; UsesUnit: Boolean; Source: string): string;
const
  FOLDERS: array[0..2] of string = ('', 'system/rtl/', 'system/');
var
  Ext, Name: string;
  i, f: Int32;
  Paths: XStringList;
begin
  // The host's own unit is the one in its folders. A file of that name beside
  // the script is another.
  if UsesUnit and (ImplicitUnit <> '') and (XprCase(UnitPath) = XprCase(ImplicitUnit)) and
     (Self.LibrarySearchPaths.High >= 0) and (ImportingFileDir <> Self.LibrarySearchPaths.Data[0]) then
  begin
    Result := FindUnitFile(UnitPath, Self.LibrarySearchPaths.Data[0], True);
    if Result <> '' then Exit;
  end;

  // the folders that the importing file names itself, then those of all
  if (Source = '') and (FCompilingStack.High >= 0) then
    Source := FCompilingStack.Data[FCompilingStack.High]
  else if Source = '' then
    Source := MainFileName;
  Paths.Init([]);
  for i := 0 to High(UnitPaths) do
    if UnitPaths[i].Source = Source then Paths.Add(UnitPaths[i].Folder);
  for i := 0 to Self.LibrarySearchPaths.High do
    Paths.Add(Self.LibrarySearchPaths.Data[i]);
  Paths.Add(GetCurrentDir);
  Result := ResolveUnitPath(UnitPath, ImportingFileDir, Paths);
  // `uses Foo` names a unit, not a file: try the source extensions, also
  // in lower case for case-sensitive file systems
  // (a dotted unit name, xpr.Types, has no source extension either)
  Ext := LowerCase(ExtractFileExt(UnitPath));
  if (Result = '') and ((Ext = '') or not ((Ext = '.xpr') or (Ext = '.pas') or (Ext = '.pp') or (Ext = '.inc'))) then
    for f := 0 to High(FOLDERS) do
    begin
      if (Result <> '') or ((f > 0) and not UsesUnit) then Break;
      Name := FOLDERS[f] + UnitPath;
      for i := 0 to High(UNIT_EXTENSIONS) do
      begin
        // a Pascal `uses` looks for Pascal source first
        if UsesUnit then Ext := UNIT_EXTENSIONS[(i + 1) mod Length(UNIT_EXTENSIONS)]
        else Ext := UNIT_EXTENSIONS[i];
        Result := ResolveUnitPath(Name + Ext, ImportingFileDir, Paths);
        if Result = '' then
          Result := ResolveUnitPath(LowerCase(Name) + Ext, ImportingFileDir, Paths);
        // the search path has 'system' in it: that one is last
        if UsesUnit and (f = 0) and (Result <> '') and
           (ExtractFileName(ExtractFileDir(Result)) = 'system') then Result := '';
        if Result <> '' then Break;
      end;
    end;
  // no source: an exported unit (xpr.unitfile)
  if Result = '' then
  begin
    Ext := UnitPath;
    if LowerCase(ExtractFileExt(UnitPath)) = '.xpr' then Ext := ChangeFileExt(UnitPath, '');
    Result := ResolveUnitPath(Ext + '.xpu', ImportingFileDir, Paths);
    if Result = '' then
      Result := ResolveUnitPath(LowerCase(Ext) + '.xpu', ImportingFileDir, Paths);
  end;
  if Result <> '' then Result := RealPath(Result);
end;

// The unit that an import with Key finds in the file Path, as in UnitIDs.
// a/one.xpr and b/two.xpr can both import 'util.xpr', each the one next to it.
// (an exported unit brings those it imports, and they are what others that ask
// for the same get)
// A source file is one unit, however the path to it is spelled: 'lib/a.xpr' in
// the program is the 'a.xpr' that lib/b.xpr imports.
function TCompilerContext.UnitKey(const Key, Path: string): string;
var Known: SizeInt;
begin
  if Key.StartsWith('#uses:') then Exit(Key);
  Result := Key + '@' + Path;
  if UnitIDs.Contains(Result) then Exit;
  if UnitIDs.Get('#file:' + Path + KeyWithoutPath(Key), Known) then
    Exit(Units[Known].Key + '@' + Path);
  if not UnitIDs.Get(Key, Known) then Exit;
  if (ExportedFile(Path) <> '') or (ExportedFile(Units[Known].Name) <> '') then
    Result := Key + '@' + Units[Known].Name;
end;

procedure TCompilerContext.NoteUnitKey(UnitID: Int32; const Key: string);
begin
  Units[UnitID].Key := Key;
  if not UnitIDs.Contains(Key) then UnitIDs[Key] := UnitID;
  UnitIDs[UnitKey(Key, Units[UnitID].Name)] := UnitID;
  if not Key.StartsWith('#uses:') then
    UnitIDs['#file:' + Units[UnitID].Name + KeyWithoutPath(Key)] := UnitID;
end;

// Pascal source, and the units of FPC's in Express, stand on what
// OnNeedPascal imports
function NeedsPascal(const Path: string): Boolean;
var Ext: string;
begin
  Ext := XprCase(ExtractFileExt(Path));
  Result := (Ext = '.simba') or (Ext = '.pas') or (Ext = '.inc') or (Ext = '.pp') or
            (Pos('/system/rtl/', StringReplace(XprCase(Path), '\', '/', [rfReplaceAll])) > 0) or
            Path.EndsWith('format.xpr', True) and (ExtractFileName(ExtractFileDir(Path)) = 'system');
end;

// `uses Name` in front of all that a source file has
procedure UseFirst(Root: XTree_Node; const Name, Alias: string; ctx: TCompilerContext);
var
  Import: XTree_ImportUnit;
  Body: XTree_ExprList;
  Unit_: XTree_Unit;
  Pos: TDocPos;
begin
  Body := XTree_ExprList(Root);
  Pos  := Body.FDocPos;
  Pos.Document := ctx.FCompilingStack.Data[ctx.FCompilingStack.High];
  Pos.Line     := 1;
  Pos.Column   := 0;
  Import := XTree_ImportUnit.Create(Name, Alias, ctx, Pos);
  Import.UsesUnit := True;
  Import.ForItself := True;
  if (Length(Body.List) = 1) and (Body.List[0] is XTree_Unit) then
  begin
    Unit_ := XTree_Unit(Body.List[0]);
    if Unit_.InterfaceBody = nil then
      Unit_.InterfaceBody := XTree_ExprList.Create(XNodeArray(nil), ctx, Pos);
    Body := Unit_.InterfaceBody;
  end;
  Insert(XTree_Node(Import), Body.List, 0);
end;

// What the file Path, that is imported here, uses without asking: '' or ImplicitUnit
function TCompilerContext.ImplicitFor(const Path: string): string;
begin
  Result := '';
  if (ImplicitUnit = '') or SystemDecl or (PreludeUnits < 2) or
     Path.StartsWith(ExtractFilePath(Units[2].Name)) or (ExportedFile(Path) <> '') or
     (Path = FindUnitFile(ImplicitUnit, ExtractFileDir(Path), True)) then Exit;
  Result := ImplicitUnit;
end;

// The name that the file which is compiled now has that unit by, '' if it has not
function TCompilerContext.ImplicitName(): string;
begin
  Result := '';
  if FCompilingStack.High >= 0 then
    Result := XprCase(ChangeFileExt(ExtractFileName(ImplicitUnit), ''));
end;

// A source file of Express: one unit for all that import it, or name it in
// `uses`. Pascal source and FPC's units keep a namespace of their own.
function TCompilerContext.IsSharedSource(const Path: string): Boolean;
begin
  Result := (XprCase(ExtractFileExt(Path)) = '.xpr') and not NeedsPascal(Path) and
            not HasOwnNamespace(False, Path);
end;

// Are the names of that import declared with its alias in front? Of a source
// file that is imported they are not: it is one unit under every alias. An
// exported file has its names in it as they were declared, and a used unit is
// known by one name to all. What there is before the program (system::) keeps
// out of its way too.
function TCompilerContext.HasOwnNamespace(UsesUnit: Boolean; const Path: string): Boolean;
begin
  Result := UsesUnit or ExportsUnit or (ExportedFile(Path) <> '') or
            (FirstOwnVar = High(Int32));
end;

// What the names of an imported unit are declared with
function TCompilerContext.UnitNamespace(UsesUnit: Boolean; const Alias, Path: string): string;
begin
  if not HasOwnNamespace(UsesUnit, Path) then
    Result := ''
  else if Alias <> '' then
    Result := Alias + '::'
  else
    Result := CurrentNamespace;
end;

// ResolvedPath: when it is known (what a unit from a file imports)
// `uses X` of an Express source file is `import X as *` with X::Name as well. What
// it sets with directives stays in it, as in Pascal.
// Returns the unit's key, which DelayedImportUnit takes
function TCompilerContext.ImportUnit(UnitPath, UnitAlias: string; DocPos: TDocPos; UsesUnit: Boolean; ResolvedPath: string; ForItself: Boolean): string;
var
  UnitAST: XTree_Node;
  LangExt, UnitCode, ImportingFileDir, SavedPrivate, SavedImplicit, CacheKey: string;
  Import: TUnitImport;
  UnitTokenizer: TTokenizer;
  i, UnitID: Int32;
  Known: SizeInt;
  SavedRecord, SavedDeclare, InGroup, ByUses, Plain: Boolean;
begin
  NoteSpelling(UnitAlias);
  UnitAlias := Xprcase(UnitAlias);

  if FCompilingStack.High >= 0 then
    ImportingFileDir := ExtractFileDir(FCompilingStack.Data[FCompilingStack.High])
  else
    if FilenameIsAbsolute(DocPos.Document) then
      ImportingFileDir := ExtractFileDir(DocPos.Document)
    else
      ImportingFileDir := IncludeTrailingBackslash(GetCurrentDir) + ExtractFileDir(DocPos.Document);

  if ResolvedPath = '' then
    ResolvedPath := FindUnitFile(UnitPath, ImportingFileDir, UsesUnit);
  // (an exported unit brings those it uses, and they can be used then)
  if (ResolvedPath = '') and not (UsesUnit and FUnitASTCache.Contains('#uses:' + UnitAlias)) then
    RaiseExceptionFmt('Cannot find unit file: `%s`', [UnitPath], DocPos);

  for i := 0 to FCompilingStack.High do
    if (FCompilingStack.Data[i] = ResolvedPath) and not (UsesUnit and IsPastInterface(ResolvedPath)) then
      RaiseExceptionFmt('Circular import detected: `%s` is already being compiled.',[ResolvedPath], DocPos);

  ByUses := UsesUnit and (UnitAlias <> '') and (ResolvedPath <> '') and IsSharedSource(ResolvedPath);
  if ByUses then UsesUnit := False;
  Plain := ByUses or HasOwnNamespace(UsesUnit, ResolvedPath);
  // in Pascal a unit has the names of the units it uses for itself
  ForItself := ByUses and (ForItself or ((FCompilingStack.High >= 0) and
               (XprCase(ExtractFileExt(FCompilingStack.Data[FCompilingStack.High])) <> '.xpr')));

  // a used unit is one unit for the whole program, whoever uses it
  if UsesUnit then
  begin
    CacheKey := '#uses:' + UnitAlias;
    if UnitAlias = '' then CacheKey += UnitPath; // two without a name are two units
    NoteUsedNS(UnitAlias);
  end
  // one file, one unit: whatever it is imported as, its names are declared
  // without a namespace (SplitAlias finds M::Name)
  else if not HasOwnNamespace(UsesUnit, ResolvedPath) then
    CacheKey := UnitPath + ':'
  // an exported unit has its names in it
  else
    CacheKey := UnitPath+':'+CurrentNamespace+UnitAlias;

  ImportedInit := -1;
  Import := Default(TUnitImport);
  Import.Path         := UnitPath;
  Import.Alias        := UnitAlias;
  Import.UsesUnit     := UsesUnit;
  Import.ByUses       := ByUses;
  Import.ForItself    := ForItself;
  Import.IsSystem     := SystemDecl;
  if HasOwnNamespace(UsesUnit, ResolvedPath) then
    Import.NS         := CurrentNamespace;
  Import.Settings     := FSettings;
  Import.Key          := CacheKey;
  Import.ResolvedPath := ResolvedPath;
  Import.Implicit     := ImplicitFor(ResolvedPath);
  Import.InitSection  := -1;
  if RecordUnits then
    Insert(Import, Units[CurrentUnit].Imports, Length(Units[CurrentUnit].Imports));
  InGroup := Units[CurrentUnit].Linked;
  MarkSection(-Length(Units[CurrentUnit].Imports));
  CacheKey := UnitKey(Import.Key, ResolvedPath);
  Result   := CacheKey;

  // 1. Check the AST cache. If not found, parse the unit and cache the result.
  //    A unit already imported under the same name in the same namespace is
  //    not compiled again (its body would run twice, its functions clash).
  //    Add and DelayedImportUnit use the same key.
  if FUnitASTCache.Get(CacheKey, UnitAST) then
  begin
    if UnitIDs.Get(CacheKey, Known) then NoteUses(Known, UnitAlias, Plain, ForItself);
    Exit;
  end;

  if Assigned(OnLoadUnit) and (FirstOwnVar <> High(Int32)) then
  begin
    UnitID := OnLoadUnit(Self, Import, DocPos);
    if UnitID > 0 then
    begin
      NoteUses(UnitID, UnitAlias, Plain, ForItself);
      if RecordUnits then
        Units[CurrentUnit].Imports[High(Units[CurrentUnit].Imports)].InitSection := ImportedInit;
      if (LoadingImports = 0) and (ImportedInit >= 0) and not InGroup then
        Emit(GetInstr(icSECTION, [Immediate(ImportedInit)]), DocPos, FSettings);
      if not (UsesUnit or ByUses) then FSettings := Units[UnitID].EndSettings;
      Exit;
    end;
    ImportedInit := -1;
  end;

  FCompilingStack.Add(ResolvedPath);
  FNamespaceStack.Add(UnitNamespace(UsesUnit, UnitAlias, ResolvedPath));

  // the imported unit does not see the importer's private names, also while
  // it is parsed (the Pascal frontend declares some types as it parses)
  SavedPrivate := Self.PrivateNamespace;
  SavedRecord  := Self.RecordInterface;
  SavedDeclare := Self.DeclarePrivate;
  SavedImplicit := Self.ImplicitUnit;
  Self.ImplicitUnit     := Import.Implicit;
  Self.PrivateNamespace := '';
  Self.RecordInterface  := False;
  Self.DeclarePrivate   := False;
  UnitID := NewUnit(ResolvedPath);
  Units[UnitID].NS := CurrentNamespace;
  NoteUses(UnitID, UnitAlias, Plain, ForItself);
  NoteUnitKey(UnitID, Import.Key);
  for i := 0 to High(LinkedUnits) do
    if LinkedUnits[i].Key = Import.Key then Units[UnitID].Linked := True;
  if InGroup then
    OpenSection(skInit, UnitID)
  else
    RunSection(skInit, UnitID);
  try
    // 1. Parse the unit and cache the result. A unit already imported under
    //    the same name in the same namespace is not compiled again (its body
    //    would run twice, its functions clash). Add and DelayedImportUnit use
    //    the same key.
    if not HasPascal and NeedsPascal(ResolvedPath) then
      OnNeedPascal(Self, ResolvedPath);
    UnitCode := LoadFileContents(ResolvedPath);
    if UnitCode = '' then
      RaiseExceptionFmt('Cannot find or read unit file: %s', [ResolvedPath], DocPos);
    if RecordUnits or Assigned(OnLoadUnit) then
      Units[UnitID].SourceHash := HashText(UnitCode);

    LangExt := XprCase(ExtractFileExt(ResolvedPath));
    if (LangExt='.simba') or (LangExt='.pas') or (LangExt='.inc') or (LangExt='.pp') then
    begin
      UnitTokenizer := TokenizePascal(ResolvedPath, UnitCode, IncludeSearchPaths(), @Units[UnitID].Included);
      try
        UnitAST := ParsePascal(UnitTokenizer, Self);
      finally
        UnitTokenizer := Default(TTokenizer);
      end;
    end else
    begin
      UnitTokenizer := Tokenize(ResolvedPath, UnitCode);
      try
        UnitAST := Parse(UnitTokenizer, Self);
      finally
        UnitTokenizer := Default(TTokenizer);  // force finalize strings/arrays now
      end;
    end;
    if Import.Implicit <> '' then
      UseFirst(UnitAST, Import.Implicit, ImplicitName(), Self);
    FUnitASTCache.Add(CacheKey, UnitAST);

    // 2. The AST's compile methods will now automatically use the new prefix.
    UnitAST.Compile(NullResVar, [cfRootBody]);
  finally
    CloseSection();
    // 3. Pop the namespace prefix off the stack when done.
    FNamespaceStack.Pop();
    Self.PrivateNamespace := SavedPrivate;
    Self.RecordInterface  := SavedRecord;
    Self.DeclarePrivate   := SavedDeclare;
    Self.ImplicitUnit     := SavedImplicit;
  end;
  FCompilingStack.Pop();
  Units[UnitID].EndSettings := FSettings;
  // the directives of a used unit end with it, as in Pascal
  if UsesUnit or ByUses then FSettings := Import.Settings;
end;

// In TCompilerContext implementation
procedure TCompilerContext.DelayedImportUnit(const Key: string; DocPos: TDocPos);
var
  Known: SizeInt;
  UnitAST: XTree_Node;
  SavedPrivate: string;
  SavedUnit, SavedFrom: Int32;
begin
  if (not FUnitASTCache.Get(Key, UnitAST)) then
    RaiseExceptionFmt('Internal compiler error: AST for unit `%s` not found during delayed compile.',[Key], DocPos);

  // a repeated import of the same unit: its delayed part already ran
  if FUnitDelayedDone.Contains(Key) then
    Exit;
  FUnitDelayedDone.Add(Key, UnitAST);

  if not UnitIDs.Get(Key, Known) then
    RaiseExceptionFmt('Internal compiler error: no unit `%s`', [Key], DocPos);
  FNamespaceStack.Add(Units[Known].NS);
  SavedUnit   := DelayedUnit;
  SavedFrom   := DelayedFrom;
  DelayedUnit := Known;
  DelayedFrom := CurrentUnit;
  SavedPrivate := Self.PrivateNamespace;
  Self.PrivateNamespace := '';
  try
    UnitAST.DelayedCompile(NullResVar, [cfRootBody]);
  finally
    DelayedUnit := SavedUnit;
    DelayedFrom := SavedFrom;
    FNamespaceStack.Pop();
    Self.PrivateNamespace := SavedPrivate;
  end;
end;


// not really good enough..
// we probably want a fully CTX state copy
// or some better design choices...
function TCompilerContext.GetMiniContext(): TMiniContext;
var
  i: Int32;
begin
  Result := TMiniContext.Create();

  SetLength(Result.vars,  Scope+1);
  SetLength(Result.types, Scope+1);
  SetLength(Result.stack, Scope+1);
  Result.NameScopeDepth := Self.NameScopeDepth;

  Result.CompilingStack.Init(Self.FCompilingStack.RawOfManaged());
  Result.NamespaceStack.Init(Self.FNamespaceStack.RawOfManaged());
  Result.PrivateNamespace := Self.PrivateNamespace;
  Result.GenericNS := Self.GenericNS;
  Result.GenericUnit := Self.GenericUnit;
  Result.FunctionChain := System.Copy(Self.FunctionChain);

  Result.vars[GLOBAL_SCOPE]  := VarDecl[GLOBAL_SCOPE];
  Result.types[GLOBAL_SCOPE] := TypeDecl[GLOBAL_SCOPE];
  Result.stack[GLOBAL_SCOPE] := StackPosArr[GLOBAL_SCOPE];

  for i:=1 to Scope do
  begin
    Result.vars[i]   := VarDecl[i].DeepCopy();
    Result.types[i]  := TypeDecl[i].DeepCopy();
    Result.stack[i]  := StackPosArr[i];
  end;
end;

procedure TCompilerContext.SetMiniContext(MCTX: TMiniContext);
var
  i,oldScope: Int32;
begin
  oldScope := self.Scope;
  Self.Scope := High(MCTX.vars);
  Self.NameScopeDepth := MCTX.NameScopeDepth;

  Self.FCompilingStack.Init(MCTX.CompilingStack.RawOfManaged());
  Self.FNamespaceStack.Init(MCTX.NamespaceStack.RawOfManaged());
  Self.PrivateNamespace := MCTX.PrivateNamespace;
  Self.GenericNS := MCTX.GenericNS;
  Self.GenericUnit := MCTX.GenericUnit;
  Self.FunctionChain := System.Copy(MCTX.FunctionChain);

  for i := Scope + 1 to oldScope do
  begin
    Self.VarDecl[i].Free;
    Self.TypeDecl[i].Free;
  end;

  SetLength(Self.VarDecl, Scope+1);
  SetLength(Self.TypeDecl, Scope+1);
  SetLength(Self.StackPosArr, Scope+1);

  for i:=1 to Scope do
  begin
    Self.VarDecl[i].Free;
    Self.TypeDecl[i].Free;
    Self.VarDecl[i]           := MCTX.vars[i].DeepCopy();
    Self.TypeDecl[i]          := MCTX.types[i].DeepCopy();
    Self.StackPosArr[i]       := MCTX.Stack[i];
  end;
end;


// ----------------------------------------------------------------------------
//
function TCompilerContext.FrameSize(): SizeInt;
begin
  result := StackPosArr[Scope];
end;

procedure TCompilerContext.IncScope();
begin
  Inc(Scope);
  SetLength(StackPosArr, Scope+1);
  SetLength(VarDecl,     Scope+1);
  SetLength(TypeDecl,    Scope+1);

  if Scope = GLOBAL_SCOPE then
  begin
    VarDecl[Scope]  := TVarDeclDictionary.Create(@HashStr);
    TypeDecl[Scope] := TStringToObject.Create(@HashStr);
  end else
  begin
    VarDecl[Scope]  := TVarDeclDictionary.Create(@HashStr);
    // its own types only: GetType goes on to the enclosing scopes
    TypeDecl[Scope] := TStringToObject.Create(@HashStr);
  end;
end;

procedure TCompilerContext.DecScope(RestoreStack: Boolean = False);
var savedPos: Int64;
begin
  if(Scope <> GLOBAL_SCOPE) then
    savedPos := StackPosArr[Scope-1]; // save parents stack pos before teardown
  VarDecl[scope].Free();
  TypeDecl[scope].Free();
  SetLength(StackPosArr, Scope);
  SetLength(VarDecl,  Scope);
  SetLength(TypeDecl, Scope);
  Dec(Scope);
  if (Scope <> GLOBAL_SCOPE) and RestoreStack then
    StackPosArr[Scope] := savedPos;
end;

procedure TCompilerContext.SyncStackPosMax(Into, From: Int32);
begin
  Self.StackPosArr[Into] := Max(
    Self.StackPosArr[Into],
    Self.StackPosArr[From]
  );
end;

function TCompilerContext.IsInsideFunction(AltScope:Int32=-1): Boolean;
begin
  if AltScope = -1 then
    AltScope := Scope;
  Result := AltScope > GLOBAL_SCOPE;
end;

function TCompilerContext.FunctionNestingDepth(): Int32;
begin
  Result := Scope;
end;

function TCompilerContext.FunctionScopeLevel(): Int32;
begin
  Result := Scope;
end;

function TCompilerContext.GetStackPos(): Int64;
begin
  Result := StackPosArr[Scope];
end;

procedure TCompilerContext.IncStackPos(Size:Int32=STACK_ITEM_ALIGN);
begin
  if (Size mod STACK_ITEM_ALIGN <> 0) or (Size = 0) then
    Size := STACK_ITEM_ALIGN * (Size div STACK_ITEM_ALIGN + 1);
  Inc(StackPosArr[Scope], Size);
end;

procedure TCompilerContext.DecStackPos(Size:Int32=STACK_ITEM_ALIGN);
begin
  if (Size mod STACK_ITEM_ALIGN <> 0) or (Size = 0) then
    Size := STACK_ITEM_ALIGN * (Size div STACK_ITEM_ALIGN + 1);
  Dec(StackPosArr[Scope], Size);
end;

// ----------------------------------------------------------------------------
//
function TCompilerContext.CodeSize(): SizeInt;
begin
  Result := Intermediate.Code.Size;
end;

function TCompilerContext.Emit(const Opcode: TInstruction; const Pos: TDocPos; const Setting: TCompilerSettings): PtrInt;
var i: Int32;
begin
  if Opcode.Code = icNOOP then RaiseException('Tried to emit `NO_OPCODE`', Pos);

  // a jump ends a basic block, and so does a function's entry or exit: the
  // next function's frame is another (StaticAddrCache must not reach into it)
  if (Opcode.Code in [icJMP..icJBREAK]) or (Opcode.Code in [icJZ,icJNZ,icJTABLE]) or
     (Opcode.Code in [icNEWFRAME, icRET, icRET_RAISE, icIncTry, icDecTry]) then
    Inc(Self.BasicBlockID);

  Self.FSettings := Setting;
  Result := Intermediate.AddInstruction(Opcode, Pos, Setting);

  // a constant of another unit is copied to this one's table
  for i := 0 to Min(Opcode.nArgs, Length(Opcode.Args)) - 1 do
    if (Opcode.Args[i].Pos = mpConst) and (UnitOfAddr(Opcode.Args[i].Arg) <> CurrentUnit) then
      Intermediate.Code.Data[Result].Args[i].Arg := LocalConst(Opcode.Args[i]);
end;

procedure TCompilerContext.PatchArg(Pos: SizeInt; ArgID:EInstructionArg; NewArg: PtrInt);
begin
  case ArgID of
    ia1: Intermediate.Code.Data[Pos].args[0].arg := NewArg;
    ia2: Intermediate.Code.Data[Pos].args[1].arg := NewArg;
    ia3: Intermediate.Code.Data[Pos].args[2].arg := NewArg;
    ia4: Intermediate.Code.Data[Pos].args[3].arg := NewArg;
    ia5: Intermediate.Code.Data[Pos].args[4].arg := NewArg;
  //ia6: Intermediate.Code.Data[Pos].args[5].arg := NewArg;
  end;
end;

procedure TCompilerContext.PatchJump(Addr: PtrInt; NewAddr: PtrInt=0);
var tmpErr: string;
begin
  Inc(Self.BasicBlockID);

  if NewAddr = 0 then
    NewAddr := Self.CodeSize();

  case Intermediate.Code.Data[Addr].Code of
    icJMP:
      Intermediate.Code.Data[Addr].Args[0].arg := NewAddr;
    icRELJMP, icJFUNC, icJCONT, icJBREAK:
      Intermediate.Code.Data[Addr].Args[0].arg := NewAddr-Addr-1;
    icJZ, icJNZ, icJNIL:
      Intermediate.Code.Data[Addr].Args[1].arg := NewAddr-Addr-1;
    else
    begin
      WriteStr(tmpErr, Intermediate.Code.Data[Addr].Code);
      try
        RaiseException('Tried to patch none-jump instruction: '+tmpErr, Intermediate.DocPos.Data[Addr]);
      except
        on E:Exception do raise e at get_caller_addr(get_frame);
      end;
    end;
  end;
end;

function TCompilerContext.RelAddr(Addr: PtrInt): TXprVar;
begin
  Result := TXprVar.Create(nil, Addr - Self.CodeSize() - 1, mpImm);
end;


// What the section being compiled is the body of
procedure TCompilerContext.SetFunction(VarAddr: Int64; ClassID: Int32 = -1; VMTIndex: Int32 = -1);
begin
  Sections[CurrentSection].DataLocation := VarAddr;
  Sections[CurrentSection].ClassID      := ClassID;
  Sections[CurrentSection].VMTIndex     := VMTIndex;
end;

// ----------------------------------------------------------------------------
// All getters prefer local with namespace before it looks outside namespace

// Is it `system::X`, a name of Express's own? Bare is the X.
function IsSystemName(const Name: string; out Bare: string): Boolean;
begin
  Result := (Length(Name) > Length(SYSTEM_NS)) and (Name[Length(SYSTEM_NS)] = ':') and
            (Name[Length(SYSTEM_NS) - 1] = ':') and
            (XprCase(Copy(Name, 1, Length(SYSTEM_NS))) = SYSTEM_NS);
  if Result then Bare := Copy(Name, Length(SYSTEM_NS) + 1, Length(Name))
  else           Bare := Name;
end;

function IsSystemName(const Name: string): Boolean;
var Bare: string;
begin
  Result := IsSystemName(Name, Bare);
end;

function PlainName(const Name: string): string;
var Bare: string;
begin
  IsSystemName(Name, Bare);
  Result := Bare;
end;

procedure TCompilerContext.NoteSystemVar(Index: Int32);
begin
  if Index > High(SystemVars) then SetLength(SystemVars, Index * 2 + 64);
  SystemVars[Index] := True;
end;

function TCompilerContext.IsSystemVar(Index: Int32): Boolean;
begin
  Result := (Index <= High(SystemVars)) and SystemVars[Index];
end;

// The global variable of that plain name that is in sight is Express's own
function TCompilerContext.IsSystemGlobal(const Name: string): Boolean;
var
  k: Int32;
  List: ^XIntList;
begin
  Result := False;
  List := Self.VarDecl[GLOBAL_SCOPE].GetRef(XprCase(Name));
  if List = nil then Exit;
  for k := 0 to List^.High do
    if VarInSight(DecodeVarIndex(List^.Data[k]).Index) then
      Exit(IsSystemVar(DecodeVarIndex(List^.Data[k]).Index));
end;

// Express's newest generic of that plain name, or nil
function TCompilerContext.SystemGeneric(const Name: string): XTree_Node;
begin
  if not GenericMap.Get(XprCase(Name), Result) then Exit(nil);
  while (Result <> nil) and not XTree_GenericFunction(Result).IsSystem do
    Result := XTree_GenericFunction(Result).PrevOverload;
end;

const
  // What GenerateIntrinsics makes for a type when it is called, less the names
  // with underscores
  INTRINSIC_NAMES: array[0..35] of string = (
    'high', 'len', 'length', 'low', 'setlen', 'collect', 'tostr', 'default',
    'next', 'prev', 'append', 'pop', 'slice', 'copy', 'contains', 'indexof',
    'delete', 'insert', 'remove', 'reverse', 'reversed', 'concat',
    'insertionsort', 'sort', 'sorted', 'format', 'sum', 'min', 'max', 'mean',
    'variance', 'stddev', 'median', 'include', 'exclude', 'toarray');

function IsIntrinsicName(const Name: string): Boolean;
var
  i: Int32;
  Key: string;
begin
  Key := XprCase(Name);
  for i := 0 to High(INTRINSIC_NAMES) do
    if INTRINSIC_NAMES[i] = Key then Exit(True);
  Result := False;
end;

// Has Express a variable, constant, routine or type of that plain name?
function TCompilerContext.HasSystemName(const Name: string): Boolean;
var
  Key: string;
  List: XIntList;
  i: Int32;
  T: XType;
begin
  Key := XprCase(Name);
  if (SystemGeneric(Key) <> nil) or SystemTypes.Get(Key, T) then Exit(True);
  if IsIntrinsicName(Key) then Exit(True);
  Result := False;
  if VarDecl[GLOBAL_SCOPE].Get(Key, List) then
    for i := 0 to List.High do
      if IsSystemVar(DecodeVarIndex(List.Data[i]).Index) then Exit(True);
  if VarDecl[GLOBAL_SCOPE].Get(SYSTEM_NS + Key, List) then
    for i := 0 to List.High do
      if IsSystemVar(DecodeVarIndex(List.Data[i]).Index) then Exit(True);
end;

// The name of a VarDecl or TypeDecl key without its namespaces (`unit::name`)
// '' of a type that is not `type T`
function DistinctName(T: XType): string;
begin
  if (T <> nil) and (T.StrictOf <> nil) then Result := T.DeclAs else Result := '';
end;

// of a type argument, in the name of what is specialized with it
function TypeArgKey(T: XType): string;
begin
  Result := T.Hash();
  if DistinctName(T) <> '' then
    Result += '=' + StringReplace(DistinctName(T), ':', '~', [rfReplaceAll]);
end;

function BareName(const Key: string): string;
var i: SizeInt;
begin
  for i := Length(Key) downto 1 do
    if Key[i] = ':' then
      Exit(Copy(Key, i + 1, Length(Key)));
  Result := Key;
end;

procedure TCompilerContext.NoteDeclared(Names: TStringToIntDict; const Key: string; AScope: SizeInt);
var
  Bare: string;
  Where: SizeInt;
begin
  Bare  := BareName(Key);
  Where := Names.GetDef(Bare, 0);
  if AScope = GLOBAL_SCOPE then
    Names[Bare] := Where or 1
  else
    Names[Bare] := Where or 2;
end;

// 0: nowhere, bit 1: at global scope, bit 2: in some routine
function TCompilerContext.WhereDeclared(Names: TStringToIntDict; const Key: string): SizeInt;
begin
  Result := Names.GetDef(BareName(Key), 0);
end;

function TCompilerContext.TryGetLocalVar(Name: string): TXprVar;
var
  idx: XIntList;
  k: Int32;
  Decoded: TEncodedVar;
begin
  Result := NullResVar;

  if PrivateNamespace <> '' then
  begin
    idx := Self.VarDecl[scope].GetDef(XprCase(PrivateNamespace + Name), NULL_INT_LIST);
    if (idx.Data <> nil) then
      for k := 0 to idx.High do
      begin
        Decoded := DecodeVarIndex(idx.Data[k]);
        if (Decoded.Depth <= NameScopeDepth) and VarInSight(Decoded.Index) then
          Exit(Self.Variables.Data[Decoded.Index]);
      end;
  end;

  if CurrentNamespace <> '' then
  begin
    idx := Self.VarDecl[scope].GetDef(XprCase(CurrentNamespace + Name), NULL_INT_LIST);
    if (idx.Data <> nil) then
    begin
      for k := 0 to idx.High do
      begin
        Decoded := DecodeVarIndex(idx.Data[k]);
        if (Decoded.Depth <= NameScopeDepth) and VarInSight(Decoded.Index) then
          Exit(Self.Variables.Data[Decoded.Index]);
      end;
    end;
  end;

  idx := Self.VarDecl[scope].GetDef(XprCase(Name), NULL_INT_LIST);
  if (idx.Data <> nil) then
  begin
    for k := 0 to idx.High do
    begin
      Decoded := DecodeVarIndex(idx.Data[k]);
      if (Decoded.Depth <= NameScopeDepth) and VarInSight(Decoded.Index) then
        Exit(Self.Variables.Data[Decoded.Index]);
    end;
  end;
end;

// M::Name of an import `as M`: the variable, constant or routine
function TCompilerContext.FindNamed(const Key: string; out V: TXprVar): Boolean;
var
  Bare: string;
  Named: TUnitSet;
  List: ^XIntList;
  k, Index: Int32;
begin
  Result := False;
  V := NullResVar;
  if not SplitAlias(Key, Bare, Named) then Exit;
  List := Self.VarDecl[GLOBAL_SCOPE].GetRef(Bare);
  if List = nil then Exit;
  for k := 0 to List^.High do
  begin
    Index := DecodeVarIndex(List^.Data[k]).Index;
    if (DecodeVarIndex(List^.Data[k]).Depth > 0) or IsMethodAside(Index) or not VarOfUnits(Index, Named) then Continue;
    V := Self.Variables.Data[Index];
    Exit(True);
  end;
end;

function TCompilerContext.TryGetGlobalVar(Name: string): TXprVar;
var
  NS: string;
  Aside: TXprVar;

  // the first variable of the key that is in sight
  function Find(const Key: string; OfUnit: Boolean; out V: TXprVar): Boolean;
  var
    k: Int32;
    List: ^XIntList;
    Decoded: TEncodedVar;
  begin
    Result := False;
    V := NullResVar;
    List := Self.VarDecl[GLOBAL_SCOPE].GetRef(XprCase(Key));
    if List = nil then Exit;
    for k := 0 to List^.High do
    begin
      Decoded := DecodeVarIndex(List^.Data[k]);
      if (OfUnit or (Decoded.Depth <= NameScopeDepth)) and VarInSight(Decoded.Index) then
        if not IsMethodAside(Decoded.Index) then
        begin
          V := Self.Variables.Data[Decoded.Index];
          Exit(True);
        end else if Aside = NullResVar then
          Aside := Self.Variables.Data[Decoded.Index];
    end;
  end;

begin
  Aside := NullResVar;
  if (PrivateNamespace <> '') and Find(PrivateNamespace + Name, False, Result) then Exit;
  if (CurrentNamespace <> '') and Find(CurrentNamespace + Name, False, Result) then Exit;
  if Find(Name, False, Result) then Exit;
  if FindNamed(XprCase(Name), Result) then Exit;
  // then the used units, the last used first
  for NS in UsedNamespacesLower() do
    if Find(NS + Name, True, Result) then Exit;
  Result := Aside;
end;


// PastTypes: also a variable that a type of the routine hides (`ref t` in F<T>)
function TCompilerContext.GetVar(Name: string; Pos:TDocPos; PastTypes: Boolean = False): TXprVar;
var
  i: Int32;
  LocalType: Boolean;
  Where: SizeInt;
  LName, LPrefixed, LPrivate, Bare: string;
  Used, Aside: TXprVar; // Aside: see IsMethodAside

  // the first variable of the key in scope i that is in sight
  function Find(const Key: string; var V: TXprVar): Boolean;
  var
    k: Int32;
    List: ^XIntList;
    Decoded: TEncodedVar;
  begin
    Result := False;
    List := Self.VarDecl[i].GetRef(Key);
    if List = nil then Exit;
    for k := 0 to List^.High do
    begin
      Decoded := DecodeVarIndex(List^.Data[k]);
      if (Decoded.Depth <= NameScopeDepth) and VarInSight(Decoded.Index) then
      begin
        V := Self.Variables.Data[Decoded.Index];
        V.NestingLevel := Self.Scope - i;
        if (not IsInsideFunction(i)) then
          V.IsGlobal := True;
        if not IsMethodAside(Decoded.Index) then Exit(True);
        if Aside = NullResVar then Aside := V;
        V := NullResVar;
      end;
    end;
  end;

  // Name of a used unit, the last used first
  function FindUsed(var V: TXprVar): Boolean;
  var
    k, Index: Int32;
    NS: string;
    List: ^XIntList;
  begin
    Result := False;
    for NS in UsedNamespacesLower() do
    begin
      List := Self.VarDecl[GLOBAL_SCOPE].GetRef(NS + LName);
      // SysUtils has two names for one variable
      if (List <> nil) and (LName = 'formatsettings') and (NS = 'sysutils::') then
        List := Self.VarDecl[GLOBAL_SCOPE].GetRef(NS + 'default' + LName);
      if List = nil then Continue;
      for k := 0 to List^.High do
      begin
        Index := DecodeVarIndex(List^.Data[k]).Index;
        if not VarInSight(Index) then Continue;
        V := Self.Variables.Data[Index];
        V.NestingLevel := Self.Scope - GLOBAL_SCOPE;
        V.IsGlobal := True;
        if not IsMethodAside(Index) then Exit(True);
        if Aside = NullResVar then Aside := V;
        V := NullResVar;
      end;
    end;
  end;

  // Express's own of the key
  function FindSystem(const Key: string; var V: TXprVar): Boolean;
  var
    k: Int32;
    List: ^XIntList;
  begin
    Result := False;
    List := Self.VarDecl[GLOBAL_SCOPE].GetRef(Key);
    if List = nil then Exit;
    for k := 0 to List^.High do
      if IsSystemVar(DecodeVarIndex(List^.Data[k]).Index) then
      begin
        V := Self.Variables.Data[DecodeVarIndex(List^.Data[k]).Index];
        V.NestingLevel := Self.Scope - GLOBAL_SCOPE;
        V.IsGlobal := True;
        Exit(True);
      end;
  end;

begin
  Result := NullResVar;
  Aside  := NullResVar;
  LName := XprCase(Name);
  if IsSystemName(LName, Bare) and (FindSystem(Bare, Result) or FindSystem(LName, Result)) then Exit;
  Where := WhereDeclared(DeclaredVars, LName);

  if Where <> 0 then
  begin
    // the keys, lowered once (not per scope)
    LPrivate := '';
    if PrivateNamespace <> '' then LPrivate := XprCase(PrivateNamespace) + LName;
    LPrefixed := '';
    if CurrentNamespace <> '' then LPrefixed := XprCase(CurrentNamespace) + LName;

    LocalType := (not PastTypes) and (WhereDeclared(DeclaredTypes, LName) and 2 <> 0);

    // Search scopes from the inside out (current scope -> parent -> ... -> global)
    for i := Self.Scope downto GLOBAL_SCOPE do
    begin
      if (i <> GLOBAL_SCOPE) and (Where and 2 = 0) and not LocalType then Continue;
      // the unit's private names first, then local w/ namespace
      if (LPrivate <> '') and Find(LPrivate, Result) then Exit;
      if (LPrefixed <> '') and Find(LPrefixed, Result) then Exit;
      if Find(LName, Result) then
      begin
        // Express's own gives way to the same name of a used unit
        if (i > GLOBAL_SCOPE) or not IsSystemGlobal(LName) or not FindUsed(Used) then Exit;
        Exit(Used);
      end;

      // a routine's own type, such as T of a generic, hides the variables of
      // that name further out: SizeOf(T) is not that of a global t
      if LocalType and (i > GLOBAL_SCOPE) and (TypeDecl[i] <> nil) and
         TypeDecl[i].Contains(LName) then
      begin
        if (Pos.Column <> -1) and (GetVar(Name, NoDocPos, True) <> NullResVar) then
          RaiseExceptionFmt('`%s` is a type here, which hides the variable of that name. Declare it with `ref %s` to use the variable', [Name, Name], Pos);
        Where := 0;
        Break;
      end;
    end;

    if (Where and 1 <> 0) and FindNamed(LName, Result) then
    begin
      Result.NestingLevel := Self.Scope - GLOBAL_SCOPE;
      Result.IsGlobal     := True;
      Exit;
    end;
    // then the used units, the last used first
    if (Where and 1 <> 0) and FindUsed(Result) then Exit;
    if Aside <> NullResVar then Exit(Aside);
  end;

  // NoDocPos = No raise, we have no where to raise this..
  // so this seems like a logical natural way to avoid error
  if (Pos.Column <> -1) then
    RaiseException(Format(eUndefinedIdentifier, [Name]) + PrivateNote(Name) + UnseenNote(Name) + DidYouMean(Name, VisibleNames()), Pos);
end;

function TCompilerContext.TryGetVar(Name: string): TXprVar;
begin
  Result := Self.GetVar(Name, NoDocPos);
  if Result.IsGlobal then // is this correct?
    Result.MemPos := mpGlobal;
end;

// True when the visible variable `Name` lives at top level (outside any
// function) but was declared inside a block (if/while/...), so it goes out of
// sight when the block ends. Lambdas made in that block must capture it.
function TCompilerContext.IsBlockScopedGlobal(Name: string): Boolean;
var
  idx: XIntList;
  k: Int32;
  Decoded: TEncodedVar;
begin
  Result := False;
  if Self.IsInsideFunction() or (DetachedCompile > 0) then Exit;
  idx := NULL_INT_LIST;
  if CurrentNamespace <> '' then // in a unit
    idx := Self.VarDecl[GLOBAL_SCOPE].GetDef(XprCase(CurrentNamespace + Name), NULL_INT_LIST);
  if idx.Data = nil then
    idx := Self.VarDecl[GLOBAL_SCOPE].GetDef(XprCase(Name), NULL_INT_LIST);
  if idx.Data = nil then Exit;
  for k := 0 to idx.High do
  begin
    Decoded := DecodeVarIndex(idx.Data[k]);
    if Decoded.Depth <= NameScopeDepth then
      Exit(Decoded.Depth > 0);
  end;
end;

// Generates a priority list from every scope.
// XXX: Functions are not truely scoped, keep in mind for now
// With ForCall only the routines ResolveMethod could pick for a call with
// ArgCount arguments (self is one, if HasSelf), the first of type First (nil:
// not known). A name like Collect has an overload for each managed type, and
// nearly all of them fall away here.
function TCompilerContext.GetVarList(Name: string; ForCall: Boolean = False; HasSelf: Boolean = False; First: XType = nil; ArgCount: Int32 = 0): TXprVarList;
var
  Found: Boolean;
  IndexList: XIntList;
  i, Penalty: Int32;
  NS, LName, LPrefixed, LPrivate, Bare: string;
  Where: SizeInt;
  PList: ^XIntList;
  Named: TUnitSet;

  procedure AddFound(Index: Int32; IsGlobal: Boolean; CostDistance: Int32);
  var temp: TXprVar;
  begin
    Found := True;
    if ForCall and not CanBeCalled(Self.Variables.Data[Index].VarType, HasSelf, First, ArgCount) then Exit;
    temp := Self.Variables.Data[Index];
    temp.NestingLevel := CostDistance;
    if IsGlobal then temp.IsGlobal := True;
    if Result.Data = nil then SetLength(Result.Data, 4); // Add grows it
    Result.Add(temp);
  end;

  procedure AddVarsFromIndexList(const IndexList: XIntList; IsGlobal: Boolean; CostDistance: Int32; SystemOnly: Boolean = False; NoSystem: Boolean = False);
  var
    j: Int32;
    Decoded: TEncodedVar;
  begin
    if IndexList.Data <> nil then
    begin
      for j := IndexList.High downto 0 do
      begin
        Decoded := DecodeVarIndex(IndexList.Data[j]);
        if SystemOnly and not IsSystemVar(Decoded.Index) then Continue;
        if NoSystem and IsSystemVar(Decoded.Index) then Continue;
        if (Decoded.Depth <= NameScopeDepth) and VarInSight(Decoded.Index) then
          AddFound(Decoded.Index, IsGlobal, CostDistance);
      end;
    end;
  end;

begin
  Result.FTop := -1;     // no memory until something is found
  Result.Data := nil;
  Found := False;
  // the keys, lowered once (not per scope)
  LName := XprCase(Name);
  // system::X, which nothing hides: only Express's own
  if IsSystemName(LName, Bare) then
  begin
    PList := Self.VarDecl[GLOBAL_SCOPE].GetRef(Bare);
    if PList <> nil then AddVarsFromIndexList(PList^, True, 0, True);
    PList := Self.VarDecl[GLOBAL_SCOPE].GetRef(LName);
    if PList <> nil then AddVarsFromIndexList(PList^, True, 0, True);
    // else a unit that a script imports `as system`
    if Found or HasSystemName(Bare) then Exit;
  end;
  Where := WhereDeclared(DeclaredVars, LName);
  if Where = 0 then Exit;
  LPrefixed := XprCase(CurrentNamespace) + LName;
  LPrivate := '';
  if PrivateNamespace <> '' then LPrivate := XprCase(PrivateNamespace) + LName;

  // Search scopes from the inside out (current scope -> parent -> ... -> global)
  for i := Self.Scope downto GLOBAL_SCOPE do
  begin
    if (i <> GLOBAL_SCOPE) and (Where and 2 = 0) then Continue;
    // in a unit its private names come first, then the namespace, then the rest
    Penalty := 0;
    if PrivateNamespace <> '' then
    begin
      PList := Self.VarDecl[i].GetRef(LPrivate);
      if PList <> nil then AddVarsFromIndexList(PList^, not IsInsideFunction(i), (Self.Scope - i));
      Penalty := 1;
    end;

    if CurrentNamespace <> '' then
    begin
      PList := Self.VarDecl[i].GetRef(LPrefixed);
      if PList <> nil then AddVarsFromIndexList(PList^, not IsInsideFunction(i), Penalty + (Self.Scope - i));
      Inc(Penalty);
    end;

    PList := Self.VarDecl[i].GetRef(LName);
    if PList <> nil then
      AddVarsFromIndexList(PList^, not IsInsideFunction(i), Penalty + (Self.Scope - i), False,
                           (i = GLOBAL_SCOPE) and (Length(UsedNamespacesLower()) > 0));
  end;

  if SplitAlias(LName, Bare, Named) then
  begin
    PList := Self.VarDecl[GLOBAL_SCOPE].GetRef(Bare);
    if PList <> nil then
      for i := PList^.High downto 0 do
        if (DecodeVarIndex(PList^.Data[i]).Depth = 0) and VarOfUnits(DecodeVarIndex(PList^.Data[i]).Index, Named) then
          AddFound(DecodeVarIndex(PList^.Data[i]).Index, True, Penalty + Self.Scope);
  end;

  // then the used units, the last used first: a later unit's routine hides an
  // earlier one's of the same signature, as in Pascal, but an earlier unit's
  // overload still serves arguments the later one does not take (operators)
  Inc(Penalty, Self.Scope + 1);
  for NS in UsedNamespacesLower() do
  begin
    PList := Self.VarDecl[GLOBAL_SCOPE].GetRef(NS + LName);
    if (PList <> nil) and (PList^.Data <> nil) then
    begin
      AddVarsFromIndexList(PList^, True, Penalty);
      Inc(Penalty);
    end;
  end;

  // and Express's own last: SysUtils has a StrToInt of its own
  if Length(UsedNamespacesLower()) > 0 then
  begin
    PList := Self.VarDecl[GLOBAL_SCOPE].GetRef(LName);
    if PList <> nil then AddVarsFromIndexList(PList^, True, Penalty, True);
  end;

  // SysUtils.Now (Pascal), where the unit has no Now: Express's own Now
  if (not Found) and (Pos('::', Name) > 0) and FSettings.PascalInts then
  begin
    i := Pos('::', Name);
    IndexList := Self.VarDecl[GLOBAL_SCOPE].GetDef(XprCase(Copy(Name, i + 2, Length(Name))), NULL_INT_LIST);
    AddVarsFromIndexList(IndexList, True, Penalty);
  end;
end;

// The checks of ResolveMethod that need no list of arguments. False means
// ResolveMethod would pass this one over, True that it has to look closer.
function TCompilerContext.CanBeCalled(T: XType; HasSelf: Boolean; First: XType; ArgCount: Int32): Boolean;
var
  M: XType_Method;
  P: XType;
begin
  Result := False;
  // (only an XType_Method has this base type: quicker than `is`)
  if (T.BaseType = xtMethod) or (T is XType_Method) then
    M := XType_Method(T)
  else if T is XType_Lambda then
    M := XType_Lambda(T).FieldTypes.Data[0] as XType_Method
  else
    Exit;

  if M.TypeMethod <> HasSelf then Exit;
  if ArgCount > M.RealParamcount then Exit;
  if WritesProperty and (M.AccessStyle = mtRead) then Exit;

  if (First <> nil) and (M.Passing[0] = pbRef) then
  begin
    P := M.Params[0];
    if (First = P) or IsUntyped(P) then Exit(True);
    // a class or an array is never one of another kind
    if (First.BaseType <> P.BaseType) and
       ((First.BaseType in [xtClass, xtArray]) or (P.BaseType in [xtClass, xtArray])) then Exit;
    if not First.Equals(P) and
       not (((First is XType_Class) and (P is XType_Class) or
             (First is XType_ClassRef) and (P is XType_ClassRef)) and P.CanAssign(First)) then
      Exit;
  end;
  Result := True;
end;

function TCompilerContext.GetTempVar(Typ: XType): TXprVar;
begin
  Assert(Typ <> nil);
  Result := TXprVar.Create(Typ);
  if Typ is XType_StaticArray then
    IncStackPos(XPR_STATIC_HEADER);
  Result.Addr := StackPos;
  if not IsInsideFunction() then
    Result.IsGlobal := True;

  Result.IsTemporary := True;

  IncStackPos(Result.VarType.Size);
  Variables.Add(Result);
end;


// ----------------------------------------------------------------------------
//

// TFoo.TItem: a type declared in the body of the class TFoo or of an ancestor.
// Of A.B where A is no class (a unit that is not used by its name): B
function TCompilerContext.GetNestedType(const LName: string): XType;
var
  i, Dot: Int32;
  C: XType;
  Inner: string;
begin
  Result := nil;
  Dot := Length(LName);
  while (Dot > 0) and (LName[Dot] <> '.') do Dec(Dot);
  if (Dot <= 1) or ((LName[1] = '!') and (Copy(LName, 1, 6) <> '!spec.')) then Exit;
  Inner := Copy(LName, Dot + 1, Length(LName));
  C := GetType(Copy(LName, 1, Dot - 1));
  if not (C is XType_Class) then Exit(GetType(Inner));
  while C <> nil do
  begin
    for i := 0 to High(XType_Class(C).NestedNames) do
      if XType_Class(C).NestedNames[i] = Inner then Exit(XType_Class(C).NestedTypes[i]);
    C := XType_Class(C).Parent;
  end;
end;

function TCompilerContext.GetType(Name: string): XType;
var
  i: Int32;
  Where: SizeInt;
  LName, LPrefixed, LPrivate, NS, Bare: string;
  Named: TUnitSet;
begin
  Result := nil;
  if (scope < 0) or (scope >= Length(TypeDecl)) then Exit;

  LName := XprCase(Name);
  if IsSystemName(LName, NS) and SystemTypes.Get(NS, Result) then Exit;
  Result := nil;
  Where := WhereDeclared(DeclaredTypes, LName);
  if Where = 0 then Exit(GetNestedType(LName));

  LPrivate := '';
  if PrivateNamespace <> '' then LPrivate := XprCase(PrivateNamespace) + LName;
  LPrefixed := '';
  if CurrentNamespace <> '' then LPrefixed := XprCase(CurrentNamespace) + LName;

  for i := Scope downto GLOBAL_SCOPE do
  begin
    if TypeDecl[i] = nil then Continue;
    if (i <> GLOBAL_SCOPE) and (Where and 2 = 0) then Continue;

    // a routine's own types are declared without a prefix: they come first
    if i > GLOBAL_SCOPE then
    begin
      Result := TypeDecl[i].GetDef(LName, nil);
      if Result <> nil then Exit;
    end;

    if LPrivate <> '' then
    begin
      if i > GLOBAL_SCOPE then
        Result := TypeDecl[i].GetDef(LPrivate, nil)
      else
        Result := GetGlobalType(LPrivate);
      if Result <> nil then Exit;
    end;

    if LPrefixed <> '' then
    begin
      if i > GLOBAL_SCOPE then
        Result := TypeDecl[i].GetDef(LPrefixed, nil)
      else
        Result := GetGlobalType(LPrefixed);
      if Result <> nil then Exit;
    end;

    // (a routine's own were looked at above)
    if i = GLOBAL_SCOPE then
      Result := GetGlobalType(LName);
    if Result <> nil then Exit;
  end;

  if SplitAlias(LName, Bare, Named) then
  begin
    Result := GetTypeOfUnits(Bare, Named);
    if Result <> nil then Exit;
  end;

  // then the used units, the last used first
  if (Where and 1 <> 0) and (TypeDecl[GLOBAL_SCOPE] <> nil) then
    for NS in UsedNamespacesLower() do
    begin
      Result := GetGlobalType(NS + LName);
      if Result <> nil then Exit;
    end;

  Result := nil;
end;

function TCompilerContext.GetType(Name: string; Pos:TDocPos): XType;
begin
  Result := Self.GetType(XprCase(Name));
  if Result = nil then
    RaiseException(Format(eUndefinedType, [Name]) + PrivateNote(Name) + UnseenNote(Name) + DidYouMean(Name, VisibleTypeNames()), Pos);
end;

var
  // the names of the base types, lowercase (see the initialization)
  BaseTypeKeyOf: EExpressBaseType;
  BaseTypeKeys: array[EExpressBaseType] of string;

function TCompilerContext.GetType(BaseType: EExpressBaseType): XType;
var i: Int32;
begin
  if BaseType = xtUnknown then Exit(nil);
  for i := Scope downto GLOBAL_SCOPE do
  begin
    if TypeDecl[i] = nil then Continue;
    Result := TypeDecl[i].GetDef(BaseTypeKeys[BaseType], nil);
    if Result <> nil then Exit;
  end;
  Result := nil;
end;

function TCompilerContext.GetType(BaseType: EExpressBaseType; Pos: TDocPos): XType;
begin
  Result := GetType(BaseType);
  if Result = nil then
    RaiseExceptionFmt(eUndefinedType,[BT2S(BaseType)], Pos);
end;


// ----------------------------------------------------------------------------
//
(*
  Registers a new class type with the compiler. This is the central function
  for creating the runtime Virtual Method Table (VMT).
*)
// The runtime table of a class, and its number
procedure TCompilerContext.AddClassTable(Typ: XType; const Name: string);
var
  Table, ParentVMT: TVirtualMethodTable;
  ParentID: Int32;
  ClassTyp: XType_Class;
begin
  if not(Typ Is XType_Class) then
    RaiseException('AddClass got a none-class type entry');

  ClassTyp := Typ as XType_Class;
  if ClassTyp = nil then
    RaiseException('Cannot add a nil class type.');

  ParentID := -1;
  if ClassTyp.Parent <> nil then
  begin
    // The parent class must have already been compiled and registered,
    // so its ClassID will be valid.
    ParentID := ClassTyp.Parent.ClassID;
  end;

  ClassTyp.ClassID := Self.Intermediate.ClassVMTs.Size();

  Table := TVirtualMethodTable.Create(ClassTyp.ClassID, ParentID);
  if ClassTyp.Name <> '' then Table.Name := ClassTyp.Name else Table.Name := Name;

  // not needed
  if ClassTyp.Parent <> nil then
  begin
    ParentVMT := Self.Intermediate.ClassVMTs.Data[ParentID];
    System.Move(ParentVMT.Methods[0], Table.Methods[0], Length(Table.Methods) * SizeOf(Pointer));
  end;

  Table.DeclType := ClassTyp; // its managed fields: see FinishClasses
  Self.Intermediate.ClassVMTs.Add(Table);
end;

// `class of Typ`
function TCompilerContext.ClassRefOf(Typ: XType): XType;
begin
  if (Typ is XType_Class) and (XType_Class(Typ).FClassRef <> nil) then
    Exit(XType_Class(Typ).FClassRef);
  Result := XType_ClassRef.Create(Typ);
  Self.AddManagedType(Result);
  if Typ is XType_Class then XType_Class(Typ).FClassRef := Result;
end;

// The slot of a method of an interface: no other method of the program has it
function TCompilerContext.NewInterfaceSlot(DocPos: TDocPos): Int32;
var i: Int32;
begin
  Inc(InterfaceSlots);
  Result := VMT_INIT_SLOT - InterfaceSlots;
  for i := 0 to Intermediate.ClassVMTs.High do
    if (Result < 0) or (XType_Class(Intermediate.ClassVMTs.Data[i].DeclType).VirtualCount > Result) then
      RaiseException('Maximum number of virtual and interface methods exceeded', DocPos);
end;

function TCompilerContext.AddClass(Name: string; Typ: XType): TVirtualMethodTable;
begin
  AddClassTable(Typ, Name);
  if XType_Class(Typ).UID = '' then
    XType_Class(Typ).UID := MakeClassUID(Name);
  Result := Self.Intermediate.ClassVMTs.Data[XType_Class(Typ).ClassID];
  Self.AddType(Name, Typ, True);
end;

(*
  Lists the managed fields of every class. Runs when everything is compiled:
  only then is every field type resolved (a field may be typed as the class
  itself, or as one declared later), so sizes and offsets are final. Then marks
  the classes whose objects can form a cycle: every subclass is known by now.
*)
procedure TCompilerContext.FinishClasses();
var
  Types: XTypeArray; // of the entries in the list being made
  Seen: array of Boolean;
  Table: TVirtualMethodTable;
  C, Cur: XType_Class;
  FreeVar: TXprVar;
  i, k: Int32;

  procedure AddManaged(Typ: XType; Offset: PtrInt);
  var
    k, n: Int32;
    Rec: XType_Record;
  begin
    if Typ is XType_Record then
    begin
      Rec := XType_Record(Typ);
      for k := 0 to Rec.FieldTypes.High do
        if not Rec.IsOverlaid(k) then
          AddManaged(Rec.FieldTypes.Data[k], Offset + Rec.FieldOffset(Rec.FieldNames.Data[k]));
    end
    else if (Typ <> nil) and Typ.IsManagedType(Self) then // a static array too: one entry
    begin
      n := Length(Types);
      SetLength(Types, n + 1);
      SetLength(Table.ManagedFields, n + 1);
      Types[n] := Typ;
      Table.ManagedFields[n].Offset    := Offset;
      Table.ManagedFields[n].BaseType  := Typ.BaseType;
      Table.ManagedFields[n].ClassID   := -1;
      if Typ is XType_Class then Table.ManagedFields[n].ClassID := XType_Class(Typ).ClassID;
      Table.ManagedFields[n].Count     := 0;
      Table.ManagedFields[n].ItemSize  := 0;
      Table.ManagedFields[n].ItemFirst := 0;
      Table.ManagedFields[n].ItemLast  := -1;
    end;
  end;

  // can an object of class Target be reached from the fields of class From?
  function Reaches(From, Target: Int32): Boolean;
  var
    k, c: Int32;
    T: TVirtualMethodTable;
  begin
    Result := False;
    T := Intermediate.ClassVMTs.Data[From];
    for k := 0 to High(T.ManagedFields) do
      if T.ManagedFields[k].BaseType = xtClass then
        for c := 0 to Intermediate.ClassVMTs.High do // the class or a descendant
          if (not Seen[c]) and (T.ManagedFields[k].ClassID >= 0) and
             XType_Class(Intermediate.ClassVMTs.Data[c].DeclType).IsA(
               XType_Class(Intermediate.ClassVMTs.Data[T.ManagedFields[k].ClassID].DeclType)) then
          begin
            Seen[c] := True;
            if (c = Target) or Reaches(c, Target) then Exit(True);
          end;
  end;

  // the interfaces that C implements by itself, or that an ancestor does
  procedure AddInterfaces(C: XType_Class);
  var
    k, n: Int32;
    Known: Boolean;
  begin
    if C = nil then Exit;
    AddInterfaces(C.Parent);
    if C.IsInterface then
    begin
      Known := False;
      for k := 0 to High(Table.Interfaces) do
        if Table.Interfaces[k] = C.ClassID then Known := True;
      if Known then Exit;
      n := Length(Table.Interfaces);
      SetLength(Table.Interfaces, n + 1);
      Table.Interfaces[n] := C.ClassID;
      Exit;
    end;
    for k := 0 to High(C.Interfaces) do
      AddInterfaces(C.Interfaces[k]);
    for k := 0 to High(C.IntfMethods) do
    begin
      n := Length(Table.IntfMethods);
      SetLength(Table.IntfMethods, n + 1);
      Table.IntfMethods[n] := C.IntfMethods[k];
      if Table.IntfMethods[n].FromSlot < 0 then
        Table.IntfMethods[n].Addr := LinkedAddr(Table.IntfMethods[n].Addr);
    end;
  end;

begin
  for i := 0 to Intermediate.ClassVMTs.High do
  begin
    Table := Intermediate.ClassVMTs.Data[i];
    Table.ManagedFields := nil;
    Types := nil;

    C   := XType_Class(Table.DeclType);
    Table.ObjectSize   := C.GetInstanceSize();
    Table.GUID         := C.GUID;
    Table.Interfaces   := nil;
    Table.IntfMethods  := nil;
    AddInterfaces(C);
    Cur := C;
    while Cur <> nil do
    begin
      for k := 0 to Cur.FieldTypes.High do
        // from Cur: a subclass can have a field of the same name as a private one here
        AddManaged(Cur.FieldTypes.Data[k], Cur.FieldOffset(Cur.FieldNames.Data[k]));
      Cur := Cur.Parent;
    end;
    Table.ManagedCount := Length(Types);

    // the item parts of arrays, static ones too, go last; arrays among those add their own
    k := 0;
    while k < Length(Types) do
    begin
      if (Types[k].BaseType = xtArray) and (Types[k] is XType_Array) then
      begin
        Table.ManagedFields[k].ItemSize  := XType_Array(Types[k]).ItemType.Size();
        Table.ManagedFields[k].ItemFirst := Length(Types);
        AddManaged(XType_Array(Types[k]).ItemType, 0);
        Table.ManagedFields[k].ItemLast  := High(Types);
      end
      else if Types[k] is XType_StaticArray then
      begin
        Table.ManagedFields[k].Count     := XType_StaticArray(Types[k]).Count;
        Table.ManagedFields[k].ItemSize  := XType_StaticArray(Types[k]).ItemType.Size();
        Table.ManagedFields[k].ItemFirst := Length(Types);
        AddManaged(XType_StaticArray(Types[k]).ItemType, 0);
        Table.ManagedFields[k].ItemLast  := High(Types);
      end;
      Inc(k);
    end;
  end;

  Intermediate.CycleHeap := nil;
  for i := 0 to Intermediate.ClassVMTs.High do
  begin
    Table := Intermediate.ClassVMTs.Data[i];
    Table.FreeAddr := -1;

    FreeVar := NullVar;
    if XType_Class(Table.DeclType).IsPascal then
      FreeVar := ResolveMethod('Destroy', [], XType_Class(Table.DeclType), nil, [], NoDocPos, nil, True, True);
    if FreeVar = NullVar then
      FreeVar := ResolveMethod('Free', [], XType_Class(Table.DeclType), nil, [], NoDocPos, nil, True, True);
    // it is run with the object alone: one that has parameters with defaults
    // would take what is on the stack for them
    if (FreeVar.VarType is XType_Method) and (XType_Method(FreeVar.VarType).ReturnType = nil) and
       (XType_Method(FreeVar.VarType).RealParamcount = 1) then
      Table.FreeAddr := LinkedAddr(FreeVar.Addr);
    Table.DestroyOnFree := XType_Class(Table.DeclType).IsPascal and (Table.FreeAddr <> -1);

    Seen := nil;
    SetLength(Seen, Intermediate.ClassVMTs.Size);
    if not Reaches(i, i) then Continue;
    if Intermediate.CycleHeap = nil then Intermediate.CycleHeap := TCycleHeap.Create();
    Table.Cycles := Intermediate.CycleHeap;
  end;
end;

procedure TCompilerContext.AddType(Name: string; Typ: XType; Manage: Boolean = False);
var
  targetScope: Int32;
begin
  if not IsInsideFunction() then
  begin
    Name := DeclNamespace(Name, False) + Name;
    targetScope := GLOBAL_SCOPE;  // always register globals at scope 0
  end else
    targetScope := Scope;

  NoteSpelling(Name);
  if SystemDecl and (targetScope = GLOBAL_SCOPE) then
    SystemTypes[BareName(XprCase(Name))] := Typ;
  if (Typ <> nil) and (Typ.DeclAs = '') and
     ((Typ.StrictOf <> nil) or (NominalMethods and (Typ.BaseType in [xtArray, xtRecord]))) then
  begin
    Typ.DeclAs    := XprCase(Name);
    DistinctTypes := True;
  end;
  if targetScope = GLOBAL_SCOPE then
  begin
    if Generating > 0 then
      SetGlobalType(XprCase(Name), Typ, GeneratingFor)
    else
      SetGlobalType(XprCase(Name), Typ, DeclaringUnit());
    NoteDecl(XprCase(Name), -1, Typ);
  end else
    TypeDecl[targetScope][XprCase(Name)] := Typ;
  NoteDeclared(DeclaredTypes, XprCase(Name), targetScope);

  if Manage then
    Self.AddManagedType(Typ);
end;

// The prefix of the private names of the unit that is being compiled.
// `!` cannot be written in a name, so no other code can reach these (the
// number is of the unit, so it is the same in every compile)
function TCompilerContext.PrivateNamespaceOf(const UnitIdent: string): string;
begin
  Result := CurrentNamespace + '!' + XprCase(UnitIdent) +
    IntToStr(HashText(Units[CurrentUnit].Name + '|' + KeyWithoutPath(Units[CurrentUnit].Key))) + '::';
end;

// The name of the static function TypeName.Name: a plain function `!TypeName.Name`.
// A built-in type has one name for it, whichever of its names is written.
function TCompilerContext.StaticName(const TypeName, Name: string): string;
var T: XType;
begin
  T := GetType(TypeName);
  if (T <> nil) and not ((T is XType_Record) or (T is XType_Enum)) and (T.BaseType in (XprSimpleTypes + XprStringTypes)) then
    Result := '!' + BT2S(T.BaseType) + '.' + Name
  else
    Result := '!' + TypeName + '.' + Name;
end;

// The static function Name of a type, by its name, or that of an ancestor:
// what to look up, or '' when there is none
function TCompilerContext.FindStatic(TypeName: string; const Name: string; T: XType = nil): string;
begin
  if T = nil then T := GetType(TypeName);
  if TypeName <> '' then
  begin
    Result := StaticName(TypeName, Name);
    if TryGetVar(Result).VarType <> nil then Exit;
  end;
  while T <> nil do
  begin
    if T.Name <> '' then
    begin
      Result := '!' + T.Name + '.' + Name;
      if TryGetVar(Result).VarType <> nil then Exit;
    end;
    if T is XType_Class then T := XType_Class(T).Parent else T := nil;
  end;
  Result := '';
end;

// The type of a closure (Pascal's `of object`): the function, the number of
// hidden arguments, and a pointer to each. Owner keeps alive what those point
// to, where that is not a variable: the box of a bound method (object.xpr).
// Lo..Hi of the ordinal type Base
function TCompilerContext.SubrangeOf(Base: XType; Lo, Hi: Int64): XType;
begin
  if Base.SubOf <> nil then Base := Base.SubOf;
  if Base is XType_Enum then
  begin
    Result := XType_Enum.Create(XType_Enum(Base).MemberNames, XType_Enum(Base).MemberValues);
    XType_Enum(Result).Scope   := XType_Enum(Base).Scope;
    XType_Enum(Result).Invalid := XType_Enum(Base).Invalid;
    Result.BaseType := Base.BaseType;
  end
  else if Base is XType_Char then Result := XType_Char.Create(Base.BaseType)
  else if Base is XType_Bool then Result := XType_Bool.Create(Base.BaseType)
  else                            Result := XType_Integer.Create(Base.BaseType);
  Result.SubOf   := Base;
  Result.RangeLo := Lo;
  Result.RangeHi := Hi;
  Self.AddManagedType(Result);
end;

function TCompilerContext.NewSetType(Elem: XType; Lo, Hi: Int64; DocPos: TDocPos): XType;
begin
  if (Elem = nil) or not (Elem.BaseType in XprOrdinalTypes + [xtBool, xtUnknown]) then
    RaiseException('A set holds ordinals (integers, chars, booleans, enums)', DocPos);

  if (Elem is XType_Enum) or (Elem.BaseType = xtBool) or (Elem.SubOf <> nil) then
    OrdinalBounds(Elem, Lo, Hi);
  if Elem.SubOf <> nil then Elem := Elem.SubOf;
  if Lo < 0   then Lo := 0;
  if Hi > 255 then Hi := 255;

  if Hi <= 31 then Result := XType_Set.Create(Elem, GetType(xtUInt32), 1, Lo, Hi)
  else             Result := XType_Set.Create(Elem, GetType(xtUInt64), 4, Lo, Hi);
  AddManagedType(Result);
end;

function TCompilerContext.UntypedVar(): XType;
var
  N: XStringList;
  T: XTypeList;
begin
  Result := GetType(UNTYPED_NAME);
  if Result <> nil then Exit;
  N.Init([]);
  T.Init([]);
  Result := XType_Record.Create(N, T);
  AddManagedType(Result);
  AddType(UNTYPED_NAME, Result, False);
  Result.Name := UNTYPED_NAME;
end;

function TCompilerContext.IsUntyped(T: XType): Boolean;
begin
  Result := (T is XType_Record) and (XType_Record(T).FieldTypes.Size = 0) and (T.Name = UNTYPED_NAME);
end;

function TCompilerContext.EnumOf(const Name: string): XType;
var T: XType;
begin
  Result := nil;
  T := GetType(Name);
  if T is XType_Set then T := XType_Set(T).ElemType;
  if T is XType_Enum then Result := T;
end;

function TCompilerContext.NewLambdaType(Method: XType): XType;
var
  Names: XStringList;
  Types: XTypeList;
  Owner: XType;
begin
  Owner := Self.GetType('!ClosureOwner');
  if Owner = nil then Owner := Self.GetType(xtPointer); // before object.xpr
  Names.Init(['method', 'size', 'args', 'owner']);
  Types.Init([Method, Self.GetType(xtInt), Self.GetType('!ClosureArray'), Owner]);
  Result := XType_Lambda.Create(Names, Types);
  Self.AddManagedType(Result);
end;

procedure TCompilerContext.AddManagedType(Typ: XType);
begin
  if Typ <> nil then
    ManagedTypes.Add(PtrUInt(Typ), Typ);
end;

procedure TCompilerContext.AddManagedNode(Node: XTree_Node);
begin
  if ManagedNodeCount >= Length(ManagedNodes) then
    SetLength(ManagedNodes, 2 * ManagedNodeCount + 256);
  ManagedNodes[ManagedNodeCount] := Node;
  Node.FManagedIndex := ManagedNodeCount;
  Inc(ManagedNodeCount);
end;

// Takes a node that is being freed off the list: the last one takes its place
procedure TCompilerContext.RemoveManagedNode(Node: XTree_Node);
var Last: XTree_Node;
begin
  Dec(ManagedNodeCount);
  Last := ManagedNodes[ManagedNodeCount];
  ManagedNodes[Node.FManagedIndex] := Last;
  Last.FManagedIndex := Node.FManagedIndex;
end;



// ----------------------------------------------------------------------------
//

(*
  Heap allocate constants later on before runtime
  We will update the bytecode to contain the address of the constant

  Some constants can go into Immediate (fits 64 bits) for higher performance
*)
function TCompilerContext.RegConst(Value: TXprVar): Int32;
begin
  Value.MemPos := mpConst;
  Result := Self.Constants.Add(Value);
end;

function TCompilerContext.RegConst(constref Value: TConstant): TXprVar;
var i, j: Int32;
begin
  Result := TXprVar.Create(GetType(Value.Typ));
  Result.MemPos := mpConst;
  Result.Addr   := UnitAddr(CurrentUnit, Intermediate.Constants.Add(Value));
  Result.NonWriteable := True;
  RegConst(Result);
end;

function TCompilerContext.RegConst(Value: Boolean): TXprVar; begin Result := RegConst(Constant(Value, xtBool)); end;
function TCompilerContext.RegConst(Value: Int64):   TXprVar; begin Result := RegConst(Constant(Value, xtInt64)); end;
function TCompilerContext.RegConst(Value: Double):  TXprVar; begin Result := RegConst(Constant(Value, xtDouble)); end;
function TCompilerContext.RegConst(Value: Pointer): TXprVar;
var
  c: TConstant;
begin
  c.val_p := Value;
  c.typ := xtPointer;
  Result := RegConst(c);
end;

function TCompilerContext.RegConst(const Value: string): TXprVar;
var
  Index: SizeInt;
begin
  if not StringConstMap.Get(Value, Index) then
  begin
    Index := Length(Intermediate.StringTable);
    SetLength(Intermediate.StringTable, Index + 1);
    Intermediate.StringTable[Index] := InternLiteral(Value);
    StringConstMap[Value] := Index;
  end;

  Result := TXprVar.Create(GetType(xtAnsiString), 0, mpConst);
  Result.Addr := UnitAddr(CurrentUnit, Index);
  Result.NonWriteable := True;
end;

// ----------------------------------------------------------------------------
//

function TCompilerContext.ManageTempVar(var Value: TXprVar; DocPos: TDocPos): Int32;
var
  declList: XIntList = (FTop:0; Data:nil);
  exists: Boolean;
  Name: string;
begin
  Name := '%'+Value.VarType.Hash()+'['+Variables.Size.ToString()+']';
  Value.IsTemporary := False;
  Value.IsBorrowedRef:=False;

  Result := Self.Variables.Add(Value);

  exists := self.VarDecl[scope].Get(XprCase(Name), declList);
  if exists then
    declList.Insert(EncodeVarIndex(NameScopeDepth, Result), 0)
  else
    declList.Init([EncodeVarIndex(NameScopeDepth, Result)]);

  Self.VarDecl[scope][XprCase(Name)] := declList;
  NoteDeclared(DeclaredVars, XprCase(Name), scope);
  Self.TrackNameScope(scope, XprCase(Name));
end;

function TCompilerContext.RegVar(Name: string; var Value: TXprVar; DocPos: TDocPos; GlobalInLocal: Boolean = False): Int32;
var
  declList: XIntList = (FTop:0; Data:nil);
  exists, TypeExtension: Boolean;
  PrefixedName: string;
  varScope, i, varDepth: Int32;

  // F(p: TPolygon) is not the body of F(p: TPointArray)
  function SameDistinct(A, B: XType_Method): Boolean;
  var k: Int32;
  begin
    for k := 0 to Min(High(A.Params), High(B.Params)) do
      if DistinctName(A.Params[k]) <> DistinctName(B.Params[k]) then Exit(False);
    Result := True;
  end;

  procedure InheritDefaults(Body, Header: XType_Method);
  var k: Int32;
  begin
    if Length(Body.ParamDefaults) <> Length(Header.ParamDefaults) then Exit;
    for k := 0 to High(Body.ParamDefaults) do
      if (Body.ParamDefaults[k] = NullVar) and (Header.ParamDefaults[k] <> NullVar) then
        Body.ParamDefaults[k] := Header.ParamDefaults[k];
  end;

begin
  Self.AssertType(Value.VarType, DocPos);

  varScope := scope;
  varDepth := NameScopeDepth;
  if GlobalInLocal then
  begin
    if not IsInsideFunction() then
      SyncStackPosMax(GLOBAL_SCOPE, varScope);
    scope := GLOBAL_SCOPE;
    varDepth := 0; // Global vars have NameScopeDepth 0
  end;

  Value.IsTemporary := False;

  // Apply the current namespace prefix to the name being registered in GLOBAL SCOPE.

  // Type extensions will pass through without namespace prefix.
  // XXX: Shadowing of currently existing global namespace in the case of .TypeMethod
  //      Solve? Keep namespace if exists? Err, no will caus weirdness
  TypeExtension := (Value.VarType is XType_Method) and (
     XType_Method(Value.VarType).TypeMethod or XType_Method(Value.VarType).ClassMethod
  );

  if ((scope = GLOBAL_SCOPE) or (not IsInsideFunction())) and (not TypeExtension) then
    PrefixedName := DeclNamespace(Name, Value.VarType.BaseType in [xtMethod, xtExternalMethod]) + Name
  else
    PrefixedName := Name;

  // a static array keeps a not-owned dynamic-array header just before it
  if Value.VarType is XType_StaticArray then
    IncStackPos(XPR_STATIC_HEADER);

  Value.Addr := StackPos;
  if not IsInsideFunction() then
    Value.IsGlobal := True;

  Result := Self.Variables.Add(Value);
  if scope <> GLOBAL_SCOPE then
    // not a global
  else if (Generating = 0) or (FirstOwnVar = High(Int32)) then
    NoteVarUnit(Result, DeclaringUnit())
  // Max<Int> of a unit's Max<T> goes with that. (`!T.F` goes with the type)
  else if (GenericUnit > 0) and (Name <> '') and (Name[1] <> '!') then
    NoteVarUnit(Result, GenericUnit);
  if SystemDecl then NoteSystemVar(Result);
  if Generating > 0 then
  begin
    if Result > High(GeneratedVars) then SetLength(GeneratedVars, Result * 2 + 64);
    GeneratedVars[Result] := True;
  end;

  if GlobalInLocal then
  begin
    exists := self.VarDecl[GLOBAL_SCOPE].Get(XprCase(PrefixedName), declList);
    // a routine's body replaces its header (forward declaration)
    if exists and (Value.VarType is XType_Method) and not XType_Method(Value.VarType).IsForward then
      for i := declList.High downto 0 do
        with Self.Variables.Data[DecodeVarIndex(declList.Data[i]).Index] do
          if (VarType is XType_Method) and XType_Method(VarType).IsForward and
             // (another unit's header is not this one's)
             (UnitOfAddr(Addr) = UnitOfAddr(Value.Addr)) and
             VarType.Equals(Value.VarType) and
             SameDistinct(XType_Method(VarType), XType_Method(Value.VarType)) and
             // (Equals passes over the class of a virtual method: another
             // class's body is not this header's)
             ((not XType_Method(VarType).ClassMethod) or
              XType_Method(VarType).Params[0].Equals(XType_Method(Value.VarType).Params[0])) then
          begin
            // Pascal puts the defaults on the header only: the body keeps them
            InheritDefaults(XType_Method(Value.VarType), XType_Method(VarType));
            // and it goes where the header is: `P: TProc = @F` may come between them
            Value.Addr := Addr;
            Self.Variables.Data[Result].Addr := Addr;
            declList.Delete(i);
          end;
    if exists then
    begin
      if (Value.VarType.BaseType in [xtMethod, xtExternalMethod]) then
        declList.Add(EncodeVarIndex(varDepth, Result))
      else
        declList.Insert(EncodeVarIndex(varDepth, Result), 0);
    end else
      declList.Init([EncodeVarIndex(varDepth, Result)]);
    Self.VarDecl[GLOBAL_SCOPE][XprCase(PrefixedName)] := declList;
    NoteDeclared(DeclaredVars, XprCase(PrefixedName), GLOBAL_SCOPE);
    Self.TrackNameScope(GLOBAL_SCOPE, XprCase(PrefixedName));
    NoteDecl(XprCase(PrefixedName), Result, nil);
  end else
  begin
    exists := self.VarDecl[varScope].Get(XprCase(PrefixedName), declList);
    if exists then
    begin
      if (Value.VarType.BaseType in[xtMethod, xtExternalMethod]) then
        declList.Add(EncodeVarIndex(varDepth, Result))
      else
        declList.Insert(EncodeVarIndex(varDepth, Result), 0);
    end else
      declList.Init([EncodeVarIndex(varDepth, Result)]);
    Self.VarDecl[varScope][XprCase(PrefixedName)] := declList;
    NoteDeclared(DeclaredVars, XprCase(PrefixedName), varScope);
    Self.TrackNameScope(varScope, XprCase(PrefixedName));
    if varScope = GLOBAL_SCOPE then NoteDecl(XprCase(PrefixedName), Result, nil);
  end;

  // this acts on whatever is `self.scope`
  IncStackPos(Value.VarType.Size);

  scope := varScope;

  if GlobalInLocal and (not IsInsideFunction()) then
  begin
    for i := 1 to scope do
      SyncStackPosMax(i, GLOBAL_SCOPE);
  end;
end;

function TCompilerContext.RegVar(Name: string; VarType: XType; DocPos: TDocPos; out Index: Int32): TXprVar;
begin
  Assert(VarType <> nil);
  Result := TXprVar.Create(VarType);
  Result.Reference := False;
  NoteSpelling(Name);
  Index := Self.RegVar(XprCase(Name), Result, DocPos);
end;

function TCompilerContext.RegVar(Name: string; VarType: XType; DocPos: TDocPos): TXprVar;
var _: Int32;
begin
  Result := Self.RegVar(XprCase(Name), VarType, DocPos, _);
end;


function TCompilerContext.RegGlobalVar(Name: string; var Value: TXprVar; DocPos: TDocPos): Int32;
var oldScope, i: Int32;
begin
  oldScope := Scope;
  if not IsInsideFunction() then
    SyncStackPosMax(GLOBAL_SCOPE, oldScope);

  scope    := GLOBAL_SCOPE;
  NoteSpelling(Name);
  Result   := Self.RegVar(XprCase(Name), Value, DocPos);
  scope    := oldScope;

  if not IsInsideFunction() then
  begin
    for i := 1 to scope do
      SyncStackPosMax(i, GLOBAL_SCOPE);
  end;
end;

function TCompilerContext.RegMethod(Name: string; var Value: TXprVar; DocPos: TDocPos): Int32;
begin
  NoteSpelling(Name);
  Result := Self.RegVar(XprCase(Name), Value, DocPos, True);
end;


function TCompilerContext.AddVar(Value: Variant; Name: string; VarType:XType): TXprVar;
var
  aConst: TXprVar;
begin
  // strings live in the string table, like a literal
  if VarType.BaseType in XprStringTypes then
    aConst := RegConst(string(Value))
  else
    aConst := RegConst(Constant(Value, VarType.BaseType));
  Result := RegVar(Name, VarType, CurrentDocPos());
  Self.Emit(GetInstr(icMOV,[Result, aConst]), CurrentDocPos(), Self.FSettings);
end;

// ----------------------------------------------------------------------------
//
function TCompilerContext.AddExternalVar(Addr: Pointer; Name: string; VarType:XType): TXprVar;
var
  ptrType: XType;
  ptrVar: TXprVar;
  Index,varDepth: Int32;
  exists: Boolean;
  PrefixedName: string;
  declList: XIntList = (FTop:0; Data:nil);
begin
  (*
  Result := Self.RegVar(Name, Self.GetType(xtPointer), CurrentDocPos(), Index);
  Self.Variables.Data[Index].Reference := True;
  Self.Variables.Data[Index].VarType   := VarType;
  Self.Variables.Data[Index].IsTemporary := False;
  Result := Self.Variables.Data[Index];
  Self.Emit(GetInstr(icMOV, [Result, External(PtrUInt(Addr), Self.GetType(xtPointer))]), CurrentDocPos(), Self.FSettings);
  *)

  // 1. Create the variable pointing directly to the absolute address via mpHeap
  Result := TXprVar.Create(VarType, PtrInt(Addr), mpHeap);
  Result.IsTemporary  := False;
  Result.NonWriteable := False;
  Result.Reference    := False;
  Index := Self.RegVar(Name, Result, CurrentDocPos());
  Self.Variables.Data[Index].Addr := PtrInt(Addr);
  Result := Self.Variables.Data[Index];
end;

function TCompilerContext.AddExternalFunc(Addr: TExternalProc; Name: string; const Params: array of XType; const PassBy: array of EPassBy; ResType: XType): TXprVar;
var
  i, Index: Int32;
  argtypes: XTypeArray;
  passing: TPassArgsBy;
  exists: Boolean;
  declList: XIntList = (FTop:0; Data:nil);
begin
  //if self.VarDecl[scope].Contains(Xprcase(Name)) then
  //  RaiseExceptionFmt(eSyntaxError, eIdentifierExists, [Name], CurrentDocPos);

  if Length(Params) <> Length(PassBy) then
    RaiseException('AddExternalFunc: Lengths must be the same for: '+ Name);

  SetLength(argtypes, Length(Params));
  SetLength(passing, Length(PassBy));
  for i:=0 to High(params) do
  begin
    passing[i]  := PassBy[i];
    argtypes[i] := Params[i];
  end;

  Result := TXprVar.Create(XType_Method.Create(Name, argtypes, passing, ResType, False), PtrInt(Addr), mpHeap);
  Self.AddManagedType(Result.VarType);
  Index := Self.Variables.Add(Result);
  if SystemDecl then NoteSystemVar(Index);

  exists := self.VarDecl[scope].Get(Xprcase(Name), declList);
  if exists then
    declList.Add(EncodeVarIndex(NameScopeDepth, Index))
  else
    declList.Init([EncodeVarIndex(NameScopeDepth, Index)]);

  Self.VarDecl[scope][Xprcase(Name)] := declList;
  NoteDeclared(DeclaredVars, Xprcase(Name), scope);
  Self.TrackNameScope(scope, Xprcase(Name));
end;

function TCompilerContext.AddExternalFunc(Addr: TExternalFunc; Name: string; const Params: array of XType; const PassBy: array of EPassBy; ResType: XType): TXprVar;
begin
  Result := Self.AddExternalFunc(TExternalProc(Addr), Name, Params, PassBy, ResType);
end;

function TCompilerContext.AddExternalMethod(Addr: TExternalProc;
  Name: string; SelfType: XType; const Params: array of XType;
  const PassBy: array of EPassBy; ResType: XType): TXprVar;
var
  i, Index: Int32;
  argtypes: XTypeArray;
  passing: TPassArgsBy;
  exists: Boolean;
  declList: XIntList = (FTop:0; Data:nil);
  method: XType_Method;
begin
  // Prepend SelfType as first param
  SetLength(argtypes, Length(Params) + 1);
  SetLength(passing,  Length(Params) + 1);
  argtypes[0] := SelfType;
  passing[0]  := pbRef;
  for i := 0 to High(Params) do
  begin
    argtypes[i+1] := Params[i];
    passing[i+1]  := PassBy[i];
  end;

  method := XType_Method.Create(Name, argtypes, passing, ResType, True); // True = TypeMethod
  method.RealParamcount := Length(Params) + 1;
  Self.AddManagedType(method);

  Result := TXprVar.Create(method, PtrInt(Addr), mpHeap);
  Index := Self.Variables.Add(Result);
  if SystemDecl then NoteSystemVar(Index);

  exists := self.VarDecl[scope].Get(XprCase(Name), declList);
  if exists then
    declList.Add(EncodeVarIndex(NameScopeDepth, Index))
  else
    declList.Init([EncodeVarIndex(NameScopeDepth, Index)]);

  Self.VarDecl[scope][XprCase(Name)] := declList;
  NoteDeclared(DeclaredVars, XprCase(Name), scope);
  Self.TrackNameScope(scope, XprCase(Name));
end;

function TCompilerContext.AddExternalMethod(Addr: TExternalFunc; Name: string; SelfType: XType; const Params: array of XType; const PassBy: array of EPassBy; ResType: XType): TXprVar;
begin
  Result := Self.AddExternalMethod(TExternalProc(Addr), Name, SelfType, Params, PassBy, ResType);
end;


function Bind(const Name: string; Ptr: Pointer): TNativeBinding;
begin
  Result.Name := Name;
  Result.Ptr  := Ptr;
  Result.IsOverload := False;
  Result.ParamTypes := nil;
end;

function BindOverload(const Name: string; Ptr: Pointer; const Params: array of XType): TNativeBinding;
var i: Int32;
begin
  Result.Name := Name;
  Result.Ptr  := Ptr;
  Result.IsOverload := True;
  SetLength(Result.ParamTypes, Length(Params));
  for i := 0 to High(Params) do
    Result.ParamTypes[i] := Params[i];
end;


procedure TCompilerContext.ParseNativeDecls(
  const Source: string;
  const Bindings: array of TNativeBinding);
var
  AST:      XTree_Node;
  i, j, k:  Int32;
  DeclList: XIntList;
  Decoded:  TEncodedVar;
  V:        TXprVar;
  M:        XType_Method;
  foundIdx: Int32;
  matched:  Boolean;
  oldJIT:   Int8;
begin
  // the ones with a body here (Abs, Move, ...) are the compiler's own code
  oldJIT := FSettings.JIT;
  FSettings.JIT := JIT_AUTO;
  try
    AST := Parse('__internal__', Self, Source);

    // Pass 1: register all types + function signatures + variables
    AST.Compile(NullResVar, [cfRootBody]);
  finally
    FSettings.JIT := oldJIT;
  end;

  // Patch: for each binding, find the exact registered var overload and overwrite
  // its Addr + MemPos. If it's a function, mark it as compiled.
  for i := 0 to High(Bindings) do
  begin
    if not VarDecl[scope].Get(XprCase(Bindings[i].Name), DeclList) then
      RaiseExceptionFmt('ParseNativeDecls: no symbol named "%s" found',
                        [Bindings[i].Name], CurrentDocPos);

    foundIdx := -1;

    // If specific parameters were provided, find the exact overload
    if Bindings[i].IsOverload then
    begin
      for j := 0 to DeclList.High do
      begin
        Decoded := DecodeVarIndex(DeclList.Data[j]);
        V := Variables.Data[Decoded.Index];
        if V.VarType is XType_Method then
        begin
          M := XType_Method(V.VarType);

          if M.RealParamcount = Length(Bindings[i].ParamTypes) then
          begin
            matched := True;
            for k := 0 to High(Bindings[i].ParamTypes) do
              if not M.Params[k].Equals(Bindings[i].ParamTypes[k]) then
              begin
                matched := False;
                break;
              end;

            if matched then
            begin
              foundIdx := Decoded.Index;
              break;
            end;
          end;
        end;
      end;
    end
    else
    begin
      Decoded := DecodeVarIndex(DeclList.Data[0]);
      foundIdx := Decoded.Index;
    end;

    if foundIdx = -1 then
      RaiseExceptionFmt('ParseNativeDecls: correct overload for "%s" not found',
                        [Bindings[i].Name], CurrentDocPos);

    V := Variables.Data[foundIdx];
    V.Addr   := PtrInt(Bindings[i].Ptr);
    V.MemPos := mpHeap;
    Variables.Data[foundIdx] := V;

    if V.VarType is XType_Method then
    begin
      // Prevent DelayedCompile from emitting wrapper bytecode for this exact method
      for j := 0 to High(DelayedNodes) do
        if (DelayedNodes[j] is XTree_Function) and
           (XTree_Function(DelayedNodes[j]).MethodVar.VarType = V.VarType) then
        begin
          XTree_Function(DelayedNodes[j]).FullyCompiled := True;
          break;
        end;
    end;
  end;

  // Pass 2: compile bodies of any non-patched (script-space) functions
  AST.DelayedCompile(NullResVar, [cfRootBody]);
end;

(*
  Marks the beginning of a code section that may contain patchable loop jumps.
  Pushes the current code size onto a stack, defining the start of the search range
  for RunPatch.
*)
procedure TCompilerContext.PreparePatch;
begin
  PatchPositions.Add(Self.CodeSize());
end;

(*
  Marks the end of a patching scope. Pops the last start position off the stack.
  This is crucial for correctly handling nested loops.
*)
procedure TCompilerContext.PopPatch;
begin
  if PatchPositions.Size = 0 then
    RaiseException('PopPatch called without a corresponding PreparePatch', CurrentDocPos);

  PatchPositions.PopFast(0);
end;

(*
  Scans the most recent code block (since the last PreparePatch) for a specific
  placeholder opcode (e.g., icJBREAK) and replaces it with a valid jump to the
  specified TargetAddr.
*)
procedure TCompilerContext.RunPatch(PlaceholderOp: EIntermediate; TargetAddr: PtrInt);
var
  i, patchStart: PtrInt;
begin
  if PatchPositions.Size = 0 then
    RaiseException('RunPatch called outside of a PreparePatch/PopPatch scope', CurrentDocPos);

  patchStart := PatchPositions.Data[PatchPositions.High];

  for i := patchStart to Intermediate.Code.High do
  begin
    if Intermediate.Code.Data[i].Code = PlaceholderOp then
    begin
      Intermediate.Code.Data[i].Code := icRELJMP;
      PatchJump(i, TargetAddr);
    end;
  end;
end;

procedure TCompilerContext.EmitReturnJump(DocPos: TDocPos);
begin
  SetLength(FReturnPatchList, Length(FReturnPatchList)+1);
  FReturnPatchList[High(FReturnPatchList)] := Self.Emit(GetInstr(icJMP,[NullVar]), DocPos, FSettings);
end;

procedure TCompilerContext.PatchReturnJumps();
var i: Int32;
begin
  for i := 0 to High(FReturnPatchList) do
    PatchJump(FReturnPatchList[i]);
  FReturnPatchList :=[];
end;

procedure TCompilerContext.EmitFinalizeScope(Flags: TCompilerFlags);
var
  managed: TXprVarList;
  i: Int32;
begin
  if cfNoCollect in Flags then Exit;
  managed := GetManagedDeclarations();
  for i := managed.High downto 0 do
    EmitFinalizeVar(managed.Data[i]);
end;

procedure TCompilerContext.EmitScopeCleanupTo(StopAtScope: SizeInt);
var
  s, i, j, k: Int32;
  xprVar: TXprVar;
  Decoded: TEncodedVar;
begin
  for s := Scope downto StopAtScope do
  begin
    with VarDecl[s] do
      for i := 0 to RealSize - 1 do
        for j := 0 to High(Items[i]) do
          for k := 0 to Items[i][j].val.High() do
          begin
            Decoded := DecodeVarIndex(Items[i][j].val.data[k]);
            //if Decoded.Depth > NameScopeDepth then Continue;

            xprVar := Variables.Data[Decoded.Index];
            if xprVar.IsTemporary then Continue;
            if xprVar.Reference  then Continue;
            if not xprVar.VarType.IsManagedType(Self) then Continue;
            EmitFinalizeVar(xprVar);
          end;
  end;
end;


function TCompilerContext.TempHighWater(): Int32;
begin
  Result := Self.Variables.Size;
end;

// Tells xpr.FrameInit where the variables and temps registered since HighWater
// lie in the frame of the function that starts with the icNEWFRAME given.
procedure TCompilerContext.NoteFrameVars(NewFrame: PtrInt; HighWater: Int32);
var
  i, n: Int32;
  V: TXprVar;
  Vars: TFrameVarArray;

  procedure Add(Addr, Size: Int64; Kind: EFrameVarKind);
  begin
    if (Addr < 0) or (Size <= 0) then Exit;
    Vars[n].Addr := Addr;
    Vars[n].Size := Size;
    Vars[n].Kind := Kind;
    Inc(n);
  end;

begin
  n := 0;
  SetLength(Vars, 4 * (Self.Variables.Size - HighWater));
  for i := HighWater to Self.Variables.High do
  begin
    V := Self.Variables.Data[i];
    if V.IsGlobal or (V.MemPos <> mpLocal) or (V.VarType = nil) then Continue;
    if V.Reference then
      Add(V.Addr, SizeOf(Pointer), fvPlain)
    else if V.VarType is XType_StaticArray then
    begin
      Add(V.Addr, V.VarType.Size(), fvStatic);
      Add(V.Addr - 3 * SizeOf(SizeInt), SizeOf(SizeInt), fvPlain); // base word
      Add(V.Addr - 2 * SizeOf(SizeInt), SizeOf(SizeInt), fvPlain); // refcount
      Add(V.Addr - 1 * SizeOf(SizeInt), SizeOf(SizeInt), fvPlain); // high
    end else
      Add(V.Addr, V.VarType.Size(), fvPlain);
  end;
  SetLength(Vars, n);

  n := Length(Intermediate.FrameVars);
  SetLength(Intermediate.FrameVars, n + 1);
  Intermediate.FrameVars[n] := Vars;
  Intermediate.Code.Data[NewFrame].Args[3].Arg := n + 1;
end;

procedure TCompilerContext.EmitAbandonedTempCleanup(HighWater: Int32);
var
  i,j: Int32;
  V: TXprVar;
begin
  { Walk every variable allocated during this statement. }
  for i := HighWater to Self.Variables.High do
  begin
    V := Self.Variables.Data[i];

    { Skip named variables - they are registered in VarDecl and collected
      at scope exit by GetManagedDeclarations + EmitFinalizeVar. }
    if not V.IsTemporary then Continue;

    { Skip reference variables - they do not own their data. }
    if V.Reference then Continue;

    if V.IsBorrowedRef then Continue;

    { Only managed types carry heap allocations that need releasing. }
    if not V.VarType.IsManagedType(Self) then Continue;

    Self.EmitCollect(V);
    // a handler finds nothing here: see EmitRaisedTempCleanup
    Self.Emit(GetInstr(icFILL, [V, Immediate(V.VarType.Size()), Immediate(0)]), CurrentDocPos(), FSettings);
    SetLength(StatementTemps, Length(StatementTemps) + 1);
    StatementTemps[High(StatementTemps)] := i;

    { Mark as borrowed so parent statements don't collect it again }
    Self.Variables.Data[i].IsBorrowedRef := True;
  end;
end;

// In a handler: releases what the statements since HighWater made and had not
// released when one of them raised, `f(new TNode())`.
procedure TCompilerContext.EmitRaisedTempCleanup(HighWater: Int32);
var
  i, n: Int32;
  V: TXprVar;
begin
  n := Length(StatementTemps);
  for i := 0 to n - 1 do
  begin
    if StatementTemps[i] < HighWater then Continue;
    V := Self.Variables.Data[StatementTemps[i]];
    Self.EmitCollect(V);
    Self.Emit(GetInstr(icFILL, [V, Immediate(V.VarType.Size()), Immediate(0)]), CurrentDocPos(), FSettings);
  end;
end;



// Exit, break and continue leave statements half done (an `if`, a `with`, a
// for-in): releases the temporaries those hold. Cleared too, since the code
// that releases them at the end of the statement may still run, for a break.
procedure TCompilerContext.EmitLeaveCleanup(Kind: EUnwindKind);
var
  k: Int32;
begin
  k := UnwindStack.High;
  while (k >= 0) and (UnwindStack.Data[k].Kind <> Kind) do Dec(k);
  if k >= 0 then EmitTempCleanup(UnwindStack.Data[k].FirstVar);
end;

procedure TCompilerContext.EmitTempCleanup(FirstVar: Int32);
var
  i: Int32;
  V: TXprVar;
begin
  for i := FirstVar to Self.Variables.High do
  begin
    V := Self.Variables.Data[i];
    if (not V.IsTemporary) or V.Reference or V.IsBorrowedRef or (V.VarType = nil) then Continue;
    if not V.VarType.IsManagedType(Self) then Continue;
    Self.EmitCollect(V);
    Self.Emit(GetInstr(icFILL, [V, Immediate(V.VarType.Size()), Immediate(0)]), CurrentDocPos(), FSettings);
  end;
end;

// Compiles a copy of a finally body for a way out of its try. The `with`
// subjects in scope there are those around the try, not where the exit is.
// A break, continue or return leaves an exception handler: the exception is
// handled, and released here as it is at the end of the handler
procedure TCompilerContext.EmitHandlerDone(const ExceptionVar: TXprVar);
begin
  Self.Emit(GetInstr(icUNSET_EXCEPTION), CurrentDocPos(), FSettings);
  Self.EmitCollect(ExceptionVar);
  Self.Emit(GetInstr(icFILL, [ExceptionVar, Immediate(ExceptionVar.VarType.Size()), Immediate(0)]), CurrentDocPos(), FSettings);
end;

procedure TCompilerContext.CompileFinally(const Item: TUnwindInfo; Flags: TCompilerFlags);
var
  Saved: TWithStack;
  Node: XTree_Node;
  i: Int32;
begin
  Saved := WithStack;
  WithStack.Init([]);
  for i := 0 to Item.WithDepth - 1 do WithStack.Add(Saved.Data[i]);
  Node := Item.FinallyBody.Copy();
  try
    Node.Compile(NullVar, Flags);
  finally
    Node.Free();
    WithStack := Saved;
  end;
end;

(*
  Extracts the latest docpos
*)
function TCompilerContext.CurrentDocPos(): TDocPos;
begin
  Result := FEmptySectionPos;
  if Self.Intermediate.DocPos.Size > 0 then
    Result :=  Self.Intermediate.DocPos.Data[Self.Intermediate.DocPos.High];
end;

// A record with a managed field, or a static array of managed items
function TCompilerContext.IsManagedRecord(ARec: XType): Boolean;
var
  i: Int32;
  Rec: XType_Record;
begin
  Result := False;
  if ARec is XType_StaticArray then
  begin
    ARec := XType_StaticArray(ARec).ItemType;
    Exit((ARec <> nil) and ARec.IsManagedType(Self));
  end;
  if not(ARec is XType_Record) then
    RaiseException('This is illegal', CurrentDocPos);

  Rec := ARec as XType_Record;
  if Rec = nil then Exit; // Safety check
  for i:=0 to Rec.FieldTypes.High do
  begin
    if Rec.FieldTypes.Data[i] = nil then Continue; // Skip nil fields

    if Rec.FieldTypes.Data[i].IsManagedType(Self) then Exit(True);
  end;
end;

procedure TCompilerContext.EmitFinalizeVar(VarToFinalize: TXprVar; ForceGlobal:Boolean=False);
var
  doJmpVar: TXprVar;
  noCollect: PtrInt;
  hasNullCheck: Boolean;
begin
  // Only managed types need finalization, and ref arguments dont need finalization
  // references also includes result var. [XXX: GLOBAL, NONLOCAL]
  if (not VarToFinalize.VarType.IsManagedType(Self)) or (VarToFinalize.Reference) or
     (VarToFinalize.IsGlobal and not ForceGlobal) then
    Exit;

  //XXX {this triggers leaking}
  //if not VarToFinalize.InCurrentScope(Self) then
  //  Exit;

  // NOT NEEDED, JUST A SHORTCUT
  if VarToFinalize.VarType is XType_Pointer then
    noCollect := Self.Emit(GetInstr(icJNIL, [VarToFinalize.IfRefDeref(Self), NullVar]), Self.CurrentDocPos(), Self.FSettings);

  // XXX, special.. maybe not.. few percent faster
  if VarToFinalize.VarType.BaseType = xtArray then
  begin
    with XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'SetLen', Self, CurrentDocPos),[XTree_Int.Create('0', Self, CurrentDocPos)], Self, CurrentDocPos) do
    try
      SelfExpr := XTree_VarStub.Create(VarToFinalize.IfRefDeref(Self), Self, CurrentDocPos);
      Compile(NullResVar,[]);
    finally
      Free();
    end;
  end else
    with XTree_Invoke.Create(XTree_Identifier.Create('Collect', Self, CurrentDocPos),[], Self, CurrentDocPos) do
    try
      SelfExpr := XTree_VarStub.Create(VarToFinalize.IfRefDeref(Self), Self, CurrentDocPos);
      Compile(NullResVar,[]);
    finally
      Free();
    end;

  // the next pass of a loop finds no object here, neither in a record's fields
  if VarToFinalize.VarType.BaseType in [xtClass, xtRecord] then
      Self.Emit(
        GetInstr(icFILL,[VarToFinalize,
                          Immediate(VarToFinalize.VarType.Size()),
                          Immediate(0)]),
        CurrentDocPos(), FSettings);

  // jump to here
  if VarToFinalize.VarType is XType_Pointer then
    Self.PatchJump(noCollect);
end;

procedure TCompilerContext.EmitCollect(VarToFinalize: TXprVar);
var
  doJmpVar: TXprVar;
  noCollect: PtrInt;
  hasNullCheck: Boolean;
begin
  // Only managed types need finalization, and references dont touch refcounting system.
  if (not VarToFinalize.VarType.IsManagedType(Self)) then
    Exit;

  // NOT NEEDED, JUST A SHORTCUT
  if VarToFinalize.VarType is XType_Pointer then
    noCollect := Self.Emit(GetInstr(icJNIL, [VarToFinalize.IfRefDeref(Self), NullVar]), Self.CurrentDocPos(), Self.FSettings);

  if VarToFinalize.VarType is XType_Array then
  begin
    with XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'SetLen', Self, CurrentDocPos),[XTree_Int.Create('0', Self, CurrentDocPos)], Self, CurrentDocPos) do
    try
      SelfExpr := XTree_VarStub.Create(VarToFinalize.IfRefDeref(Self), Self, CurrentDocPos);
      Compile(NullResVar,[]);
    finally
      Free();
    end;
  end else
    with XTree_Invoke.Create(XTree_Identifier.Create('Collect', Self, CurrentDocPos),[], Self, CurrentDocPos) do
    try
      SelfExpr := XTree_VarStub.Create(VarToFinalize.IfRefDeref(Self), Self, CurrentDocPos);
      Compile(NullResVar,[]);
    finally
      Free();
    end;

  // jump to here
  if VarToFinalize.VarType is XType_Pointer then
    Self.PatchJump(noCollect);
end;

// Takes or gives up a reference on every item of a static array: a few one by
// one, more in a loop
procedure TCompilerContext.EmitStaticRefs(Arr: TXprVar; Inc: Boolean);
const
  UNROLLED = 8;
var
  T: XType_StaticArray;
  Item, Base, Ptr, Left, More: TXprVar;
  i: Int32;
  Start: PtrInt;

  procedure OnItem();
  begin
    if Inc then Self.EmitIncref(Item) else Self.EmitDecref(Item);
  end;

begin
  T := XType_StaticArray(Arr.VarType);
  if (T.Count <= UNROLLED) and not Arr.Reference then
  begin
    for i := 0 to T.Count - 1 do
    begin
      Item := Arr;
      Item.VarType := T.ItemType;
      Item.Addr := Arr.Addr + i * T.ItemType.Size();
      OnItem();
    end;
    Exit;
  end;

  Ptr := GetTempVar(GetType(xtPointer));
  Base := Arr;
  if Arr.Reference then
  begin
    Base.Reference := False;
    Base.VarType := Ptr.VarType;
    Self.Emit(GetInstr(icMOV, [Ptr, Base]), CurrentDocPos(), FSettings);
  end else
    Self.Emit(GetInstr(icADDR, [Ptr, Base, Immediate(T.Size()), Immediate(0)]), CurrentDocPos(), FSettings);
  Left := GetTempVar(GetType(xtInt));
  Self.Emit(GetInstr(icMOV, [Left, RegConst(Int64(T.Count))]), CurrentDocPos(), FSettings);

  System.Inc(BasicBlockID); // the loop comes back here
  Start := CodeSize();
  Item := Ptr;
  Item.Reference := True;
  Item.VarType := T.ItemType;
  OnItem();
  Self.Emit(GetInstr(icADD, [Ptr, RegConst(Int64(T.ItemType.Size())), Ptr]), CurrentDocPos(), FSettings);
  Self.Emit(GetInstr(icSUB, [Left, RegConst(Int64(1)), Left]), CurrentDocPos(), FSettings);
  More := GetTempVar(GetType(xtBool));
  Self.Emit(GetInstr(icGT, [Left, RegConst(Int64(0)), More]), CurrentDocPos(), FSettings);
  Self.Emit(GetInstr(icJNZ, [More, RelAddr(Start)]), CurrentDocPos(), FSettings);
end;

procedure TCompilerContext.EmitDecref(VarToDecref: TXprVar);
var
  i: Int32;
  RecType: XType_Record;
  FieldVar: TXprVar;
  FieldNode, VarNode: XTree_Node;
begin
  // --- Pre-condition Checks ---
  // If the variable's type isn't managed, there's nothing to do.
  if not VarToDecref.VarType.IsManagedType(Self) then
    Exit;

  case VarToDecref.VarType.BaseType of
    xtArray, xtAnsiString, xtUnicodeString, xtClass:
    begin
      Self.Emit(GetInstr(icDECLOCK, [VarToDecref.IfRefDeref(Self)]), Self.CurrentDocPos, Self.FSettings);
    end;

    xtRecord:
    if VarToDecref.VarType is XType_StaticArray then
      Self.EmitStaticRefs(VarToDecref, False)
    else
    begin
      // recursive to find arrays
      RecType := VarToDecref.VarType as XType_Record;
      VarNode := XTree_VarStub.Create(VarToDecref, Self, CurrentDocPos);
      try
        for i := 0 to RecType.FieldTypes.High do
        begin
          if RecType.FieldTypes.Data[i].IsManagedType(Self) and not RecType.IsOverlaid(i) then
          begin
            FieldNode := XTree_Field.Create(VarNode,
              XTree_Identifier.Create(RecType.FieldNames.Data[i], Self, CurrentDocPos),
              Self, CurrentDocPos);
            try
              FieldVar := FieldNode.Compile(NullResVar,[]);
              Self.EmitDecref(FieldVar); // Recursive call
            finally
              FieldNode.Free;
            end;
          end;
        end;
      finally
        VarNode.Free;
      end;
    end;
  end;
end;

procedure TCompilerContext.EmitIncref(VarToIncref: TXprVar);
var
  i: Int32;
  RecType: XType_Record;
  FieldVar: TXprVar;
  FieldNode, VarNode: XTree_Node;
begin
  if not VarToIncref.VarType.IsManagedType(Self) then
    Exit;

  case VarToIncref.VarType.BaseType of
    xtArray, xtAnsiString, xtUnicodeString, xtClass:
    begin
      Self.Emit(GetInstr(icINCLOCK, [VarToIncref.IfRefDeref(Self)]), Self.CurrentDocPos, Self.FSettings);
    end;

    xtRecord:
    if VarToIncref.VarType is XType_StaticArray then
      Self.EmitStaticRefs(VarToIncref, True)
    else
    begin
      RecType := VarToIncref.VarType as XType_Record;
      VarNode := XTree_VarStub.Create(VarToIncref, Self, CurrentDocPos);
      try
        for i := 0 to RecType.FieldTypes.High do
        begin
          if RecType.FieldTypes.Data[i].IsManagedType(Self) and not RecType.IsOverlaid(i) then
          begin
            FieldNode := XTree_Field.Create(VarNode,
              XTree_Identifier.Create(RecType.FieldNames.Data[i], Self, CurrentDocPos),
              Self, CurrentDocPos);
            try
              FieldVar := FieldNode.Compile(NullResVar,[]);
              Self.EmitIncref(FieldVar); // Safely recursive call
            finally
              FieldNode.Free;
            end;
          end;
        end;
      finally
        VarNode.Free;
      end;
    end;
  end;
end;


// In the implementation section:
// What native code passes to a function of type Sig that it calls. It lives as
// long as the bytecode.
function TCompilerContext.NewCallbackInfo(Sig: XType; ABI: Int32): Pointer;
var
  Info: PXprCallbackTypeInfo;
  Method: XType_Method;
  i, First: Int32;
begin
  Method := Sig as XType_Method;
  Info := AllocMem(SizeOf(TXprCallbackTypeInfo));
  Intermediate.AddNativeImport(Info);
  if Method.RealParamcount > Length(Info^.ArgTypes) then
    RaiseException('Too many parameters for a native callback', CurrentDocPos);

  Info^.ABI      := TFFIABI(ABI);
  Info^.ArgCount := Method.RealParamcount;
  First := Length(Method.Params) - Info^.ArgCount; // no Self, as in XprBuildImport
  for i := 0 to Info^.ArgCount - 1 do
  begin
    // a ref parameter comes as the address of the variable
    Info^.ArgIsRef[i] := Method.Passing[First + i] = pbRef;
    if Info^.ArgIsRef[i] then
      Info^.ArgTypes[i] := xtPointer
    else
      Info^.ArgTypes[i] := Method.Params[First + i].BaseType;
    Info^.ArgSizes[i] := XprTypeSize[Info^.ArgTypes[i]];
  end;

  Info^.HasReturn := (Method.ReturnType <> nil) and (Method.ReturnType.BaseType <> xtUnknown);
  if Info^.HasReturn then
  begin
    Info^.RetType := Method.ReturnType.BaseType;
    Info^.RetSize := XprTypeSize[Info^.RetType];
  end;
  Result := Info;
end;

// An Express function is a position in the bytecode, which native code cannot
// call. Where one with a calling convention becomes a pointer, or a routine
// type with one, it is the address of its native callback instead. Any other
// value is returned as it is.
function TCompilerContext.EmitNativePointer(Func: TXprVar; TargetType: XType; DocPos: TDocPos): TXprVar;
var
  Method: XType_Method;
  Info: PXprCallbackTypeInfo;
  Conv, Wanted, FuncName: string;
  i: Int32;

  procedure CheckPlain(T: XType; const What: string);
  begin
    if (T <> nil) and (T.BaseType = xtUnknown) then
      RaiseExceptionFmt('Undefined type "%s" in %s of %s', [T.Name, What, FuncName], DocPos);
    if (T <> nil) and
       (T.IsManagedType(Self) or (T is XType_StaticArray) or (T.BaseType = xtRecord)) then
      RaiseExceptionFmt('%s cannot be called from native code: %s is a `%s`. Use a pointer or a ref parameter',
        [FuncName, What, T.ToString()], DocPos);
  end;

begin
  Result := Func;
  if (TargetType = nil) or not (Func.VarType is XType_Method) then Exit;
  Method := XType_Method(Func.VarType);

  if Method.Name <> '' then FuncName := '`' + Method.Name + '`'
  else                      FuncName := 'A `' + Method.ToString() + '`';

  if Method.BaseType = xtExternalMethod then
  begin
    if (TargetType is XType_Method) and (TargetType.BaseType = xtMethod) then
      RaiseExceptionFmt('%s is a native routine, and cannot be used as a `%s`: that type has no calling convention',
        [FuncName, TargetType.ToString()], DocPos);
    Exit;
  end;
  if Method.BaseType <> xtMethod then Exit;

  Conv := ConventionName(Method.CallingConvention);
  if (TargetType is XType_Method) and (TargetType.BaseType = xtExternalMethod) then
  begin
    Wanted := ConventionName(XType_Method(TargetType).CallingConvention);
    if Conv = '' then
      RaiseExceptionFmt('%s has no calling convention, so native code cannot call it: declare it `%s`',
        [FuncName, XType_Method(TargetType).CallingConvention], DocPos);
    if Conv <> Wanted then
      RaiseExceptionFmt('%s is `%s`, but a `%s` function is expected',
        [FuncName, Method.CallingConvention, XType_Method(TargetType).CallingConvention], DocPos);
  end
  else if (TargetType.BaseType <> xtPointer) or (Conv = '') then
    Exit;

  if Method.ClassMethod then
    RaiseExceptionFmt('%s is a virtual method, which native code cannot call', [FuncName], DocPos);
  if Length(Method.Params) > Method.RealParamcount then
    RaiseExceptionFmt('%s uses variables of the function around it (`%s`): make its pointer with create_callback, from a lambda',
      [FuncName, Method.ParamNames[Method.RealParamcount]], DocPos);
  for i := 0 to Method.RealParamcount - 1 do
    ResolveToFinalType(Method.Params[i]);
  if Method.ReturnType <> nil then
    ResolveToFinalType(Method.ReturnType);
  for i := 0 to Method.RealParamcount - 1 do
    if Method.Passing[i] <> pbRef then
      CheckPlain(Method.Params[i], 'parameter ' + IntToStr(i + 1));
  CheckPlain(Method.ReturnType, 'the result');

  Info := NewCallbackInfo(Method, Ord(StrToABI(Conv)));
  Info^.Shared := True;

  Func := Func.IfRefDeref(Self);
  if Func.IsGlobal and IsInsideFunction() then Func.MemPos := mpGlobal;
  Result := GetTempVar(TargetType);
  Self.Emit(GetInstr(icCREATE_CALLBACK, [Func, Immediate(PtrInt(Info)), Result]), DocPos, FSettings);
end;

// The type of a pointer to the routine that native code can call, which is what
// addr(Cmp) gives; nil when the routine has no calling convention.
function TCompilerContext.NativePointerType(Routine: XType): XType;
var
  Method: XType_Method;
  n: Int32;
begin
  Result := nil;
  if not (Routine is XType_Method) or (Routine is XType_Lambda) then Exit;
  if Routine.BaseType = xtExternalMethod then Exit(Routine);

  Method := XType_Method(Routine);
  if (Method.BaseType <> xtMethod) or Method.ClassMethod or
     (ConventionName(Method.CallingConvention) = '') then Exit;

  // hidden parameters are left out: EmitNativePointer refuses such a routine
  n := Method.RealParamcount;
  Result := XType_Method.Create('', System.Copy(Method.Params, 0, n), System.Copy(Method.Passing, 0, n),
                                Method.ReturnType, False);
  XType_Method(Result).CallingConvention := Method.CallingConvention;
  Result.BaseType := xtExternalMethod;
  AddManagedType(Result);
end;

function TCompilerContext.EmitUpcastIfNeeded(VarToCast: TXprVar; TargetType: XType; DerefIfUpcast: Boolean): TXprVar;
var
  InstrCast: EIntermediate;
  TempVar: TXprVar;
begin
  Assert(TargetType <> nil, 'Unknown target type');
  Result := VarToCast;

  // soft failure - danger
  if not TargetType.CanAssign(VarToCast.VarType) then
    Exit();

  if DerefIfUpcast and VarToCast.Reference then
    VarToCast := VarToCast.DerefToTemp(Self);

  VarToCast := EmitNativePointer(VarToCast, TargetType, CurrentDocPos);
  Result := VarToCast;

  if (VarToCast.VarType.BaseType = TargetType.BaseType) and
     (VarToCast.VarType.BaseType <> xtPointer) then
    Exit(VarToCast);

  // reinterpret?
  if (TargetType is XType_Ordinal) and (BaseIntType(VarToCast.VarType.BaseType) = BaseIntType(TargetType.BaseType)) then
  begin
    Result.VarType := TargetType;
    Exit;
  end;

  if (VarToCast.VarType.BaseType = xtPointer) and (TargetType.BaseType = xtPointer) then
  begin
    if (XType_Pointer(TargetType).ItemType = nil) and (XType_Pointer(VarToCast.VarType).ItemType = nil) then
      Exit;

    if (XType_Pointer(TargetType).ItemType <> nil) and (XType_Pointer(VarToCast.VarType).ItemType <> nil) then
      if XType_Pointer(TargetType).ItemType.BaseType = XType_Pointer(VarToCast.VarType).ItemType.BaseType then
        Exit;
  end;

  // Maybe upcast
  if VarToCast.VarType.BaseType <> TargetType.BaseType then
  begin
    // true dynamic cast
    if DerefIfUpcast and VarToCast.Reference then
      VarToCast := VarToCast.DerefToTemp(Self);

    TempVar := Self.GetTempVar(TargetType);

    InstrCast := TargetType.EvalCode(op_Asgn, VarToCast.VarType);
    if InstrCast = icNOOP then
      RaiseExceptionFmt(eNotCompatible3+' in upcasting',[OperatorToStr(op_Asgn), BT2S(TargetType.BaseType), BT2S(VarToCast.VarType.BaseType)], CurrentDocPos);

    Self.Emit(GetInstr(InstrCast,  [TempVar, VarToCast]), CurrentDocPos, Self.FSettings);
    Exit(TempVar);
  end;

  Result := VarToCast;
end;

procedure TCompilerContext.VarToDefault(TargetVar: TXprVar);
var
  MagicNode: XTree_Node;
  DefaultIntrinsic: XTree_Invoke;
  VarStub: XTree_VarStub;
begin
  // Cannot default a nil or non-local variable. (also block references?)
  if (TargetVar = NullResVar) or (TargetVar.MemPos <> mpLocal) then
    Exit;

  // 1. Retrieve the prototype 'default' intrinsic node from the global map.
  if not MagicMethods.Get('default', MagicNode) then
    RaiseException('Internal compiler error: "default" magic intrinsic not registered.', NoDocPos);

  VarStub := XTree_VarStub.Create(TargetVar, Self, Self.CurrentDocPos);
  try
    DefaultIntrinsic := XTree_Invoke(MagicNode);
    DefaultIntrinsic.FContext := Self;
    DefaultIntrinsic.FDocPos  := Self.CurrentDocPos;
    DefaultIntrinsic.Method   := nil; // Not needed, the type itself is the dispatcher
    DefaultIntrinsic.SelfExpr := nil;
    DefaultIntrinsic.FResType := nil;
    DefaultIntrinsic.FResTypeHint := nil;

    SetLength(DefaultIntrinsic.Args, 1);
    DefaultIntrinsic.Args[0] := VarStub;
    DefaultIntrinsic.Compile(NullResVar,[]);
  finally
    // The VarStub is owned by the intrinsic's Args array, but since the
    // intrinsic node is a reused prototype, we must free the stub manually.
    VarStub.Free;
    DefaultIntrinsic.Args :=[];
  end;
end;

procedure TCompilerContext.EmitRangeCheck(ArrVar, IndexVar, ExceptionVar: TXprVar; DocPos: TDocPos);
begin
  Self.Emit(GetInstr(icBCHK,[ArrVar, IndexVar, ExceptionVar]), DocPos, Self.FSettings);
end;

function TCompilerContext.GetManagedDeclarations(): TXprVarList;
var
  i,j,k: Int32;
  xprVar: TXprVar;
  Decoded: TEncodedVar;
begin
  Result.Init([]);
  // looks crazy, but it's not that bad

  with Self.VarDecl[scope] do
    for i:=0 to RealSize-1 do
      for j:=0 to High(Items[i]) do
        for k:=0 to Items[i][j].val.High() do
        begin
          Decoded := DecodeVarIndex(Items[i][j].val.data[k]);
          //if Decoded.Depth > NameScopeDepth then Continue;

          xprVar := Self.Variables.Data[Decoded.Index];

          if (xprVar.VarType.IsManagedType(Self)) then
            Result.Add(xprVar);
        end;
end;

// The managed globals of one unit. What is not in a unit's globals (a variable
// of the host) counts as the program's.
function TCompilerContext.GetGlobalManagedDeclarations(UnitID: Int32): TXprVarList;
var i,j,k,s,Owner: Int32; xprVar: TXprVar; Decoded: TEncodedVar;
begin
  Result.Init([]);
  for s:=GLOBAL_SCOPE to High(Self.VarDecl) do
  begin
    if Self.IsInsideFunction(s) then
      break;

    with Self.VarDecl[s] do
      for i := 0 to RealSize-1 do
        for j := 0 to High(Items[i]) do
          for k := 0 to Items[i][j].val.High() do
          begin
            Decoded := DecodeVarIndex(Items[i][j].val.data[k]);
            xprVar := Self.Variables.Data[Decoded.Index];
            Owner := 1;
            if xprVar.MemPos in [mpLocal, mpGlobal] then Owner := UnitOfAddr(xprVar.Addr);
            if (Owner = UnitID) and xprVar.VarType.IsManagedType(Self) then
              Result.Add(xprVar);
          end;
  end;
end;

function TCompilerContext.GetClosureVariables(): TVarList;
var
  i,j,k,s: Int32;
  xprVar: TNamedVar;
  Decoded: TEncodedVar;
begin
  Result.Init([]);

  for s := Scope downto 1 do
  begin
    with Self.VarDecl[s] do
      for i := 0 to RealSize-1 do
        for j := 0 to High(Items[i]) do
        begin
          xprVar.XprVar := NullVar;
          for k := 0 to Items[i][j].val.High do
          begin
            Decoded := DecodeVarIndex(Items[i][j].val.data[k]);
            if Decoded.Depth <= NameScopeDepth then
            begin
              xprVar.XprVar := Self.Variables.Data[Decoded.Index];
              break;
            end;
          end;
          if xprVar.XprVar = NullVar then continue;
          xprVar.Name := Items[i][j].key;
          Result.Add(xprVar);
        end;

    break; // Only capture from the immediate parent scope level
  end;
end;



function TCompilerContext.GetConversionCost(FromType, ToType: XType): Int32;
var
  FromMethod, ToMethod: XType_Method;
  castCandidate: TXprVar;
  testList: TXprVarList;
  i: Int32;

  // an `operator :=` that is marked autocast
  function Autocast(): Int32;
  begin
    Result := -1;
    // (one step only: looking for the cast must not look for casts itself)
    if FInAutocast then Exit;
    FInAutocast := True;
    try
      castCandidate := Self.ResolveMethod('__asgn__', [ToType, FromType], nil, nil, [], NoDocPos);
    finally
      FInAutocast := False;
    end;
    if (castCandidate <> NullResVar) and
       (castCandidate.VarType is XType_Method) and
       XType_Method(castCandidate.VarType).IsAutocast then
      Result := 99999;
  end;

begin
  if FromType.Equals(ToType) then
    Exit(0);

  // --- Pascal's sized booleans and short strings ---
  if (FromType is XType_WideBool) or (ToType is XType_WideBool) then
  begin
    if ((FromType is XType_WideBool) or (FromType.BaseType = xtBool)) and
       ((ToType is XType_WideBool) or (ToType.BaseType = xtBool)) then
    begin
      if ToType.Size() >= FromType.Size() then Exit(10 + ToType.Size() - FromType.Size());
      Exit(20 + FromType.Size() - ToType.Size());
    end;
    Exit(Autocast());
  end;
  if (FromType is XType_ShortString) or (ToType is XType_ShortString) then
  begin
    if ToType is XType_ShortString then
    begin
      if FromType is XType_ShortString then Exit(10);
      if FromType.BaseType = xtAnsiString then Exit(70);
      if FromType is XType_Char then Exit(80);
      Exit(-1);
    end;
    if ToType.BaseType = xtAnsiString then Exit(20);
    if ToType.BaseType = xtUnicodeString then Exit(30);
    Exit(Autocast());
  end;

  // --- String conversions ---
  if (FromType is XType_String) or (ToType is XType_String) then
  begin
    if (FromType is XType_Char) and (ToType is XType_String) then
      Exit(50); // allowed via bcCh2Str, less preferred than Char overload
    if FSettings.PascalInts and (FromType is XType_String) and (ToType is XType_String) and ToType.CanAssign(FromType) then
      Exit(60); // Pascal's String and UnicodeString
    if (FromType.BaseType = xtPointer) and (XType_Pointer(FromType).ItemType = nil) and
       (ToType is XType_String) then
    begin
      if FSettings.PascalInts then Exit(250); // no text at all in FPC: a class or a pointer comes first
      Exit(10); // nil -> String
    end;
    if (FromType is XType_String) and (ToType.BaseType = xtPointer) and
       (XType_Pointer(ToType).ItemType = nil) then
      Exit(200); // String -> untyped Pointer
    Exit(Autocast());
  end;

  // --- Class conversions (check BEFORE pointer logic) ---
  if (FromType is XType_Class) or (ToType is XType_Class) then
  begin
    if (FromType is XType_Class) and (ToType is XType_Class) and ToType.CanAssign(FromType) then
      Exit(5);
    if (FromType.BaseType = xtPointer) and (XType_Pointer(FromType).ItemType = nil) and
       (ToType is XType_Class) then
      Exit(10); // nil -> Class
    if (FromType is XType_Class) and (ToType.BaseType = xtPointer) and
       (XType_Pointer(ToType).ItemType = nil) then
      Exit(200); // Class -> untyped Pointer
    Exit(Autocast());
  end;

  // --- Callable conversions (check BEFORE pointer logic) ---
  if (FromType is XType_Method) or (FromType is XType_Lambda) or
     (ToType is XType_Method) or (ToType is XType_Lambda) then
  begin
    if (FromType.BaseType = xtPointer) and (XType_Pointer(FromType).ItemType = nil) then
      Exit(10); // nil -> method/lambda
    if ((FromType is XType_Method) or (FromType is XType_Lambda)) and
       (ToType.BaseType = xtPointer) and (XType_Pointer(ToType).ItemType = nil) then
      Exit(200); // callable -> untyped Pointer
    if ToType.CanAssign(FromType) then
    begin
      if ToType.BaseType in XprIntTypes then Exit(300); // its address as a number, last of all
      Exit(10);
    end;
    Exit(-1);
  end;

  // --- Array conversions (check BEFORE pointer logic) ---
  if (FromType is XType_Array) or (ToType is XType_Array) then
  begin
    if (FromType is XType_Array) and (ToType is XType_Array) and FromType.Equals(ToType) then
      Exit(0);
    if (FromType.BaseType = xtPointer) and (XType_Pointer(FromType).ItemType = nil) and
       (ToType is XType_Array) then
      Exit(10); // nil -> array
    if (FromType is XType_Array) and (ToType.BaseType = xtPointer) and
       (XType_Pointer(ToType).ItemType = nil) then
      Exit(200); // array -> untyped Pointer
    Exit(Autocast());
  end;

  // --- Raw pointer logic (only pure xtPointer) ---
  if (FromType.BaseType = xtPointer) and (ToType.BaseType = xtPointer) then
  begin
    // nil is assignable to any pointer (a plain one first)
    if (XType_Pointer(FromType).ItemType = nil) then
      if (XType_Pointer(ToType).ItemType = nil) and not (ToType is XType_ClassRef) then Exit(0) else Exit(1);

    if (XType_Pointer(ToType).ItemType = nil) then
      Exit(200); // "wild" pointer, less ideal, but still legal

    Result := GetConversionCost(XType_Pointer(FromType).ItemType,
                                XType_Pointer(ToType).ItemType);
    // (^Char is no ^UInt8, though a Char is a number)
    if (Result > 0) and not ToType.CanAssign(FromType) then Result := -1;
    Exit;
  end;

  // pointer := anything else is not permitted autocast in a call.
  if (ToType is XType_Pointer) then
    Exit(-1);

  // a set of the same elements in another size
  if (ToType is XType_Set) and XType_Set(ToType).Converts(FromType) then
    Exit(10);

  // --- Integer widening ---
  if (FromType.BaseType in XprIntTypes) and (ToType.BaseType in XprIntTypes) and
     (FromType.Size < ToType.Size) then
  begin
    // (the closest size comes first: an Int8 is an Int32 before it is an Int64)
    Result := 8;
    i := FromType.Size;
    while i < ToType.Size do
    begin
      i := i * 2;
      Inc(Result);
    end;
    if (FromType.BaseType in XprSignedInts) = (ToType.BaseType in XprSignedInts) then Exit;
    if ToType.BaseType in XprSignedInts then Exit(Result + 3);
    Exit(150); // a negative value does not fit: after Int -> Float
  end;

  // --- Float widening ---
  if (FromType.BaseType in XprFloatTypes) and (ToType.BaseType in XprFloatTypes) and
     (FromType.Size < ToType.Size) then
    Exit(10);

  // --- UInt64 → Int64: only a float loses digits ---
  if (FromType.BaseType = xtUInt64) and (ToType.BaseType = xtInt64) then
    Exit(90);

  // --- Pascal: any whole number type comes before a float ---
  if FSettings.PascalInts and (FromType.BaseType in XprIntTypes) and (ToType.BaseType in XprIntTypes) and
     (FromType.Size > ToType.Size) then
  begin
    Result := 92;
    i := ToType.Size;
    while i < FromType.Size do
    begin
      i := i * 2;
      Inc(Result);
    end;
    if (FromType.BaseType in XprSignedInts) <> (ToType.BaseType in XprSignedInts) then Inc(Result, 4);
    Exit;
  end;

  // --- Int → Float ---
  if (FromType.BaseType in XprIntTypes) and (ToType.BaseType in XprFloatTypes) then
    Exit(100);

  // --- Fallback ---
  if ToType.CanAssign(FromType) then
  begin
    // a number for a Bool or a Char: another number type comes first
    if (ToType.BaseType in XprBoolTypes + XprCharTypes) <> (FromType.BaseType in XprBoolTypes + XprCharTypes) then
      Exit(300);
    // an address for a number: a Pointer comes first
    if (ToType.BaseType in XprIntTypes) and (FromType.BaseType in XprPointerTypes) then
      Exit(300);
    Exit(200);
  end;

  // --- Autocast [operator overload] ---
  Result := Autocast();
end;

function TCompilerContext.GenerateIntrinsics(Name: string; Arguments: array of XType; SelfType: XType; CompileAs: string = ''): XTree_Node;
var
  CURRENT_SCOPE, CleanScope, i: Int32;
  SavedDecl: Boolean;
  SavedMiniCtx: TMiniContext;
begin
  Result := nil;
  TTypeIntrinsics(TypeIntrinsics).FContext := Self;
  // a set's own operations come first: Len, ToStr and Contains mean something else for it
  if SelfType is XType_Set then
    Result := (TypeIntrinsics as TTypeIntrinsics).GenerateSetOp(Name, SelfType, Arguments);
  if (Result = nil) and (Pos(LAPE_STR, Name) = 1) then
    Result := (TypeIntrinsics as TTypeIntrinsics).GenerateLapeStr(Name, SelfType, Arguments)
  else if Result = nil then
  case XprCase(Name) of
    // Core
    '_refcnt': Result := (TypeIntrinsics as TTypeIntrinsics).GenerateRefcount(SelfType, Arguments);
    'high'   : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateHigh(SelfType, Arguments);
    'len'    : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateLen(SelfType, Arguments);
    'length' : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateLen(SelfType, Arguments);
    'low'    : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateLow(SelfType, Arguments);
    'setlen' : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateSetLen(SelfType, Arguments);
    'collect': Result := (TypeIntrinsics as TTypeIntrinsics).GenerateCollect(SelfType, Arguments);
    'tostr'  : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateToStr(SelfType, Arguments);
    'default': Result := (TypeIntrinsics as TTypeIntrinsics).GenerateDefault(SelfType, Arguments);
    'next'   : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateNext(SelfType, Arguments);
    'prev'   : Result := (TypeIntrinsics as TTypeIntrinsics).GeneratePrev(SelfType, Arguments);

    '__passign__'  : Result := (TypeIntrinsics as TTypeIntrinsics).GeneratePtrAssign(SelfType, Arguments, CompileAs);
    '__pdispose__' : Result := (TypeIntrinsics as TTypeIntrinsics).GeneratePtrDispose(SelfType, Arguments, CompileAs);
    '__eq__'       : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateEq(SelfType, Arguments);
    '__neq__'      : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateNeq(SelfType, Arguments);

    'append'  : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateAppend(SelfType, Arguments);
    '__appendrange__': Result := (TypeIntrinsics as TTypeIntrinsics).GenerateAppendRange(SelfType, Arguments);
    'pop'     : Result := (TypeIntrinsics as TTypeIntrinsics).GeneratePop(SelfType, Arguments);
    'slice'   : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateSlice(SelfType, Arguments);
    'copy'    : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateCopy(SelfType, Arguments);
    'contains': Result := (TypeIntrinsics as TTypeIntrinsics).GenerateContains(SelfType, Arguments);
    'indexof' : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateIndexOf(SelfType, Arguments);
    'delete'  : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateDelete(SelfType, Arguments);
    'insert'  : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateInsert(SelfType, Arguments);
    'remove'  : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateRemove(SelfType, Arguments);
    'reverse' : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateReverse(SelfType, Arguments);
    'reversed': Result := (TypeIntrinsics as TTypeIntrinsics).GenerateReversed(SelfType, Arguments);
    'concat'  : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateConcat(SelfType, Arguments);

    'insertionsort': Result := (TypeIntrinsics as TTypeIntrinsics).GenerateInsertionSort(SelfType, Arguments);

    'sort':
      if Length(Arguments) = 0 then
        Result := (TypeIntrinsics as TTypeIntrinsics).GenerateSort(SelfType, Arguments)
      else
        Result := (TypeIntrinsics as TTypeIntrinsics).GenerateSortOneArg(SelfType, Arguments);

    'sorted':
      if Length(Arguments) = 0 then
        Result := (TypeIntrinsics as TTypeIntrinsics).GenerateSorted(SelfType, Arguments)
      else if (Length(Arguments) = 1) and
              ((Arguments[0] is XType_Lambda) or (Arguments[0] is XType_Method)) then
        Result := (TypeIntrinsics as TTypeIntrinsics).GenerateSortedCmp(SelfType, Arguments)
      else
        Result := (TypeIntrinsics as TTypeIntrinsics).GenerateSortedWeighted(SelfType, Arguments);


    'format': Result := (TypeIntrinsics as TTypeIntrinsics).GenerateFormat(SelfType, Arguments);

    // --- numeric -------------------------------------------------------------
    'sum'        : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateSum(SelfType, Arguments);
    'min'        : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateMin(SelfType, Arguments);
    'max'        : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateMax(SelfType, Arguments);
    'mean'       : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateMean(SelfType, Arguments);
    'variance'   : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateVariance(SelfType, Arguments);
    'stddev'     : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateStdDev(SelfType, Arguments);
    'median'     : Result := (TypeIntrinsics as TTypeIntrinsics).GenerateMedian(SelfType, Arguments);
    else
      NotIntrinsic[XprCase(Name)] := 1;
  end;

  if (Result <> nil) then
  begin
    CURRENT_SCOPE := Result.FContext.Scope;

    // Push the current local block's watermark up to Global before compiling the method
    if not Result.FContext.IsInsideFunction(CURRENT_SCOPE) then
      Result.FContext.SyncStackPosMax(GLOBAL_SCOPE, CURRENT_SCOPE);

    Result.FContext.Scope := GLOBAL_SCOPE;
    Inc(Result.FContext.DetachedCompile);
    Inc(Generating);
    SavedDecl  := SystemDecl;
    SystemDecl := True;
    try
      Result.Compile(NullResVar,[]);
    finally
      SystemDecl := SavedDecl;
      Dec(Generating);
      Dec(Result.FContext.DetachedCompile);
    end;
    XTree_Function(Result).PreCompiled := True;

    Result.FContext.Scope := CURRENT_SCOPE;

    if not Result.FContext.IsInsideFunction(CURRENT_SCOPE) then
    begin
      for i := 1 to CURRENT_SCOPE do
        Result.FContext.SyncStackPosMax(i, GLOBAL_SCOPE);
    end;
  end;
end;

function TCompilerContext.ResolveMethod(Name: string; Arguments: XTypeArray; SelfType, RetType: XType;
                                        ExplicitTypeParams: XTypeArray; DocPos: TDocPos;
                                        ArgNames: TStringArray = nil; SkipFreeGenerics: Boolean = False; ConcreteOnly: Boolean = False): TXprVar;
var
  intrinsic, generics: XTree_Node;
const
  COST_IMPOSSIBLE  = -1;
  SCOPE_PENALTY    =  1000;

  function IsCompatible(ArgType, ParamType: XType): Int32;
  begin
    Result := -1;
    if ArgType.Equals(ParamType) then
      Exit(0);
    if IsUntyped(ParamType) then
      Exit(200);

    if ((ArgType is XType_Class) and (ParamType is XType_Class)) or
       ((ArgType is XType_ClassRef) and (ParamType is XType_ClassRef)) then
    begin
      if ParamType.CanAssign(ArgType) then
        Result := 10;
    end;
  end;

  // Size<Int8>(): the specialization with those type arguments, no other one
  function HasTypeArgs(FType: XType_Method): Boolean;
  var
    j: Int32;
  begin
    if Length(ExplicitTypeParams) = 0 then Exit(True);
    Result := Length(FType.TypeArgs) = Length(ExplicitTypeParams);
    for j := 0 to High(ExplicitTypeParams) do
      if Result then
        Result := FType.TypeArgs[j].Equals(ExplicitTypeParams[j]) and
                  (DistinctName(FType.TypeArgs[j]) = DistinctName(ExplicitTypeParams[j]));
  end;

  function TakesExactly(FType: XType_Method): Boolean;
  var
    j, off: Int32;
  begin
    off := Ord(SelfType <> nil);
    Result := Length(FType.Params) = Length(Arguments) + off;
    for j := 0 to High(Arguments) do
      if Result then
        Result := (Arguments[j] <> nil) and FType.Params[j + off].Equals(Arguments[j]);
  end;

  // Does a specialization take these arguments by converting a number to the
  // type of a type parameter? Same(300) after Same(Int8(1)) would cut 300.
  function ConvertsToTypeArg(Func: XType): Boolean;
  var
    FType: XType_Method;
    j, k, off: Int32;
    P: XType;
  begin
    Result := False;
    if (Length(ExplicitTypeParams) > 0) or not (Func is XType_Method) then Exit;
    for j := 0 to High(ArgNames) do
      if ArgNames[j] <> '' then Exit;
    FType := XType_Method(Func);
    off := Ord(SelfType <> nil);
    for j := 0 to High(Arguments) do
    begin
      if (Arguments[j] = nil) or (j + off > High(FType.Params)) then Continue;
      P := FType.Params[j + off];
      if (P = nil) or P.Equals(Arguments[j]) or
         not ((P.BaseType in XprNumericTypes) and (Arguments[j].BaseType in XprNumericTypes) or
              (P.BaseType in XprStringTypes)  and (Arguments[j].BaseType in XprStringTypes) or
              // a small set where a large one is given
              (P is XType_Set) and (Arguments[j] is XType_Set)) then Continue;
      for k := 0 to High(FType.TypeArgs) do
        if P.Equals(FType.TypeArgs[k]) then Exit(True);
    end;
  end;

  // Show<TPoints> of `func Show<T>(x: T)`, for a TPolygon = type TPoints
  function MadeForLikeType(Func: XType): Boolean;
  var
    FType: XType_Method;
    j, k, off: Int32;
    Given: XType;
  begin
    Result := False;
    if (not DistinctTypes) or (Length(ExplicitTypeParams) > 0) or not (Func is XType_Method) then Exit;
    for j := 0 to High(ArgNames) do
      if ArgNames[j] <> '' then Exit;
    FType := XType_Method(Func);
    off := Ord(SelfType <> nil);
    for j := 0 to Min(High(FType.Params), High(Arguments) + off) do
    begin
      if j < off then Given := SelfType else Given := Arguments[j - off];
      if (Given = nil) or (DistinctName(FType.Params[j]) = DistinctName(Given)) then Continue;
      for k := 0 to High(FType.TypeArgs) do
        if FType.Params[j].Equals(FType.TypeArgs[k]) then Exit(True);
    end;
  end;

  // Style<TWidget> of `func T.Style<T>(): T`, for a TButton: it would give back a
  // TWidget, and only because somebody asked for that one first
  function MadeForParent(Func: XType): Boolean;
  var
    FType: XType_Method;
    k: Int32;
  begin
    Result := False;
    if (Length(ExplicitTypeParams) > 0) or not ((SelfType is XType_Class) and (Func is XType_Method)) then Exit;
    FType := XType_Method(Func);
    if (Length(FType.TypeArgs) = 0) or (Length(FType.Params) = 0) or FType.Params[0].Equals(SelfType) then Exit;
    for k := 0 to High(FType.TypeArgs) do
      if FType.Params[0].Equals(FType.TypeArgs[k]) then Exit(True);
  end;

  // Named arguments (ArgNames[i] <> ''): place each argument in the slot of
  // the parameter it names, positional ones in order. Unfilled slots stay nil
  // and must have a default. False if a name is unknown or a slot is given twice.
  function MapNamedArgs(FType: XType_Method; const Effective: XTypeArray; const Names: TStringArray; out Mapped: XTypeArray): Boolean;
  var
    j, k, pos, idx: Int32;
    Filled: array of Boolean;
  begin
    Result := False;
    Mapped := nil;
    SetLength(Mapped, FType.RealParamcount);
    SetLength(Filled, FType.RealParamcount);
    for k := 0 to High(Mapped) do begin Mapped[k] := nil; Filled[k] := False; end;

    pos := 0;
    for j := 0 to High(Effective) do
    begin
      if (j > High(Names)) or (Names[j] = '') then
      begin
        if (pos > High(Mapped)) or Filled[pos] then Exit;
        idx := pos;
        Inc(pos);
      end else
      begin
        idx := -1;
        for k := 0 to High(Mapped) do
          if (k < Length(FType.ParamNames)) and (XprCase(FType.ParamNames[k]) = XprCase(Names[j])) then
          begin
            idx := k;
            Break;
          end;
        if (idx < 0) or Filled[idx] then Exit;
      end;
      Mapped[idx] := Effective[j];
      Filled[idx] := True;
    end;
    Result := True;
  end;

  // type TPolygon = type TPointArray: the methods of TPolygon are not those of
  // TPointArray, though both are an array of TPoint. How far the type that a
  // method was declared for is from the self type: 0 its own name, 1 the type it
  // is a `type` of, and so on. What was declared for no name in particular comes
  // last, another name is -1.
  function NameDistance(Declared: XType): Int32;
  var T: XType;
  begin
    Result := 0;
    T := SelfType;
    while T <> nil do
    begin
      if T.DeclAs = Declared.DeclAs then Exit;
      Inc(Result);
      T := T.StrictOf;
    end;
    if Declared.DeclAs <> '' then Result := -1;
  end;

  // of how many record arguments is the very type the parameter's. And how near
  // the distinct type of an argument is to that of its parameter
  function SameRecords(F: XType_Method; const Given: XTypeArray): Int32;
  var
    j, Near: Int32;
    T: XType;
  begin
    Result := 0;
    if DistinctTypes then
      for j := 0 to Min(High(Given), High(F.Params)) do
      begin
        T    := Given[j];
        Near := 16;
        while (T <> nil) and (T.DeclAs <> F.Params[j].DeclAs) do
        begin
          T := T.StrictOf;
          Dec(Near);
        end;
        if (T <> nil) and (Near > 0) then Inc(Result, Near);
      end;
    for j := 0 to Min(High(Given), High(F.Params)) do
      if (Given[j] is XType_Record) and (F.Params[j] is XType_Record) and
         ((Given[j] = F.Params[j]) or
          ((Given[j].Name <> '') and (Given[j].Name = F.Params[j].Name))) then
        Inc(Result);
  end;

  function Resolve(const CandidateList: TXprVarList; ForThisName: Boolean = False): TXprVar;
  var
    i, j: Int32;
    BestScore, BestSame, CurrentScore, TotalScore: Int32;
    FType: XType_Method;
    EffectiveArgs, CandArgs: XTypeArray;
    EffectiveNames: TStringArray;
    HasNames: Boolean;
    BestCandidate, CandidateVar: TXprVar;
    Ambiguous: Boolean;
    AllHaveDefaults: Boolean;
  begin
    if CandidateList.Size = 0 then Exit(NullVar);

    EffectiveArgs :=[];
    BestCandidate := NullVar;
    BestScore := MaxInt;
    BestSame := 0;

    if (SelfType <> nil) then
    begin
      SetLength(EffectiveArgs, Length(Arguments) + 1);
      EffectiveArgs[0] := SelfType;
      for j := 0 to High(Arguments) do EffectiveArgs[j + 1] := Arguments[j];
    end else
    begin
      EffectiveArgs := Arguments;
    end;

    HasNames := False;
    for j := 0 to High(ArgNames) do
      if ArgNames[j] <> '' then HasNames := True;
    EffectiveNames := nil;
    if HasNames then
    begin
      if SelfType <> nil then EffectiveNames := [''];
      for j := 0 to High(ArgNames) do
        EffectiveNames += ArgNames[j];
    end;

    Ambiguous := False;
    for i := 0 to CandidateList.High do
    begin
      CandidateVar := CandidateList.Data[i];
      if (not((CandidateVar.VarType is XType_Method) or (CandidateVar.VarType is XType_Lambda))) then
        Continue;

      if CandidateVar.VarType is XType_Lambda then
        FType := XType_Lambda(CandidateVar.VarType).FieldTypes.Data[0] as XType_Method
      else
        FType := XType_Method(CandidateVar.VarType);

      if (SelfType <> nil) and not FType.TypeMethod then Continue;
      // what a class has for a method of its interface is a method of its own
      if (SelfType is XType_Class) and (Length(FType.Params) > 0) and (FType.Params[0] is XType_Class) and
         XType_Class(FType.Params[0]).IsInterface and not XType_Class(SelfType).IsInterface then Continue;
      if ForThisName and (Length(FType.Params) > 0) and (NameDistance(FType.Params[0]) < 0) then Continue;
      // a method of a distinct type is not one of the type it was made of
      if (SelfType <> nil) and DistinctTypes and not NominalMethods and (Length(FType.Params) > 0) and
         (FType.Params[0].StrictOf <> nil) and (NameDistance(FType.Params[0]) < 0) then Continue;
      // a method needs its self: Foo(arr) is not arr.Foo()
      if (SelfType = nil) and FType.TypeMethod then Continue;
      if not HasTypeArgs(FType) then Continue;
      if FType.ExactArgs and not TakesExactly(FType) then Continue;
      // Primary check: exact match, or fewer args if trailing params have defaults
      if Length(EffectiveArgs) > FType.RealParamcount then Continue;
      if HasNames then
      begin
        // slots reordered by name; unfilled ones are checked for defaults below
        if not MapNamedArgs(FType, EffectiveArgs, EffectiveNames, CandArgs) then Continue;
      end else
        CandArgs := EffectiveArgs;

      if (not HasNames) and (Length(EffectiveArgs) < FType.RealParamcount) then
      begin
        // Only valid if all unmatched (trailing) params have defaults
        AllHaveDefaults := True;
        for j := Length(EffectiveArgs) to FType.RealParamcount - 1 do
          if (j >= Length(FType.ParamDefaults)) or (FType.ParamDefaults[j] = NullVar) then
          begin
            AllHaveDefaults := False;
            Break;
          end;
        if not AllHaveDefaults then Continue;
      end;
      TotalScore := (CandidateVar.NestingLevel * SCOPE_PENALTY);
      if ForThisName and (Length(FType.Params) > 0) then
        Inc(TotalScore, NameDistance(FType.Params[0]));

      // Score the argument list
      for j := 0 to High(CandArgs) do
      begin
        // nil = pass/unfilled named slot - treat as free (cost 0) if param has default
        if CandArgs[j] = nil then
        begin
          if (j < Length(FType.ParamDefaults)) and (FType.ParamDefaults[j] <> NullVar) then
            CurrentScore := 0
          else
          begin
            TotalScore := -1;
            Break;
          end;
          TotalScore := TotalScore + CurrentScore;
          Continue;
        end;

        if (FType.Passing[j] = pbRef) then
        begin
          CurrentScore := IsCompatible(CandArgs[j], FType.Params[j]);
          // the function could put another class in a child class's variable:
          // only self, which is not written to, may be of a child class
          if (CurrentScore > 0) and not (FType.TypeMethod and (j = 0)) and
             not IsUntyped(FType.Params[j]) then CurrentScore := -1;
          if (CurrentScore = -1) then
          begin
            TotalScore := -1;
            break;
          end;
        end else // pbCopy
        begin
          CurrentScore := GetConversionCost(CandArgs[j], FType.Params[j]);
        end;

        if CurrentScore = COST_IMPOSSIBLE then
        begin
          TotalScore := -1;
          break;
        end;

        TotalScore := TotalScore + CurrentScore;
      end;

      if TotalScore = -1 then Continue;

      // Logic for comparing scores and handling ambiguity
      if TotalScore < BestScore then
      begin
        BestScore := TotalScore;
        BestSame := SameRecords(FType, CandArgs);
        BestCandidate := CandidateVar;
        Ambiguous := False;
      end
      // two records with the same fields, TPoint and TSize: the one meant
      else if (TotalScore = BestScore) and (SameRecords(FType, CandArgs) <> BestSame) then
      begin
        if SameRecords(FType, CandArgs) > BestSame then
        begin
          BestSame := SameRecords(FType, CandArgs);
          BestCandidate := CandidateVar;
          Ambiguous := False;
        end;
      end
      else if TotalScore = BestScore then
      begin
        if (BestCandidate <> NullVar) and (SelfType is XType_Class) then
        begin
          if ((BestCandidate.VarType is XType_Lambda) and (XType_Method(XType_Lambda(BestCandidate.VarType).FieldTypes.Data[0]).Params[0].CanAssign(FType.Params[0]) and
             not FType.Params[0].Equals(XType_Method(XType_Lambda(BestCandidate.VarType).FieldTypes.Data[0]).Params[0]))) or

            ((BestCandidate.VarType is XType_Method) and (XType_Method(BestCandidate.VarType).Params[0].CanAssign(FType.Params[0]) and
             not FType.Params[0].Equals(XType_Method(BestCandidate.VarType).Params[0]))) then
          begin
            BestCandidate := CandidateVar;
          end
          else
          begin
            Ambiguous := True; // newest wins
            //BestCandidate := NullVar;
          end;
        end
        else begin
          Ambiguous := True; // newest wins
          //BestCandidate := NullVar;
        end;
      end;
    end;

    if Ambiguous and (BestScore < MaxInt) then
    begin
      // Identical signature: last registration wins (user override existing methods).
      // This is intentional - not a true ambiguity, but we should hint!
      // not for the compiler's own generated code, which the user cannot change
      // `Collect` is the compiler's own call, made once per managed type
      if XprCase(Name) <> 'collect' then
        Self.Hint(Format('Ambiguous call to `%s`: more than one overload has this exact signature, the one declared last is used', [Name]), DocPos);
    end;

    Result := BestCandidate;
  end;

var
  Func: XTree_Function;
  CURRENT_SCOPE, i, SavedUnit: Int32;
  First: XType;
  LName: string;
  ByName, SystemOnly, SavedDecl: Boolean;
  Bare: string; // Name, without its system::

  // Difference([[1, 2]]), with a Difference of the program's: not the method of
  // arrays, whatever is wrong with the arguments
  function HiddenByRoutine(G: XTree_Node): Boolean;
  var
    List: TXprVarList;
    j: Int32;
  begin
    Result := False;
    if (SelfType <> nil) or SystemOnly or (XTree_GenericFunction(G).GenericFunction.SelfType = nil) then Exit;
    List := Self.GetVarList(LName);
    for j := 0 to List.High do
      // (Max<Int> of Max(1, 2) hides nothing: Max(1.5, 2.5) makes another)
      if (List.Data[j].VarType is XType_Method) and not XType_Method(List.Data[j].VarType).TypeMethod and
         (Length(XType_Method(List.Data[j].VarType).TypeArgs) = 0) then
        Exit(True);
  end;

  // Nothing for this name, and no intrinsic or generic: the methods of a type like it
  function OfLikeType(): TXprVar;
  begin
    if ByName then
      Result := Resolve(Self.GetVarList(Name, True, True, First, Length(Arguments) + 1))
    else
      Result := NullVar;
  end;

  // The newest generic of the name that is in sight
  function GetGeneric(out G: XTree_Node): Boolean;
  begin
    if SystemOnly then
    begin
      G := SystemGeneric(LName);
      Exit(G <> nil);
    end;
    if not Self.GenericMap.Get(LName, G) then G := nil;
    while (G <> nil) and not UnitInSight(XTree_GenericFunction(G).UnitID) do
      G := XTree_GenericFunction(G).PrevOverload;
    Result := G <> nil;
  end;

  // The type arguments the generic takes for these arguments
  function InferTypeArgs(out TypeArgs: XTypeArray): Boolean;
  var
    G: XTree_Node;
    j: Int32;
  begin
    TypeArgs := nil;
    Result := False;
    for j := 0 to High(Arguments) do
      if (Arguments[j] = nil) or (Arguments[j].BaseType = xtUnknown) then Exit;
    if not GetGeneric(G) then Exit;
    if SkipFreeGenerics and (XTree_GenericFunction(G).GenericFunction.SelfType = nil) then Exit;
    G := XTree_GenericFunction(G).OverloadForArgs(SelfType, Arguments);
    if G = nil then Exit;
    try
      TypeArgs := XTree_GenericFunction(G).CopyMethod(Arguments, SelfType, RetType, nil, DocPos).TypeArgs;
      Result := Length(TypeArgs) > 0;
    except
      on E: ExpressError do Result := False; // it takes none: the conversion stands
    end;
  end;

begin
  // Size<T>() in a generic's body: T is a type declared there
  if Length(ExplicitTypeParams) > 0 then
    ExplicitTypeParams := System.Copy(ExplicitTypeParams);
  for i := 0 to High(ExplicitTypeParams) do
    Self.ResolveToFinalType(ExplicitTypeParams[i]);

  // the text has the names of a record's fields, and (X, Y) is the same type as
  // (W, H): one method for each spelling
  if (Name = LAPE_STR) and (SelfType <> nil) then
    Name := LAPE_STR + XprCase(SelfType.ToString());

  SystemOnly := IsSystemName(Name, Bare);
  LName := XprCase(Bare);

  // the first argument, which goes in the first parameter unless it is named
  First := SelfType;
  if (First = nil) and (Length(Arguments) > 0) and
     ((Length(ArgNames) = 0) or (ArgNames[0] = '')) then
    First := Arguments[0];
  ByName := DistinctTypes and (SelfType <> nil) and not (SelfType is XType_Class);
  Result := Resolve(Self.GetVarList(Name, True, SelfType <> nil, First, Length(Arguments) + Ord(SelfType <> nil)), ByName);

  // a specialization that fits by a conversion only: ask the generic itself
  if (Result <> NullVar) and (not ConcreteOnly) and
     (ConvertsToTypeArg(Result.VarType) or MadeForParent(Result.VarType) or MadeForLikeType(Result.VarType)) then
    if InferTypeArgs(ExplicitTypeParams) then
      Result := Resolve(Self.GetVarList(Name, True, SelfType <> nil, First, Length(Arguments) + Ord(SelfType <> nil)));

  // r.Default, where the type has a field of that name, is the field
  if (Result = NullVar) and IsIntrinsicName(Bare) and
     (((SelfType is XType_Record) and (XType_Record(SelfType).FieldOffset(Bare) <> -1)) or
      ((SelfType is XType_Class) and (XType_Class(SelfType).FieldOffset(Bare) <> -1))) then
    ConcreteOnly := True;

  // ConcreteOnly: look up what is declared, never instantiate an intrinsic or generic
  if (Result = NullVar) and not ConcreteOnly then
  begin
    intrinsic := nil;
    if (SelfType is XType_Set) or not Self.NotIntrinsic.Contains(LName) then
      intrinsic := Self.GenerateIntrinsics(Bare, arguments, selftype);

    if intrinsic <> nil then
    begin
      Result := XTree_Function(intrinsic).MethodVar;
      if LName = 'format' then XType_Method(Result.VarType).ExactArgs := True;
    end
    else if GetGeneric(generics) and not HiddenByRoutine(generics) and
            not (SkipFreeGenerics and (XTree_GenericFunction(generics).GenericFunction.SelfType = nil)) then
    begin
      generics := XTree_GenericFunction(generics).OverloadForArgs(SelfType, Arguments);
      if generics = nil then Exit(OfLikeType());
      Func := XTree_GenericFunction(generics).CopyMethod(Arguments, SelfType, RetType, ExplicitTypeParams, DocPos);

      CURRENT_SCOPE :=  Func.FContext.Scope;
      if not Func.FContext.IsInsideFunction(CURRENT_SCOPE) then
        Func.FContext.SyncStackPosMax(GLOBAL_SCOPE, CURRENT_SCOPE);

      Func.FContext.Scope := GLOBAL_SCOPE;
      Inc(Func.FContext.DetachedCompile);
      Inc(Generating);
      SavedDecl  := SystemDecl;
      SystemDecl := XTree_GenericFunction(generics).IsSystem;
      SavedUnit   := GenericUnit;
      GenericUnit := XTree_GenericFunction(generics).UnitID;
      try
        Result := Func.Compile(NullResVar,[]);
        if Result.VarType is XType_Method then
          XType_Method(Result.VarType).TypeArgs := Func.TypeArgs;
      finally
        GenericUnit := SavedUnit;
        SystemDecl := SavedDecl;
        Dec(Generating);
        Dec(Func.FContext.DetachedCompile);
      end;
      Self.DelayedNodes += Func;

      Func.FContext.Scope := CURRENT_SCOPE;
      if not Func.FContext.IsInsideFunction(CURRENT_SCOPE) then
      begin
        for i := 1 to CURRENT_SCOPE do
          Func.FContext.SyncStackPosMax(i, GLOBAL_SCOPE);
      end;
    end;
  end;

  if (Result = NullVar) and not ConcreteOnly then Result := OfLikeType();
end;

// TTree = record kids: array of TTree, or PNode = ^TNode where TNode has a
// PNode: what T refers to by the name of a record that is declared now, or as
// Before, is Now. (a record in itself, without a pointer or array between, is
// no type and stays unresolved)
procedure TCompilerContext.TieType(T: XType; const Name: string; Before, Now: XType);
var
  Seen: XTypeArray;
  LName: string;

  function IsIt(Item: XType): Boolean;
  begin
    Result := (Item <> nil) and ((Item = Before) or ((Item.BaseType = xtUnknown) and (XprCase(Item.Name) = LName)));
  end;

  procedure Tie(T: XType);
  var
    i: Int32;
    M: XType_Method;
  begin
    if (T = nil) or (T.BaseType = xtUnknown) or (T is XType_Class) or (T is XType_String) then Exit;
    for i := 0 to High(Seen) do
      if Seen[i] = T then Exit;
    Seen += T;

    if T is XType_Record then
    begin
      for i := 0 to XType_Record(T).FieldTypes.High do
        Tie(XType_Record(T).FieldTypes.Data[i]);
    end
    else if T is XType_StaticArray then
      Tie(XType_StaticArray(T).ItemType)
    else if T is XType_Array then
    begin
      if IsIt(XType_Array(T).ItemType) then
        XType_Array(T).ItemType := Now
      else
        Tie(XType_Array(T).ItemType);
    end
    else if T is XType_Method then
    begin
      M := XType_Method(T);
      for i := 0 to High(M.Params) do
        if IsIt(M.Params[i]) then
          M.Params[i] := Now
        else
          Tie(M.Params[i]);
      if IsIt(M.ReturnType) then
        M.ReturnType := Now
      else
        Tie(M.ReturnType);
    end
    else if (T.BaseType = xtPointer) and (T is XType_Pointer) then
    begin
      if IsIt(XType_Pointer(T).ItemType) then
        XType_Pointer(T).ItemType := Now
      else
        Tie(XType_Pointer(T).ItemType);
    end;
  end;

begin
  Seen  := nil;
  LName := XprCase(Name);
  Tie(T);
end;

// The header of a method can name a class that comes after it. Such a method is
// kept until all of its types are there (see CompleteMethods)
procedure TCompilerContext.NoteMethod(Method: XType);
var
  seen: Int64;
  copy_: XType;
begin
  seen  := FUnresolvedSeen;
  copy_ := Method;
  Self.ResolveToFinalType(copy_);
  if FUnresolvedSeen <> seen then
    Insert(Method, FWaitingMethods, Length(FWaitingMethods));
end;

// Changed in place: the variable of the method, the table of virtual methods and
// the function itself all have this one object
procedure TCompilerContext.CompleteMethods();
var
  i, k, n: Int32;
  seen: Int64;
  M: XType_Method;
begin
  n := 0;
  for i := 0 to High(FWaitingMethods) do
  begin
    M := FWaitingMethods[i] as XType_Method;
    seen := FUnresolvedSeen;
    for k := 0 to High(M.Params) do Self.ResolveToFinalType(M.Params[k]);
    if M.ReturnType <> nil then Self.ResolveToFinalType(M.ReturnType);
    if FUnresolvedSeen <> seen then
    begin
      FWaitingMethods[n] := M;
      Inc(n);
    end;
  end;
  SetLength(FWaitingMethods, n);
end;

procedure TCompilerContext.ResolveToFinalType(var PseudoType: XType);
var
  i: Int32;
  inner: XType;
  newFT: XTypeList;
  newP: XTypeArray;
  changed: Boolean;
  oldRec: XType_Record;
  oldM: XType_Method;
  lo, hi: Int64;
  seen: Int64;
begin
  if PseudoType = nil then Exit;
  // a class already walked to the end, unchanged since: nothing to do
  if (PseudoType is XType_Class) and
     (XType_Class(PseudoType).FinalFieldCount = XType_Class(PseudoType).FieldTypes.Size + 1) and
     (XType_Class(PseudoType).FinalParent = XType_Class(PseudoType).Parent) then
    Exit;
  // PNode = ^TNode where TNode holds a PNode: stop where the walk came back round
  for i := 0 to FResolvingCount - 1 do
    if FResolvingTypes[i] = PseudoType then Exit;
  if FResolvingCount >= Length(FResolvingTypes) then
    SetLength(FResolvingTypes, 2 * FResolvingCount + 16);
  FResolvingTypes[FResolvingCount] := PseudoType;
  Inc(FResolvingCount);
  try
  if PseudoType is XType_StaticArray then
  begin
    // array[TEnum] whose enum the parser could not see: its bounds now
    if XType_StaticArray(PseudoType).IndexTypeName <> '' then
    begin
      inner := Self.GetType(XType_StaticArray(PseudoType).IndexTypeName);
      if OrdinalBounds(inner, lo, hi) then
      begin
        if hi >= lo then
        begin
          XType_StaticArray(PseudoType).Lo := lo;
          XType_StaticArray(PseudoType).Count := hi - lo + 1;
          XType_StaticArray(PseudoType).IndexTypeName := '';
        end;
      end
      else if inner <> nil then
        RaiseExceptionFmt('Static array index type `%s` is not supported', [inner.ToString()], NoDocPos)
      else
        Inc(FUnresolvedSeen);
    end;
    // array[0..N - 1] of a constant from another unit
    if XType_StaticArray(PseudoType).HiExpr <> nil then
    begin
      if TryConstOrdinal(Self, XTree_Node(XType_StaticArray(PseudoType).LoExpr), lo) and
         TryConstOrdinal(Self, XTree_Node(XType_StaticArray(PseudoType).HiExpr), hi) then
      begin
        if hi < lo then
          RaiseExceptionFmt('Static array upper bound %d is below its lower bound %d', [hi, lo],
                            XTree_Node(XType_StaticArray(PseudoType).HiExpr).FDocPos);
        XType_StaticArray(PseudoType).Lo := lo;
        XType_StaticArray(PseudoType).Count := hi - lo + 1;
        XType_StaticArray(PseudoType).LoExpr := nil;
        XType_StaticArray(PseudoType).HiExpr := nil;
      end else
        RaiseException('A static array bound must be a constant', XTree_Node(XType_StaticArray(PseudoType).HiExpr).FDocPos);
    end;
    inner := XType_StaticArray(PseudoType).ItemType;
    Self.ResolveToFinalType(inner);
    if inner <> XType_StaticArray(PseudoType).ItemType then
    begin
      PseudoType := XType_StaticArray.Create(inner, XType_StaticArray(PseudoType).Lo, XType_StaticArray(PseudoType).Count);
      Self.AddManagedType(PseudoType);
    end;
    Exit;
  end;
  if PseudoType is XType_Set then
  begin
    inner := XType_Set(PseudoType).ElemType;
    Self.ResolveToFinalType(inner);
    if inner <> XType_Set(PseudoType).ElemType then
      PseudoType := NewSetType(inner, XType_Set(PseudoType).Lo, XType_Set(PseudoType).Hi, NoDocPos);
    Exit;
  end;
  case PseudoType.BaseType of
    xtUnknown:
      begin
        if PseudoType.RangeHiExpr <> nil then
        begin
          if not (TryConstOrdinal(Self, XTree_Node(PseudoType.RangeLoExpr), lo) and
                  TryConstOrdinal(Self, XTree_Node(PseudoType.RangeHiExpr), hi)) then
            RaiseException('The bounds of a subrange must be constants', XTree_Node(PseudoType.RangeLoExpr).FDocPos);
          inner := XTree_Node(PseudoType.RangeLoExpr).ResType();
          if not ((inner is XType_Enum) or (inner.BaseType in XprCharTypes + [xtBool])) then
            if (hi > High(Int32)) or (lo < Low(Int32)) then
              inner := GetType(xtInt64)
            else
              inner := GetType(xtInt32);
          inner := SubrangeOf(inner, lo, hi);
        end
        else if (PseudoType.Name = '') and (PseudoType.TypeOfExpr <> nil) then
          inner := XTree_Node(PseudoType.TypeOfExpr).ResType()
        else
          inner := Self.GetType(PseudoType.Name);
        if inner <> nil then PseudoType := inner;
        if (inner = nil) or (inner.BaseType = xtUnknown) then Inc(FUnresolvedSeen);
      end;

    xtArray:
      begin
        inner := XType_Array(PseudoType).ItemType;
        Self.ResolveToFinalType(inner);
        if inner <> XType_Array(PseudoType).ItemType then
        begin
          PseudoType := XType_Array.Create(inner);
          Self.AddManagedType(PseudoType);
        end;
      end;

    xtPointer:
      begin
        inner := XType_Pointer(PseudoType).ItemType;
        if inner <> nil then
        begin
          Self.ResolveToFinalType(inner);
          // `class of TFoo` before TFoo: that type itself is completed
          if PseudoType is XType_ClassRef then
            XType_Pointer(PseudoType).ItemType := inner
          else if inner <> XType_Pointer(PseudoType).ItemType then
          begin
            PseudoType := XType_Pointer.Create(inner);
            Self.AddManagedType(PseudoType);
          end;
        end;
      end;

    xtAnsiString, xtUnicodeString:
      begin
        inner := XType_String(PseudoType).ItemType;
        Self.ResolveToFinalType(inner);
        if inner <> XType_String(PseudoType).ItemType then
        begin
          PseudoType := XType_String.Create(inner);
          PseudoType.BaseType := (PseudoType as XType_String).BaseType; // Keep Ansi/Unicode distinct
          Self.AddManagedType(PseudoType);
        end;
      end;

    xtRecord:
      begin
        oldRec := XType_Record(PseudoType);
        changed := False;
        newFT.Init([]);
        for i := 0 to oldRec.FieldTypes.High do
        begin
          inner := oldRec.FieldTypes.Data[i];
          Self.ResolveToFinalType(inner);
          newFT.Add(inner);
          if inner <> oldRec.FieldTypes.Data[i] then changed := True;
        end;
        if changed then
        begin
          if oldRec is XType_Lambda then
            PseudoType := XType_Lambda.Create(oldRec.FieldNames, newFT)
          else
          begin
            PseudoType := XType_Record.Create(oldRec.FieldNames, newFT);
            XType_Record(PseudoType).Aligned := oldRec.Aligned;
            // the variant parts and visibility go with the fields
            XType_Record(PseudoType).FieldArm := System.Copy(oldRec.FieldArm);
            XType_Record(PseudoType).FieldVisibility := System.Copy(oldRec.FieldVisibility);
            XType_Record(PseudoType).UnitDoc := oldRec.UnitDoc;
          end;
          PseudoType.Name := oldRec.Name;
          Self.AddManagedType(PseudoType);
        end else
          newFT.Free;
      end;

    xtMethod, xtExternalMethod:
      begin
        oldM := XType_Method(PseudoType);
        changed := False;
        inner := oldM.ReturnType;
        Self.ResolveToFinalType(inner);
        if inner <> oldM.ReturnType then changed := True;

        SetLength(newP, Length(oldM.Params));
        for i := 0 to High(oldM.Params) do
        begin
          newP[i] := oldM.Params[i];
          Self.ResolveToFinalType(newP[i]);
          if newP[i] <> oldM.Params[i] then changed := True;
        end;

        if changed then
        begin
          inner := XType_Method.Create(
            oldM.Name,
            newP,
            oldM.Passing,
            inner,
            oldM.TypeMethod);
          XType_Method(inner).ClassMethod       := oldM.ClassMethod;
          XType_Method(inner).ParamNames        := oldM.ParamNames;
          XType_Method(inner).ParamDefaults     := oldM.ParamDefaults;
          XType_Method(inner).CallingConvention := oldM.CallingConvention;
          XType_Method(inner).RealParamcount    := oldM.RealParamcount;
          XType_Method(inner).AccessStyle       := oldM.AccessStyle;
          XType_Method(inner).ReadsField        := oldM.ReadsField;
          XType_Method(inner).IsNested          := oldM.IsNested;
          XType_Method(inner).NestingLevel      := oldM.NestingLevel;
          XType_Method(inner).IsAutocast        := oldM.IsAutocast;
          XType_Method(inner).Visibility        := oldM.Visibility;
          XType_Method(inner).UnitDoc           := oldM.UnitDoc;
          XType_Method(inner).BaseType          := oldM.BaseType;

          PseudoType := inner;
          Self.AddManagedType(PseudoType);
        end;
      end;

    xtClass:
      begin
        // Classes are authoritative structural types, modifying them in-place is safe here
        // since generic classes generate entirely fresh copies during SpecializeType.
        seen := FUnresolvedSeen;
        inner := XType(XType_Class(PseudoType).Parent);
        Self.ResolveToFinalType(inner);
        XType_Class(PseudoType).Parent := XType_Class(inner);

        for i := 0 to XType_Class(PseudoType).FieldTypes.High do
        begin
          inner := XType_Class(PseudoType).FieldTypes.Data[i];
          Self.ResolveToFinalType(inner);
          XType_Class(PseudoType).FieldTypes.Data[i] := inner;
        end;

        // nothing below was left unresolved: the next walk can stop here (a
        // class that refers back to one still being walked is fine, as that
        // one is changed in place)
        if (FUnresolvedSeen = seen) and not XType_Class(PseudoType).IsForwardShell then
        begin
          XType_Class(PseudoType).FinalFieldCount := XType_Class(PseudoType).FieldTypes.Size + 1;
          XType_Class(PseudoType).FinalParent := XType_Class(PseudoType).Parent;
        end;
      end;
  end;
  finally
    Dec(FResolvingCount);
  end;
end;

procedure TCompilerContext.AssertType(T: XType; Docpos: TDocPos);
begin
  try
    T.Assert()
  except on E: Exception do
    Self.RaiseException(E.Message, Docpos);
  end;
end;



// ----------------------------------------------------------------------------
//
function TCompilerContext.GetSourceText(const Document: string): string;
var i: Int32;
begin
  for i := 0 to High(HostSources) do
    if HostSources[i].Name = Document then Exit(HostSources[i].Text);
  if (Document = '__main__') or (Document = '__system__') or
     ((MainFileName <> '') and (Document = MainFileName)) then
    Exit(Self.MainFileContents);
  if (Document = '') or (Document = '__internal__') or (Document = '__interp__') then
    Exit('');

  // hints can come many to a file: read it once
  if Document = FSourceCacheName then
    Exit(FSourceCacheText);
  if LowerCase(ExtractFileExt(Document)) = '.xpu' then
    Exit('');
  try
    Result := LoadFileContents(Document);
  except
    Result := '';
  end;
  FSourceCacheName := Document;
  FSourceCacheText := Result;
end;

// The line DocPos points into, with a caret under the token
function TCompilerContext.GetLineString(DocPos: TDocPos): string;
var Text: string;
begin
  Result := '';
  if isNoDocPos(DocPos) or (DocPos.Line < 1) then Exit;
  Text := GetSourceText(DocPos.Document);
  if Text = '' then Exit; // it is not there
  Result := SourceSnippet(SourceLine(Text, DocPos.Line), DocPos.Line, DocPos.Column);
end;

// `file:line:col: error: Msg`, then the source line with a caret
function TCompilerContext.MakeError(Typ: EExceptionType; Msg: string; DocPos: TDocPos): ExpressError;
var
  Text, Snip, Head, Notes: string;
  i: Int32;
begin
  // a message of several lines: the first is the error, the rest are notes
  // that go under the source excerpt
  Notes := '';
  i := Pos(LineEnding, Msg);
  if i > 0 then
  begin
    Notes := Copy(Msg, i, MaxInt);
    Head := Copy(Msg, 1, i - 1);
  end else
    Head := Msg;
  Snip := GetLineString(DocPos);
  Text := AtPos(DocPos) + Head;
  if Snip <> '' then Text += LineEnding + Snip;
  Text += Notes;
  case Typ of
    eRuntimeError: Result := RuntimeError.Create(Text, DocPos);
    eSyntaxError:  Result := SyntaxError.Create(Text, DocPos);
    eUnknownError: Result := UnknownError.Create(Text, DocPos);
    else           Result := ExpressError.Create(Text, DocPos);
  end;
  Result.Detail := Msg;
end;

procedure TCompilerContext.NoteSpelling(const Name: string);
var
  Key: string;
begin
  Key := XprCase(Name);
  if (Key <> Name) and not NameSpelling.Contains(Key) then
    NameSpelling.Add(Key, Name);
end;

function TCompilerContext.Spelled(const Key: string): string;
begin
  Result := NameSpelling.GetDef(Key, Key);
end;

// A name in the private namespace of a unit other than the one compiled now
function TCompilerContext.IsForeignPrivate(const Key: string): Boolean;
var p: SizeInt;
begin
  p := Pos('::!', Key);
  if (p = 0) and (Copy(Key, 1, 1) = '!') and (Pos('::', Key) > 0) then p := 1;
  if p = 0 then Exit(False);
  Result := (PrivateNamespace = '') or (Copy(Key, 1, Length(PrivateNamespace)) <> XprCase(PrivateNamespace));
end;

(*
  When `Name` (as written, maybe `M::Name`) is not found but a unit declares
  it in its implementation, says so: it is private to that unit.
*)
function TCompilerContext.PrivateNote(const Name: string): string;
var
  i, b, k: Int32;
  Key, Want, UnitPart: string;
  p, q: SizeInt;

  function Check(const AKey: string): Boolean;
  begin
    Result := False;
    p := Pos('!', AKey);
    if p = 0 then Exit;
    q := Pos('::', Copy(AKey, p, MaxInt));
    if q = 0 then Exit;
    // `ns::!unitN::name` without its private part is `ns::name`
    if Copy(AKey, 1, p-1) + Copy(AKey, p + q + 1, MaxInt) <> Want then Exit;
    UnitPart := Copy(AKey, p + 1, q - 2);
    Result := True;
  end;

begin
  Result := '';
  Want := XprCase(Name);
  for i := 0 to High(VarDecl) do
    if VarDecl[i] <> nil then
      for b := 0 to High(VarDecl[i].Items) do
        for k := 0 to High(VarDecl[i].Items[b]) do
          if Check(VarDecl[i].Items[b][k].key) then
            Break;
  if UnitPart = '' then
    for i := 0 to High(TypeDecl) do
      if TypeDecl[i] <> nil then
        for b := 0 to High(TypeDecl[i].Items) do
          for k := 0 to High(TypeDecl[i].Items[b]) do
            if Check(TypeDecl[i].Items[b][k].key) then
              Break;
  if UnitPart = '' then Exit;
  // drop the counter that made the namespace unique
  while (UnitPart <> '') and (UnitPart[Length(UnitPart)] in ['0'..'9']) do
    SetLength(UnitPart, Length(UnitPart) - 1);
  Result := Format(': it is private to unit `%s` (declared outside its interface)', [Spelled(UnitPart)]);
end;

// Every variable and function name in sight, for "did you mean" suggestions
function TCompilerContext.VisibleNames(): TStringArray;
var
  i, b, k: Int32;
begin
  Result := nil;
  for i := Self.Scope downto GLOBAL_SCOPE do
  begin
    if (i < 0) or (i > High(VarDecl)) or (VarDecl[i] = nil) then Continue;
    for b := 0 to High(VarDecl[i].Items) do
      for k := 0 to High(VarDecl[i].Items[b]) do
          if not IsForeignPrivate(VarDecl[i].Items[b][k].key) and
             (VarDecl[i].Items[b][k].val.Data <> nil) and
             VarInSight(DecodeVarIndex(VarDecl[i].Items[b][k].val.Data[0]).Index) then
          begin
            SetLength(Result, Length(Result) + 1);
            Result[High(Result)] := Spelled(VarDecl[i].Items[b][k].key);
          end;
  end;
end;

function TCompilerContext.VisibleTypeNames(): TStringArray;
var
  i, b, k: Int32;
begin
  Result := nil;
  for i := Self.Scope downto GLOBAL_SCOPE do
  begin
    if (i < 0) or (i > High(TypeDecl)) or (TypeDecl[i] = nil) then Continue;
    for b := 0 to High(TypeDecl[i].Items) do
      for k := 0 to High(TypeDecl[i].Items[b]) do
          if not IsForeignPrivate(TypeDecl[i].Items[b][k].key) and
             ((i > GLOBAL_SCOPE) or TypeInSight(TypeDecl[i].Items[b][k].key)) then
          begin
            SetLength(Result, Length(Result) + 1);
            Result[High(Result)] := Spelled(TypeDecl[i].Items[b][k].key);
          end;
  end;
end;

procedure TCompilerContext.AddDiagnostic(Kind: EDiagnosticKind; Msg: string; DocPos: TDocPos);
var
  i: Int32;
  D: TDiagnostic;
  Snip: string;
begin
  // nothing to point the user at in the compiler's own generated code
  if (DocPos.Document = '__internal__') or isNoDocPos(DocPos) then Exit;

  // a node compiled twice (generics, inlining, delayed bodies) says it once
  for i := 0 to High(Diagnostics) do
    if (Diagnostics[i].Kind = Kind) and (Diagnostics[i].Msg = Msg) and
       (Diagnostics[i].DocPos.Line = DocPos.Line) and
       (Diagnostics[i].DocPos.Column = DocPos.Column) and
       (Diagnostics[i].DocPos.Document = DocPos.Document) then Exit;

  D.Kind := Kind;
  D.Msg := Msg;
  D.DocPos := DocPos;
  SetLength(Diagnostics, Length(Diagnostics) + 1);
  Diagnostics[High(Diagnostics)] := D;

  if Assigned(OnDiagnostic) then
    OnDiagnostic(D)
  else
  begin
    // stderr: a hint must not end up in the program's own output
    WriteLn(StdErr, D.ToString());
    Snip := GetLineString(DocPos);
    if Snip <> '' then WriteLn(StdErr, Snip);
  end;
end;

procedure TCompilerContext.Hint(Msg: string; DocPos: TDocPos);
begin
  if not FSettings.NoHints then AddDiagnostic(dkHint, Msg, DocPos);
end;

procedure TCompilerContext.Warning(Msg: string; DocPos: TDocPos);
begin
  if not FSettings.NoWarnings then AddDiagnostic(dkWarning, Msg, DocPos);
end;

procedure TCompilerContext.RaiseException(Msg:string);
begin
  raise MakeError(eGeneralError, Msg, CurrentDocPos()) at get_caller_addr(get_frame);
end;

procedure TCompilerContext.RaiseException(Msg:string; DocPos: TDocPos);
begin
  raise MakeError(eGeneralError, Msg, DocPos) at get_caller_addr(get_frame);
end;

procedure TCompilerContext.RaiseExceptionFmt(Msg:string; Args: array of const; DocPos: TDocPos);
begin
  raise MakeError(eGeneralError, Format(Msg, Args), DocPos) at get_caller_addr(get_frame);
end;

procedure TCompilerContext.RaiseException(Typ:EExceptionType; Msg:string; DocPos: TDocPos);
begin
  raise MakeError(Typ, Msg, DocPos) at get_caller_addr(get_frame);
end;

procedure TCompilerContext.RaiseExceptionFmt(Typ:EExceptionType; Msg:string; Args: array of const; DocPos: TDocPos);
begin
  raise MakeError(Typ, Format(Msg, Args), DocPos) at get_caller_addr(get_frame);
end;

// ----------------------------------------------------------------------------
//
procedure TCompilerContext.RegisterInternals;
begin
  AddType(BT2S(xtBool),        XType_Bool.Create(xtBool), True);
  AddType(BT2S(xtAnsiChar),    XType_Char.Create(xtAnsiChar), True);
  AddType(BT2S(xtUnicodeChar), XType_Char.Create(xtUnicodeChar), True);

  AddType(BT2S(xtInt8),     XType_Integer.Create(xtInt8), True);
  AddType(BT2S(xtInt16),    XType_Integer.Create(xtInt16), True);
  AddType(BT2S(xtInt32),    XType_Integer.Create(xtInt32), True);
  AddType(BT2S(xtInt64),    XType_Integer.Create(xtInt64), True);
  AddType(BT2S(xtUInt8),    XType_Integer.Create(xtUInt8), True);
  AddType(BT2S(xtUInt16),   XType_Integer.Create(xtUInt16), True);
  AddType(BT2S(xtUInt32),   XType_Integer.Create(xtUInt32), True);
  AddType(BT2S(xtUInt64),   XType_Integer.Create(xtUInt64), True);

  AddType(BT2S(xtSingle),   XType_Float.Create(xtSingle), True);
  AddType(BT2S(xtDouble),   XType_Float.Create(xtDouble), True);

  AddType(BT2S(xtPointer),  XType_Pointer.Create(nil), True);

  AddType(BT2S(xtAnsiString), XType_String.Create(self.GetType(xtAnsiChar)), True);
  AddType(BT2S(xtUnicodeString), XType_String.Create(self.GetType(xtUnicodeChar)), True);

  AddType('ByteBool',    XType_WideBool.Create(xtInt8), True);
  AddType('WordBool',    XType_WideBool.Create(xtInt16), True);
  AddType('LongBool',    XType_WideBool.Create(xtInt32), True);
  AddType('QWordBool',   XType_WideBool.Create(xtInt64), True);
  AddType('ShortString', XType_ShortString.Create(self.GetType(xtAnsiChar), 255), True);

  (* alias and system specific *)
  AddType('Int',    self.GetType(xtInt));
  AddType('Float',  self.GetType(xtDouble));
  AddType('Char',   self.GetType(xtChar));
  AddType('String', self.GetType(xtAnsiString));

  AddType('SizeInt',   self.GetType(xtInt));
  AddType('NativeInt', self.GetType(xtInt));
  AddType('PtrInt',    self.GetType(xtInt));
  AddType('UInt',       self.GetType(xtUInt));
  AddType('SizeUInt',   self.GetType(xtUInt));
  AddType('NativeUInt', self.GetType(xtUInt));
  AddType('PtrUInt',    self.GetType(xtUInt));

  (* complex and special internals *)
  AddType('!ClosureArray',   XType_Array.Create(self.GetType(xtPointer)), True);

  AddType('!ClosureRec',     NewLambdaType(GetType(xtPointer)));

  // record
  AddType('!AnonRecord', XType.Create(xtRecord), True);

  // < 64 bytes
  RegConst(0); RegConst(1); RegConst(2); RegConst(10);
  RegConst(1.0); RegConst(0.0);
end;


procedure TCompilerContext.AddUnitPath(const Source, Folder: string);
var i: Int32;
begin
  for i := 0 to High(UnitPaths) do
    if (UnitPaths[i].Source = Source) and (UnitPaths[i].Folder = Folder) then Exit;
  SetLength(UnitPaths, Length(UnitPaths) + 1);
  UnitPaths[High(UnitPaths)].Source := Source;
  UnitPaths[High(UnitPaths)].Folder := Folder;
end;

// {$unitpath a;b}: from the folder of the source, or else from one that units
// are looked for in
procedure TCompilerContext.AddUnitPaths(const Folders: string; const DocPos: TDocPos);
var
  Folder, Found: string;
  i: Int32;
begin
  for Folder in Folders.Split([';']) do
  begin
    if Trim(Folder) = '' then Continue;
    Found := CreateAbsoluteSearchPath(Trim(Folder), ExtractFileDir(ExpandFileName(DocPos.Document)));
    for i := 0 to LibrarySearchPaths.High do
      if not DirectoryExists(Found) then
        Found := CreateAbsoluteSearchPath(Trim(Folder), ExpandFileName(LibrarySearchPaths.Data[i]));
    if not DirectoryExists(Found) then
      Found := ExpandFileName(Trim(Folder));
    if not DirectoryExists(Found) then
      RaiseExceptionFmt('Cannot find the folder `%s`', [Trim(Folder)], DocPos);
    AddUnitPath(DocPos.Document, ExpandFileName(Found));
  end;
end;

procedure TCompilerContext.ProcessDirective(const Directive: string);
begin
  ProcessDirective(Directive, CurrentDocPos());
end;

procedure TCompilerContext.ProcessDirective(const Directive: string; const DocPos: TDocPos);
var
  S: TStringArray;
  DirectiveName, DirectiveValue: string;
begin
  // Simple directive parser
  S := Directive.Split([' ']);
  if Length(S) = 0 then Exit;
  // ensure 2 elements
  SetLength(s, 2);

  if S[0].EndsWith('+') and (S[1] = '') then
  begin
    SetLength(S[0], Length(S[0])-1);
    S[1] := 'true';
  end;

  if S[0].EndsWith('-') and (S[1] = '') then
  begin
    SetLength(S[0], Length(S[0])-1);
    S[1] := 'false';
  end;
  if S[1] = '+' then S[1] := 'true';
  if S[1] = '-' then S[1] := 'false';

  DirectiveName  := XprCase(S[0]);
  DirectiveValue := XprCase(S[1]);

  case DirectiveName of
    'rangechecks', 'r':
      case DirectiveValue of
        'on','true':   FSettings.RangeChecks := True;
        'off','false': FSettings.RangeChecks := False;
      else
        RaiseException('Unknown rangecheck setting', DocPos);
      end;
    'inline':
      case DirectiveValue of
        'on',  'true' : FSettings.CanInline := True;
        'off', 'false': FSettings.CanInline := False;
      else
        RaiseException('Unknown inline setting', DocPos);
      end;
    'jit':
      case DirectiveValue of
        'on':  FSettings.JIT := 2;
        'off': FSettings.JIT := 0;
        'low': FSettings.JIT := 1;
        'max': FSettings.JIT := 2;
        'full':FSettings.JIT := 3;
        'auto':FSettings.JIT := JIT_AUTO;
      else
        RaiseException('Unknown JIT mode', DocPos);
      end;
    'scopedenums':
      case DirectiveValue of
        'on', 'true':  FSettings.UnscopedEnums := False;
        'off','false': FSettings.UnscopedEnums := True;
      else
        RaiseException('Unknown scopedenums setting', DocPos);
      end;
    'hints':
      case DirectiveValue of
        'on', 'true':  FSettings.NoHints := False;
        'off','false': FSettings.NoHints := True;
      else
        RaiseException('Unknown hints setting', DocPos);
      end;
    'warnings':
      case DirectiveValue of
        'on', 'true':  FSettings.NoWarnings := False;
        'off','false': FSettings.NoWarnings := True;
      else
        RaiseException('Unknown warnings setting', DocPos);
      end;
    // Delphi's switch: off makes s[i] on strings 1-based, as in FPC
    'zerobasedstrings':
      case DirectiveValue of
        'on', 'true':  FSettings.OneBasedStrings := False;
        'off','false': FSettings.OneBasedStrings := True;
      else
        RaiseException('Unknown zerobasedstrings setting', DocPos);
      end;
    // off: `cdecl` on a routine is only read, @Routine stays Express's own
    // address of it, which native code cannot call
    'callbacks':
      case DirectiveValue of
        'on', 'true':  FSettings.NoCallbacks := False;
        'off','false': FSettings.NoCallbacks := True;
      else
        RaiseException('Unknown callbacks setting', DocPos);
      end;
    // For an executable on Windows: has it a console? As in FPC a unit has no
    // say in it
    'apptype':
      case DirectiveValue of
        'console': if CurrentUnit <= 1 then AppType := atConsole;
        'gui':     if CurrentUnit <= 1 then AppType := atGUI;
      else
        RaiseException('Unknown apptype: it is console or gui', DocPos);
      end;
    // the path is from the folder of the program, and may have spaces in it
    'appicon':
      begin
        DirectiveValue := Trim(Copy(Trim(Directive), Length('appicon') + 1, MaxInt)).DeQuotedString(#39).DeQuotedString('"');
        if DirectiveValue = '' then RaiseException('Expected the path of an .ico file', DocPos);
        if CurrentUnit <= 1 then
          AppIcon := ExpandFileName(IncludeTrailingPathDelimiter(ExtractFileDir(ExpandFileName(MainFileName))) + DirectiveValue);
      end;
    // more folders for the units that this file names, and only for those
    'unitpath':
      begin
        DirectiveValue := Trim(Copy(Trim(Directive), Length('unitpath') + 1, MaxInt)).DeQuotedString(#39).DeQuotedString('"');
        if DirectiveValue = '' then RaiseException('Expected a folder', DocPos);
        AddUnitPaths(DirectiveValue, DocPos);
      end;
    'assertions', 'c':
      case DirectiveValue of
        'on', 'true':  FSettings.Assertions := True;
        'off','false': FSettings.Assertions := False;
      else
        RaiseException('Unknown assertions setting', DocPos);
      end;

    else
      RaiseException('Unknown directive: '+DirectiveName, DocPos);
    end;
end;

procedure TCompilerContext.PushSettingOverride(setting: TCompilerSettings);
begin
  Self.FSettingOverride.Add(setting);
end;

function TCompilerContext.PopSettingOverride(): TCompilerSettings;
begin
  Result := Self.FSettingOverride.Pop();
end;

function TCompilerContext.CurrentSetting(Default: TCompilerSettings): TCompilerSettings;
begin
  if Self.FSettingOverride.Size = 0 then
    Result := Default
  else
    Result := Self.FSettingOverride.Data[Self.FSettingOverride.High()];
  Result.LoopDepth := FSettings.LoopDepth;
end;


// -----------------------------
// --- with X,Y,Z resolution ---
// -----------------------------
// Prop[i] where Prop is an indexed property of a with subject, or of Self
function TCompilerContext.TryResolveWithIndexed(const Name: string; const Indices: XTypeArray; DocPos: TDocPos; out FieldNode: XTree_Node): Boolean;
var
  i: Int32;
  Typ: XType;
  M: TXprVar;
begin
  Result := False;
  FieldNode := nil;
  if IsSystemName(Name) then Exit;
  for i := WithStack.High downto 0 do
  begin
    Typ := WithStack.Data[i].ObjVar.VarType;
    M := Self.TryGetVar(Name);
    if (M.VarType <> nil) and not (M.VarType is XType_Method) and (WithStack.Data[i].Implicit or not M.IsGlobal) then Continue;
    if (Typ is XType_Class) and (XType_Class(Typ).FieldOffset(Name) <> -1) then Exit;
    if (Typ is XType_Record) and (XType_Record(Typ).FieldOffset(Name) <> -1) then Exit;

    M := Self.ResolveMethod(Name, Indices, Typ, nil, [], DocPos);
    if (M = NullVar) or not (M.VarType is XType_Method) or (XType_Method(M.VarType).AccessStyle <> mtRead) then Continue;
    FieldNode := XTree_Field.Create(XTree_VarStub.Create(WithStack.Data[i].ObjVar, Self, DocPos),
                                    XTree_Identifier.Create(Name, Self, DocPos), Self, DocPos);
    Exit(True);
  end;
end;

// The type of a property that has a write routine and no read, or nil
function TCompilerContext.WriteOnlyType(const Name: string; Owner: XType): XType;
var
  List: TXprVarList;
  M: XType_Method;
  i: Int32;
begin
  Result := nil;
  if Owner = nil then Exit;
  List := Self.GetVarList(Name, True, True, Owner, 2);
  for i := 0 to List.High do
  begin
    if not (List.Data[i].VarType is XType_Method) then Continue;
    M := XType_Method(List.Data[i].VarType);
    if (M.AccessStyle = mtWrite) and (Length(M.Params) = 2) and M.Params[0].CanAssign(Owner) then
      Exit(M.Params[1]);
  end;
end;

// Pascal: TMine(x).FField is allowed where TMine is a descendant that this file
// declares, also when it is only there for that
function TCompilerContext.HasOwnDescendant(T: XType; Owner: XType; const Document: string): Boolean;
begin
  Result := False;
  if not FSettings.PascalInts then Exit;
  while (T is XType_Class) and (T <> Owner) do
  begin
    if SameUnitFile(XType_Class(T).DeclaredIn, Document) then Exit(True);
    T := XType_Class(T).Parent;
  end;
end;

function TCompilerContext.TryResolveWith(const Name: string; DocPos: TDocPos; out FieldNode: XTree_Node): Boolean;

  // Every method T has with this name is one that this code may not use
  function HidesMethod(T: XType_Class): Boolean;
  var
    List: TVMList;
    k: Int32;
    M: XType_Method;
    Owner: XType;
  begin
    if not T.VMT.Get(XprCase(Name), List) then Exit(False);
    for k := 0 to List.High do
    begin
      M := List.Data[k].MethodDef as XType_Method;
      if (M.Visibility = fvPublic) or SameUnitFile(M.UnitDoc, DocPos.Document) or (Length(M.Params) = 0) then Exit(False);
      Owner := M.Params[0];
      if InMethodOf(Owner, M.Visibility = fvProtected) or
         ((M.Visibility = fvProtected) and HasOwnDescendant(T, Owner, DocPos.Document)) then Exit(False);
    end;
    Result := List.High >= 0;
  end;

var
  i: Int32;
  typ: XType;
  found: Boolean;
  VarStub: XTree_VarStub;
  Shadow: XType;
  M: TXprVar;
  StaticFn: string;
  Info: TFieldInfo;
  DeclClass: XType_Class;
begin
  Result := False;
  FieldNode := nil;
  if IsSystemName(Name) then Exit;

  for i := WithStack.High downto 0 do
  begin
    typ := WithStack.Data[i].ObjVar.VarType;
    found := False;

    if WithStack.Data[i].Implicit then
    begin
      M := Self.TryGetVar(Name);
      if (M.VarType <> nil) and not M.IsGlobal then Continue;
    end;

    if typ is XType_Class then
    begin
      // a field of the subject that this code may not use hides nothing
      if FSettings.PascalInts and (not WithStack.Data[i].Implicit) and
         XType_Class(typ).FieldInfoOf(Name, Info, DeclClass) and (Info.Visibility <> fvPublic) and
         ((Info.UnitDoc = '') or not SameUnitFile(Info.UnitDoc, DocPos.Document)) and
         not InMethodOf(DeclClass, Info.Visibility = fvProtected) and
         not ((Info.Visibility = fvProtected) and HasOwnDescendant(typ, DeclClass, DocPos.Document)) then Continue;
      if FSettings.PascalInts and (not WithStack.Data[i].Implicit) and HidesMethod(XType_Class(typ)) then Continue;
      if XType_Class(typ).FieldOffset(Name) <> -1 then found := True
      else if XType_Class(typ).VMT.Contains(XprCase(Name)) then found := True;
    end
    else if typ is XType_Record then
    begin
      if XType_Record(typ).FieldOffset(Name) <> -1 then found := True;
    end;

    // Check properties/read-methods (a variable of the name, such as a
    // parameter `default`, is not hidden by a method like Default())
    if (not found) and (typ <> nil) then
    begin
      Shadow := Self.TryGetVar(Name).VarType;
      // a type's own methods are not variables that hide it
      if (Shadow = nil) or ((Shadow is XType_Method) and XType_Method(Shadow).TypeMethod) then
        // (in Pascal a type has what it declares, not Express's s.Default and s.Pop)
        found := Self.ResolveMethod(Name, [], typ, nil, [], DocPos, nil, False,
                                    FSettings.PascalInts and IsIntrinsicName(Name)) <> NullVar
      // Pascal: what a with subject has hides the variables around it, and what
      // Self has, inherited or not, the variables and routines outside the class
      else if FSettings.PascalInts and (typ is XType_Class) then
      begin
        M := Self.ResolveMethod(Name, [], typ, nil, [], DocPos);
        found := (M.VarType is XType_Method) and
                 (WithStack.Data[i].Implicit or (XType_Method(M.VarType).AccessStyle = mtRead)) and
                 (Length(XType_Method(M.VarType).Params) > 0) and (XType_Method(M.VarType).Params[0] is XType_Class);
      end;
    end;

    if (not found) and FSettings.PascalInts then
      found := Self.WriteOnlyType(Name, typ) <> nil;

    if found then
    begin
      VarStub := XTree_VarStub.Create(WithStack.Data[i].ObjVar, Self, DocPos);
      // Pascal: a bare function of the subject that is no field is a call (ClassName)
      if FSettings.PascalInts and (typ is XType_Class) and (XType_Class(typ).FieldOffset(Name) = -1) then
      begin
        M := Self.ResolveMethod(Name, [], typ, nil, [], DocPos);
        if (M <> NullVar) and (M.VarType is XType_Method) and
           (XType_Method(M.VarType).AccessStyle = mtMethod) and
           (XType_Method(M.VarType).ReturnType <> nil) then
        begin
          FieldNode := XTree_Invoke.Create(XTree_Identifier.Create(Name, Self, DocPos), [], Self, DocPos);
          XTree_Invoke(FieldNode).SelfExpr := VarStub;
          Exit(True);
        end;
      end;
      FieldNode := XTree_Field.Create(
        VarStub,
        XTree_Identifier.Create(Name, Self, DocPos),
        Self, DocPos
      );
      Result := True;
      Exit;
    end;

    // a static function of Self's class that a used unit declares
    if FSettings.PascalInts and WithStack.Data[i].Implicit and (typ is XType_Class) and (Self.TryGetVar(Name).VarType = nil) then
    begin
      StaticFn := FindStatic('', Name, typ);
      if StaticFn <> '' then
      begin
        FieldNode := XTree_Invoke.Create(XTree_Identifier.Create(StaticFn, Self, DocPos), [], Self, DocPos);
        Exit(True);
      end;
    end;
  end;
end;

// ============================================================================
// Basenode
//
var
  __TOTAL_NODES: Int32 = 0;

constructor XTree_Node.Create(ACTX: TCompilerContext; DocPos: TDocPos);
begin
  Inc(__TOTAL_NODES);
  Self.FDocPos   := DocPos;
  Self.FContext  := ACTX;
  Self.FResType  := nil;
  if ACTX <> nil then
  begin
    ACTX.AddManagedNode(Self);
    Self.FSettings := ACTX.FSettings;
  end
  (* else
    WriteLn('Will leak: ', Self.InstanceSize, 'b');
  *)
end;


destructor XTree_Node.Destroy;
begin
  if FContext <> nil then
    FContext.RemoveManagedNode(Self);
  inherited;
end;

function XTree_Node.Emit(instr: EIntermediate; args: array of TXprVar; Doc: TDocPos): SizeInt;
begin
  Result := ctx.Emit(GetInstr(instr, args), FDocPos, FContext.CurrentSetting(Self.FSettings));
end;

function XTree_Node.Emit(instr: EIntermediate; Doc: TDocPos): SizeInt;
begin
  Result := ctx.Emit(GetInstr(instr), FDocPos, FContext.CurrentSetting(Self.FSettings));
end;

function XTree_Node.Emit(Opcode: TInstruction; Doc: TDocPos): SizeInt;
begin
  Result := ctx.Emit(OpCode, FDocPos, FContext.CurrentSetting(Self.FSettings));
end;


function XTree_Node.ToString(offset:string=''): string;
begin
  Result := Offset + System.Copy(Self.ClassName(), 7, Length(Self.ClassName())-6)+'(...)';
end;

function XTree_Node.ResType(): XType;
begin
  Result := FResType;
end;

function XTree_Node.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  result := NullResVar;
end;

function XTree_Node.CompileLValue(Dest: TXprVar): TXprVar;
begin
  Result := NullResVar; // silent handling in whatever node
end;

function XTree_Node.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags=[]): TXprVar;
begin
  result := NullResVar;
end;

procedure XTree_Node.Hint(Msg: string);
begin
  Hint(Msg, FDocPos);
end;

procedure XTree_Node.Hint(Msg: string; ADocPos: TDocPos);
begin
  if (FContext <> nil) and not FSettings.NoHints and not FContext.FSettings.NoHints then
    FContext.AddDiagnostic(dkHint, Msg, ADocPos);
end;

procedure XTree_Node.Warning(Msg: string);
begin
  Warning(Msg, FDocPos);
end;

procedure XTree_Node.Warning(Msg: string; ADocPos: TDocPos);
begin
  if (FContext <> nil) and not FSettings.NoWarnings and not FContext.FSettings.NoWarnings then
    FContext.AddDiagnostic(dkWarning, Msg, ADocPos);
end;

procedure XTree_Node.SetResTypeHint(AHintType: XType);
begin
  Self.FResTypeHint := AHintType;
end;

function XTree_Node.Copy(): XTree_Node;
begin
  RaiseException('Internal error: Basenode is virtual', FDocPos);
  Result := nil;
end;


(*~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~*)

constructor XType.Create(ABaseType: EExpressBaseType = xtUnknown);
begin
  TypeOfExpr := nil;
  RangeLoExpr := nil;
  RangeHiExpr := nil;
  BaseType := ABaseType;
end;

destructor XType.Destroy;
begin
  TypeOfExpr := nil;
  RangeLoExpr := nil;
  RangeHiExpr := nil;
  inherited;
end;

function XType.Size(): SizeInt;
begin
  Result := XprTypeSize[BaseType];
end;

function XType.Alignment(): SizeInt;
var
  MAX_ALIGNMENT: Int32;
begin
  System.Assert(Self<>nil, 'XType.Alignment: THIS IS IMPOSSIBLE');
  Result := XprTypeSize[Self.BaseType];

  // Default to 8-byte max alignment.
  // - 64-bit x86 (CPUAMD64)
  // - 64-bit ARM (CPUAARCH64)
  // - 32-bit ARM (CPUARM)
  // - 32-bit x86 on Windows (Win32)
  MAX_ALIGNMENT := 8;

  // Linux 32bit aligns with sizeof(gpr) google says.
  {$IFDEF CPUI386}
    {$IFDEF UNIX}
      MAX_ALIGNMENT := 4;
    {$ENDIF}
  {$ENDIF}

  // 3. Apply the cap (safer and faster than using the Math.Min function)
  if Result > MAX_ALIGNMENT then
    Result := MAX_ALIGNMENT;

  // 4. Fallback for unhandled/unknown types (-1)
  if Result <= 0 then
    Result := 1;
end;

procedure XType.Assert();
begin
  if(Self = nil) then raise Exception.Create('Unrecognized type. Resolved to nil');
end;

function XType.Hash(): string;
begin
  Result := BT2S(Self.BaseType);
end;

function XType.ToString(): string;
begin
  if Self.Name <> '' then
    Result := Self.Name
  else
    Result := Self.ClassName;
end;

function XType.EvalCode(OP: EOperator; Other: XType): EIntermediate;
begin
  if other = nil then
    RaiseException('nil type passed to EvalCode');

  Result := OP2IC(OP);
end;

function XType.CanAssign(Other: XType): Boolean;
begin
  Result := True;
end;

function XType.ResType(OP: EOperator; Other: XType; ctx: TCompilerContext): XType;
begin
  Result := ctx.GetType(GetEvalRes(OP, Self.BaseType, Other.BaseType));
end;

function XType.Equals(Other: XType): Boolean;
begin
  Result := Self.BaseType = Other.BaseType;
end;

function XType.IsManagedType(ctx: TCompilerContext): Boolean;
begin
  System.Assert(Self <> nil, 'XType.IsManagedType: It should be impossible');
  Result := (Self.BaseType in XprRefcountedTypes) or
            ((Self.BaseType = xtRecord) and ctx.IsManagedRecord(Self));
end;

(*~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~*)

constructor TXprVar.Create(AType: XType; AAddr:PtrInt=0; AMemPos: EMemPos=mpLocal);
begin
  Self.VarType   := AType;
  Self.Addr      := AAddr;
  Self.MemPos    := AMemPos;
  Self.Reference := False;
  Self.IsGlobal  := False;
  Self.NestingLevel := 0;
  Self.NonWriteable := False;
  Self.KnownValue := False;
  Self.ConstValue := 0;
  Self.IsTemporary := False;
  Self.IsBorrowedRef := False;
  Self.Boxed := False;
end;

function TXprVar.IfRefDeref(ctx: TCompilerContext): TXprVar;
begin
  if Self.Reference then
  begin
    Result := Self.Deref(ctx, NullResVar);
    //Result.IsTemporary := Self.IsTemporary;
  end
  else
    Result := Self;
end;

function TXprVar.DerefToTemp(ctx: TCompilerContext): TXprVar;
begin
  Result := Self.Deref(ctx, NullResVar);
end;

function TXprVar.Deref(ctx: TCompilerContext; Dest: TXprVar): TXprVar;
var
  instr: EIntermediate;
begin
  Assert(Self.VarType <> nil);

  if Dest = NullResVar then
  begin
    Result := ctx.GetTempVar(Self.VarType);
    Result.IsBorrowedRef := True;
    ctx.Variables.Data[ctx.Variables.High] := Result;  // write flag back to canonical store
  end
  else
    Result := Dest;


  ctx.Emit(
    GetInstr(icDREF,[Result, Self, Immediate(Self.VarType.Size)]),
    ctx.Intermediate.DocPos.Data[ctx.Intermediate.Code.High],
    ctx.FSettings
  );
end;

function TXprVar.IsManaged(ctx: TCompilerContext): Boolean;
begin
  if Self.IsTemporary then Exit(False);
  Result := Self.VarType.IsManagedType(ctx);
end;

function TXprVar.InCurrentScope(ctx: TCompilerContext): Boolean;
begin
  Result := Self.NestingLevel = ctx.Scope;
end;

(*~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~*)

operator = (L,R: TXprVar): Boolean;
begin
  Result := (L.VarType = R.VarType) and (L.Addr = R.Addr) and (L.Reference = R.Reference) and (L.IsGlobal = R.IsGlobal);
end;

operator <> (L,R: TXprVar): Boolean;
begin
  Result := (L.VarType <> R.VarType) or (L.Addr <> R.Addr) or (L.Reference <> R.Reference) or (L.IsGlobal <> R.IsGlobal);
end;


// ----------------------------------------------------------------------------
//
function GetInstr(OP: EIntermediate; args: array of TXprVar): TInstruction;
var
  i: Int32;
begin
  FillChar(Result, SizeOf(TInstruction), 0);
  Result.Code  := OP;
  Result.nArgs := Length(args);
  for i:=0 to Min(High(Result.Args), Result.nArgs-1) do
  begin
    Result.Args[i].Arg := args[i].Addr;
    if(args[i].VarType <> nil) then
      Result.Args[i].BaseType := args[i].VarType.BaseType
    else
      Result.Args[i].BaseType := xtUnknown;
    Result.Args[i].Pos := args[i].MemPos;

    // might be useful
    Result.Args[i].NestingLevel := args[i].NestingLevel;
    Result.Args[i].IsTemporary  := args[i].IsTemporary;
    Result.Args[i].Reference    := args[i].Reference;
  end;
end;

function GetInstr(OP: EIntermediate): TInstruction;
begin
  FillChar(Result, SizeOf(TInstruction), 0);
  Result.Code  := OP;
  Result.nArgs := 0;
end;

function STORE_FAST(Left, Right: TXprVar; Heap: Boolean): TInstruction;
begin
  if Heap then
    Result := GetInstr(icMOVH,[Left, Right, Immediate(Right.VarType.Size)])
  else
    Result := GetInstr(icMOV,  [Left, Right, Immediate(Right.VarType.Size)]);
end;

function Immediate(v: PtrInt; Typ: XType = nil): TXprVar;
begin
  Result := TXprVar.Create(Typ, v, mpImm);
end;

function External(v: PtrInt; Typ: XType = nil): TXprVar;
begin
  Result := TXprVar.Create(Typ, v, mpHeap);
end;

function OpAddr(v: PtrInt; loc:EMemPos=mpHeap): TXprVar;
begin
  Result := TXprVar.Create(nil, v, loc);
end;


operator + (left: XNodeArray; Right: XNodeArray): XNodeArray;
var i: Int32;
begin
  SetLength(Result, Length(left)+Length(right));

  for i := 0 to High(left) do Result[i] := left[i];

  for i := 0 to High(right) do Result[Length(left) + i] := right[i];
end;

// Opens Count places at At. By assignment, not Move: objects are counted when
// Express compiles this. What is in the places is to be written over.
procedure OpenNodes(var Arr: XNodeArray; At, Count: Int32);
var i: Int32;
begin
  SetLength(Arr, Length(Arr) + Count);
  for i := High(Arr) downto At + Count do
    Arr[i] := Arr[i - Count];
end;

operator + (left: XTypeArray; Right: XType): XTypeArray;
begin
  Result := left;
  SetLength(Result, Length(Result)+1);
  Result[High(Result)] := Right;
end;

// ============================================================================
// Whether SubstTypeParams would change the type: it refers to a type parameter,
// or to a type that is this specialization's own. It may refer to itself.
function TCompilerContext.NamesTypeParam(T: XType; const Params: TStringArray): Boolean;
var
  Seen: XTypeArray;

  function Walk(T: XType): Boolean;
  var i: Int32;
  begin
    Result := False;
    if T = nil then Exit;
    for i := 0 to High(FOwnFrom) do
      if FOwnFrom[i] = T then Exit(True);
    if T.BaseType = xtUnknown then
    begin
      for i := 0 to High(Params) do
        if XprCase(T.Name) = XprCase(Params[i]) then Exit(True);
      Exit;
    end;
    for i := 0 to High(Seen) do
      if Seen[i] = T then Exit;
    Seen += T;

    if T.BaseType = xtPointer then
      Result := Walk(XType_Pointer(T).ItemType)
    else if T is XType_Set then
      Result := Walk(XType_Set(T).ElemType)
    else if T is XType_Record then
    begin
      for i := 0 to XType_Record(T).FieldTypes.High do
        if Walk(XType_Record(T).FieldTypes.Data[i]) then Exit(True);
    end
    else if T is XType_StaticArray then
      Result := Walk(XType_StaticArray(T).ItemType)
    else if T is XType_Array then
      Result := Walk(XType_Array(T).ItemType)
    else if T is XType_Method then
    begin
      for i := 0 to High(XType_Method(T).Params) do
        if Walk(XType_Method(T).Params[i]) then Exit(True);
      Result := Walk(XType_Method(T).ReturnType);
    end;
  end;

begin
  Seen := nil;
  Result := Walk(T);
end;

// Of the types declared in a generic's body, those that depend on its type
// parameters. One that refers to such a type does too, in any order.
function TCompilerContext.DependentTypes(const Decls: XNodeArray; const Params: TStringArray): XNodeArray;
var
  Names: TStringArray;
  Open: array of Boolean;
  i: Int32;
  Found: Boolean;
begin
  Result := nil;
  Names  := Copy(Params);
  Open   := nil;
  SetLength(Open, Length(Decls));
  repeat
    Found := False;
    for i := 0 to High(Decls) do
      if (not Open[i]) and (Decls[i] is XTree_TypeDecl) and
         NamesTypeParam(XTree_TypeDecl(Decls[i]).TypeDef, Names) then
      begin
        Open[i] := True;
        Found   := True;
        Names   += XTree_TypeDecl(Decls[i]).Name;
      end;
  until not Found;

  for i := 0 to High(Decls) do
    if Open[i] then Result += Decls[i];
end;

// SubstTypeParams
// Walks a type tree and replaces xtUnknown type-param placeholders with their
// concrete types, creating NEW type objects (never mutating shared originals).
//
function TCompilerContext.SubstTypeParams(T: XType;
    const Params: TStringArray; const Concretes: XTypeArray): XType;
var
  i:          Int32;
  inner:      XType;
  newRet:     XType;
  newP:       XTypeArray;
  newPassing: TPassArgsBy;
  TM:         XType_Method;
  REC:        XType_Record;
  newFT:      XTypeList;
  changed:    Boolean;
begin
  /// XXX Todo E2 presevation
  if T = nil then Exit(nil);

  for i := 0 to High(FOwnFrom) do
    if T = FOwnFrom[i] then Exit(FOwnTo[i]);

  // Direct type param placeholder: T, K, V, U ...
  if T.BaseType = xtUnknown then
  begin
    for i := 0 to High(Params) do
      if XprCase(T.Name) = XprCase(Params[i]) then
        Exit(Concretes[i]);
    Exit(T);
  end;

  // (PNode = ^TNode, and TNode holds a PNode: the walk would not end)
  if not NamesTypeParam(T, Params) then Exit(T);

  if T is XType_Set then
  begin
    inner := SubstTypeParams(XType_Set(T).ElemType, Params, Concretes);
    if inner <> XType_Set(T).ElemType then
      Exit(NewSetType(inner, XType_Set(T).Lo, XType_Set(T).Hi, NoDocPos));
    Exit(T);
  end;

  if (T.BaseType = xtPointer) and (XType_Pointer(T).ItemType <> nil) then
  begin
    inner := SubstTypeParams(XType_Pointer(T).ItemType, Params, Concretes);
    if inner <> XType_Pointer(T).ItemType then
    begin
      if T is XType_ClassRef then Exit(ClassRefOf(inner));
      Result := XType_Pointer.Create(inner);
      Self.AddManagedType(Result);
      Exit;
    end;
    Exit(T);
  end;

  // (first: A; second: B) - record with generic field types
  if T is XType_Record then
  begin
    REC     := XType_Record(T);
    changed := False;
    newFT.Init([]);
    for i := 0 to REC.FieldTypes.High do
    begin
      inner := SubstTypeParams(REC.FieldTypes.Data[i], Params, Concretes);
      newFT.Add(inner);
      if inner <> REC.FieldTypes.Data[i] then changed := True;
    end;
    if changed then
    begin
      if REC is XType_Lambda then
        Result := XType_Lambda.Create(REC.FieldNames, newFT)
      else
      begin
        Result := XType_Record.Create(REC.FieldNames, newFT);
        XType_Record(Result).Aligned := REC.Aligned;
      end;
      Result.Name := REC.Name;
      Self.AddManagedType(Result);
      Exit;
    end;
    newFT.Free;
    Exit(T);
  end;

  // array[N] of T
  if T is XType_StaticArray then
  begin
    inner := SubstTypeParams(XType_StaticArray(T).ItemType, Params, Concretes);
    if inner <> XType_StaticArray(T).ItemType then
    begin
      Result := XType_StaticArray.Create(inner, XType_StaticArray(T).Lo, XType_StaticArray(T).Count);
      Self.AddManagedType(Result);
      Exit;
    end;
    Exit(T);
  end;

  // array of T
  if T is XType_Array then
  begin
    inner := SubstTypeParams(XType_Array(T).ItemType, Params, Concretes);
    if inner <> XType_Array(T).ItemType then
    begin
      Result := XType_Array.Create(inner);
      Self.AddManagedType(Result);
      Exit;
    end;
    Exit(T);
  end;

  // func(T): U
  if T is XType_Method then
  begin
    TM      := XType_Method(T);
    newRet  := SubstTypeParams(TM.ReturnType, Params, Concretes);
    changed := newRet <> TM.ReturnType;
    SetLength(newP,       Length(TM.Params));
    SetLength(newPassing, Length(TM.Passing));
    for i := 0 to High(TM.Params) do
    begin
      newP[i]       := SubstTypeParams(TM.Params[i], Params, Concretes);
      newPassing[i] := TM.Passing[i];
      if newP[i] <> TM.Params[i] then changed := True;
    end;
    if changed then
    begin
      Result := XType_Method.Create(TM.Name, newP, newPassing, newRet, TM.TypeMethod);
      XType_Method(Result).RealParamcount    := TM.RealParamcount;
      XType_Method(Result).ParamNames        := TM.ParamNames;
      XType_Method(Result).ParamDefaults     := TM.ParamDefaults;
      XType_Method(Result).CallingConvention := TM.CallingConvention;
      XType_Method(Result).ClassMethod       := TM.ClassMethod;
      XType_Method(Result).AccessStyle       := TM.AccessStyle;
      XType_Method(Result).ReadsField        := TM.ReadsField;
      XType_Method(Result).IsNested          := TM.IsNested;
      XType_Method(Result).NestingLevel      := TM.NestingLevel;
      XType_Method(Result).IsAutocast        := TM.IsAutocast;
      XType_Method(Result).Visibility        := TM.Visibility;
      XType_Method(Result).UnitDoc           := TM.UnitDoc;
      Self.AddManagedType(Result);
      Exit;
    end;
    Exit(T);
  end;

  // Pointer / other
  Result := T;
end;

// ============================================================================
// SpecializeType
// Looks up a generic type template (class or alias), copies its AST,
// injects 'type K = Int; type V = String' at the front (same as CopyMethod)
// compiles the concrete class, registers and caches it.
function TCompilerContext.SpecializeType(SourceName, ConcreteTypeName: string;
                                          ExplicitParams: XTypeArray;
                                          DocPos: TDocPos): XType;
var
  clone, template: XTree_Node;
  cloneClass:      XTree_ClassDecl;
  TypeParams:      TStringArray;
  TypeConstraints: TStringArray;
  cacheKey, name:  string;
  i, j, k, oldLen: Int32;
  method:          XTree_Function;
  cached, resolvedDef, templateDef, selfTyp: XType;
  specNode: XTree_Specialize;
  nested, SavedFor, SavedUnit: Int32;
  typNode: XTree_TypeDecl;
  SavedGenNS: string;
  SavedFrom, SavedTo: XTypeArray;

  // The types declared in a generic's body are bound like its type parameters:
  // each specialization has its own, in its fields and its methods.
  procedure BindOwnTypes(const Own: XNodeArray);
  var
    i: Int32;
    T: XType;
    Pointers: XTypeArray;
  begin
    Pointers := nil;
    for i := 0 to High(Own) do
    begin
      T := XTree_TypeDecl(Own[i]).TypeDef;
      if (T.BaseType = xtPointer) and (XType_Pointer(T).ItemType <> nil) and not (T is XType_ClassRef) then
      begin
        // PNode = ^TNode comes before TNode, which can hold a PNode: what it
        // points to is filled in when all are there
        T := XType_Pointer.Create(XType_Pointer(T).ItemType);
        Self.AddManagedType(T);
        Pointers += T;
      end else
        T := SubstTypeParams(T, TypeParams, ExplicitParams);
      FOwnFrom       += XTree_TypeDecl(Own[i]).TypeDef;
      FOwnTo         += T;
      TypeParams     += XTree_TypeDecl(Own[i]).Name;
      ExplicitParams += T;
    end;

    for i := 0 to High(Pointers) do
      XType_Pointer(Pointers[i]).ItemType :=
        SubstTypeParams(XType_Pointer(Pointers[i]).ItemType, TypeParams, ExplicitParams);
  end;

begin
  // Look up the template first - needed for constraint validation regardless of cache
  template := GetGenericType(SourceName);
  if template = nil then
    Self.RaiseException(Format('specialize: no generic type named `%s`', [SourceName]) + UnseenNote(SourceName), DocPos);

  if template is XTree_ClassDecl then
  begin
    TypeParams      := XTree_ClassDecl(template).TypeParams;
    TypeConstraints := XTree_ClassDecl(template).TypeConstraints;
  end
  else if template is XTree_TypeDecl then
  begin
    TypeParams      := XTree_TypeDecl(template).TypeParams;
    TypeConstraints := XTree_TypeDecl(template).TypeConstraints;
  end
  else
    Self.RaiseExceptionFmt('specialize: `%s` is not a generic type template', [SourceName], DocPos);

  if Length(ExplicitParams) <> Length(TypeParams) then
    Self.RaiseExceptionFmt(
      'specialize: `%s` expects %d type parameter(s), got %d',
      [SourceName, Length(TypeParams), Length(ExplicitParams)], DocPos);

  // Validate constraints before cache check - always enforce even on repeated calls
  for i := 0 to High(TypeParams) do
  begin
    if (i > High(TypeConstraints)) or (TypeConstraints[i] = '') then Continue;
    case XprCase(TypeConstraints[i]) of
      'type': ; // accepts anything
      'array':
        if not (ExplicitParams[i] is XType_Array) then
          Self.RaiseExceptionFmt(
            'specialize: type param `%s` of `%s` requires an array type, got `%s`',
            [TypeParams[i], SourceName, ExplicitParams[i].ToString()], DocPos);
      'class':
        if not (ExplicitParams[i] is XType_Class) then
          Self.RaiseExceptionFmt(
            'specialize: type param `%s` of `%s` requires a class type, got `%s`',
            [TypeParams[i], SourceName, ExplicitParams[i].ToString()], DocPos);
      'pointer':
        if ExplicitParams[i].BaseType <> xtPointer then
          Self.RaiseExceptionFmt(
            'specialize: type param `%s` of `%s` requires a pointer type, got `%s`',
            [TypeParams[i], SourceName, ExplicitParams[i].ToString()], DocPos);
      'numeric':
        if (ExplicitParams[i] is XType_Pointer) or
           not (ExplicitParams[i] is XType_Numeric) then
          Self.RaiseExceptionFmt(
            'specialize: type param `%s` of `%s` requires a numeric scalar type, got `%s`',
            [TypeParams[i], SourceName, ExplicitParams[i].ToString()], DocPos);
    end;
  end;

  // Cache check - constraints passed, safe to return existing specialization
  cacheKey := XprCase(ConcreteTypeName);
  cached := Self.GetType(cacheKey);
  if cached <> nil then
    Exit(cached);
  clone := template.Copy();

  SavedFrom := FOwnFrom;
  SavedTo   := FOwnTo;
  FOwnFrom  := nil;
  FOwnTo    := nil;
  SavedFor  := GeneratingFor;
  GeneratingFor := UnitOfTypeArgs(ExplicitParams);
  try
  if clone is XTree_ClassDecl then
  begin
    cloneClass := XTree_ClassDecl(clone);
    SetLength(cloneClass.TypeParams, 0);
    SetLength(cloneClass.TypeConstraints, 0);
    cloneClass.ClassDeclName := ConcreteTypeName;

    // Add the generic class name itself (e.g. 'TSet') to the substitution list,
    // mapping it directly to the concrete class type being built.
    selfTyp := XType.Create(xtUnknown);
    selfTyp.Name := ConcreteTypeName;
    Self.AddManagedType(selfTyp);

    oldLen := Length(TypeParams);
    SetLength(TypeParams, oldLen + 1);
    SetLength(ExplicitParams, oldLen + 1);
    TypeParams[oldLen] := SourceName;
    ExplicitParams[oldLen] := selfTyp;      // "TSet_Int64" --> "TSet"

    // type TItems = specialize TList<T> in the class: each specialization of
    // the class has its own, and that is what the name stands for in it
    for i := 0 to High(cloneClass.TypeDecls) do
      if cloneClass.TypeDecls[i] is XTree_Specialize then
      begin
        specNode := XTree_Specialize(cloneClass.TypeDecls[i]);
        if not specNode.IsTypeSpecialization then Continue;
        selfTyp := XType.Create(xtUnknown);
        selfTyp.Name := ConcreteTypeName + '.' + specNode.ConcreteTypeName;
        Self.AddManagedType(selfTyp);
        TypeParams     += specNode.ConcreteTypeName;
        ExplicitParams += selfTyp;
        specNode.ConcreteTypeName := selfTyp.Name;
      end;

    BindOwnTypes(DependentTypes(cloneClass.TypeDecls, TypeParams));

    // Parent can be generic placeholders as well - Resolve
    for i := 0 to High(cloneClass.ParentExplicitTypes) do
      cloneClass.ParentExplicitTypes[i] := SubstTypeParams(
        cloneClass.ParentExplicitTypes[i], TypeParams, ExplicitParams);

    // Resolve every outer uses of all templates types
    // field declr and function declr.
    for i:=0 to High(cloneClass.Fields) do
      XTree_VarDecl(cloneClass.Fields[i]).VarType := SubstTypeParams(
        XTree_VarDecl(cloneClass.Fields[i]).VarType,
        TypeParams,
        ExplicitParams
      );

    for i:=0 to High(cloneClass.Methods) do
    begin
      // arguments
      for k:=0 to High(XTree_Function(cloneClass.Methods[i]).ArgTypes) do
        XTree_Function(cloneClass.Methods[i]).ArgTypes[k] := SubstTypeParams(
          XTree_Function(cloneClass.Methods[i]).ArgTypes[k],
          TypeParams,
          ExplicitParams
        );

      // result
      if XTree_Function(cloneClass.Methods[i]).RetType <> nil then
        XTree_Function(cloneClass.Methods[i]).RetType := SubstTypeParams(
          XTree_Function(cloneClass.Methods[i]).RetType,
          TypeParams,
          ExplicitParams
        );
    end;

    for i := 0 to High(cloneClass.TypeDecls) do
    begin
      if cloneClass.TypeDecls[i] is XTree_Specialize then
      begin
        specNode := XTree_Specialize(cloneClass.TypeDecls[i]);
        for k := 0 to High(specNode.ExplicitTypes) do
          specNode.ExplicitTypes[k] := SubstTypeParams(specNode.ExplicitTypes[k], TypeParams, ExplicitParams);
      end
      else if cloneClass.TypeDecls[i] is XTree_TypeDecl then
      begin
        typNode := XTree_TypeDecl(cloneClass.TypeDecls[i]);
        typNode.TypeDef := SubstTypeParams(typNode.TypeDef, TypeParams, ExplicitParams);
      end;
    end;

    // Inject 'type K = Int; type V = String' at the front of each method body
    // so DelayedCompile can resolve type params used inside method bodies.
    for i := 0 to High(cloneClass.Methods) do
    begin
      if not (cloneClass.Methods[i] is XTree_Function) then Continue;
      method := XTree_Function(cloneClass.Methods[i]);
      if method.ProgramBlock = nil then Continue;

      OpenNodes(method.ProgramBlock.List, 0, Length(TypeParams));
      for j := 0 to High(TypeParams) do
      begin
        //Writeln('[',ConcreteTypeName,'] Injecting: ', TypeParams[j],' = ', ExplicitParams[j].ToString());
        method.ProgramBlock.List[j] := XTree_TypeDecl.Create(
          TypeParams[j],
          ExplicitParams[j],
          Self,
          DocPos
        );
      end;

      // the class's own nested types (THashElement = record key: K ...) are
      // this specialization's in the body, not another one's of the same name
      nested := 0;
      for j := 0 to High(cloneClass.TypeDecls) do
        if cloneClass.TypeDecls[j] is XTree_TypeDecl then Inc(nested);
      if nested > 0 then
      begin
        OpenNodes(method.ProgramBlock.List, Length(TypeParams), nested);
        k := Length(TypeParams);
        for j := 0 to High(cloneClass.TypeDecls) do
          if cloneClass.TypeDecls[j] is XTree_TypeDecl then
          begin
            method.ProgramBlock.List[k] := XTree_TypeDecl.Create(
              XTree_TypeDecl(cloneClass.TypeDecls[j]).Name,
              XTree_TypeDecl(cloneClass.TypeDecls[j]).TypeDef, Self, DocPos);
            Inc(k);
          end;
      end;
    end;

    // the bodies are compiled where the generic was declared: they see its unit's uses
    SavedGenNS := Self.GenericNS;
    Self.GenericNS := XTree_ClassDecl(template).GenericNS;
    SavedUnit        := Self.GenericUnit;
    Self.GenericUnit := XTree_ClassDecl(template).GenericUnit;
    Inc(Generating);
    try
      cloneClass.Compile(NullResVar, []);
    finally
      Dec(Generating);
      Self.GenericNS := SavedGenNS;
      Self.GenericUnit := SavedUnit;
    end;
    Result := Self.GetType(XprCase(ConcreteTypeName));
  end
  else
  begin
    // Simple type alias: e.g. type TArray<T> = array of T
    // Use SubstTypeParams to build a FRESH type structure without mutating
    // the template's TypeDef (which would corrupt subsequent specializations).
    j := Length(TypeParams);
    BindOwnTypes(XTree_TypeDecl(template).OwnTypes);
    for i := j to High(ExplicitParams) do
      Self.ResolveToFinalType(ExplicitParams[i]);
    templateDef := XTree_TypeDecl(template).TypeDef;
    resolvedDef := SubstTypeParams(templateDef, TypeParams, ExplicitParams);
    // Resolve any remaining xtUnknown references (e.g. named types not in params)
    Self.ResolveToFinalType(resolvedDef);
    Inc(Generating);
    Self.AddType(ConcreteTypeName, resolvedDef, True);
    Dec(Generating);
    Result := resolvedDef;

    // a generic record's methods: a copy of each for this specialization,
    // with the type parameters (and the generic's own name) bound in its body
    if Length(XTree_TypeDecl(template).Methods) > 0 then
    begin
      oldLen := Length(TypeParams);
      SetLength(TypeParams, oldLen + 1);
      SetLength(ExplicitParams, oldLen + 1);
      TypeParams[oldLen] := SourceName;
      ExplicitParams[oldLen] := resolvedDef;
      for i := 0 to High(XTree_TypeDecl(template).Methods) do
      begin
        method := XTree_Function(XTree_TypeDecl(template).Methods[i].Copy());
        method.SelfType := resolvedDef;
        for k := 0 to High(method.ArgTypes) do
          method.ArgTypes[k] := SubstTypeParams(method.ArgTypes[k], TypeParams, ExplicitParams);
        if method.RetType <> nil then
          method.RetType := SubstTypeParams(method.RetType, TypeParams, ExplicitParams);
        if method.ProgramBlock <> nil then
        begin
          OpenNodes(method.ProgramBlock.List, 0, Length(TypeParams));
          for j := 0 to High(TypeParams) do
            method.ProgramBlock.List[j] := XTree_TypeDecl.Create(TypeParams[j], ExplicitParams[j], Self, DocPos);
        end;
        SavedGenNS := Self.GenericNS;
        Self.GenericNS := XTree_TypeDecl(template).GenericNS;
        SavedUnit        := Self.GenericUnit;
        Self.GenericUnit := XTree_TypeDecl(template).GenericUnit;
        Inc(Generating);
        try
          method.Compile(NullResVar, []);
        finally
          Dec(Generating);
          Self.GenericNS := SavedGenNS;
          Self.GenericUnit := SavedUnit;
        end;
      end;
    end;
  end;

  finally
    FOwnFrom := SavedFrom;
    FOwnTo   := SavedTo;
    GeneratingFor := SavedFor;
  end;

  if Result = nil then
    Self.RaiseExceptionFmt(
      'specialize: compilation of `%s` produced no type', [ConcreteTypeName], DocPos);
end;

initialization
  InitCriticalSection(LiteralPoolLock);
  for BaseTypeKeyOf := Low(EExpressBaseType) to High(EExpressBaseType) do
    BaseTypeKeys[BaseTypeKeyOf] := XprCase(BT2S(BaseTypeKeyOf));

finalization
  // (run by Express, objects in cycles go after this, and they hold uncounted
  // references into the pool: there it is left)
  {$IFNDEF EXPRESS}FreeLiteralPool();{$ENDIF}
  DoneCriticalSection(LiteralPoolLock);

end.
