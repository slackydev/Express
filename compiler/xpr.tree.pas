unit xpr.Tree;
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

interface

uses
  SysUtils, xpr.Types, xpr.Tokenizer, xpr.CompilerContext, xpr.Intermediate;

type
  (*
    A list of statements or expressions
  *)
  XTree_ExprList = class(XTree_Node)
    List: XNodeArray;
    DelayedList: XNodeArray;
    NoScope: Boolean; // several declarations of one statement: they belong to the block around it

    constructor Create(AList: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    constructor Create(AStmt: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); overload;
    destructor Destroy(); override;
    function ToString(offset:string=''): string; override;

    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    procedure HintUnreachable(i: Int32);

    function Copy(): XTree_Node; override;
  end;

  XTree_Annotation = class(XTree_Node)
    Identifier: XTree_Node;
    Value: XTree_Node;
    constructor Create(ACTX: TCompilerContext; DocPos: TDocPos); override;
    function Copy(): XTree_Node; override;
  end;

  XTree_Annotating = class(XTree_Node)
    Annotations: XTree_ExprList;
    Values: TStringToVarDict;
    procedure ProcessAnnotations();
    procedure PushCompilerSetting();
    procedure PopCompilerSetting();
    destructor Destroy; override;
  end;

  (* basic stub helper *)
  XTree_VarStub = class(XTree_Node)
    VarDecl: TXprVar;
    constructor Create(AVar: TXprVar; ACTX: TCompilerContext; DocPos: TDocPos); overload;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // A text of the string table, which is loaded where it is used
  XTree_TextStub = class(XTree_VarStub)
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;


  (*
    A stub for all constants
  *)
  XTree_Const = class(XTree_Node)
    StrValue: string;
    Expected: EExpressBaseType;

    function ToString(offset:string=''): string; override;

    function ResType(): XType; override;
    function SetExpectedType(ExpectedType: EExpressBaseType): Boolean; virtual;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_Bool  = class(XTree_Const)
    Value: Boolean;
    constructor Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function ToString(Offset:string=''): string; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_Pointer  = class(XTree_Const)
    Value: PtrInt;
    constructor Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function ToString(Offset:string=''): string; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_Char  = class(XTree_Const)
    Value: WideChar;
    constructor Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_Int  = class(XTree_Const)
    Value: Int64;
    IsUnsigned: Boolean; // above High(Int64): Value holds the bits
    constructor Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function SetExpectedType(ExpectedType: EExpressBaseType): Boolean; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function ToString(Offset:string=''): string; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_Float = class(XTree_Const)
    Value: Double;
    constructor Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function SetExpectedType(ExpectedType: EExpressBaseType): Boolean; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function ToString(Offset:string=''): string; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_String = class(XTree_Const)
    constructor Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    import 'path/test.xpr' as *
  *)
  XTree_ImportUnit = class(XTree_Node)
    UnitPath: string;
    UnitAlias: string;
    // Pascal `uses`: one unit for the program, in the namespace `UnitAlias::`,
    // which the importer's lookups also fall back to
    UsesUnit: Boolean;
    ForItself: Boolean; // see TUnitImport
    UnitKey: string; // once compiled: see TCompilerContext.ImportUnit
    IsSystem: Boolean; // see TUnitImport
    ResolvedPath: string; // where it is known already which file it is
    constructor Create(APath, AAlias: string; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    A unit: a file that starts with `unit Name` (or Pascal's `unit Name;`).
      interface       declarations every importer sees
      implementation  declarations only the unit itself sees
      initialization  runs where the unit is first imported
      finalization    runs once at program exit (also after an unhandled
                      error or Halt), units in reverse import order
    Each section is optional. Names of the private sections get a private
    namespace prefix (see TCompilerContext.PrivateNamespace).
  *)
  XTree_Unit = class(XTree_Node)
    UnitIdent: string;
    InterfaceBody, ImplementationBody, InitBody, FinalBody: XTree_ExprList;
    PrivNS: string;
    constructor Create(AName: string; AInterface, AImplementation, AInit, AFinal: XTree_ExprList;
                       ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    procedure CompileRest(Flags: TCompilerFlags; const Names: XStringList);
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    A unit's finalization, emitted at program exit by CompileAST. It runs only
    when the unit's initialization has finished (its Flag is set).
  *)
  XTree_UnitFinalizer = class(XTree_Node)
    Body: XTree_ExprList;
    Flag: TXprVar;
    UnitCTX: TMiniContext;
    UnitID: Int32;
    Guarded: XTree_Node;
    constructor Create(ABody: XTree_ExprList; AFlag: TXprVar; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
  end;

  // Runs a section that a unit file brought: its finalization, at program exit
  XTree_RunSection = class(XTree_Node)
    Section: Int32; // -1: there is none
    constructor Create(ASection: Int32; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
  end;

  XTree_TypeDecl = class(Xtree_Node)
    Name: string;
    TypeDef: XType;
    // Generic type parameters e.g. type TArray<T> = array of T
    TypeParams:      TStringArray;
    TypeConstraints: TStringArray;
    // methods of a generic record (Pascal): each specialization gets a copy
    Methods: XNodeArray;
    // and the types of its body that depend on the parameters: each
    // specialization has its own
    OwnTypes: XNodeArray;
    GenericNS: string; // the namespace a generic was declared in: its bodies see that unit's uses
    GenericUnit: Int32; // and the unit, 0: Express's own
    Distinct: Boolean; // type Name = type TypeDef: a type of its own (DistinctOf)

    constructor Create(AName:String; ATypeDef: XType; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    A variable
  *)
  XTree_Identifier = class(XTree_Node)
    Name: string;
    constructor Create(AName:String; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(offset:string=''): string; override;

    function ResType(): XType; override;

    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;
  XIdentNodeList = specialize TArrayList<XTree_Identifier>;

  (*
    Pascal (objfpc): a bare name the parser could not place, such as a
    routine of a unit that is compiled later. A function that takes no
    arguments is called, as Pascal does; anything else is the identifier.
  *)
  XTree_AutoCallIdent = class(XTree_Identifier)
    function CallsFunction(): Boolean;
    function AsCall(): XTree_Node;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    Much like a stub node it needs no compilation
  *)
  XTree_Destructure = class(XTree_Node)
    Targets: XNodeArray;

    constructor Create(ATargets: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function ToString(offset: string = ''): string; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    Declaring variables
    ref a,b,c
  *)
  XTree_NonLocalDecl = class(XTree_Node)
    Variables: XIdentNodeList;

    constructor Create(AVariables: XIdentNodeList; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    Declaring variables
    var a,b,c: type
    var a,b,c: expr
    var a,b,c: type = expr
  *)
  XTree_VarDecl = class(XTree_Node)
    Variables: XIdentNodeList;
    VarType: XType;
    Expr: XTree_Node;
    VarTypeName: string;
    IsConst, IsTypeOf: Boolean;
    // as a class field: who may use it; UnitWide (Pascal, not `strict`)
    // also lets the rest of the declaring file use it
    Visibility: EFieldVisibility;
    UnitWide: Boolean;
    // not '': no variable of the program's, but the host's of that name
    HostName: string;

    constructor Create(AVariables: XIdentNodeList; AExpr: XTree_Node; AType: XType; Constant:Boolean; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    constructor Create(AVariable: string; AExpr: XTree_Node; AType: XType; Constant:Boolean; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;

    function ToString(offset:string=''): string; override;

    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    Represents a destructuring declaration, which is a variant of vardecl
    var (a, b) := record
  *)
  XTree_DestructureDecl = class(XTree_Node)
    Pattern: XTree_Destructure; // The (a, b) part
    Expression: XTree_Node;            // The foo() part

    constructor Create(APattern: XTree_Destructure; AExpression: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    Represents an initializer list literal., [1, 2, 3] or [10, 20]
  *)
  XTree_InitializerList = class(XTree_Node)
    Items: XNodeArray; // The list of expressions inside the brackets
    TypedAs: XType;    // set when a call picked the list's type from its parameter
    MayBeShort: Boolean; // Lape: the fields of a record that it has no item for are zero
    Names: TStringArray; // (A: 1; C: 2), a typed constant: the record's field of each item

    constructor Create(AItems: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function ToString(offset: string = ''): string; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_TypeCast = class(XTree_Node)
    TargetType: XType;
    Expression: XTree_Node;
    constructor Create(ATargetType: XType; AExpr: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function Copy(): XTree_Node; override;
    procedure RetypeUntypedDeref();
    function OfUntyped(): XTree_Node;
    function ConstantObject(): Pointer;
  end;

  (*
    Represents a full 'class ... end' declaration.
    Its job is not to emit executable code, but to build and register
    the class's metadata (its XType_Class) in the compiler context.
  *)
  XTree_ClassDecl = class(XTree_Node)
    ClassDeclName: string;
    GenericNS: string; // the namespace a generic was declared in: its bodies see that unit's uses
    GenericUnit: Int32; // and the unit, 0: Express's own
    ParentName: string;
    ParentExplicitTypes: XTypeArray;
    TypeDecls: XNodeArray;
    Fields: XNodeArray;
    Methods: XNodeArray;
    ClassDeclType: XType;
    // Generic type parameters e.g. class<K, V>
    TypeParams:      TStringArray;
    TypeConstraints: TStringArray;
    // 'TFoo = class;': registers a shell that the full declaration fills in,
    // so types that referenced the forward name keep one identity
    IsForwardDecl: Boolean;
    // Pascal's `interface`, its GUID, and the interfaces a class implements
    IsInterface: Boolean;
    GUID: string;
    Interfaces: TStringArray;

    procedure BindInterfaces(NewType: XType);
    constructor Create(AName, AParentName: string; ATypeDecls, AFields, AMethods: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset:string=''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  //
  XTree_ClassCreate = class(XTree_Node)
    ClassTyp:           XType;
    ClassIdent:         string;
    Args:               XNodeArray;
    ExplicitTypeParams: XTypeArray;  // from new TPair<Int, String>(...) syntax
    CtorName:           string;      // the constructor to run, Create unless named
    ClassExpr:          XTree_Node;  // a class reference: which class is known when it runs
    procedure FindClassExpr();
    procedure InitDefaults(const Obj, Ref: TXprVar);
    function RecordCtorName(): string;
    function IsArrayCreate(T: XType): Boolean;
    procedure SpecializeClass();

    constructor Create(AClassTyp: XType; AArgs: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    constructor Create(AClassIdent: String; AArgs: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  //
  XTree_DynCast = class(XTree_Node)
    Expression: XTree_Node;   // The node for 'myObject'
    TargetTypeNode: XTree_Identifier; // The node for 'TChildClass'

    constructor Create(AExpr: XTree_Node; ATargetType: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // 'expr as func(T): R' - selects a specific overload of a function by signature.
  // Resolves at compile time; returns the matched method var.
  XTree_FuncSelect = class(XTree_Node)
    Expression:  XTree_Node;  // the overloaded name (XTree_Identifier or field)
    TargetType:  XType;       // the func(T): R type parsed from the RHS of 'as'

    constructor Create(AExpr: XTree_Node; ATargetType: XType;
                       ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_TypeIs = class(XTree_Node)
    Expression: XTree_Node;   // The node for 'myObject'
    TargetTypeNode: XTree_Identifier; // The node for 'TChildClass'

    constructor Create(AExpr: XTree_Node; ATargetType: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* A conditional (ternary) expression that returns a value *)
  XTree_IfExpr = class(XTree_Node)
    Condition: XTree_Node;
    ThenExpr: XTree_Node;
    ElseExpr: XTree_Node;

    constructor Create(ACond, AThen, AElse: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset: string = ''): string; override;

    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // Named argument in a call
  // Test(z:=55, y:=11)
  // Test(x:=pass, z:=999)
  XTree_NamedArg = class(XTree_Node)
    ArgName: string;
    Value:   XTree_Node;  // nil means pass/use default
    constructor Create(AName: string; AValue: XTree_Node;
                       ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* return from function *)
  XTree_Return = class(XTree_Node)
    Expr: XTree_Node;
    constructor Create(AExpr: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* Exit the current loop immediately *)
  XTree_Break = class(XTree_Node)
    // Empty string = unlabeled break (exits innermost loop).
    // Non-empty = labeled break (exits the loop marked with LabelName).
    LabelName: string;
    constructor Create(ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* Skip to the next iteration of the current loop *)
  XTree_Continue = class(XTree_Node)
    // Empty string = unlabeled continue (targets innermost loop).
    // Non-empty = labeled continue (targets the loop marked with LabelName).
    LabelName: string;
    constructor Create(ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* Declaring function *)
  XTree_Function = class(XTree_Annotating)
    Name:     string;
    ArgNames: TStringArray;
    ArgPass:  TPassArgsBy;
    ArgTypes: XTypeArray;
    ArgDefaults: XNodeArray;  // parallel to ArgNames; nil = required param
    RetType:  XType;
    ProgramBlock: XTree_ExprList;
    IsNested: Boolean;
    MiniCTX: TMiniContext;
    SingleExpression: Boolean;
    isProperty: Boolean;
    ReadsField: string;      // see XType_Method.ReadsField
    isConstructor: Boolean;
    Visibility: EFieldVisibility; // of a Pascal method
    isStatic: Boolean; // of a generic class: a routine of each specialization, no self
    isForwardDecl: Boolean;
    isImplementation: Boolean;

    // parallel to ArgNames, may be shorter: the captured variable is boxed
    ArgBoxed: TBoolArray;
    ArgKnown: array of Int64; // of a constant pointer that it captures: the address, else 0

    // Currently only used for VMT info
    Extra: SizeInt;

    // Two ways to achieve the same (This is an afterthought)
    SelfType: XType;
    TypeName: String;
    CallingConvention: string;

    // populated after .Compile for .DelayedCompile
    PreCompiled: Boolean;
    FullyCompiled: Boolean;
    MethodVar: TXprVar;
    UnitID: Int32; // whose code the body is, once compiled

    // Generic type parameter names declared on this function: func Foo<T, U>(...)
    // Empty for non-generic functions.
    TypeParams: TStringArray;
    // Parallel to TypeParams: constraint name per param, e.g. 'numeric', 'array', 'class', ''
    TypeConstraints: TStringArray;
    // What the type parameters stand for, in a specialization
    TypeArgs: XTypeArray;

    //internal function properties
    InternalFlags: TCompilerFlags;

    //constructor Create(AName: string; AArgNames: TStringArray; AArgTypes: XTypeArray; AProg: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    constructor Create(AName: string; AArgNames: TStringArray; ByRef: TPassArgsBy; AArgTypes: XTypeArray; ARet:XType; AProg: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    destructor Destroy(); override;

    function ResType(): XType; override;
    function ToString(Offset:string=''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_GenericFunction = class(XTree_Node)
    GenericFunction: XTree_Function;
    PrevOverload: XTree_GenericFunction; // an earlier generic of the same name
    UnitID: Int32; // the unit it is declared in, 0 if all may see it
    IsSystem: Boolean; // Express's own, that system::Name finds

    function AcceptsArgCount(n: Int32): Boolean;
    function OverloadFor(n: Int32): XTree_GenericFunction;
    function OverloadForArgs(ASelfType: XType; const ArgTypes: XTypeArray): XTree_GenericFunction;
    function ConstraintsFit(ASelfType: XType; const ArgTypes: XTypeArray): Boolean;

    constructor Create(AMethod: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CopyMethod(ArgTypes: XTypeArray; ASelfType, ARetType: XType;
                        ExplicitParams: XTypeArray; DocPos: TDocPos): XTree_Function;
    function Copy(): XTree_Node; override;
  end;

  // specialize(FuncName<ConcreteType1, ConcreteType2>)
  // Forces specialization of a generic function and returns its method pointer.
  // Used to obtain a typed function pointer or to pre-instantiate a generic.
  XTree_Specialize = class(XTree_Node)
    FuncName:             string;
    ExplicitTypes:        XTypeArray;
    IsTypeSpecialization: Boolean;  // True when used as: type TA = specialize TMap<K,V>
    ConcreteTypeName:     string;   // name to register (the TA in the example above)

    constructor Create(AFuncName: string; ATypes: XTypeArray;
                       ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    constructor CreateTypeSpec(AConcreteTypeName, ASourceName: string;
                               ATypes: XTypeArray;
                               ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* obj.Method taken as a value (Pascal @obj.Method, Express addr(obj.Method)):
     a closure over a heap copy of obj, whose function forwards to obj.Method *)
  XTree_BoundMethod = class(XTree_Node)
    Obj: XTree_Node;
    BoundName: string;
    FMethod: XType;   // the method bound, self as its first parameter
    FForwarder: TXprVar;

    constructor Create(AObj: XTree_Node; ABoundName: string; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    // x.M where x's type has no field M but has a method M, else nil
    class function TryFrom(Node: XTree_Node; ACTX: TCompilerContext): XTree_BoundMethod;
    function FindMethod(): XType; // an XType_Method
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_ClosureFunction = class(XTree_Node)
    ClosureFunction: XTree_Function;

    constructor Create(AMethod: XTree_Function; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* A field lookup *)
  XTree_Field = class(XTree_Node)
    Left:  XTree_Node;
    Right: XTree_Node;
    FStatic: XTree_Node;  // see StaticCall

    constructor Create(ALeft, ARight: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(Offset:string=''): string; override;
    function StaticCall(): XTree_Node;
    function ResType(): XType; override;

    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* Call a function *)
  XTree_Invoke = class(XTree_Node)
    Method: XTree_Node;
    Args: XNodeArray;
    SelfExpr: XTree_Node;
    SpecializeResType: string;
    ExplicitTypeParams: XTypeArray;  // from Compare<Int>(...) syntax
    PropertyAccess: Boolean;
    PropertyWrite: Boolean;   // of an indexed one: v[1, 2] := x is no read of v[1, 2, x]
    FStaticChecked: Boolean;    // StaticRewrite ran
    FStaticNode: XTree_Node;    // Len/High/Low of a static array: its constant

    constructor Create(AFunc: XTree_Node; ArgList: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(Offset:string=''): string; override;
    function InfoString(funcType: XType): string;
    function DefaultArg(FuncType: XType; Param: Int32): XTree_Node;
    function StaticRewrite(): Boolean;
    function ResolveWithPChars(out Func: TXprVar; out FuncType: XType): Boolean;
    function ResolveMethodInner(out Func: TXprVar; out FuncType: XType): Boolean;
    procedure FitArgs(Callee: XType; Offset: Int32);
    function ResolveMethod(out Func: TXprVar; out FuncType: XType): Boolean;
    function RetypeListArgs(var Arguments: XTypeArray; RetType: XType; const ArgNames: TStringArray): TXprVar;
    function PickRoutineArgs(Arguments: XTypeArray; RetType: XType; const ArgNames: TStringArray): TXprVar;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;

    // type casts need this
    function CastType(): XType;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // x.M where M may be a field or, when x's type has no field M, a parameterless
  // method of x called without parentheses (Lape: a.Low, s.Length)
  XTree_FieldOrCall = class(XTree_Field)
    FDecided: Boolean;
    FCall: XTree_Invoke;
    function AsCall(): XTree_Invoke;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;


  XTree_InheritedCall = class(XTree_Node)
    Args: XNodeArray;
    SelfExpr: XTree_Node;
    FNoParent: Boolean; // TObject's Create/Destroy, which Express's TObject does not have: nothing to call
    InhMethod: string; // `inherited Create(..)`: the parent's method by name, else the current one's
    ResolvedParentMethod: TXprVar;

    constructor Create(AArgs: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* An array lookup *)
  XTree_Index = class(XTree_Node)
    Expr: XTree_Node;
    Indices: XNodeArray;
    ForceTypeSize: Int32; // useful for length and refcount
    FIsProperty: Boolean;
    FOneBasedDone: Boolean; // the index of a 1-based string was shifted (see AdjustOneBased)
    // s[i] written in Pascal source: 1-based under {$zerobasedstrings off}
    // (not an index the compiler makes itself, such as in string compare)
    SourceIndex: Boolean;
    procedure AdjustOneBased();

    constructor Create(AExpr, AIndex: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    constructor Create(AExpr: XTree_Node; const AIndices:array of XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(Offset:string=''): string; override;
    function GetIndicesTypes(): XTypeArray;
    function ResType(): XType; override;
    function CompileStatic(Dest: TXprVar; Flags: TCompilerFlags; LValue: Boolean): TXprVar;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;


  (*
    A static array seen as `array of T`, for the array intrinsics and for
    parameters of that type. A plain variable is used in place: its header
    (the two words before it) is written and its address taken. Anything
    else (a field, an element, a ref parameter, a call result) is copied
    into a temporary first, so the view never outlives what it points at.
  *)
  // Inc(p) of a pointer whose type the Pascal parser could not see: the
  // step is SizeOf(p^) for a typed pointer, else 1, decided when compiled
  XTree_PtrStep = class(XTree_Node)
    Expr: XTree_Node;
    constructor Create(AExpr: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(Offset:string=''): string; override;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_StaticView = class(XTree_Node)
    Expr: XTree_Node;
    constructor Create(AExpr: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(Offset:string=''): string; override;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* if statement *)
  XTree_If = class(XTree_Annotating)
    Conditions: XNodeArray;
    Bodys: XNodeArray;
    ElseBody: XTree_Node;
    constructor Create(AConds, ABodys: XNodeArray; AElseBody: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(offset:string=''): string; override;

    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* switch...of...case...end *)
  XTree_Case = class(XTree_Node)
    Expression: XTree_Node;
    Branches: TCaseBranchArray;
    ElseBody: XTree_Node;

    constructor Create(AExpression: XTree_Node; ABranches: TCaseBranchArray; AElseBody: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function ToString(offset: string = ''): string; override;
    function Copy(): XTree_Node; override;
  end;

  (* while loop *)
  XTree_While = class(XTree_Annotating)
    Condition: XTree_Node;
    Body: XTree_ExprList;
    constructor Create(ACond: XTree_Node; ABody: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(offset:string=''): string; override;

    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* pass / nop *)
  XTree_Pass = class(XTree_Node)
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // Between the host's source and the program's: what came before it is in
  // sight everywhere, as the system library is (see TCompilerContext.StartProgram)
  XTree_ProgramStart = class(XTree_Node)
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
  end;

  (* exeptions *)
  XTree_Raise = class(XTree_Node)
    ExceptionObject: XTree_Node;
    AllowText: Boolean; // {$mode lape}: raise 'text' raises an Exception with it
    constructor Create(AExceptionObject: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_Try = class(XTree_Node)
    TryBody: XTree_ExprList;
    Handlers: TExceptionHandlerArray;
    ElseBody: XTree_Node; // For the final optional 'except' (catch-all)

    constructor Create(ATryBody: XTree_ExprList; AHandlers: TExceptionHandlerArray; AElseBody: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* for loop *)
  XTree_For = class(XTree_Annotating)
    EntryStmt, Condition, LoopStmt: XTree_Node;
    Body: XTree_ExprList;
    constructor Create(AEntryStmt, ACondition, ALoopStmt: XTree_Node; ABody: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(offset:string=''): string; override;

    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* for..in loop *)
  XTree_ForIn = class(XTree_Annotating)
    ItemVar: XTree_Node;
    Collection: XTree_Node;
    Body: XTree_ExprList;
    DeclareIdent: Byte;

    constructor Create(AItemVar: XTree_Node; ACollection: XTree_Node; ADeclareIdent: Byte; ABody: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(offset:string=''): string; override;

    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;


  (* repeat..until loop *)
  XTree_Repeat = class(XTree_Annotating)
    Condition: XTree_Node;
    Body: XTree_ExprList;
    constructor Create(ACond: XTree_Node; ABody: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags = []): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    try <body> finally <cleanup> end
    FinallyBody always executes, regardless of whether an exception was raised,
    returning from a function, breaking a loop, etc...
  *)
  XTree_TryFinally = class(XTree_Node)
    TryBody:     XTree_ExprList;
    FinallyBody: XTree_ExprList;

    constructor Create(ATryBody: XTree_ExprList; AFinallyBody: XTree_ExprList;
                       ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    Pascal-style counted range loop:
      for i := lo to hi do <body>
      for i := lo downto hi do <body>
      for i := lo to hi by step do <body>   (extension)

    Desugared at compile time into an XTree_For (C-style) so no new VM opcodes
    are required.  StepExpr = nil means implicit ±1 based on IsDownTo.
    DeclareIdent = true means the loop variable is declared by the loop header.
  *)
  XTree_ForTo = class(XTree_Annotating)
    LoopVar:      XTree_Node;   // XTree_Identifier naming the counter
    StartExpr:    XTree_Node;   // lower bound (evaluated once)
    EndExpr:      XTree_Node;   // upper bound (evaluated once, cached)
    StepExpr:     XTree_Node;   // nil = implicit ±1; explicit for 'by N'
    IsDownTo:     Boolean;      // false = to (ascending), true = downto (descending)
    DeclareIdent: Boolean;      // true = loop declares the counter; false = reuses existing var
    Body:         XTree_ExprList;

    constructor Create(ALoopVar: XTree_Node; AStart, AEnd, AStep: XTree_Node;
                       AIsDownTo, ADeclareIdent: Boolean;
                       ABody: XTree_ExprList;
                       ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    Pascal/Delphi scope-injecting 'with':
      with subject [, subject2 ...] do <body> end

    Subjects is an array because FPC/Delphi allows multiple comma-separated
    subjects that open nested scopes left-to-right.

    A stack lives in CTX of existing "with"-subjects.
  *)
  XTree_With = class(XTree_Node)
    Subjects: XNodeArray;
    Body:     XTree_ExprList;
    ImplicitSelf: Boolean; // a Pascal method's Self: locals and parameters hide its fields

    constructor Create(ASubjects: XNodeArray; ABody: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    A jump target.
      label_name:
    Compile records the current code offset in a per-function label table so
    that XTree_Goto nodes can be back- or forward-patched.
  *)
  XTree_Label = class(XTree_Node)
    LabelName: string;

    constructor Create(AName: string; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*
    Unconditional jump to a label.
      goto label_name

    Emit icRELJMP with a NullVar placeholder; resolve / back-patch once the
    label's offset is known (labels may appear after the goto in source).
  *)
  XTree_Goto = class(XTree_Node)
    LabelName: string;

    constructor Create(AName: string; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ToString(offset: string = ''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (* operator types *)
  XTree_UnaryOp = class(XTree_Node)
    Left: XTree_Node;
    OP: EOperator;
    FBound: XTree_Node; // @obj.Method: the XTree_BoundMethod it stands for
    // Pascal @Routine of a routine the parser did not know (another unit's):
    // the routine itself, as a routine is its own address
    RoutineIsAddr: Boolean;
    ProcVarIsAddr: Boolean; // and @ProcVar is what the variable holds ({$mode delphi}, Lape)

    constructor Create(Operation:EOperator; ALeft: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(offset:string=''): string; override;

    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // `not` that is logical on booleans and bitwise on integers, as in Pascal.
  // A frontend that wants this builds this node instead of a plain op_NOT.
  XTree_DualNot = class(XTree_UnaryOp)
    constructor Create(ALeft: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Copy(): XTree_Node; override;
  end;

  // A condition that accepts any ordinal or pointer as well as a Bool:
  // non-zero / non-nil is true (Lape and C style truthiness).
  XTree_Truthy = class(XTree_Node)
    Expr: XTree_Node;
    constructor Create(AExpr: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // Calls the definition that the routine being compiled shadows: the most
  // recent earlier routine of the same name and signature (a native one too).
  // Lape's `inherited` in an overriding free routine or type method.
  XTree_ShadowedCall = class(XTree_Node)
    Name: string;
    Args: XNodeArray;
    SelfExpr: XTree_Node;
    constructor Create(const AName: string; AArgs: XNodeArray; ASelf: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Shadowed(): TXprVar;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // Membership in a list of values and inclusive ranges: x in [a, b..c].
  // Each Hi[i] is nil for a single value; Left is evaluated once.
  (* a += b. On an array with an item that fits: Append in place, so a loop of
     Result += x is linear. Anything else: a := a + b. *)
  XTree_AddAssign = class(XTree_Node)
    Left, Right: XTree_Node;
    FAsPlusAssign: XTree_Node;

    constructor Create(ALeft, ARight: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function IsAppend(): Boolean;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // {$mode lape}: Left op= Right through an `operator op=` of the program's,
  // which has the variable to change. Without one that fits it is
  // Left := Left op Right, as elsewhere.
  XTree_OpAssign = class(XTree_Node)
    OP: EOperator; // the binary one
    Left, Right: XTree_Node;
    FPlain: XTree_Node;
    constructor Create(AOP: EOperator; ALeft, ARight: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_InRanges = class(XTree_Node)
    Left: XTree_Node;
    Lo, Hi: XNodeArray;
    constructor Create(ALeft: XTree_Node; ALo, AHi: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // A bracketed list of elements and ranges, [a, b..c]. It is built as what its
  // context asks for: a set (a set variable, the other side of a set operator)
  // or an array (an array variable or parameter), and otherwise as a set of its
  // first element's type.
  XTree_RangeList = class(XTree_Node)
    Lo, Hi: XNodeArray;   // Hi[i] = nil: Lo[i] is a single element
    constructor Create(ALo, AHi: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_BinaryOp = class(XTree_Node)
    Left, Right: XTree_Node;
    OP: EOperator;
    InViaContains: Boolean;
    ViaSetOp: string;         // a set operator: the set's intrinsic that does it
    ViaSetOpOnRight: Boolean; // the set is the right operand (a >= b is b <= a)
    FScaledPtr: Boolean;      // Pascal p + n: the step is being compiled scaled
    RealDiv: Boolean;         // `/` under a {$mode}: of two integers it is a Double, `div` is not
    ToInt32: Boolean;         // Pascal: only 32 bits of the result are kept
    WordDiv: Boolean;         // Pascal's `div`: an `operator div` goes before an `operator /`

    constructor Create(Operation:EOperator; ALeft, ARight: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(offset:string=''): string; override;

    function RedefineConstant(A,B: XTree_Node): Boolean;
    procedure NodeTypeHint(A,B: XTree_Node);
    function OperatorFor(AOP: EOperator; L, R: XType): TXprVar;
    function IsTextTimes(): Boolean;
    procedure HintMixedSignedness(LeftType, RightType: XType);
    procedure HintConstantCompare(LeftType, RightType: XType);
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function CompileLValue(Dest: TXprVar): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_Assign = class(XTree_BinaryOp)
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  (*  print 'print' *)
  XTree_Print = class(XTree_Node)
    Args: XNodeArray;
    constructor Create(ArgList: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos); virtual; reintroduce;
    function ToString(offset:string=''): string; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // Write / WriteLn style output: arguments are joined with no separator,
  // the line break is optional, and each argument may carry a field width
  // and (for floats) a number of decimals, as in Pascal's `x:8:2`.
  // Strings and chars are written as they are, other values through ToStr.
  XTree_Write = class(XTree_Print)
    NewLine: Boolean;
    ToText: string;               // the method that makes a value a string
    Widths, Decimals: XNodeArray; // parallel to Args; nil entries = none
    Target: XTree_Node;           // WriteStr(Target, ...): the text goes there
    FileNode: XTree_Node;         // Write(f, ...): the Text it goes to
    NoCheck: Boolean;             // under {$I-}
    constructor Create(ArgList: XNodeArray; ANewLine: Boolean; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  // ToString(x) in {$mode lape}: the text Write writes there
  XTree_LapeStr = class(XTree_Node)
    Value: XTree_Node;
    constructor Create(AValue: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos); reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

  XTree_ListComp = class(XTree_Node)
    ItemVar:    XTree_Node;   // XTree_Identifier or XTree_Destructure
    Collection: XTree_Node;   // for-in: the iterable; nil for range
    StartExpr:  XTree_Node;   // range: start value; nil for for-in
    EndExpr:    XTree_Node;   // range: end value (inclusive); nil for for-in
    FilterExpr: XTree_Node;   // where(...); nil = no filter
    YieldExpr:  XTree_Node;   // expression to collect
    IsRange:    Boolean;
    DeclareVar: Boolean;

    constructor Create(AItemVar, ACollection, AStart, AEnd, AFilter, AYield: XTree_Node;
                       AIsRange, ADeclareVar: Boolean; ACTX: TCompilerContext; DocPos: TDocPos);
                       virtual; reintroduce;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
    function Copy(): XTree_Node; override;
  end;

function CompileAST(astnode:XTree_Node; writeTree: Boolean=False; doFree:Boolean = True): TIntermediateCode;
// Start: False when source of the host's follows, which has a XTree_ProgramStart
procedure CompilePrelude(ctx: TCompilerContext; Start: Boolean = True);
function StaticRangeHeader(Count: Int64): Pointer;
function StaticRangeCount(P: Pointer): Int64;

operator + (left: XNodeArray; Right: XTree_Node): XNodeArray;
function NodeArray(Arr: array of XTree_Node): XNodeArray;
type
  // What the lambdas of a routine use, by name alone (LambdaCaptures)
  TLambdaScan = record
    Used: TStringArray;           // names used in a lambda and not declared there
    FuncNames: TStringArray;      // the nested routines,
    FuncUses: array of TStringArray; // and the names each uses
  end;
  PLambdaScan = ^TLambdaScan;

function ScanFunctionCaptures(Func: XTree_Function; ctx: TCompilerContext; Lambdas: PLambdaScan = nil; Body: XTree_ExprList = nil): TStringArray;
function LambdaCaptures(Body: XTree_ExprList; ctx: TCompilerContext; IsRoot: Boolean): TStringArray;
procedure ListGenerics(Node: XTree_Node; var List: XNodeArray; AndTypes: Boolean = False);

var
  // > 0 while an error is caught and never shown (TryResType)
  GProbing: Int32 = 0;
  // > 0 while the compiler builds code that may touch private fields (default())
  GInternalFieldAccess: Int32 = 0;

function TryConstOrdinal(ctx: TCompilerContext; N: XTree_Node; out V: Int64): Boolean;
function TryConstPointer(ctx: TCompilerContext; N: XTree_Node; out V: Int64): Boolean;

implementation

uses
  xpr.Utils,
  xpr.Vartypes,
  xpr.Errors,
  xpr.Langdef,
  xpr.MagicIntrinsics,
  xpr.ConstObject,
  xpr.Dictionary,
  xpr.ffi,
  xpr.libffi,
  xpr.Linker,
  Math, Variants;

// Compiles a statement that may be skipped, or run many times: its temporaries
// are released where they are made. Left to the end of the whole statement,
// their slots would hold what an earlier pass of a loop left in them.
procedure CompileBranch(Node: XTree_Node; Flags: TCompilerFlags);
var hwm: Int32;
begin
  hwm := Node.ctx.TempHighWater();
  Node.Compile(NullResVar, Flags);
  if not (cfNoCollect in Flags) then
    Node.ctx.EmitAbandonedTempCleanup(hwm);
end;

// ============================================================================
// Static arrays: helpers shared by indexing, assignment and the array view
// ============================================================================

var
  StaticHeaderLock: TRTLCriticalSection;
  StaticHeaders: array of record Count: Int64; P: Pointer; end;

// A not-owned array header for `Count` items, with no items behind it: what a
// range check (BCHK) reads to bound a 0-based index of a static array. One
// per distinct count, kept for the life of the process.
// The count such a header is for, -1 if P is not one
function StaticRangeCount(P: Pointer): Int64;
var i: Int32;
begin
  Result := -1;
  EnterCriticalSection(StaticHeaderLock);
  try
    for i := 0 to High(StaticHeaders) do
      if StaticHeaders[i].P = P then Exit(StaticHeaders[i].Count);
  finally
    LeaveCriticalSection(StaticHeaderLock);
  end;
end;

function StaticRangeHeader(Count: Int64): Pointer;
var
  i: Int32;
  P: PSizeInt;
begin
  EnterCriticalSection(StaticHeaderLock);
  try
    for i := 0 to High(StaticHeaders) do
      if StaticHeaders[i].Count = Count then Exit(StaticHeaders[i].P);
    P := AllocMem(3 * SizeOf(SizeInt));
    P[0] := -1;          // refcount: not owned
    P[1] := Count - 1;   // high
    Result := @P[2];
    SetLength(StaticHeaders, Length(StaticHeaders) + 1);
    StaticHeaders[High(StaticHeaders)].Count := Count;
    StaticHeaders[High(StaticHeaders)].P := Result;
  finally
    LeaveCriticalSection(StaticHeaderLock);
  end;
end;

procedure FreeStaticHeaders();
var i: Int32;
begin
  for i := 0 to High(StaticHeaders) do
    FreeMem(StaticHeaders[i].P - 2 * SizeOf(SizeInt));
  StaticHeaders := nil;
end;

function IntTypeOfSize(ctx: TCompilerContext; n: Int32): XType;
begin
  case n of
    1: Result := ctx.GetType(xtUInt8);
    2: Result := ctx.GetType(xtUInt16);
    4: Result := ctx.GetType(xtUInt32);
  else Result := ctx.GetType(xtInt64);
  end;
end;

// The slot of a Reference var, read as the pointer it holds.
function AsPointerVar(ctx: TCompilerContext; V: TXprVar): TXprVar;
begin
  Result := V;
  Result.Reference := False;
  Result.VarType := ctx.GetType(xtPointer);
end;

// A pointer temp holding the address of V's items plus Shift bytes.
function StaticBasePtr(Node: XTree_Node; V: TXprVar; Shift: PtrInt): TXprVar;
var A: TXprVar; i: Int32;
begin
  if V.Reference then
  begin
    A := AsPointerVar(Node.ctx, V);
    if Shift = 0 then Exit(A);
    Result := Node.ctx.GetTempVar(Node.ctx.GetType(xtPointer));
    Node.Emit(GetInstr(icADD, [A, Node.ctx.RegConst(Int64(Shift)), Result]), Node.FDocPos);
  end else
  begin
    A := V;
    A.Addr := V.Addr + Shift;
    // a frame address is fixed: within one basic block it is taken once
    with Node.ctx do
    begin
      for i := 0 to High(StaticAddrCache) do
        if (StaticAddrCache[i].Block = BasicBlockID) and (StaticAddrCache[i].Scope = Scope) and
           (StaticAddrCache[i].Addr = A.Addr) and (StaticAddrCache[i].MemPos = A.MemPos) and
           (StaticAddrCache[i].IsGlobal = A.IsGlobal) then
          Exit(StaticAddrCache[i].Ptr);
      if (Length(StaticAddrCache) > 0) and (StaticAddrCache[0].Block <> BasicBlockID) then
        StaticAddrCache := nil;
    end;
    Result := Node.ctx.GetTempVar(Node.ctx.GetType(xtPointer));
    Node.Emit(GetInstr(icADDR, [Result, A, Immediate(V.VarType.Size()), Immediate(-Shift)]), Node.FDocPos);
    with Node.ctx do
    begin
      SetLength(StaticAddrCache, Length(StaticAddrCache) + 1);
      StaticAddrCache[High(StaticAddrCache)].Block := BasicBlockID;
      StaticAddrCache[High(StaticAddrCache)].Scope := Scope;
      StaticAddrCache[High(StaticAddrCache)].Addr := A.Addr;
      StaticAddrCache[High(StaticAddrCache)].MemPos := A.MemPos;
      StaticAddrCache[High(StaticAddrCache)].IsGlobal := A.IsGlobal;
      StaticAddrCache[High(StaticAddrCache)].Ptr := Result;
    end;
  end;
end;

// A temp that holds a copy of what something else owns: nothing releases it
function BorrowedTemp(ctx: TCompilerContext; T: XType): TXprVar;
begin
  Result := ctx.GetTempVar(T);
  Result.IsBorrowedRef := True;
  ctx.Variables.Data[ctx.Variables.High].IsBorrowedRef := True;
end;

// Dst := Src for two values of one static array type (or any plain block of
// Size bytes). Either side may be a Reference (a slot holding the address).
procedure EmitStaticCopy(Node: XTree_Node; Dst, Src: TXprVar; Size: SizeInt);
var
  D, S, T: TXprVar;
  Item: XType;
  Off, n: SizeInt;
begin
  if Size <= 0 then Exit;

  // the innermost item, if it is a plain value: copies go item by item in
  // its own type, so the JIT sees the same type a slot was written with
  Item := Dst.VarType;
  while Item is XType_StaticArray do Item := XType_StaticArray(Item).ItemType;
  if (Item = nil) or not (Item.BaseType in XprSimpleTypes + [xtPointer]) or (Size mod Item.Size <> 0) then
    Item := nil;

  if (not Dst.Reference) and (not Src.Reference) then
  begin
    if (Dst.Addr = Src.Addr) and (Dst.MemPos = Src.MemPos) and (Dst.IsGlobal = Src.IsGlobal) then Exit;
    if (Item <> nil) and (Size div Item.Size <= 16) then
    begin
      n := Item.Size;
      Off := 0;
      while Off < Size do
      begin
        D := Dst; D.Addr := Dst.Addr + Off; D.VarType := Item;
        S := Src; S.Addr := Src.Addr + Off; S.VarType := Item;
        Node.Emit(GetInstr(icMOV, [D, S, Immediate(n)]), Node.FDocPos);
        Inc(Off, n);
      end;
    end else
      Node.Emit(GetInstr(icMOV, [Dst, Src, Immediate(Size)]), Node.FDocPos);
  end
  else if not Dst.Reference then
  begin
    D := Dst;
    if (Item <> nil) and (Size = Item.Size) then D.VarType := Item;
    Node.Emit(GetInstr(icDREF, [D, AsPointerVar(Node.ctx, Src), Immediate(Size)]), Node.FDocPos);
  end
  else if not Src.Reference then
  begin
    D := Dst; S := Src;
    if (Item <> nil) and (Size = Item.Size) then
    begin
      D.VarType := Item;
      S.VarType := Item;
      Node.Emit(GetInstr(icMOVH, [D, S, Immediate(Size)]), Node.FDocPos);
    end
    else if (Item <> nil) and (Size div Item.Size <= 16) then
    begin
      // item by item through a pointer: a store of a whole static array
      // into a place behind a reference (A[i].raw := x.raw) went wrong
      n := Item.Size;
      Off := 0;
      while Off < Size do
      begin
        T := Node.ctx.GetTempVar(Node.ctx.GetType(xtPointer));
        Node.Emit(GetInstr(icADD, [AsPointerVar(Node.ctx, Dst), Node.ctx.RegConst(Off), T]), Node.FDocPos);
        T.Reference := True;
        T.VarType := Item;
        S := Src; S.Addr := Src.Addr + Off; S.VarType := Item;
        Node.Emit(GetInstr(icMOVH, [T, S, Immediate(n)]), Node.FDocPos);
        Inc(Off, n);
      end;
    end else
      Node.Emit(GetInstr(icMOVH, [D, S, Immediate(Size)]), Node.FDocPos);
  end else
  begin
    T := BorrowedTemp(Node.ctx, Src.VarType);
    EmitStaticCopy(Node, T, Src, Size);
    EmitStaticCopy(Node, Dst, T, Size);
  end;
end;

// Dst := all zero
procedure EmitStaticZero(Node: XTree_Node; Dst: TXprVar);
var T: TXprVar;
begin
  if Dst.VarType.Size <= 0 then Exit;
  if not Dst.Reference then
    Node.Emit(GetInstr(icFILL, [Dst, Immediate(Dst.VarType.Size), Immediate(0)]), Node.FDocPos)
  else
  begin
    T := BorrowedTemp(Node.ctx, Dst.VarType);
    Node.Emit(GetInstr(icFILL, [T, Immediate(T.VarType.Size), Immediate(0)]), Node.FDocPos);
    EmitStaticCopy(Node, Dst, T, Dst.VarType.Size);
  end;
end;

// Dst := Src for two static arrays of one type, whose items may be refcounted:
// the new items are kept, the old ones released
procedure EmitStaticAssign(Node: XTree_Node; Dst, Src: TXprVar; Flags: TCompilerFlags);
var
  Old, T: TXprVar;
  Size: SizeInt;
begin
  Size := Dst.VarType.Size();
  if not Dst.IsManaged(Node.ctx) then
  begin
    EmitStaticCopy(Node, Dst, Src, Size);
    Exit;
  end;
  if (not Dst.Reference) and (not Src.Reference) and (Dst.Addr = Src.Addr) and
     (Dst.MemPos = Src.MemPos) and (Dst.IsGlobal = Src.IsGlobal) then Exit;

  // what Src refers to may be gone with the old items: node.kids := node.kids[0].kids
  if Src.Reference then
  begin
    T := BorrowedTemp(Node.ctx, Dst.VarType);
    EmitStaticCopy(Node, T, Src, Size);
    Src := T;
  end;
  Src.VarType := Dst.VarType;
  if not (cfNoRefcount in Flags) then
    Node.ctx.EmitIncref(Src);

  if not (cfNoCollect in Flags) then
  begin
    Old := Dst;
    if Dst.Reference then
    begin
      Old := BorrowedTemp(Node.ctx, Dst.VarType);
      EmitStaticCopy(Node, Old, Dst, Size);
    end;
    Node.ctx.EmitCollect(Old);
  end;
  EmitStaticCopy(Node, Dst, Src, Size);
end;

// The base word of a static array local: Addr(item Lo) - Lo * ItemSize
function StaticSlotVar(ctx: TCompilerContext; V: TXprVar): TXprVar;
begin
  Result := V;
  Result.Reference := False;
  Result.VarType := ctx.GetType(xtPointer);
  Result.Addr := V.Addr - XPR_STATIC_HEADER;
end;

// Set the base word of a local static array variable, once where it is declared
procedure InitStaticSlot(Node: XTree_Node; V: TXprVar);
var
  T: XType_StaticArray;
  A: TXprVar;
begin
  if not (V.VarType is XType_StaticArray) or V.Reference or V.IsGlobal or
     not Node.ctx.IsInsideFunction() then Exit;
  T := XType_StaticArray(V.VarType);
  A := V;
  A.Addr := V.Addr - T.Lo * T.ItemType.Size();
  // (the operands past the second: see FindAliases)
  Node.Emit(GetInstr(icADDR, [StaticSlotVar(Node.ctx, V), A, Immediate(T.Size()), Immediate(V.Addr - A.Addr)]), Node.FDocPos);
  with Node.ctx do
  begin
    SetLength(StaticSlots, Length(StaticSlots) + 1);
    StaticSlots[High(StaticSlots)].Method := Pointer(GetCurrentMethod());
    StaticSlots[High(StaticSlots)].Addr := V.Addr;
  end;
end;

// V is the variable `Node` names, with its header in front of it (RegVar)
function IsStaticInPlace(Node: XTree_Node; V: TXprVar): Boolean;
var D: TXprVar;
begin
  Result := False;
  if not (Node is XTree_Identifier) or V.Reference then Exit;
  D := Node.ctx.TryGetVar(XTree_Identifier(Node).Name);
  Result := (D.VarType = V.VarType) and (D.VarType is XType_StaticArray) and (not D.Reference) and
            (D.MemPos <> mpHeap) and (D.Addr = V.Addr) and (D.IsGlobal = V.IsGlobal);
end;

function HasStaticSlot(Node: XTree_Node; V: TXprVar): Boolean;
var i: Int32;
begin
  Result := False;
  if V.IsGlobal or not IsStaticInPlace(Node, V) then Exit;
  with Node.ctx do
    for i := High(StaticSlots) downto 0 do
      if (StaticSlots[i].Addr = V.Addr) and (StaticSlots[i].Method = Pointer(GetCurrentMethod())) then
        Exit(True);
end;

// Is Name a variable here, or a field of SelfType? Then Name[i] indexes that,
// and is no property, nor a call of a routine of the name, like Mean and Max
function NamesValue(ctx: TCompilerContext; const Name: string; SelfType: XType): Boolean;
var V: TXprVar;
begin
  if SelfType = nil then
  begin
    V := ctx.TryGetVar(Name);
    Result := (V.VarType <> nil) and not (V.VarType is XType_Method);
  end
  else if SelfType is XType_Record then
    Result := XType_Record(SelfType).FieldOffset(Name) <> -1
  else if SelfType is XType_Class then
    Result := XType_Class(SelfType).FieldOffset(Name) <> -1
  else
    Result := False;
end;

// The value of a node that can be read in place (no copy), or NullResVar
function StaticPlace(Node: XTree_Node): TXprVar;
begin
  if (Node is XTree_Identifier) or (Node is XTree_Index) or (Node is XTree_Field) or
     (Node is XTree_VarStub) or ((Node is XTree_UnaryOp) and (XTree_UnaryOp(Node).OP = op_DEREF)) then
    Result := Node.CompileLValue(NullResVar)
  else
    Result := NullResVar;
end;

// The value of any node of a static array type, in place where possible
function StaticValue(Node: XTree_Node; Flags: TCompilerFlags): TXprVar;
begin
  Result := StaticPlace(Node);
  if Result = NullResVar then
    Result := Node.Compile(NullResVar, Flags);
end;

// A compile-time integer index: a literal, or a negated one
function StaticConstIndex(Node: XTree_Node; out V: Int64): Boolean;
begin
  Result := False;
  if Node is XTree_Int then
  begin
    V := XTree_Int(Node).Value;
    Exit(True);
  end;
  if (Node is XTree_UnaryOp) and (XTree_UnaryOp(Node).OP = op_SUB) and (XTree_UnaryOp(Node).Left is XTree_Int) then
  begin
    V := -XTree_Int(XTree_UnaryOp(Node).Left).Value;
    Exit(True);
  end;
end;

function InStrArray(const S: string; const Arr: TStringArray): Boolean;
var i: Int32;
begin
  for i := 0 to High(Arr) do
    if Arr[i] = S then Exit(True);
  Result := False;
end;

// -- constant range diagnostics -----------------------------------------------

// The value of an integer literal, also a negated one: `300`, `-1`
function ConstIntValue(N: XTree_Node; out V: Int64): Boolean;
begin
  Result := False;
  if N is XTree_Int then
  begin
    V := XTree_Int(N).Value;
    Exit(True);
  end;
  if (N is XTree_UnaryOp) and (XTree_UnaryOp(N).OP in [op_SUB, op_USUB]) and
     (XTree_UnaryOp(N).Left is XTree_Int) and (XTree_Int(XTree_UnaryOp(N).Left).Value <> Low(Int64)) then
  begin
    V := -XTree_Int(XTree_UnaryOp(N).Left).Value;
    Exit(True);
  end;
end;

// Pascal: of the integer that Node gives, a place of type T keeps 32 bits or
// less. Then its sums need no more (XTree_BinaryOp.ToInt32).
procedure KeepInt32(Node: XTree_Node; T: XType);
begin
  if (T = nil) or not (T.BaseType in XprIntTypes) or (T.Size > 4) then Exit;
  while (Node is XTree_BinaryOp) and Node.FSettings.PascalInts do
  begin
    if not (XTree_BinaryOp(Node).OP in [op_ADD, op_SUB, op_MUL, op_AND, op_OR, op_BND, op_BOR, op_XOR, op_SHL]) then Exit;
    XTree_BinaryOp(Node).ToInt32 := True;
    if XTree_BinaryOp(Node).OP <> op_SHL then KeepInt32(XTree_BinaryOp(Node).Right, T);
    Node := XTree_BinaryOp(Node).Left;
  end;
end;

// The range of an integer type. UInt64 reaches past Int64: HasHi is False
// for it, so only its low end is used.
function IntTypeRange(T: EExpressBaseType; out Lo, Hi: Int64; out HasHi: Boolean): Boolean;
begin
  Result := T in XprIntTypes;
  if not Result then Exit;
  HasHi := True;
  case T of
    xtInt8:   begin Lo := Low(Int8);  Hi := High(Int8);  end;
    xtInt16:  begin Lo := Low(Int16); Hi := High(Int16); end;
    xtInt32:  begin Lo := Low(Int32); Hi := High(Int32); end;
    xtInt64:  begin Lo := Low(Int64); Hi := High(Int64); end;
    xtUInt8:  begin Lo := 0; Hi := High(UInt8);  end;
    xtUInt16: begin Lo := 0; Hi := High(UInt16); end;
    xtUInt32: begin Lo := 0; Hi := High(UInt32); end;
    else      begin Lo := 0; Hi := High(Int64); HasHi := False; end;
  end;
end;

// V as a variable of type T holds it, after the bits that do not fit are cut
function WrapToType(V: Int64; T: EExpressBaseType): Int64;
begin
  case T of
    xtInt8:   Result := Int8(V);
    xtInt16:  Result := Int16(V);
    xtInt32:  Result := Int32(V);
    xtUInt8:  Result := UInt8(V);
    xtUInt16: Result := UInt16(V);
    xtUInt32: Result := UInt32(V);
    else      Result := V;
  end;
end;

// `var b: UInt8 := 300` keeps 44: say so where the constant is written
procedure WarnConstantRange(Node: XTree_Node; Target: XType; Value: XTree_Node);
var
  V, Lo, Hi: Int64;
  HasHi: Boolean;
begin
  if (Target = nil) or not ConstIntValue(Value, V) then Exit;
  if (Value is XTree_Int) and XTree_Int(Value).IsUnsigned and (Target.BaseType = xtUInt64) then Exit;
  if not IntTypeRange(Target.BaseType, Lo, Hi, HasHi) then Exit;
  if (V >= Lo) and ((not HasHi) or (V <= Hi)) then Exit;
  if HasHi then
    Node.Warning(Format('Constant %d is out of range for `%s` (%d..%d): it is stored as %d',
      [V, Target.ToString(), Lo, Hi, WrapToType(V, Target.BaseType)]), Value.FDocPos)
  else
    Node.Warning(Format('Constant %d is out of range for `%s`, which cannot be negative: it is stored as %s',
      [V, Target.ToString(), UIntToStr(UInt64(V))]), Value.FDocPos);
end;


// -- "no overload matches" messages -------------------------------------------

// `name(Int64, ref String): Bool` for a candidate in an error message
function SignatureStr(const Name: string; M: XType_Method): string;
var
  i, start: Int32;
begin
  start := 0;
  if M.TypeMethod and (Length(M.Params) > 0) then start := 1;
  Result := Name + '(';
  for i := start to High(M.Params) do
  begin
    if (i < Length(M.Passing)) and (M.Passing[i] = pbRef) then Result += 'ref ';
    if (i < Length(M.ParamNames)) and (M.ParamNames[i] <> '') then
      Result += M.ParamNames[i] + ': ';
    if M.Params[i] <> nil then Result += M.Params[i].ToString() else Result += '?';
    if i < High(M.Params) then Result += '; ';
  end;
  Result += ')';
  if M.ReturnType <> nil then Result += ': ' + M.ReturnType.ToString();
end;

function MethodOf(T: XType): XType_Method;
begin
  Result := nil;
  if T is XType_Method then Result := XType_Method(T)
  else if (T is XType_Lambda) and (XType_Lambda(T).FieldType('method') is XType_Method) then
    Result := XType_Method(XType_Lambda(T).FieldType('method'));
end;

// Overloads of Name that a call could have meant: for `x.Name()` the type
// methods of x's type, otherwise every function so named.
function CallCandidates(ctx: TCompilerContext; const Name: string; SelfType: XType): TStringArray;
var
  list: TXprVarList;
  i: Int32;
  M: XType_Method;
  sig: string;
begin
  Result := nil;
  list := ctx.GetVarList(Name);
  for i := 0 to list.High do
  begin
    M := MethodOf(list.Data[i].VarType);
    if M = nil then Continue;
    if SelfType <> nil then
    begin
      if not M.TypeMethod or (Length(M.Params) = 0) or (M.Params[0] = nil) then Continue;
      if not (M.Params[0].Equals(SelfType) or M.Params[0].CanAssign(SelfType)) then Continue;
    end;
    sig := SignatureStr(Name, M);
    // generic instances and re-registrations repeat a signature
    if InStrArray(sig, Result) then Continue;
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := sig;
  end;
end;

// Type methods of SelfType by name, for "did you mean" on `x.Nmae()`
function MethodNamesOf(ctx: TCompilerContext; SelfType: XType): TStringArray;
var
  names: TStringArray;
  i: Int32;
begin
  Result := nil;
  names := ctx.VisibleNames();
  for i := 0 to High(names) do
    if Length(CallCandidates(ctx, names[i], SelfType)) > 0 then
    begin
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := names[i];
    end;
end;

// Field and method names of a record or class (its parents too), for "did
// you mean" on `p.nmae`
function MemberNamesOf(ctx: TCompilerContext; T: XType): TStringArray;
var
  i: Int32;
  C: XType_Class;
  meths: TStringArray;
  procedure Add(const S: string);
  begin
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := S;
  end;
begin
  if GProbing > 0 then Exit(nil);
  Result := nil;
  if T is XType_Record then
    for i := 0 to XType_Record(T).FieldNames.High do Add(XType_Record(T).FieldNames.Data[i]);
  if T is XType_Class then
  begin
    C := XType_Class(T);
    while C <> nil do
    begin
      for i := 0 to C.FieldNames.High do Add(C.FieldNames.Data[i]);
      C := C.Parent;
    end;
  end;
  meths := MethodNamesOf(ctx, T);
  for i := 0 to High(meths) do Add(meths[i]);
end;

// The error for a call no overload of Name accepts. Its first line is the
// error; the overloads there are follow it, one to a line.
function NoMatchMessage(ctx: TCompilerContext; const Name: string; SelfType: XType; const Args: XNodeArray): string;
const
  MAX_SHOWN = 8;
var
  argStr: string;
  cands: TStringArray;
  i: Int32;
begin
  if GProbing > 0 then Exit(Name);
  argStr := '';
  for i := 0 to High(Args) do
  begin
    if i > 0 then argStr += ', ';
    if Args[i] = nil then
      argStr += '<default>'
    else
      try
        if Args[i] is XTree_NamedArg then
          argStr += XTree_NamedArg(Args[i]).ArgName + ': ' + XTree_NamedArg(Args[i]).Value.ResType().ToString()
        else
          argStr += Args[i].ResType().ToString();
      except
        argStr += '?';
      end;
  end;

  cands := CallCandidates(ctx, Name, SelfType);
  if Length(cands) = 0 then
  begin
    if SelfType <> nil then
      Exit(Format('`%s` has no method `%s`', [SelfType.ToString(), Name]) +
           DidYouMean(Name, MethodNamesOf(ctx, SelfType)));
    Exit(Format('Function `%s` is not defined', [Name]) + ctx.PrivateNote(Name) + ctx.UnseenNote(Name) + DidYouMean(Name, ctx.VisibleNames()));
  end;

  if SelfType <> nil then
    Result := Format('No overload of `%s.%s` takes (%s)', [SelfType.ToString(), Name, argStr])
  else
    Result := Format('No overload of `%s` takes (%s)', [Name, argStr]);

  if Length(cands) = 1 then
    Result += LineEnding + '  candidate: ' + cands[0]
  else
  begin
    Result += LineEnding + '  candidates:';
    for i := 0 to Min(High(cands), MAX_SHOWN - 1) do
      Result += LineEnding + '    ' + cands[i];
    if Length(cands) > MAX_SHOWN then
      Result += LineEnding + Format('    ... and %d more', [Length(cands) - MAX_SHOWN]);
  end;
end;



var
  __TIMETHING, __TIMETHING_TMP: Double;


// HELPERS

operator + (left: XNodeArray; Right: XTree_Node): XNodeArray;
begin
  Result := Copy(Left);
  SetLength(Result, Length(Result)+1);
  Result[High(Result)] := Right;
end;

function SameData(x: TInstructionData; y: TXprVar): Boolean;
begin
  Result := (x.Pos = y.MemPos) and (x.BaseType = y.VarType.BaseType) and
            (x.NestingLevel = y.NestingLevel) and (x.Reference = y.Reference) and
            (x.IsTemporary = y.IsTemporary);
end;

function TransferableData(x: TInstructionData; y: TXprVar): Boolean;
begin
  // x must be the very slot y names: only then is the instruction the one that produced y.
  Result := (x.Arg = y.Addr) and (x.Pos = y.MemPos) and (BaseIntType(x.BaseType) = BaseIntType(y.VarType.BaseType)) and
            (x.NestingLevel = y.NestingLevel) and (x.Reference = y.Reference) and
            (x.IsTemporary = y.IsTemporary);
end;

function NodeArray(Arr: array of XTree_Node): XNodeArray;
var i: Int32;
begin
  SetLength(Result, Length(Arr));
  for i := 0 to High(Arr) do Result[i] := Arr[i];
end;


// The generics that a file declares, in order; not those inside its routines.
// AndTypes: also the other types of the file or of a unit's interface.
procedure ListGenerics(Node: XTree_Node; var List: XNodeArray; AndTypes: Boolean = False);
var i: Int32;
begin
  if Node is XTree_ExprList then
  begin
    for i := 0 to High(XTree_ExprList(Node).List) do
      ListGenerics(XTree_ExprList(Node).List[i], List, AndTypes);
  end
  else if Node is XTree_Unit then
  begin
    ListGenerics(XTree_Unit(Node).InterfaceBody, List, AndTypes);
    ListGenerics(XTree_Unit(Node).ImplementationBody, List);
  end
  else if (Node is XTree_GenericFunction) or
     ((Node is XTree_TypeDecl) and (AndTypes or (Length(XTree_TypeDecl(Node).TypeParams) > 0))) or
     ((Node is XTree_ClassDecl) and (Length(XTree_ClassDecl(Node).TypeParams) > 0)) then
    List += Node;
end;

function CopyNodeArray(Src: XNodeArray): XNodeArray;
var
  i: Integer;
begin
  if Src = nil then Exit(nil);
  SetLength(Result, Length(Src));
  for i := 0 to High(Src) do
  begin
    if Src[i] <> nil then
      Result[i] := Src[i].Copy()
    else
      Result[i] := nil;
  end;
end;

function CopyIdentNodeList(Src: XIdentNodeList): XIdentNodeList;
var
  i: Integer;
begin
  Result.Init([]);
  if Src.Data = nil then Exit(Result);
  for i := 0 to Src.High() do
  begin
    if Src.Data[i] <> nil then
      Result.Add(Src.Data[i].Copy() as XTree_Identifier)
    else
      Result.Add(nil);
  end;
end;



// Compiles the bodies that were put off, and those that they bring
procedure CompileDelayed(Root: XTree_ExprList);
begin
  Root.DelayedCompile(NullResVar, []);
  while Length(Root.ctx.DelayedNodes) > 0 do
  begin
    Root.DelayedList := Root.ctx.DelayedNodes;
    Root.ctx.DelayedNodes := [];
    Root.DelayedCompile(NullResVar, []);
  end;
end;

// Most programs use little of FPC's System unit: a routine of it (of what
// ImportPascalCompatModules adds) waits in SpareNodes, declared, until some
// code refers to it.
procedure PutAsideSpares(ctx: TCompilerContext);
var
  i, n: Int32;
  Func: XTree_Function;
begin
  n := 0;
  for i := 0 to High(ctx.DelayedNodes) do
  begin
    if ctx.DelayedNodes[i] is XTree_Function then
    begin
      Func := XTree_Function(ctx.DelayedNodes[i]);
      if (Func.UnitID >= ctx.SpareFrom) and (Func.UnitID <= ctx.SpareTo) and
         (UnitOfAddr(Func.MethodVar.Addr) = Func.UnitID) and
         not (Func.SelfType is XType_Class) then // (those are called through the class)
      begin
        ctx.SpareNodes += Func;
        Continue;
      end;
    end;
    ctx.DelayedNodes[n] := ctx.DelayedNodes[i];
    Inc(n);
  end;
  SetLength(ctx.DelayedNodes, n);
end;

// Compiles the spare routines that any code refers to, and those that they do
procedure CompileSpares(Root: XTree_ExprList);
var
  ctx: TCompilerContext;
  Next: Int32;
  Spares: XNodeArray;

  procedure LookIn(const Code: TInstructionList);
  var
    i, k, n: Int32;
  begin
    for i := 0 to Code.High do
      for k := 0 to Code.Data[i].nArgs - 1 do
        if (Code.Data[i].Args[k].Pos in [mpLocal, mpGlobal]) and (UnitOfAddr(Code.Data[i].Args[k].Arg) > 1) then
          for n := 0 to High(Spares) do
            if (Spares[n] <> nil) and (XTree_Function(Spares[n]).MethodVar.Addr = Code.Data[i].Args[k].Arg) then
            begin
              ctx.DelayedNodes += Spares[n];
              Spares[n] := nil;
              Break;
            end;
  end;

begin
  ctx := Root.ctx;
  if Length(ctx.SpareNodes) = 0 then Exit;
  Spares := ctx.SpareNodes;
  ctx.SpareNodes := nil;

  LookIn(ctx.Intermediate.Code); // the open section, the program's own
  Next := 0;
  while Next <= High(ctx.Sections) do
  begin
    if Next <> ctx.CurrentSection then LookIn(ctx.Sections[Next].Code);
    Inc(Next);
    if Next > High(ctx.Sections) then CompileDelayed(Root);
  end;
end;

(*
  Finishes what was compiled before the program, the system library. So it
  comes out the same whatever the program is, and a precompiled unit can refer
  to it.
*)
procedure CompilePrelude(ctx: TCompilerContext; Start: Boolean);
var
  Root: XTree_ExprList;
  Settings: TCompilerSettings;
begin
  Settings := ctx.FSettings; // Emit changes them
  Root := XTree_ExprList.Create(XNodeArray(nil), ctx, NoDocPos);
  try
    PutAsideSpares(ctx);
    CompileDelayed(Root);
    Root.DelayedList := nil;
  finally
    Root.Free();
  end;
  ctx.FSettings := Settings;
  if Start then ctx.StartProgram();
end;

function CompileAST(astnode: XTree_Node; writeTree: Boolean = False; doFree: Boolean = True): TIntermediateCode;
var
  i, u, LateUnit, tryFinallyPatch: Int32;
  managed: TXprVarList;
  FreeLast: array of TXprVar; // by Ord(kind): a dynamic array holds its (managed) items cleanly
  nek: ENativeErrorKind;
  IsTemplate: Boolean;
begin
  if writeTree then
  begin
    WriteLn('----| TREE STRUCTURE |--------------------------------------------');
    WriteFancy(astnode.ToString());
    WriteLn('------------------------------------------------------------------'+#13#10);
  end;

  // TRY ->
  tryFinallyPatch := astnode.Emit(GetInstr(icIncTry, [NullVar]), astnode.FDocPos);

  astnode.Compile(NullResVar, [cfRootBody]);

  // FINALLY ->
  astnode.ctx.PatchArg(tryFinallyPatch, ia1, astnode.ctx.CodeSize());

  // Units' finalization sections, the last imported first. This is where
  // the program ends on every path (normal, unhandled error, Halt).
  for i := High(astnode.ctx.UnitFinalizers) downto 0 do
    astnode.ctx.UnitFinalizers[i].Compile(NullResVar, [cfRootBody]);


  // ---------------------------------------------------------------------------
  // Finalize globals explicitly - EmitFinalizeVar skips globals by default,
  // so we call it with ForceGlobal=True here at program exit.

  // Late releases: the runtime error templates go last
  SetLength(FreeLast, Ord(High(ENativeErrorKind)) + 1);
  LateUnit := 1;
  for nek := Low(ENativeErrorKind) to High(ENativeErrorKind) do
  begin
    FreeLast[Ord(nek)] := astnode.ctx.TryGetVar(NATIVE_ERROR_TEMPLATES[nek]);
    if FreeLast[Ord(nek)] <> NullVar then
      LateUnit := UnitOfAddr(FreeLast[Ord(nek)].Addr);
  end;

  // The program's globals first, then each unit's own, the last imported first
  u := 1;
  repeat
    // a unit from a file has its release with it
    if astnode.ctx.Units[u].FileHash <> 0 then
    begin
      if astnode.ctx.Units[u].ReleaseSection >= 0 then
        astnode.Emit(GetInstr(icSECTION, [Immediate(astnode.ctx.Units[u].ReleaseSection)]), astnode.ctx.CurrentDocPos());
      Dec(u);
      Continue;
    end;

    if u > 1 then astnode.ctx.RunSection(skRelease, u);
    managed := astnode.ctx.GetGlobalManagedDeclarations(u);
    for i := managed.High downto 0 do
    begin
      // Pass by exception handlers for now
      IsTemplate := False;
      for nek := Low(ENativeErrorKind) to High(ENativeErrorKind) do
        if FreeLast[Ord(nek)] = managed.Data[i] then IsTemplate := True;
      if IsTemplate then
        continue;

      astnode.ctx.EmitFinalizeVar(managed.Data[i], True);
    end;
    if u > 1 then astnode.ctx.CloseSection();
    if u = 1 then u := High(astnode.ctx.Units) else Dec(u);
  until u <= 1;

  // Free Exception handlers
  if LateUnit > 1 then astnode.ctx.RunSection(skRelease, LateUnit);
  for nek := High(ENativeErrorKind) downto Low(ENativeErrorKind) do
    if FreeLast[Ord(nek)] <> NullVar then astnode.ctx.EmitFinalizeVar(FreeLast[Ord(nek)], True);
  if LateUnit > 1 then astnode.ctx.CloseSection();


  // Emit final program RET directly. XTree_Return would call GetManagedDeclarations
  // which skips globals, so globals would not be finalized if we used it here.
  astnode.ctx.Emit(GetInstr(icRET, []), astnode.ctx.CurrentDocPos(), astnode.ctx.FSettings);

  CompileDelayed(astnode as XTree_ExprList);
  CompileSpares(astnode as XTree_ExprList);

  astnode.ctx.PlaceUnits();
  astnode.ctx.FinishClasses();
  LinkUnits(astnode.ctx);
  Result := astnode.ctx.Intermediate;
end;

function IsSelf(Node: XTree_Node): Boolean;
begin
  Result := (Node is XTree_Identifier) and (XprCase(XTree_Identifier(Node).Name) = 'self');
end;

function IsConstructor(Node: XTree_Node): Boolean;
var Name: string;
begin
  Result := False;
  if (Node is XTree_Identifier) then
  begin
    Name := XprCase(XTree_Identifier(Node).Name);
    Result := (Name = 'create') or (Name = '!init_defaults');
  end;
end;

function IsConstructor(Typ: XType): Boolean;
var Name: string;
begin
  Result := False;
  if (Typ is XType_Method) then
  begin
    Name := XprCase(Typ.Name);
    Result := XType_Method(Typ).IsCtor or
      ((Name = 'create') or (Name = '!init_defaults')) and XType_Method(Typ).ClassMethod;
  end;
end;

function IsDestructor(Node: XTree_Node): Boolean;
begin
  Result := (Node is XTree_Identifier) and (XprCase(XTree_Identifier(Node).Name) = 'free');
end;

function IsDestructor(Typ: XType): Boolean;
begin
  Result := (XprCase(Typ.Name) = 'free') and (Typ is XType_method) and XType_method(Typ).ClassMethod;
end;

// Common type of two values for inference (list literals, if-expressions).
// Simple types and strings use CommonArithmeticCast. Structured types must match,
// classes widen to their nearest common ancestor, and nil (untyped Pointer)
// widens to the other side's class or pointer type. Returns nil if there is none.
function CommonInferredType(ctx: TCompilerContext; A, B: XType): XType;
const
  STRUCTURED = [xtPointer, xtRecord, xtArray, xtMethod, xtExternalMethod, xtClass];
var
  Base: EExpressBaseType;
  C: XType_Class;

  function IsNilPtr(T: XType): Boolean;
  begin
    Result := (T.BaseType = xtPointer) and (T is XType_Pointer) and (XType_Pointer(T).ItemType = nil);
  end;

  function IsDescendant(Child, Ancestor: XType_Class): Boolean;
  begin
    while Child <> nil do
    begin
      if Child = Ancestor then Exit(True);
      Child := Child.Parent;
    end;
    Result := False;
  end;

begin
  Result := nil;
  if (A = nil) or (B = nil) then Exit;

  if (A = B) or (A.Equals(B) and B.Equals(A)) then Exit(A);

  // ['a', 'bc']: a text of one character is a char by itself
  if (A.BaseType in XprStringTypes) and (B.BaseType in XprCharTypes) then Exit(A);
  if (B.BaseType in XprStringTypes) and (A.BaseType in XprCharTypes) then Exit(B);

  if not (A.BaseType in STRUCTURED) and not (B.BaseType in STRUCTURED) then
  begin
    Base := CommonArithmeticCast(A.BaseType, B.BaseType);
    if Base <> xtUnknown then Result := ctx.GetType(Base);
    Exit;
  end;

  if (A is XType_Class) and (B is XType_Class) then
  begin
    C := XType_Class(A);
    while (C <> nil) and not IsDescendant(XType_Class(B), C) do
      C := C.Parent;
    Exit(C);
  end;

  if IsNilPtr(B) and (A.BaseType in [xtPointer, xtClass]) then Exit(A);
  if IsNilPtr(A) and (B.BaseType in [xtPointer, xtClass]) then Exit(B);
end;


// ============================================================================
// List of expressions and statements
//
constructor XTree_ExprList.Create(AList: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.List := AList;
  Self.DelayedList := [];
end;

constructor XTree_ExprList.Create(AStmt: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  SetLength(Self.List, 1);
  Self.List[0] := AStmt;
end;

destructor XTree_ExprList.Destroy();
begin
  inherited;
end;

function XTree_ExprList.ToString(Offset:string=''): string;
var i:Int32;
begin
  Result := Offset + _AQUA_+'ExprList'+_WHITE_+'('+ LineEnding;
  for i:=0 to High(Self.List) do
  begin
    if Self.List[i] <> nil then
    begin
      Result += Self.List[i].ToString(Offset + '  ');
      if i <> High(Self.List) then Result += ', ';
      Result += LineEnding;
    end;
  end;
  Result += Offset + ')';

  if Length(DelayedList) > 0 then
  begin
    Result += LineEnding + Offset + _AQUA_+'ExprList[Delayed]'+_WHITE_+'('+ LineEnding;
    for i:=0 to High(Self.DelayedList) do
    begin
      Result += Self.DelayedList[i].ToString(Offset + '  ');
      if i <> High(Self.DelayedList) then Result += ', ';
      Result += LineEnding;
    end;
    Result += Offset + ')';
  end;
end;

// A statement after `return`, `break`, `continue` or `raise` in the same
// block never runs. Declarations after it are fine: they are not run anyway.
procedure XTree_ExprList.HintUnreachable(i: Int32);
var
  j: Int32;
  Stmt, Next: XTree_Node;
  Word: string;
begin
  Stmt := Self.List[i];
  if Stmt is XTree_Return then Word := 'return'
  else if Stmt is XTree_Break then Word := 'break'
  else if Stmt is XTree_Continue then Word := 'continue'
  else if Stmt is XTree_Raise then Word := 'raise'
  else Exit;

  for j := i + 1 to High(Self.List) do
  begin
    Next := Self.List[j];
    if Next is XTree_Label then Exit; // a goto leads there
    if (Next = nil) or (Next is XTree_Function) or (Next is XTree_Pass) or (Next is XTree_TypeDecl) or
       (Next is XTree_ExprList) and (Length(XTree_ExprList(Next).List) = 0) then Continue;
    // code a frontend made from the statement itself sits at its position
    // (or before it): only what the user wrote later counts
    if (Next.FDocPos.Document <> Stmt.FDocPos.Document) or
       (Next.FDocPos.Line < Stmt.FDocPos.Line) or
       ((Next.FDocPos.Line = Stmt.FDocPos.Line) and (Next.FDocPos.Column <= Stmt.FDocPos.Column)) then Exit;
    Self.Hint(Format('Unreachable code: it comes after `%s`', [Word]), Next.FDocPos);
    Exit;
  end;
end;

function XTree_ExprList.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;

  // The labels of this list, for the gotos in it and in the statements it holds
  procedure AddLabels();
  var
    Node: XTree_Node;
    n: Int32;
  begin
    for Node in Self.List do
      if Node is XTree_Label then
      begin
        n := Length(ctx.Labels);
        SetLength(ctx.Labels, n + 1);
        ctx.Labels[n].Name       := XprCase(XTree_Label(Node).LabelName);
        ctx.Labels[n].UnwindSize := ctx.UnwindStack.Size;
        ctx.Labels[n].FirstVar   := ctx.TempHighWater();
        ctx.Labels[n].Address    := -1;
        ctx.Labels[n].Jumps      := nil;
      end;
  end;

var
  SavedNames: TStringArray;
  i, k, hwm, localVarWatermark, firstLabel: Int32;
  needsBlockScope, isFunctionBody, isRootBody: Boolean;
  V: TXprVar;
begin
  isFunctionBody := cfFunctionBody in Flags;
  isRootBody := cfRootBody in Flags;
  needsBlockScope := not (cfFunctionBody in Flags) and not (cfRootBody in Flags) and not Self.NoScope;
  Flags -= [cfRootBody, cfFunctionBody];

  if needsBlockScope then
    ctx.PushNameScope();

  SavedNames := ctx.LambdaNames;
  if isRootBody then ctx.LambdaNames := LambdaCaptures(Self, ctx, True);

  try
    i := 0;
    localVarWatermark := ctx.TempHighWater();
    firstLabel := Length(ctx.Labels);
    AddLabels();
    while i <= High(Self.List) do
    begin
      if Self.List[i] <> nil then
      begin
        { Snapshot the variable pool size before each statement.
          Any TXprVar allocated after this point belongs to this statement. }
        hwm := ctx.TempHighWater();
        for k := firstLabel to High(ctx.Labels) do ctx.Labels[k].FirstVar := hwm;

        Self.List[i].Compile(NullResVar, Flags);
        HintUnreachable(i);

        { After the statement: release any managed temps that were not claimed
          by an assignment. This covers:
            - Discarded function return values: SomeFunc() as a statement
            - String/array expression intermediates: "a"+"b"+"c" where the
              result is not assigned
            - Any other expression whose managed result goes unused
          Vars that were claimed (IncRef'd by ManageMemory) have their Collect
          emitted here too, but Collect only decrements when rc>1, so claimed
          vars correctly end up at rc=1 (owned by the named destination). }
        if not (cfNoCollect in Flags) then
          ctx.EmitAbandonedTempCleanup(hwm);
      end;
      Inc(i);
    end;


    { This handles the case of managed type declared within branches
      See refcount test 13, and further test 15
      Named-var cleanup for loop-body declared vars (e.g. test 15).
      Skip when we ARE the function body - EmitFinalizeScope in the final
      block handles those. }
    if not isFunctionBody and not Self.NoScope then
    begin
      if not (cfNoCollect in Flags) then
      begin
        for i := localVarWatermark to ctx.Variables.High do
        begin
          V := ctx.Variables.Data[i];
          if V.IsTemporary then Continue;
          if V.Reference then Continue;
          if not V.VarType.IsManagedType(ctx) then Continue;
          ctx.EmitFinalizeVar(V);
        end;
      end;
    end;
  finally
    ctx.LambdaNames := SavedNames;
    SetLength(ctx.Labels, firstLabel);
    if needsBlockScope then
      ctx.PopNameScope();
  end;

  Result := NullResVar;
end;

function XTree_ExprList.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i:Int32;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName(), ' - Delayed nodes: ', Length(DelayedList));{$ENDIF}
  for i:=0 to High(Self.List) do
    Self.List[i].DelayedCompile(NullResVar);

  for i:=0 to High(Self.DelayedList) do
    Self.DelayedList[i].Compile(NullResVar, Flags);

  for i:=0 to High(Self.DelayedList) do
  begin
    {$IFDEF DEBUGGING_TREE}WriteLn('Is delayed node function: ', Self.DelayedList[i] is XTree_Function);{$ENDIF}
    Self.DelayedList[i].DelayedCompile(NullResVar);
  end;

  Result := NullResVar;
end;

constructor XTree_Annotation.Create(ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Identifier := nil;
  Value := nil;
end;

procedure XTree_Annotating.ProcessAnnotations();
var
  i,j: Int32;
  a: XTree_Annotation;
  strval, name: string;
  argval, arguments: TStringArray;
begin
  // create only once!
  if(Self.Values = nil) then
    Self.Values := TStringToVarDict.Create(@HashStr); //Dict[str]:=variant

  if Self.Annotations = nil then
    Exit;

  for i:=0 to High(Self.Annotations.List) do
  begin
    a := XTree_Annotation(Self.Annotations.List[i]);
    name := XprCase(XTree_Identifier(a.Identifier).Name);

    if a.Value = nil then
      Values.Add(name, True)
    else if a.Value is XTree_String then
    begin
      strval := XTree_String(a.Value).StrValue;
      strval := strval.Replace(' ', '', [rfReplaceAll]);

      arguments := strval.Split([';']);

      if (Length(arguments) = 1) and (name <> 'opt') then
        //@jit('max') || @native('kernel32.dll::GetTickCount')
        Values.Add(name, strval)
      else if name = 'opt' then
        //@opt('jit:max; unroll:true; inline:true');
        for j:=0 to High(arguments) do
        begin
          argval := arguments[j].Split([':']);

          if Length(argval) >= 2 then
            Values.Add(XprCase(argval[0]), argval[1])
          else if Length(argval) = 1 then
            Values.Add(XprCase(argval[0]), True);
        end;
    end
    else if a.Value is XTree_Bool then
      Values.Add(name, XTree_Bool(a.Value).Value)
    else if a.Value is XTree_Int then
      Values.Add(name, XTree_Int(a.Value).Value);
  end;
end;

procedure XTree_Annotating.PushCompilerSetting();
var
  value: Variant;
  strval: string;
  setting: TCompilerSettings;
begin
  setting := ctx.CurrentSetting(Self.FSettings);

  if Self.Values.Get('jit', value) then
  begin
    strval := XprCase(VarToStr(value));
    if (strval = 'full') then
      setting.JIT := 3;
    if (strval = 'max') or (strval='true') or (strval = 'on') then
      setting.JIT := 2;
    if (strval = 'low') then
      setting.JIT := 1;
    if (strval = 'off') or (strval='false') then
      setting.JIT := 0;

    if (strval = 'auto') then
      setting.JIT := JIT_AUTO;

    if (Length(strval) = 1) and (strval[1] in ['0','1','2','3','4']) then  setting.JIT := StrToInt(strval);
  end;

  if Self.Values.Get('r', value) or Self.Values.Get('rangechecks', value)  then
  begin
    strval := XprCase(VarToStr(value));
    if (strval = 'on')  or (strval = 'true')  or (strval='1') then setting.RangeChecks:=True;
    if (strval = 'off') or (strval = 'false') or (strval='0') then setting.RangeChecks:=False;
  end;

  if Self.Values.Get('cse', value)  then
  begin
    strval := XprCase(VarToStr(value));
    if (strval = 'on')  or (strval = 'true')  or (strval='1') then ;//setting.CSE:=True;
    if (strval = 'off') or (strval = 'false') or (strval='0') then ;//setting.CSE:=False;
  end;

  if Self.Values.Get('inline', value)  then
  begin
    strval := XprCase(VarToStr(value));
    if (strval = 'on')  or (strval = 'true')  or (strval='1') then setting.InlineMarked:=True;
    if (strval = 'off') or (strval = 'false') or (strval='0') then setting.InlineMarked:=False;
  end;

  if Self.Values.Get('regcost', value)  then
  begin
    strval := VarToStr(value);
    setting.JITPenalty:=StrToIntDef(strval,0);
  end;

  ctx.PushSettingOverride(setting);
end;

procedure XTree_Annotating.PopCompilerSetting();
begin
  ctx.PopSettingOverride();
end;

destructor XTree_Annotating.Destroy;
begin
  Values.Free;  // TStringToVarDict created in ProcessAnnotations
  inherited;
end;

constructor XTree_VarStub.Create(AVar: TXprVar; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.VarDecl := AVar;
end;

function XTree_VarStub.ResType(): XType;
begin
  Result := VarDecl.VarType;
end;

function XTree_VarStub.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := VarDecl;
end;

function XTree_TextStub.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  if Dest <> NullResVar then Result := Dest
  else                       Result := ctx.GetTempVar(VarDecl.VarType);
  Self.Emit(GetInstr(icMOV, [Result, VarDecl]), FDocPos);
end;

function XTree_TextStub.CompileLValue(Dest: TXprVar): TXprVar;
begin
  Result := NullResVar;
end;

function XTree_VarStub.CompileLValue(Dest: TXprVar): TXprVar;
begin
  Result := VarDecl;
end;



// ============================================================================
// Script constants
//
function XTree_Const.ToString(Offset:string=''): string;
begin
  Result := Offset + Self.ClassName+'('+_PURPLE_+Self.StrValue+_WHITE_+')';
end;

function XTree_Const.ResType(): XType;
begin
  if (FResType = nil) then
    FResType := ctx.GetType(Self.Expected);
  Result := inherited;
end;

function XTree_Const.SetExpectedType(ExpectedType: EExpressBaseType): Boolean;
begin
  Result := False;
end;

function XTree_Const.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := NullResVar;
  ctx.RaiseException(eUnexpected, FDocPos);
end;

function XTree_Const.CompileLValue(Dest: TXprVar): TXprVar;
begin
  Result := NullResVar; // Signal: not directly addressable, caller must spill to temp
end;

// BOOL
constructor XTree_Bool.Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.StrValue := AValue;
  Self.Value    := AValue.ToBoolean();
  Self.Expected := xtBool;
end;

function XTree_Bool.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := ctx.RegConst(Constant(Value, Expected));
end;

function XTree_Bool.ToString(Offset:string=''): string;
begin
  Result := Offset + Self.ClassName+'('+_PURPLE_+BoolToStr(Self.Value)+_WHITE_+')';
end;

// POINTER
constructor XTree_Pointer.Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.StrValue := AValue;
  if AValue = 'nil' then Self.Value := 0
  else                   Self.Value := AValue.ToInt64();
  Self.Expected := xtPointer;
end;

function XTree_Pointer.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := ctx.RegConst(Pointer(Value));
end;

function XTree_Pointer.ToString(Offset:string=''): string;
begin
  Result := Offset + Self.ClassName+'('+_PURPLE_+IntToStr(Self.Value)+_WHITE_+')';
end;

// CHAR
constructor XTree_Char.Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  if Length(AValue) <> 1 then ctx.RaiseException(eUnexpected, DocPos);
  Self.StrValue := AValue[1];
  Self.Value    := AValue[1];
  Self.Expected := xtAnsiChar;
end;

function XTree_Char.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := ctx.RegConst(Constant(Value, Expected));
end;

// INT
constructor XTree_Int.Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.StrValue := AValue;
  // Report overflow as a compile error at the literal, not a bare EConvertError.
  // (Pascal has the upper half of UInt64 as well)
  if ACTX.FSettings.PascalInts and TryStrToUInt64(AValue, UInt64(Self.Value)) and (Self.Value < 0) then
  begin
    Self.Expected := xtUInt64;
    Self.IsUnsigned := True;
    Exit;
  end;
  if not TryStrToInt64(AValue, Self.Value) then
    ACTX.RaiseExceptionFmt('Integer literal `%s` is out of range (Int64: %d..%d)',
      [AValue, Low(Int64), High(Int64)], DocPos);
  Self.Expected := SmallestIntSize(Value, xtInt);
end;

function XTree_Int.SetExpectedType(ExpectedType: EExpressBaseType): Boolean;
begin
  if Self.IsUnsigned then Exit(ExpectedType = xtUInt64);
  case ExpectedType of
    xtBool:   if (Value < 0) or (Value > 1) then Exit(False);
    xtInt8:   if (Value < Low(Int8))  or (Value > High(Int8))  then Exit(False);
    xtInt16:  if (Value < Low(Int16)) or (Value > High(Int16)) then Exit(False);
    xtInt32:  if (Value < Low(Int32)) or (Value > High(Int32)) then Exit(False);
    xtInt64:  ;
    xtUInt8:  if (Value < 0) or (Value > High(UInt8))  then Exit(False);
    xtUInt16: if (Value < 0) or (Value > High(UInt16)) then Exit(False);
    xtUInt32: if (Value < 0) or (Value > High(UInt32)) then Exit(False);
    xtUInt64: if Value < 0 then Exit(False);
  else
    Exit(False);
  end;

  Expected := ExpectedType;
  FResType := ctx.GetType(Self.Expected);
  Result := True;
end;

function XTree_Int.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := ctx.RegConst(Constant(Value, Expected));
end;

function XTree_Int.ToString(Offset:string=''): string;
begin
  Result := Offset + Self.ClassName+'('+_PURPLE_+IntToStr(Self.Value)+_WHITE_+')';
end;


// FLOAT
constructor XTree_Float.Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.StrValue := AValue;
  Self.Value    := AValue.ToExtended();
  Self.Expected := xtDouble;
end;

function XTree_Float.SetExpectedType(ExpectedType: EExpressBaseType): Boolean;
begin
  if not(ExpectedType in XprFloatTypes) then Exit(False);
  Expected := ExpectedType;
  FResType := ctx.GetType(Self.Expected);
  Result := True;
end;

function XTree_Float.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := ctx.RegConst(Constant(Value, Expected));
end;

function XTree_Float.ToString(Offset:string=''): string;
begin
  Result := Offset + Self.ClassName+'('+_PURPLE_+FloatToStr(Self.Value)+_WHITE_+')';
end;

// STRING
constructor XTree_String.Create(AValue: string; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.StrValue := AValue;
  Self.Expected := xtAnsiString; // This is an AnsiString literal
end;

function XTree_String.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  constString: TXprVar;
begin
  constString := ctx.RegConst(Self.StrValue);

  // Reduce complication, and simplify instructionset by treating this as a
  // LOAD instruction. Same should be done for any other Table constants.

  // It's getting assigned to somewhere, no need
  if Dest <> NullResVar then
  begin
    Self.Emit(GetInstr(icMOV, [dest, constString]), FDocPos);
    Result := dest;
  end else
  begin
    Result := ctx.GetTempVar(ctx.GetType(xtAnsiString));
    Self.Emit(GetInstr(icMOV, [Result, constString]), FDocPos);
  end;

  (*
  with XTree_UnaryOp.Create(op_INCREF, nil, FContext, FDocPos) do
  try
    FSettings := ctx.CurrentSetting(Self.FSettings);
    Left  := XTree_VarStub.Create(Result, FContext, FDocPos);
    Compile();
  finally
    Free();
  end;
  *)
end;


constructor XTree_ImportUnit.Create(APath, AAlias: string; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.UnitPath := APath;
  Self.UnitAlias := AAlias;
end;

function XTree_ImportUnit.ToString(offset: string): string;
begin
  Result := offset + _AQUA_+'Import "'+_PURPLE_+UnitPath+_AQUA_+'" as '+_YELLOW_+UnitAlias+_WHITE_;
end;

function XTree_ImportUnit.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var SavedDecl: Boolean;
begin
  // The compile step simply delegates the work to the compiler context.
  SavedDecl := ctx.SystemDecl;
  if Self.IsSystem then ctx.SystemDecl := True;
  try
    Self.UnitKey := ctx.ImportUnit(Self.UnitPath, Self.UnitAlias, FDocPos, Self.UsesUnit, Self.ResolvedPath, Self.ForItself);
  finally
    ctx.SystemDecl := SavedDecl;
  end;
  Result := NullResVar;
end;

// ============================================================================
// UNIT
//
constructor XTree_Unit.Create(AName: string; AInterface, AImplementation, AInit, AFinal: XTree_ExprList;
                              ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.UnitIdent          := AName;
  Self.InterfaceBody      := AInterface;
  Self.ImplementationBody := AImplementation;
  Self.InitBody           := AInit;
  Self.FinalBody          := AFinal;
  Self.PrivNS             := '';
end;

function XTree_Unit.ToString(offset: string): string;
begin
  Result := offset + _AQUA_ + 'Unit ' + _YELLOW_ + UnitIdent + _WHITE_ + '(...)';
end;

function XTree_Unit.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  SavedPrivate: string;
  SavedRecord, SavedDeclare: Boolean;
  SavedNames: XStringList;
  Flag: TXprVar;

  // A routine without a body in the interface, whose body the implementation
  // has, is only its header (a forward declaration).
  function TypeNameOf(F: XTree_Function): string;
  begin
    Result := F.TypeName;
    if (Result = '') and (F.SelfType <> nil) then Result := F.SelfType.Name;
    Result := XprCase(Result);
  end;

  procedure MarkHeader(Node: XTree_Node; const InClass: string);
  var
    j: Int32;
    F, G: XTree_Function;
    Owner: string;
  begin
    if not (Node is XTree_Function) then Exit;
    F := XTree_Function(Node);
    if F.isForwardDecl then Exit;
    if (F.ProgramBlock <> nil) and (Length(F.ProgramBlock.List) > 0) then Exit;
    Owner := InClass;
    if Owner = '' then Owner := TypeNameOf(F);
    for j := 0 to High(ImplementationBody.List) do
      if ImplementationBody.List[j] is XTree_Function then
      begin
        G := XTree_Function(ImplementationBody.List[j]);
        if (XprCase(G.Name) = XprCase(F.Name)) and (TypeNameOf(G) = Owner) then
        begin
          F.isForwardDecl := True;
          Exit;
        end;
      end;
  end;

  procedure MarkHeaders();
  var
    i, j: Int32;
    C: XTree_ClassDecl;
  begin
    if (InterfaceBody = nil) or (ImplementationBody = nil) then Exit;
    for i := 0 to High(InterfaceBody.List) do
      if InterfaceBody.List[i] is XTree_ClassDecl then
      begin
        C := XTree_ClassDecl(InterfaceBody.List[i]);
        for j := 0 to High(C.Methods) do
          MarkHeader(C.Methods[j], XprCase(C.ClassDeclName));
      end else
        MarkHeader(InterfaceBody.List[i], '');
  end;

begin
  if PrivNS = '' then
  begin
    ctx.NoteSpelling(UnitIdent);
    ctx.Units[ctx.CurrentUnit].Ident := UnitIdent;
    PrivNS := ctx.PrivateNamespaceOf(UnitIdent);
  end;

  MarkHeaders();
  // the sections are the unit's top level, not nested blocks
  Flags += [cfRootBody];

  SavedPrivate := ctx.PrivateNamespace;
  SavedRecord  := ctx.RecordInterface;
  SavedDeclare := ctx.DeclarePrivate;
  SavedNames   := ctx.InterfaceNames;
  ctx.InterfaceNames.Init([]);
  try
    // The whole unit sees its private names (routine bodies in the
    // interface too). The interface declares public names, and notes them.
    ctx.PrivateNamespace := PrivNS;
    ctx.DeclarePrivate   := False;
    ctx.RecordInterface  := True;
    ctx.EnterUnitInterface();
    if InterfaceBody <> nil then
      InterfaceBody.Compile(NullResVar, Flags);
    ctx.RecordInterface := False;
    // from here a unit this one uses may use it back (Pascal allows the cycle);
    // implementations that waited for this interface are compiled here
    ctx.MarkInterfaceDone();
    ctx.MarkSection(SECTION_REST);

    // A unit that uses this one is still in its interface: this one's
    // implementation waits until no unit is, as it may use that unit back
    // (xpr.Types' interface uses xpr.Tokenizer, whose implementation uses
    // xpr.Types).
    if ctx.UnitInInterface() then
      ctx.DeferUnitRest(@CompileRest, Flags, ctx.InterfaceNames)
    else if ctx.Units[ctx.CurrentUnit].Linked then
    begin
      ctx.OpenRest(ctx.CurrentUnit);
      try
        CompileRest(Flags, ctx.InterfaceNames);
      finally
        ctx.CloseSection();
      end;
    end else
      CompileRest(Flags, ctx.InterfaceNames);
  finally
    ctx.PrivateNamespace := SavedPrivate;
    ctx.RecordInterface  := SavedRecord;
    ctx.DeclarePrivate   := SavedDeclare;
    ctx.InterfaceNames   := SavedNames;
  end;
  Result := NullResVar;
end;

(*
  The implementation, initialization and finalization of the unit, after its
  interface: now, or later (see ctx.DeferUnitRest) with the unit's file and
  namespace current again.
*)
procedure XTree_Unit.CompileRest(Flags: TCompilerFlags; const Names: XStringList);
var
  SavedPrivate: string;
  SavedRecord, SavedDeclare: Boolean;
  SavedNames: XStringList;
  Flag: TXprVar;
begin
  SavedPrivate := ctx.PrivateNamespace;
  SavedRecord  := ctx.RecordInterface;
  SavedDeclare := ctx.DeclarePrivate;
  SavedNames   := ctx.InterfaceNames;
  try
    ctx.PrivateNamespace := PrivNS;
    ctx.RecordInterface  := False;
    ctx.InterfaceNames   := Names;

    // the other sections declare private names
    ctx.DeclarePrivate := True;
    if ImplementationBody <> nil then
      ImplementationBody.Compile(NullResVar, Flags);

    Flag := NullResVar;
    if FinalBody <> nil then
    begin
      Flag := ctx.RegVar('!initialized', ctx.GetType(xtBool), FDocPos);
      Flag.IsGlobal := not ctx.IsInsideFunction();
      if Flag.IsGlobal then Flag.MemPos := mpGlobal;
    end;

    if InitBody <> nil then
      InitBody.Compile(NullResVar, Flags);

    if FinalBody <> nil then
    begin
      with XTree_Assign.Create(op_Asgn, XTree_VarStub.Create(Flag, ctx, FDocPos),
                               XTree_Bool.Create('True', ctx, FDocPos), ctx, FDocPos) do
        Compile(NullResVar, Flags - [cfRootBody]);
      ctx.UnitFinalizers += XTree_UnitFinalizer.Create(FinalBody, Flag, ctx, FinalBody.FDocPos);
    end;
  finally
    ctx.PrivateNamespace := SavedPrivate;
    ctx.RecordInterface  := SavedRecord;
    ctx.DeclarePrivate   := SavedDeclare;
    ctx.InterfaceNames   := SavedNames;
  end;
end;

function XTree_Unit.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  SavedPrivate: string;
begin
  SavedPrivate := ctx.PrivateNamespace;
  try
    ctx.PrivateNamespace := PrivNS;
    if InterfaceBody <> nil then InterfaceBody.DelayedCompile(Dest, Flags);
    if ImplementationBody <> nil then ImplementationBody.DelayedCompile(Dest, Flags);
    if InitBody <> nil then InitBody.DelayedCompile(Dest, Flags);
    if FinalBody <> nil then FinalBody.DelayedCompile(Dest, Flags);
  finally
    ctx.PrivateNamespace := SavedPrivate;
  end;
  Result := NullResVar;
end;

function XTree_Unit.Copy(): XTree_Node;
  function C(L: XTree_ExprList): XTree_ExprList;
  begin
    if L = nil then Result := nil else Result := L.Copy() as XTree_ExprList;
  end;
begin
  Result := XTree_Unit.Create(UnitIdent, C(InterfaceBody), C(ImplementationBody),
                              C(InitBody), C(FinalBody), FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

constructor XTree_UnitFinalizer.Create(ABody: XTree_ExprList; AFlag: TXprVar; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Body    := ABody;
  Self.Flag    := AFlag;
  // the unit's namespaces and file, to compile the body as part of the unit
  Self.UnitCTX := ACTX.GetMiniContext();
  Self.UnitID  := ACTX.CurrentUnit;
  Self.Guarded := nil;
end;

function XTree_UnitFinalizer.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  ProgramCTX: TMiniContext;
begin
  ProgramCTX := ctx.GetMiniContext();
  ctx.SetMiniContext(UnitCTX);
  ctx.RunSection(skFinish, UnitID);
  try
    Guarded := XTree_If.Create([XTree_VarStub.Create(Flag, ctx, FDocPos)], [Body], nil, ctx, FDocPos);
    Guarded.Compile(NullResVar, Flags);
  finally
    ctx.CloseSection();
    ctx.SetMiniContext(ProgramCTX);
    ProgramCTX.Free();
  end;
  Result := NullResVar;
end;

constructor XTree_RunSection.Create(ASection: Int32; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Section := ASection;
end;

function XTree_RunSection.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  if Section >= 0 then
    Self.Emit(GetInstr(icSECTION, [Immediate(Section)]), ctx.CurrentDocPos());
  Result := NullResVar;
end;

function XTree_ImportUnit.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  // The compile step simply delegates the work to the compiler context.
  ctx.DelayedImportUnit(Self.UnitKey, FDocPos);
  Result := NullResVar;
end;




constructor XTree_TypeDecl.Create(AName:String; ATypeDef: XType; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Name:= AName;
  Self.TypeDef := ATypeDef;
end;

function XTree_TypeDecl.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var Before, Typ: XType;
begin
  // Generic type declaration - store as template, don't compile yet
  if Length(TypeParams) > 0 then
  begin
    ctx.SetGenericType(Self.Name, Self);
    ctx.NoteTemplate(Self);
    Self.GenericNS := ctx.CurrentNamespace;
    Self.GenericUnit := ctx.DeclaringUnit();
    Exit(NullResVar);
  end;

  if Self.TypeDef is XType_Record then
  begin
    // a record that refers to itself: the name is not declared yet
    Before := Self.TypeDef;
    ctx.TieType(Before, Self.Name, nil, Before);
    ctx.ResolveToFinalType(Self.TypeDef);
    ctx.TieType(Self.TypeDef, Self.Name, Before, Self.TypeDef);
  end else
    ctx.ResolveToFinalType(Self.TypeDef);
  Typ := Self.TypeDef;
  if Self.Distinct then
  begin
    if Typ.BaseType = xtUnknown then
      ctx.RaiseExceptionFmt('Unknown type `%s`', [Typ.Name], FDocPos);
    Typ := DistinctOf(Typ);
    if Typ <> nil then
    begin
      if Typ.BaseType in [xtRecord, xtArray, xtPointer] then Typ.Name := Self.Name;
    end
    // (there it is another name for the type)
    else if FSettings.PascalInts then
      Typ := Self.TypeDef
    else
      ctx.RaiseExceptionFmt('Cannot make a distinct type of `%s`: only of a number, a character, a string, a pointer, an array or a record', [Self.TypeDef.ToString()], FDocPos);
  end;
  ctx.AddType(Self.Name, Typ, True);
  Result := NullResVar;
end;

function XTree_TypeDecl.Copy(): XTree_Node;
var
  clone: XTree_TypeDecl;
begin
  clone := XTree_TypeDecl.Create(Self.Name, Self.TypeDef, FContext, FDocPos);
  clone.TypeParams      := Self.TypeParams;
  clone.TypeConstraints := Self.TypeConstraints;
  clone.Methods         := Self.Methods; // templates: specialization copies each
  clone.OwnTypes        := Self.OwnTypes;
  clone.Distinct        := Self.Distinct;
  clone.FSettings       := Self.FSettings;
  Result := clone;
end;

// ============================================================================
// Holding an identifier, it has no other purpose than to be used as a lookup
//
constructor XTree_Identifier.Create(AName:String; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Name     := AName;
end;

function XTree_Identifier.ToString(Offset:string=''): string;
begin
  Result := Offset + _YELLOW_+Self.Name+_WHITE_;
end;

function XTree_Identifier.ResType(): XType;
var
  foundVar: TXprVar;
  FieldNode: XTree_Node;
begin
  Assert(Self.Name <> '');
  if (Self.FResType = nil) then
  begin
    // always check with for ident first!
    if ctx.TryResolveWith(Self.Name, FDocPos, FieldNode) then
    begin
      try
        Self.FResType := FieldNode.ResType();
      finally
        FieldNode.Free;
      end;
      Exit(Self.FResType);
    end;

    foundVar := ctx.GetVar(Self.Name, NoDocPos);
    if foundVar <> NullResVar then
    begin
      Self.FResType := foundVar.VarType;
      if Self.FResType = nil then
        ctx.RaiseExceptionFmt('Variable `%s` has no defined type', [Self.Name], FDocPos);
    end
    else if ctx.GetType(Self.Name) <> nil then
    begin
      Self.FResType := ctx.GetType(Self.Name);
      // the name of a class is a value: x.ClassType = TFoo
      if Self.FResType is XType_Class then
        Self.FResType := ctx.ClassRefOf(Self.FResType);
    end
    else if GProbing > 0 then
      ctx.RaiseException(Format(eUndefinedIdentifier, [Self.Name]), FDocPos)
    else
      ctx.RaiseException(Format(eUndefinedIdentifier, [Self.Name]) + ctx.PrivateNote(Self.Name) + ctx.UnseenNote(Self.Name) + DidYouMean(Self.Name, ctx.VisibleNames()), FDocPos);
  end;
  Result := inherited;
end;


function HostRoutineValue(ctx: TCompilerContext; const V: TXprVar; DocPos: TDocPos): TXprVar; forward;
function AsValue(Node: XTree_Node): XTree_Node; forward;
procedure FitVariantLiteral(Node: XTree_Node; Target: XType); forward;

function XTree_Identifier.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  foundVar, localVar: TXprVar;
  FieldNode: XTree_Node;
  MemberVal: Int64;
begin
  if ctx.TryResolveWith(Self.Name, FDocPos, FieldNode) then
  begin
    try
      Result := FieldNode.Compile(Dest, Flags);
    finally
      FieldNode.Free;
    end;
    Exit;
  end;

  Result := NullResVar;

  // the class itself, as a value
  if (ctx.TryGetVar(Self.Name) = NullResVar) and (ctx.GetType(Self.Name) is XType_Class) then
  begin
    Result := Dest;
    if Result = NullResVar then Result := ctx.GetTempVar(ctx.ClassRefOf(ctx.GetType(Self.Name)));
    Self.Emit(GetInstr(icCLASSREF, [Result, Immediate(XType_Class(ctx.GetType(Self.Name)).ClassID)]), FDocPos);
    Exit;
  end;

  foundVar := ctx.GetVar(Self.Name, FDocPos);

  // a member of an enum, which is also declared as a constant by its own name:
  // the value itself, there is no need to read it from memory
  if foundVar.IsGlobal and foundVar.NonWriteable and (foundVar.VarType is XType_Enum) and
     XType_Enum(foundVar.VarType).MemberValue(Self.Name, MemberVal) then
  begin
    Result := ctx.RegConst(Constant(MemberVal, foundVar.VarType.BaseType));
    Result.VarType := foundVar.VarType;
    Exit;
  end;

  if (foundVar.MemPos = mpHeap) then
  begin
   // heap variables pass straight to the VM as mpHeap
   Result := foundVar;
   if (foundVar.VarType is XType_Method) and (foundVar.VarType.BaseType <> xtExternalMethod) and
      not XType_Method(foundVar.VarType).ClassMethod then
     Result := HostRoutineValue(ctx, foundVar, FDocPos);
  end
  else if (foundVar.IsGlobal and ctx.IsInsideFunction()) then
  begin
    if (foundVar.VarType.BaseType <> xtMethod) and not IsSystemName(Self.Name) then
    begin
      // XXX we are moving away from this.. bit by bit.
      // Note: JIT doesnt have global support at the moment, none-local path is
      // recomended still.
      Self.Hint('Global `'+Self.Name+'` used inside a function: declare it with `ref '+Self.Name+'` to state the intent');
    end;
    (*
    // create a local reference of global
    localVar :=  ctx.GetTempVar(foundVar.VarType);
    localVar.Reference := True;
    ctx.Variables.Data[ctx.Variables.High].Reference := True;
    // dont register it, force new load every time - this handles uses without explicit ref declaration
    Self.Emit(GetInstr(icLOAD_GLOBAL, [localVar, foundVar]), FDocPos);
    foundVar.MemPos := mpGlobal;
    Result := localVar;
    *)

    foundVar.MemPos := mpGlobal; // just set global
    Result := foundVar;
  end
  else
  begin
    // This means the variable was NOT captured by capture machanics
    if foundVar.NestingLevel <> 0 then
      ctx.RaiseExceptionFmt('This is bad, non-local var was not captured `%s`', [Name], FDocPos);

    // It's a simple local variable (NestingLevel = 0).
    // No special instruction is needed; just return the variable itself.
    Result := foundVar;
  end;

  if result = NullResVar then
    ctx.RaiseException('This is bad!');
end;

function XTree_Identifier.CompileLValue(Dest: TXprVar): TXprVar;
var
  FieldNode: XTree_Node;
begin
  // a field of a with subject (Pascal's implicit Self too) is written in
  // place: compiled as a value, a class field would be a copy
  if ctx.TryResolveWith(Self.Name, FDocPos, FieldNode) then
  begin
    try
      Result := FieldNode.CompileLValue(Dest);
    finally
      FieldNode.Free;
    end;
    if Result <> NullResVar then Exit;
  end;

  Result := Self.Compile(Dest,[]);
  Result.IsTemporary := False;
end;


// ============================================================================
// Variables that a lambda uses live in a box, a TClosureBox<T> on the heap.
// The routine reaches it through a reference, and so do the lambdas, which
// count the box: they share the variable, for as long as one of them is left.
//
function HasName(const Items: TStringArray; const Name: string): Boolean; forward;

procedure CompileAssign(Node, L, R: XTree_Node; Flags: TCompilerFlags = []);
begin
  with XTree_Assign.Create(op_Asgn, L, R, Node.ctx, Node.FDocPos) do
  try
    FSettings := ctx.CurrentSetting(Node.FSettings);
    Compile(NullResVar, Flags);
  finally
    Free();
  end;
end;

// one box class per type; types live as long as the context
function ClosureBoxType(ctx: TCompilerContext; T: XType; DocPos: TDocPos): XType;
var i, CURRENT_SCOPE: Int32;
begin
  CURRENT_SCOPE := ctx.Scope;
  if not ctx.IsInsideFunction(CURRENT_SCOPE) then
    ctx.SyncStackPosMax(GLOBAL_SCOPE, CURRENT_SCOPE);
  ctx.Scope := GLOBAL_SCOPE;
  Inc(ctx.DetachedCompile);
  try
    Result := ctx.SpecializeType('TClosureBox', '!ClosureBox' + T.Hash(), [T], DocPos);
  finally
    Dec(ctx.DetachedCompile);
  end;
  ctx.Scope := CURRENT_SCOPE;
  if not ctx.IsInsideFunction(CURRENT_SCOPE) then
    for i := 1 to CURRENT_SCOPE do
      ctx.SyncStackPosMax(i, GLOBAL_SCOPE);
end;

// Box := new TClosureBox<T>(); the variable refers to its Item
procedure EmitNewBox(Node: XTree_Node; Box, Variable: TXprVar);
begin
  Variable.Reference := False;
  Variable.Boxed     := False;
  Variable.VarType   := Node.ctx.GetType(xtPointer);
  CompileAssign(Node, XTree_VarStub.Create(Box, Node.ctx, Node.FDocPos),
                XTree_ClassCreate.Create(Box.VarType, [], Node.ctx, Node.FDocPos));
  CompileAssign(Node, XTree_VarStub.Create(Variable, Node.ctx, Node.FDocPos),
                XTree_UnaryOp.Create(op_Addr,
                  XTree_Field.Create(XTree_VarStub.Create(Box, Node.ctx, Node.FDocPos),
                                     XTree_Identifier.Create('Item', Node.ctx, Node.FDocPos), Node.ctx, Node.FDocPos),
                  Node.ctx, Node.FDocPos));
end;

// Declares a variable, in a box if a lambda uses one of that name. Returns its
// index in ctx.Variables.
function DeclareVar(Node: XTree_Node; const Name: string; T: XType; DocPos: TDocPos): Int32;
var
  ctx: TCompilerContext;
  BoxIdx: Int32;
begin
  ctx := Node.ctx;
  // a global of the program itself is always there
  if (not HasName(ctx.LambdaNames, XprCase(Name))) or
     ((not ctx.IsInsideFunction()) and (ctx.NameScopeDepth = 0)) or
     (ctx.GetType('!ClosureOwner') = nil) then
  begin
    ctx.RegVar(Name, T, DocPos, Result);
    Exit;
  end;

  ctx.RegVar('!box_' + Name, ClosureBoxType(ctx, T, DocPos), DocPos, BoxIdx);
  ctx.RegVar(Name, ctx.GetType(xtPointer), DocPos, Result);
  EmitNewBox(Node, ctx.Variables.Data[BoxIdx], ctx.Variables.Data[Result]);
  ctx.Variables.Data[Result].Reference := True;
  ctx.Variables.Data[Result].Boxed     := True;
  ctx.Variables.Data[Result].VarType   := T;
end;

// The counter of a loop: each round has its own, which starts at the value
// the round before left
procedure RenewBox(Node: XTree_Node; const Name: string; Flags: TCompilerFlags);
var
  V: TXprVar;
  ctx: TCompilerContext;
  Keep: XTree_VarDecl;
  hwm: Int32;
begin
  ctx := Node.ctx;
  V := ctx.TryGetVar(Name);
  if not V.Boxed then Exit;
  hwm := ctx.TempHighWater();
  ctx.PushNameScope();
  try
    Keep := XTree_VarDecl.Create('!keep_' + Name, XTree_VarStub.Create(V, ctx, Node.FDocPos), V.VarType, False, ctx, Node.FDocPos);
    try
      Keep.Compile(NullResVar, Flags);
    finally
      Keep.Free();
    end;
    EmitNewBox(Node, ctx.GetVar('!box_' + Name, Node.FDocPos), V);
    CompileAssign(Node, XTree_VarStub.Create(V, ctx, Node.FDocPos), XTree_Identifier.Create('!keep_' + Name, ctx, Node.FDocPos), Flags);
    if not (cfNoCollect in Flags) then
    begin
      ctx.EmitFinalizeVar(ctx.GetVar('!keep_' + Name, Node.FDocPos), True);
      ctx.EmitAbandonedTempCleanup(hwm); // every pass makes its own
    end;
  finally
    ctx.PopNameScope();
  end;
end;

constructor XTree_NonLocalDecl.Create(AVariables: XIdentNodeList; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Variables := AVariables;
end;

function XTree_NonLocalDecl.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  foundVar, localVar: TXprVar;
  i: Int32;
begin
  Result := NullResVar;
  for i:=0 to Self.Variables.High() do
  begin
    Result := NullResVar;
    foundVar := ctx.GetVar(Self.Variables.Data[i].Name, FDocPos, True);

    if (foundVar.IsGlobal and ctx.IsInsideFunction()) then
    begin
      // create a local reference of global
      localVar := TXprVar.Create(foundVar.VarType);
      localVar.Reference := True; // this should be enough
      ctx.RegVar(Self.Variables.Data[i].Name, localVar, FDocPos);
      foundVar.MemPos := mpGlobal;
      Self.Emit(GetInstr(icLOAD_GLOBAL, [localVar, foundVar]), FDocPos);
    end else if foundVar <> NullResVar then
      ctx.RaiseException('Cannot load local var as nonlocal!', FDocPos)
    else
      ctx.RaiseException(eUndefinedIdentifier, FDocPos);
  end;
end;

function XTree_NonLocalDecl.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := inherited;
end;

// ============================================================================
// Variable declaration
//
constructor XTree_VarDecl.Create(AVariables: XIdentNodeList; AExpr: XTree_Node; AType: XType; Constant:Boolean; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Variables := AVariables;
  Self.VarType   := AType;     // this is resolved in parsing. It's too early though!
  Self.Expr      := AExpr;
  Self.IsConst   := Constant;
end;

constructor XTree_VarDecl.Create(AVariable: string; AExpr: XTree_Node; AType: XType; Constant:Boolean; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Variables.Init([]);
  Self.Variables.Add(XTree_Identifier.Create(AVariable, FContext, FDocPos));

  Self.VarType   := AType;
  Self.Expr      := AExpr;
  Self.IsConst   := Constant;
end;

function XTree_VarDecl.ToString(Offset:string=''): string;
var i:Int32;
begin
  Result := Offset + _AQUA_+'VarDecl'+_WHITE_+'(';
  for i:=0 to Self.Variables.High do
  begin
    Result += Self.Variables.Data[i].ToString();
    if i <> Self.Variables.High then Result += ', ';
  end;

  if VarType <> nil then
    Result += ': '+ Self.VarType.ToString()
  else
    Result += ': <expr>'; // might not be resolved yet

  if(Expr <> nil) then Result += _GRAY_ + ' <- '+ _WHITE_ + Self.Expr.ToString();
  Result += ')';
end;

function XTree_VarDecl.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;

  function FirstItemType(): XType;
  begin
    try
      if (Self.Expr is XTree_InitializerList) and (Length(XTree_InitializerList(Self.Expr).Items) > 0) then
        Result := XTree_InitializerList(Self.Expr).Items[0].ResType()
      else if (Self.Expr is XTree_RangeList) and (Length(XTree_RangeList(Self.Expr).Lo) > 0) then
        Result := XTree_RangeList(Self.Expr).Lo[0].ResType()
      else
        Result := nil;
    except
      Result := nil;
    end;
  end;

var
  i, varidx: Int32;
  tmpRes: TXprVar;
  CreatedIndices: array of Int32;
  stub: XTree_VarStub;
  nek: ENativeErrorKind;
  Hidden, Known: Boolean;
  Value: Int64;
begin
  if (VarType <> nil) and ((Self.VarType.BaseType = xtUnknown) or (IsTypeOf)) then
  begin
    if VarType.TypeOfExpr <> nil then
    begin
      Self.VarType := XTree_Node(VarType.TypeOfExpr).ResType();
    end
    else
      Self.VarType := ctx.GetType(Self.VarType.Name, Self.FDocPos);
  end;

  // Pascal const S = [a, b] of members of another unit's enum: a set of it
  if (Self.VarType = nil) and Self.IsConst and FSettings.PascalInts and
     (FirstItemType() is XType_Enum) then
    Self.VarType := ctx.NewSetType(FirstItemType(), 0, 0, FDocPos);

  // immediate resolve!
  if Self.VarType <> nil then
    ctx.ResolveToFinalType(Self.VarType);

  if Self.HostName <> '' then
  begin
    for i := 0 to Self.Variables.High do
      ctx.AddExternalVar(ctx.HostNative(Self.HostName, FDocPos), Self.Variables.Data[i].Name, Self.VarType);
    Exit(NullResVar);
  end;

  // a huge one would overflow the stack
  if (Self.VarType is XType_StaticArray) and (Self.VarType.Size() > MAX_STATIC_VAR_SIZE) then
    ctx.RaiseExceptionFmt('Static array `%s` is too large (%d bytes, limit %d); use a dynamic array',
      [Self.VarType.ToString(), Self.VarType.Size(), MAX_STATIC_VAR_SIZE], FDocPos);

  if VarType = nil then
  begin
    if Self.Expr = nil then
      ctx.RaiseException('Variable declaration requires an explicit type or an initial assignment', FDocPos);

    Self.VarType := Self.Expr.ResType();
    if Self.VarType = nil then
      ctx.RaiseExceptionFmt('Could not infer type for variable `%s`', [Self.Variables.Data[0].Name], FDocPos);

    // Pascal's var P := @Cmp, of a routine with a calling convention: a native
    // pointer, as FPC's @Cmp is (Express writes addr(Cmp) for that)
    if FSettings.PascalInts and (ctx.NativePointerType(Self.VarType) <> nil) then
      Self.VarType := ctx.NativePointerType(Self.VarType);
  end;

  // Track the exact variable indices we allocate
  CreatedIndices := nil;
  SetLength(CreatedIndices, Self.Variables.Size);

  // the value of an ordinal constant, for array bounds and the like
  Known := Self.IsConst and (Self.VarType.BaseType in XprOrdinalTypes) and TryConstOrdinal(ctx, Self.Expr, Value);
  // and the address in a pointer, for a cast of it to a class
  if Self.IsConst and (Self.VarType.BaseType = xtPointer) and not (Self.VarType is XType_ClassRef) then
    Known := TryConstPointer(ctx, Self.Expr, Value);
  if Known and (Self.VarType.BaseType <> xtPointer) then
    Value := WrapToType(Value, Self.VarType.BaseType);

  for i:=0 to Self.Variables.High do
  begin
    Self.Variables.Data[i].FResType := self.VarType;
    varidx := DeclareVar(Self, Self.Variables.Data[i].Name, self.VarType, Self.FDocPos);
    CreatedIndices[i] := varidx;
    InitStaticSlot(Self, ctx.Variables.Data[varidx]);
  end;

  if Self.Expr <> nil then
  begin
    for i:=0 to Self.Variables.High do
    begin
      varidx := CreatedIndices[i];

      // `var x := x + 1` where another x is in sight: that one is meant. A
      // function's own name stays in sight in its body.
      Hidden := not ((Self.Expr is XTree_ClosureFunction) or (Self.Expr is XTree_Function));
      if Hidden then
      begin
        ctx.SetVarSight(Self.Variables.Data[i].Name, varidx, False);
        if ctx.TryGetVar(Self.Variables.Data[i].Name) = NullResVar then
        begin
          ctx.SetVarSight(Self.Variables.Data[i].Name, varidx, True);
          Hidden := False;
        end;
      end;

      // Use VarStub so we write directly to the exact memory slot we just allocated,
      // completely bypassing identifier name lookup to prevent overload cross-talk.
      stub := XTree_VarStub.Create(ctx.Variables.Data[varidx], ctx, Self.FDocPos);
      with XTree_Assign.Create(op_Asgn, stub, Self.Expr, ctx, Self.Expr.FDocPos) do
      try
        FSettings := ctx.CurrentSetting(Self.FSettings);
        Compile(NullResVar, Flags);

        // Magic variables: the templates runtime errors are raised from
        for nek := Low(ENativeErrorKind) to High(ENativeErrorKind) do
          if Self.Variables.Data[i].Name = NATIVE_ERROR_TEMPLATES[nek] then
            Self.Emit(GetInstr(icSET_ERRHANDLER, [ctx.Variables.Data[varidx], Immediate(Ord(nek))]), FDocPos);
      finally
        if Hidden then ctx.SetVarSight(Self.Variables.Data[i].Name, varidx, True);
        stub.Free();
        Free();
      end;
    end;
  end else
  begin
    {fill with 0}
    for i:=0 to Self.Variables.High do
    begin
      tmpRes := ctx.Variables.Data[CreatedIndices[i]];
      if tmpRes.Boxed then Continue; // a new object is zeroed
      Self.Emit(GetInstr(icFILL, [TmpRes, Immediate(TmpRes.VarType.Size()), Immediate(0)]), FDocPos);
    end;
  end;

  for i:=0 to High(CreatedIndices) do
  begin
    ctx.Variables.Data[CreatedIndices[i]].NonWriteable := Self.IsConst;
    ctx.Variables.Data[CreatedIndices[i]].KnownValue   := Known;
    if Known then
      ctx.Variables.Data[CreatedIndices[i]].ConstValue := Value;
  end;

  Result := NullResVar;
end;

function XTree_VarDecl.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName());{$ENDIF}
  if Self.Expr <> nil then
    Self.Expr.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

(*
  special case of vardecl
*)
constructor XTree_DestructureDecl.Create(APattern: XTree_Destructure; AExpression: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Pattern := APattern;
  Self.Expression := AExpression;
end;

function XTree_DestructureDecl.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i: Integer;
  SourceType: XType;
  RecType: XType_Record;
  TargetIdent: XTree_Identifier;
begin
  if not (Expression is XTree_InitializerList) then
  begin
    SourceType := Expression.ResType();
    if not (SourceType is XType_Record) then
      ctx.RaiseException('The right-hand side of a destructuring declaration must be a record type.', Expression.FDocPos);

    RecType := SourceType as XType_Record;
    if RecType.FieldNames.Size <> Length(Pattern.Targets) then
      ctx.RaiseExceptionFmt('The number of variables to declare (%d) does not match the number of fields in the source record (%d).',
        [Length(Pattern.Targets), RecType.FieldNames.Size], Pattern.FDocPos);

    // Declare each new variable as per the record field types.
    for i := 0 to High(Pattern.Targets) do
    begin
      TargetIdent := Pattern.Targets[i] as XTree_Identifier;
      DeclareVar(Self, TargetIdent.Name, RecType.FieldTypes.Data[i], TargetIdent.FDocPos);
    end;
  end else
  begin
    // Handle initializer lists on right hand side.
    // >> var (a,b) := [100,100];
    //
    // Declare each new variable as per the record field types.
    if Length(XTree_InitializerList(Expression).Items) <> Length(Pattern.Targets) then
          ctx.RaiseExceptionFmt('The number of variables to declare (%d) does not match the number of fields in the list (%d).',
            [Length(Pattern.Targets), Length(XTree_InitializerList(Expression).Items)], Pattern.FDocPos);

    for i := 0 to High(Pattern.Targets) do
    begin
      TargetIdent := Pattern.Targets[i] as XTree_Identifier;
      DeclareVar(Self, TargetIdent.Name, XTree_InitializerList(Expression).Items[i].ResType(), TargetIdent.FDocPos);
    end;
  end;

  // Let assign handle it as per usual
  with XTree_Assign.Create(op_Asgn, Pattern, Expression, ctx, FDocPos) do
  try
    FSettings := ctx.CurrentSetting(Self.FSettings);
    Compile(NullResVar, Flags);
  finally
    Free;
  end;

  Result := NullResVar;
end;

function XTree_DestructureDecl.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Expression.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;


// ============================================================================
// x := [1,2,3,4,5,6]
//
//
constructor XTree_InitializerList.Create(AItems: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Items := AItems;
end;

function XTree_InitializerList.ToString(offset: string): string;
var
  i: Integer;
begin
  Result := offset + _AQUA_ + 'InitializerList' + _WHITE_ + '[';
  for i := 0 to High(Items) do
  begin
    Result += Items[i].ToString('');
    if i < High(Items) then
      Result += ', ';
  end;
  Result += ']';
end;

function XTree_InitializerList.ResType(): XType;
var
  i: Integer;
  ItemType, CommonItemType: XType;
  RecHint: XType_Record;
begin
  // a list where a set is expected is that set
  if FResTypeHint is XType_Set then Exit(FResTypeHint);
  // a list where a static array is expected fills that array
  if FResTypeHint is XType_StaticArray then Exit(FResTypeHint);
  if TypedAs <> nil then Exit(TypedAs);

  // Contextual typing: a list next to a record (r = [1, 2], arr + [1, 2] for an
  // array of records) is that record, when the field count matches.
  if (FResTypeHint <> nil) and (Length(Items) > 0) then
  begin
    RecHint := nil;
    if FResTypeHint is XType_Record then
      RecHint := XType_Record(FResTypeHint)
    else if (FResTypeHint is XType_Array) and (XType_Array(FResTypeHint).ItemType is XType_Record) and
            not (Items[0] is XTree_InitializerList) and (Items[0].ResType() <> nil) and
            not (Items[0].ResType().BaseType in [xtRecord, xtArray]) then
      RecHint := XType_Record(XType_Array(FResTypeHint).ItemType);
    if (RecHint <> nil) and ((RecHint.FieldNames.Size = Length(Items)) or (Names <> nil)) then
      Exit(RecHint);
  end;

  // This method is now ONLY for INFERENCE MODE.
  // It should only be called when the list is a standalone expression.
  if FResType <> nil then Exit(FResType);

  if Length(Items) = 0 then
    ctx.RaiseException('Cannot infer type of an empty initializer list "[]".', FDocPos);

  CommonItemType := Items[0].ResType();
  for i := 1 to High(Items) do
  begin
    ItemType := Items[i].ResType();
    ItemType := CommonInferredType(ctx, CommonItemType, ItemType);
    if ItemType = nil then
      ctx.RaiseExceptionFmt('Incompatible types in initializer list: Cannot find a common type between `%s` and `%s`.',
        [CommonItemType.ToString(), Items[i].ResType().ToString()], FDocPos);
    CommonItemType := ItemType;
  end;

  FResType := XType_Array.Create(CommonItemType);
  ctx.AddManagedType(FResType);
  Result := FResType;
end;

function XTree_InitializerList.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  ItemCount,i,j: Int32;
  Item: XTree_Node;
  ItemResult, TargetVar: TXprVar;
  TargetType: XType;
  ArrayType: XType_Array;
  RecType: XType_Record;
  SetLenCall: XTree_Invoke;
  IndexNode: XTree_Index;
  AssignNode: XTree_Assign;
  TargetStub: XTree_VarStub;
  FieldNode: XTree_Field;

  function ZeroFor(T: XType): XTree_Node;
  begin
    case T.BaseType of
      xtSingle, xtDouble: Result := XTree_Float.Create('0.0', ctx, FDocPos);
      xtPointer, xtArray, xtAnsiString, xtUnicodeString, xtMethod, xtExternalMethod, xtClass:
        Result := XTree_Pointer.Create('nil', ctx, FDocPos);
      xtRecord:
        begin
          Result := XTree_InitializerList.Create([], ctx, FDocPos);
          XTree_InitializerList(Result).MayBeShort := True;
        end;
    else
      Result := XTree_Int.Create('0', ctx, FDocPos);
      if T is XType_Enum then
        Result := XTree_TypeCast.Create(T, Result, ctx, FDocPos);
    end;
  end;

begin
  ItemCount := Length(Self.Items);

  // a list in a set context builds the set
  if ((Dest <> NullResVar) and (Dest.VarType is XType_Set)) or
     ((Dest = NullResVar) and (Self.ResType() is XType_Set)) then
  begin
    with XTree_RangeList.Create(Self.Items, nil, ctx, FDocPos) do
    try
      FSettings := Self.FSettings;
      SetResTypeHint(Self.ResType());
      Result := Compile(Dest, Flags);
    finally
      Lo := nil;
      Free;
    end;
    Exit;
  end;

  // Check if a destination was provided
  if Dest <> NullResVar then
  begin
    // assignment "x := [1, 2]"
    // The type is determined by the LHS.
    TargetVar := Dest;
    TargetType := Dest.VarType;
  end
  else
  begin
    // inference "[1, 2]"
    // The type must be inferred from the list's content. This call will also cache the type.
    TargetType := Self.ResType();
    if TargetType = nil then Exit(NullResVar); // ResType already raised an error.

    // Create a temporary variable to hold the newly created array.
    TargetVar := ctx.GetTempVar(TargetType);
  end;

  TargetStub := XTree_VarStub.Create(TargetVar, ctx, FDocPos);
  try
    // zero fill
    if (Dest = NullResVar) and TargetType.IsManagedType(ctx) then
      Self.Emit(GetInstr(icFILL, [TargetVar, Immediate(TargetType.Size()), Immediate(0)]), FDocPos);

    // Element stores must refcount even when the target is a temporary
    // (XTree_Assign passes one as Dest). Index LValues inherit IsTemporary
    // from the array, and a temporary LValue skips ManagedAssign.
    if TargetType.IsManagedType(ctx) then
      TargetStub.VarDecl.IsTemporary := False;

    // array[N] of T := [a, b, ..]: every item, or none (all zero)
    if TargetType is XType_StaticArray then
    begin
      if (ItemCount <> 0) and (ItemCount <> XType_StaticArray(TargetType).Count) then
        ctx.RaiseExceptionFmt('Incorrect number of initializers for `%s`: expected %d, got %d.',
          [TargetType.ToString(), XType_StaticArray(TargetType).Count, ItemCount], FDocPos);
      if ItemCount = 0 then
        EmitStaticZero(Self, TargetVar);
      for j := 0 to ItemCount - 1 do
      begin
        IndexNode := XTree_Index.Create(TargetStub,
          XTree_Int.Create(IntToStr(XType_StaticArray(TargetType).Lo + j), ctx, FDocPos), ctx, FDocPos);
        IndexNode.FSettings := Self.FSettings;
        ItemResult := IndexNode.CompileLValue(NullResVar);
        Items[j].SetResTypeHint(XType_StaticArray(TargetType).ItemType);
        AssignNode := XTree_Assign.Create(op_Asgn, XTree_VarStub.Create(ItemResult, ctx, FDocPos), Items[j], ctx, FDocPos);
        try
          AssignNode.FSettings := Self.FSettings;
          AssignNode.Compile(NullResVar, Flags);
        finally
          AssignNode.Free;
        end;
      end;
      Exit(TargetVar);
    end;

    case TargetType.BaseType of
      xtArray, xtAnsiString, xtUnicodeString:
      begin
        ArrayType := TargetType as XType_Array;

        // Call SetLen.
        SetLenCall := XTree_Invoke.Create(
          XTree_Identifier.Create(SYSTEM_NS + 'SetLen', ctx, FDocPos),
          [XTree_Int.Create(IntToStr(ItemCount), ctx, FDocPos)], // The arguments
          ctx, FDocPos
        );
        SetLenCall.SelfExpr := TargetStub;

        try
          SetLenCall.Compile(NullResVar, Flags);
        finally
          SetLenCall.Free;
        end;

        // itemwise assignment, this can be optimized a bit
        for j := 0 to ItemCount - 1 do
        begin
          // array of const: a TVarRec of each item, of its text when there is
          // none for a value of its type
          if ArrayType.TakesAny() then Items[j] := AsValue(Items[j]);
          if ArrayType.TakesAny() and (Items[j].ResType() <> nil) and
             not Items[j].ResType().Equals(ArrayType.ItemType) then
          begin
            // a number that fits is an Integer, as in Pascal
            if (Items[j] is XTree_UnaryOp) and (XTree_UnaryOp(Items[j]).OP = op_Sub) and (XTree_UnaryOp(Items[j]).Left is XTree_Int) then
              Items[j] := XTree_Int.Create('-' + XTree_Int(XTree_UnaryOp(Items[j]).Left).StrValue, ctx, FDocPos);
            if (Items[j] is XTree_Int) and (Items[j].ResType().BaseType = xtInt64) then
              XTree_Int(Items[j]).SetExpectedType(xtInt32);
            if ctx.ResolveMethod('__VarRec', [Items[j].ResType()], nil, nil, [], FDocPos) = NullResVar then
            begin
              SetLenCall := XTree_Invoke.Create(XTree_Identifier.Create('ToStr', ctx, FDocPos), [], ctx, FDocPos);
              SetLenCall.SelfExpr := Items[j];
              SetLenCall.FSettings := Self.FSettings;
              Items[j] := SetLenCall;
            end;
            Items[j] := XTree_Invoke.Create(XTree_Identifier.Create('__VarRec', ctx, FDocPos), [Items[j]], ctx, FDocPos);
            Items[j].FSettings := Self.FSettings;
          end;
          // A nested list takes the element type: [[1, 2], [3, 4]] into an array of records
          if (Items[j] is XTree_InitializerList) and (ArrayType.ItemType <> nil) and
             (ArrayType.ItemType.BaseType in [xtRecord, xtArray]) then
          begin
            ItemResult := ctx.GetTempVar(ArrayType.ItemType);
            if ArrayType.ItemType.IsManagedType(ctx) then
              Self.Emit(GetInstr(icFILL, [ItemResult, Immediate(ArrayType.ItemType.Size()), Immediate(0)]), FDocPos);
            ItemResult := Items[j].Compile(ItemResult, Flags);
          end else
            ItemResult := Items[j].Compile(NullResVar, Flags);
          if (ArrayType.ItemType is XType_WideBool) or (ArrayType.ItemType is XType_ShortString) or
             (ItemResult.VarType is XType_WideBool) or (ItemResult.VarType is XType_ShortString) then
          begin
            // (converted where it is stored)
            ItemResult := ItemResult.IfRefDeref(ctx);
          end else
          ItemResult := ctx.EmitUpcastIfNeeded(ItemResult.IfRefDeref(ctx), ArrayType.ItemType, False);

          if not ItemResult.VarType.IsManagedType(ctx) then
            ItemResult.IsTemporary := True;

          IndexNode := XTree_Index.Create(TargetStub, XTree_Int.Create(IntToStr(j), ctx, FDocPos), ctx, FDocPos);
          AssignNode := XTree_Assign.Create(op_Asgn, IndexNode, XTree_VarStub.Create(ItemResult, ctx, FDocPos), ctx, FDocPos);
          try
            AssignNode.Compile(NullResVar, Flags);
          finally
            AssignNode.Free;
          end;
        end;
      end;

      xtRecord:
      begin
        RecType := TargetType as XType_Record;
        // by name: the other fields first, as those of a variant part overlap
        if Names <> nil then
        begin
          for j := 0 to RecType.FieldNames.High do
          begin
            Item := nil;
            for i := 0 to High(Names) do
              if XprCase(Names[i]) = XprCase(RecType.FieldNames.Data[j]) then Item := Items[i];
            if (Item <> nil) or (RecType.FieldTypes.Data[j].BaseType = xtRecord) or
               (RecType.FieldTypes.Data[j] is XType_StaticArray) then Continue;
            AssignNode := XTree_Assign.Create(op_Asgn,
              XTree_Field.Create(TargetStub, XTree_Identifier.Create(RecType.FieldNames.Data[j], ctx, FDocPos), ctx, FDocPos),
              ZeroFor(RecType.FieldTypes.Data[j]), ctx, FDocPos);
            AssignNode.Compile(NullResVar, Flags);
          end;
          for i := 0 to High(Names) do
          begin
            Item := XTree_Field.Create(TargetStub, XTree_Identifier.Create(Names[i], ctx, FDocPos), ctx, FDocPos);
            if Item.ResType() = nil then
              ctx.RaiseExceptionFmt('Record `%s` has no field `%s`', [RecType.Name, Names[i]], FDocPos);
            AssignNode := XTree_Assign.Create(op_Asgn, Item, Items[i], ctx, FDocPos);
            AssignNode.Compile(NullResVar, Flags);
          end;
          Result := TargetVar;
          Exit;
        end;

        if (ItemCount <> RecType.FieldNames.Size) and not (MayBeShort and (ItemCount < RecType.FieldNames.Size)) then
          ctx.RaiseExceptionFmt('Incorrect number of initializers for record `%s`: expected %d, got %d.', [RecType.Name, RecType.FieldNames.Size, ItemCount], FDocPos);

        for j := 0 to RecType.FieldNames.High do
        begin
          FieldNode := XTree_Field.Create(TargetStub, XTree_Identifier.Create(RecType.FieldNames.Data[j], ctx, FDocPos), ctx, FDocPos);
          ItemResult := FieldNode.Compile(NullResVar, Flags);

          if not ItemResult.VarType.IsManagedType(ctx) then
             ItemResult.IsTemporary := True;

          if j < ItemCount then
            Item := Items[j]
          else
            Item := ZeroFor(ItemResult.VarType);
          AssignNode := XTree_Assign.Create(op_Asgn, XTree_VarStub.Create(ItemResult, ctx, FDocPos), Item, ctx, FDocPos);
          try
            AssignNode.Compile(NullResVar, Flags);
          finally
            AssignNode.Free;
          end;
        end;
      end;

    else
      ctx.RaiseExceptionFmt('Type `%s` cannot be initialized with an initializer list.', [TargetType.ToString()], FDocPos);
    end;
  finally
    TargetStub.Free;
  end;

  Result := TargetVar;
end;

function XTree_InitializerList.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i: Integer;
begin
  // An initializer list itself has no delayed logic, but its item expressions might.
  for i := 0 to High(Items) do
    if Items[i] <> nil then
      Items[i].DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_InitializerList.CompileLValue(Dest: TXprVar): TXprVar;
begin
  Result := Self.Compile(Dest, []);
end;

// ============================================================================
// (a,b,c) := <record>
//
constructor XTree_Destructure.Create(ATargets: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Targets := ATargets;
end;

function XTree_Destructure.ToString(offset: string): string;
var
  i: Integer;
begin
  Result := offset + _AQUA_ + 'Destructure' + _WHITE_ + '(';
  for i := 0 to High(Self.Targets) do
  begin
    Result += Self.Targets[i].ToString('');
    if i < High(Self.Targets) then
      Result += ', ';
  end;
  Result += ')';
end;

function XTree_Destructure.ResType(): XType;
begin
  ctx.RaiseException('A destructuring pattern (a, b) cannot be used as a value.', FDocPos);
  Result := nil;
end;

function XTree_Destructure.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := NullResVar;
end;

function XTree_Destructure.CompileLValue(Dest: TXprVar): TXprVar;
begin
  result := inherited;
end;


// ============================================================================
// Type casting
// > Double(myInt)
//
constructor XTree_TypeCast.Create(ATargetType: XType; AExpr: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.TargetType := ATargetType;
  Self.Expression := AExpr;
end;

// 'a' where a set of chars wants an element: the char, not a string (Express)
function SafeResType(Node: XTree_Node): XType; forward;
function TryResType(Node: XTree_Node): XType; forward;
function PropertyField(ctx: TCompilerContext; Node: XTree_Node): XTree_Node; forward;

// Pascal: an array of characters is also a text (a String), and a PChar
function IsCharArray(Node: XTree_Node): Boolean;
var T: XType;
begin
  Result := False;
  if (Node = nil) or (Node is XTree_InitializerList) or (Node is XTree_Const) then Exit;
  T := SafeResType(Node);
  if T is XType_ShortString then Exit(True);
  if not Node.FSettings.PascalInts then Exit;
  Result := (T is XType_StaticArray) and (XType_StaticArray(T).ItemType <> nil) and
            (XType_StaticArray(T).ItemType.BaseType = xtAnsiChar);
end;

function IsPCharNode(Node: XTree_Node): Boolean;
var T: XType;
begin
  T := SafeResType(Node);
  Result := Node.FSettings.PascalInts and (T is XType_Pointer) and not (T is XType_Array) and
            (T.BaseType = xtPointer) and (XType_Pointer(T).ItemType <> nil) and
            (XType_Pointer(T).ItemType.BaseType = xtAnsiChar);
end;

// @x in Pascal, of a variable
function IsPlainAddress(Node: XTree_Node): Boolean;
var T: XType;
begin
  Result := False;
  if not (Node is XTree_UnaryOp) or (XTree_UnaryOp(Node).OP <> op_Addr) or not Node.FSettings.PascalInts then Exit;
  T := SafeResType(Node);
  Result := (T is XType_Pointer) and (T.BaseType = xtPointer) and (XType_Pointer(T).ItemType <> nil);
end;

function CharArrayAsPChar(Node: XTree_Node): XTree_Node;
var ctx: TCompilerContext;
begin
  ctx := Node.FContext;
  Result := XTree_UnaryOp.Create(op_Addr, Node, ctx, Node.FDocPos);
  Result.FSettings := Node.FSettings;
  Result := XTree_TypeCast.Create(ctx.GetType('PChar'), Result, ctx, Node.FDocPos);
  Result.FSettings := Node.FSettings;
end;

// A routine of system/pascal.xpr for short strings: Place's address and the
// characters it has room for, then Args
function ShortStringCall(const Name: string; Place: XTree_Node; const Args: array of XTree_Node): XTree_Node;
var
  ctx: TCompilerContext;
  All: XNodeArray;
  i: Int32;
begin
  ctx := Place.FContext;
  Result := XTree_UnaryOp.Create(op_Addr, Place, ctx, Place.FDocPos);
  Result.FSettings := Place.FSettings;
  Result := XTree_TypeCast.Create(ctx.GetType(xtPointer), Result, ctx, Place.FDocPos);
  Result.FSettings := Place.FSettings;
  All := [Result, XTree_Int.Create(IntToStr(XType_ShortString(Place.ResType()).Hi), ctx, Place.FDocPos)];
  for i := 0 to High(Args) do All += [Args[i]];
  Result := XTree_Invoke.Create(XTree_Identifier.Create(Name, ctx, Place.FDocPos), All, ctx, Place.FDocPos);
  Result.FSettings := Place.FSettings;
end;

function CharArrayAsText(Node: XTree_Node): XTree_Node;
var ctx: TCompilerContext;
begin
  ctx := Node.FContext;
  if Node.ResType() is XType_ShortString then
  begin
    Result := ShortStringCall('__shorttext', Node, []);
    Exit;
  end;
  Result := XTree_Invoke.Create(XTree_Identifier.Create('__charstext', ctx, Node.FDocPos),
    [CharArrayAsPChar(Node), XTree_Int.Create(IntToStr(XType_StaticArray(Node.ResType()).Count), ctx, Node.FDocPos)],
    ctx, Node.FDocPos);
  Result.FSettings := Node.FSettings;
end;

// What a variable of Pascal's sized booleans and short strings is as a value: a
// Bool, a String. Any other node is itself.
function AsValue(Node: XTree_Node): XTree_Node;
var
  T: XType;
  ctx: TCompilerContext;
begin
  Result := Node;
  if (Node = nil) or (Node is XTree_Const) or (Node is XTree_InitializerList) then Exit;
  T := TryResType(Node);
  if T is XType_ShortString then Exit(CharArrayAsText(Node));
  if not (T is XType_WideBool) then Exit;
  ctx := Node.FContext;
  Result := XTree_TypeCast.Create(ctx.GetType(T.BaseType), Node, ctx, Node.FDocPos);
  Result.FSettings := Node.FSettings;
  Result := XTree_BinaryOp.Create(op_NEQ, Result, XTree_Int.Create('0', ctx, Node.FDocPos), ctx, Node.FDocPos);
  Result.FSettings := Node.FSettings;
end;

// Express: 'a' where a character is expected
function OneCharText(Node: XTree_Node): Boolean;
begin
  Result := (Node is XTree_String) and (Length(XTree_String(Node).StrValue) = 1);
end;

// 'abc' as the items of an array of Count characters
function TextAsChars(Node: XTree_Node; Count: SizeInt): XTree_Node;
var
  i: SizeInt;
  Text: string;
  Items: XNodeArray;
begin
  if Node is XTree_Char then Text := XTree_Char(Node).StrValue
  else Text := XTree_String(Node).StrValue;
  if Length(Text) > Count then
    Node.FContext.RaiseExceptionFmt('The text has %d characters, the array holds %d', [Length(Text), Count], Node.FDocPos);
  SetLength(Items, Count);
  for i := 0 to Count - 1 do
    if i < Length(Text) then
      Items[i] := XTree_Char.Create(Text[i + 1], Node.FContext, Node.FDocPos)
    else
      Items[i] := XTree_Char.Create(#0, Node.FContext, Node.FDocPos);
  Result := XTree_InitializerList.Create(Items, Node.FContext, Node.FDocPos);
end;

function AsSetElem(Node: XTree_Node; SetT: XType): XTree_Node;
begin
  Result := Node;
  if (Node is XTree_String) and (Length(XTree_String(Node).StrValue) = 1) and (SetT is XType_Set) and
     (XType_Set(SetT).ElemType.BaseType in XprCharTypes) then
    Result := XTree_Char.Create(XTree_String(Node).StrValue, Node.FContext, Node.FDocPos);
end;

// LV := RV, for sets of the same elements that are stored in another size, and
// for Pascal's sized booleans and short strings
function TryConvertSet(Node: XTree_Node; const LV, RV: TXprVar): Boolean;
var
  ctx: TCompilerContext;
  Place, Value: XTree_Node;
  Plain: TXprVar;

  procedure Compile(What: XTree_Node);
  begin
    What.FSettings := Node.FSettings;
    What.Compile(NullResVar, []);
  end;

begin
  ctx := Node.FContext;
  if (LV.VarType is XType_WideBool) or (RV.VarType is XType_WideBool) then
  begin
    if not ((LV.VarType is XType_WideBool) or (LV.VarType.BaseType = xtBool)) or
       not ((RV.VarType is XType_WideBool) or (RV.VarType.BaseType = xtBool)) then Exit(False);
    Value := XTree_VarStub.Create(RV, ctx, Node.FDocPos);
    Value.FSettings := Node.FSettings;
    Value := AsValue(Value);
    Plain := LV;
    if LV.VarType is XType_WideBool then
    begin
      // True is -1, all bits set
      Plain.VarType := ctx.GetType(LV.VarType.BaseType);
      Value := XTree_TypeCast.Create(Plain.VarType, Value, ctx, Node.FDocPos);
      Value := XTree_BinaryOp.Create(op_SUB, XTree_Int.Create('0', ctx, Node.FDocPos), Value, ctx, Node.FDocPos);
    end;
    Compile(XTree_Assign.Create(op_Asgn, XTree_VarStub.Create(Plain, ctx, Node.FDocPos), Value, ctx, Node.FDocPos));
    Exit(True);
  end;

  if (LV.VarType is XType_ShortString) or (RV.VarType is XType_ShortString) then
  begin
    Value := XTree_VarStub.Create(RV, ctx, Node.FDocPos);
    Value.FSettings := Node.FSettings;
    Value := AsValue(Value);
    Place := XTree_VarStub.Create(LV, ctx, Node.FDocPos);
    Place.FSettings := Node.FSettings;
    if LV.VarType is XType_ShortString then
    begin
      if not (Value.ResType() is XType_String) and not (Value.ResType() is XType_Char) then Exit(False);
      if Value.ResType().BaseType <> xtAnsiString then
        Value := XTree_TypeCast.Create(ctx.GetType(xtAnsiString), Value, ctx, Node.FDocPos);
      Compile(ShortStringCall('__shortset', Place, [Value]));
    end
    else if LV.VarType is XType_String then
      Compile(XTree_Assign.Create(op_Asgn, Place, Value, ctx, Node.FDocPos))
    else
      Exit(False);
    Exit(True);
  end;

  Result := (LV.VarType is XType_Set) and XType_Set(LV.VarType).Converts(RV.VarType);
  if not Result then Exit;
  with XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + '__setfrom__', Node.FContext, Node.FDocPos),
                           [XTree_VarStub.Create(RV, Node.FContext, Node.FDocPos)], Node.FContext, Node.FDocPos) do
  try
    FSettings := Node.FSettings;
    SelfExpr  := XTree_VarStub.Create(LV, Node.FContext, Node.FDocPos);
    Compile(NullResVar, []);
  finally
    Free;
  end;
end;

function XTree_TypeCast.ResType(): XType;
var
  AnonRec: XType_record;
  nameList: XStringList;
  typeList: XTypeList;
  i: Int32;
begin
  if Self.FResType = nil then
  begin
    KeepInt32(Expression, TargetType);
    // anonymous record?
    if (Expression is XTree_InitializerList) and (Self.TargetType.BaseType = xtRecord) and
       (not(Self.TargetType is XType_Record)) and (not(Self.TargetType is XType_StaticArray)) then
    begin
      nameList.Init([]);
      typeList.Init([]);

      for i:=0 to High(XTree_InitializerList(Expression).Items) do
      begin
        nameList.Add(IntToStr(i));
        typeList.Add(XTree_InitializerList(Expression).Items[i].ResType());
      end;

      AnonRec := XType_Record.Create(nameList, typeList);
      ctx.AddManagedType(AnonRec);
      Self.FResType := AnonRec;
      Exit(Self.FResType);
    end;

    ctx.ResolveToFinalType(Self.TargetType);
    Self.FResType := Self.TargetType;
  end;

  // The result of a cast is always the target type.
  Result := Self.FResType;
end;

(*
  T(p^) for an untyped pointer p (Pascal's PtrInt(Pointer(x)^) := y): the
  memory p points at, seen as a T. Rewritten as (^T(p))^.
*)
procedure XTree_TypeCast.RetypeUntypedDeref();
var
  PT: XType;
  LT: XType;
begin
  if not ((Expression is XTree_UnaryOp) and (XTree_UnaryOp(Expression).OP = op_DEREF)) then Exit;
  LT := XTree_UnaryOp(Expression).Left.ResType();
  if not (LT is XType_Pointer) or (LT is XType_Array) or (LT is XType_Class) then Exit;
  // also Pointer(pb^) for a ^Byte pb: Pascal casts the memory, no ordinal
  // of another size becomes an address
  if not ((XType_Pointer(LT).ItemType = nil) or
          ((Self.ResType().BaseType = xtPointer) and not (Self.ResType() is XType_Array) and
           not (Self.ResType() is XType_Class) and
           (XType_Pointer(LT).ItemType.BaseType in XprOrdinalTypes) and
           (XType_Pointer(LT).ItemType.Size <> SizeOf(Pointer)))) then Exit;
  PT := XType_Pointer.Create(Self.ResType());
  ctx.AddManagedType(PT);
  XTree_UnaryOp(Expression).Left :=
    XTree_TypeCast.Create(PT, XTree_UnaryOp(Expression).Left, ctx, FDocPos);
  XTree_UnaryOp(Expression).FResType := nil;
end;

// Node is the name of a type, and not of a variable
function IsTypeName(ctx: TCompilerContext; Node: XTree_Node): Boolean;
begin
  Result := (Node is XTree_Identifier) and
            (ctx.TryGetVar(XTree_Identifier(Node).Name).VarType = nil) and
            (ctx.GetType(XTree_Identifier(Node).Name) <> nil);
end;

// Obj.Prop, where Prop is a property that reads a field without a method: that
// field, Obj.FProp. nil for anything else.
function PropertyField(ctx: TCompilerContext; Node: XTree_Node): XTree_Node;
var
  Getter: TXprVar;
  Prop: XTree_Node;
  Part: string;
begin
  Result := nil;
  Prop := Node;
  if (Node is XTree_Identifier) and not ctx.TryResolveWith(XTree_Identifier(Node).Name, Node.FDocPos, Prop) then Exit;
  if not (Prop is XTree_Field) or not (XTree_Field(Prop).Right is XTree_Identifier) then Exit;

  Getter := ctx.ResolveMethod(XTree_Identifier(XTree_Field(Prop).Right).Name, [], XTree_Field(Prop).Left.ResType(), nil, [], Node.FDocPos);
  if not (Getter.VarType is XType_Method) or (XType_Method(Getter.VarType).ReadsField = '') then Exit;
  Result := XTree_Field(Prop).Left;
  for Part in XType_Method(Getter.VarType).ReadsField.Split(['.']) do
  begin
    Result := XTree_Field.Create(Result, XTree_Identifier.Create(Part, ctx, Node.FDocPos), ctx, Node.FDocPos);
    Result.FSettings := Node.FSettings;
  end;
end;

// The type of an expression, or nil when it has none (yet). What the error would
// say is not worked out: to find the names it could have meant takes long.
function TryResType(Node: XTree_Node): XType;
begin
  Result := nil;
  if Node = nil then Exit;
  Inc(GProbing);
  try
    try
      Result := Node.ResType();
    except
      Result := nil;
    end;
  finally
    Dec(GProbing);
  end;
end;

function SafeResType(Node: XTree_Node): XType;
begin
  Result := nil;
  if Node = nil then Exit;
  // only what can name a static array: a literal is typed by its context later
  if not ((Node is XTree_Identifier) or (Node is XTree_Index) or (Node is XTree_Field) or
          (Node is XTree_VarStub) or (Node is XTree_Invoke) or (Node is XTree_UnaryOp)) then Exit;
  Result := TryResType(Node);
end;

// The value of a constant ordinal expression, worked out without compiling
// it: numbers, characters, named constants, enum members, Low/High/Ord/SizeOf,
// casts to an ordinal type and the integer operators over them
function TryConstOrdinal(ctx: TCompilerContext; N: XTree_Node; out V: Int64): Boolean;
var
  A, B: Int64;
  Name, Owner: string;
  T: XType;
  Arg: XTree_Node;
begin
  V := 0;
  Result := ConstIntValue(N, V);
  if Result or (N = nil) then Exit;

  if N is XTree_Bool then
  begin
    V := Ord(XTree_Bool(N).Value);
    Exit(True);
  end;
  if N is XTree_Char then
  begin
    V := Ord(XTree_Char(N).Value);
    Exit(True);
  end;

  if N is XTree_Identifier then
  begin
    Name := XTree_Identifier(N).Name;
    if ctx.TryGetConstOrdinal(Name, V) then Exit(True);
    T := ctx.TryGetVar(Name).VarType;
    Exit((T is XType_Enum) and XType_Enum(T).MemberValue(Name, V));
  end;

  // TEnum.Member, Unit.Const
  if (N is XTree_Field) and (XTree_Field(N).Left is XTree_Identifier) and (XTree_Field(N).Right is XTree_Identifier) then
  begin
    Owner := XTree_Identifier(XTree_Field(N).Left).Name;
    Name  := XTree_Identifier(XTree_Field(N).Right).Name;
    T := ctx.GetType(Owner);
    if T is XType_Enum then
      Exit(XType_Enum(T).MemberValue(Name, V));
    Exit(ctx.TryGetConstOrdinal(Owner + '::' + Name, V));
  end;

  if (N is XTree_Invoke) and (XTree_Invoke(N).SelfExpr = nil) and (Length(XTree_Invoke(N).Args) = 1) and
     (XTree_Invoke(N).Method is XTree_Identifier) then
  begin
    Name := XprCase(XTree_Identifier(XTree_Invoke(N).Method).Name);
    while Pos(':', Name) > 0 do Delete(Name, 1, Pos(':', Name)); // system::ord
    Arg  := XTree_Invoke(N).Args[0];
    T := nil;
    if Arg is XTree_Identifier then
      T := ctx.GetType(XTree_Identifier(Arg).Name);
    if T <> nil then
      ctx.ResolveToFinalType(T);
    case Name of
      'low', 'high':
        begin
          if (T = nil) and (Arg is XTree_Identifier) then
            T := ctx.TryGetVar(XTree_Identifier(Arg).Name).VarType;
          if T is XType_StaticArray then
          begin
            A := XType_StaticArray(T).Lo;
            B := XType_StaticArray(T).Hi;
          end
          else if not OrdinalBounds(T, A, B) then Exit(False);
          if Name = 'low' then V := A else V := B;
          Exit(True);
        end;
      'sizeof':
        begin
          if T = nil then T := SafeResType(Arg);
          if (T = nil) or (T.BaseType = xtUnknown) then Exit(False);
          if T is XType_Class then V := SizeOf(Pointer) else V := T.Size();
          Exit(True);
        end;
      'ord':  Exit(TryConstOrdinal(ctx, Arg, V));
      'succ': begin Result := TryConstOrdinal(ctx, Arg, V); Inc(V); Exit; end;
      'pred': begin Result := TryConstOrdinal(ctx, Arg, V); Dec(V); Exit; end;
      'abs':  begin Result := TryConstOrdinal(ctx, Arg, V); V := Abs(V); Exit; end;
    end;
    T := ctx.GetType(Name);
    if (T <> nil) and (T.BaseType in XprOrdinalTypes) and TryConstOrdinal(ctx, Arg, V) then
    begin
      V := WrapToType(V, T.BaseType);
      Exit(True);
    end;
    Exit(False);
  end;

  if N is XTree_UnaryOp then
  begin
    if not TryConstOrdinal(ctx, XTree_UnaryOp(N).Left, A) then Exit(False);
    Result := True;
    case XTree_UnaryOp(N).OP of
      op_ADD: V := A;
      op_SUB, op_USUB: V := -A;
      op_INV:          V := not A;
    else
      Result := False;
    end;
    Exit;
  end;

  if (N is XTree_BinaryOp) and not (N is XTree_Assign) and not XTree_BinaryOp(N).RealDiv then
  begin
    if not (TryConstOrdinal(ctx, XTree_BinaryOp(N).Left, A) and
            TryConstOrdinal(ctx, XTree_BinaryOp(N).Right, B)) then Exit(False);
    Result := True;
    case XTree_BinaryOp(N).OP of
      op_ADD:  V := A + B;
      op_SUB:  V := A - B;
      op_MUL:  V := A * B;
      op_DIV:  if B <> 0 then V := A div B else Result := False;
      op_MOD:  if B <> 0 then V := A mod B else Result := False;
      op_SHL:  V := A shl B;
      op_SHR:  V := A shr B;
      op_BND:  V := A and B;
      op_BOR:  V := A or B;
      op_XOR:  V := A xor B;
    else
      Result := False;
    end;
  end;
end;

// The address that a constant pointer holds, Pointer(-1) or the name of one
function TryConstPointer(ctx: TCompilerContext; N: XTree_Node; out V: Int64): Boolean;
var
  X: TXprVar;
  T: XType;
  Arg: XTree_Node;
begin
  Result := False;
  V := 0;
  if N is XTree_Pointer then
  begin
    V := XTree_Pointer(N).Value;
    Exit(True);
  end;

  if (N is XTree_Identifier) or
     // Unit.Const
     ((N is XTree_Field) and (XTree_Field(N).Left is XTree_Identifier) and (XTree_Field(N).Right is XTree_Identifier)) then
  begin
    if N is XTree_Identifier then
      X := ctx.TryGetVar(XTree_Identifier(N).Name)
    else
      X := ctx.TryGetVar(XTree_Identifier(XTree_Field(N).Left).Name + '::' + XTree_Identifier(XTree_Field(N).Right).Name);
    V := X.ConstValue;
    Exit(X.KnownValue and (X.VarType <> nil) and (X.VarType.BaseType = xtPointer));
  end;

  T   := nil;
  Arg := nil;
  if N is XTree_TypeCast then
  begin
    T   := N.ResType();
    Arg := XTree_TypeCast(N).Expression;
  end
  else if (N is XTree_Invoke) and (XTree_Invoke(N).SelfExpr = nil) and (Length(XTree_Invoke(N).Args) = 1) and
          (XTree_Invoke(N).Method is XTree_Identifier) then
  begin
    T   := XTree_Invoke(N).CastType();
    Arg := XTree_Invoke(N).Args[0];
  end;
  if (T = nil) or (Arg = nil) then Exit;
  ctx.ResolveToFinalType(T);
  if not (T is XType_Pointer) or (T.BaseType <> xtPointer) or (T is XType_ClassRef) then Exit;
  Result := TryConstPointer(ctx, Arg, V) or TryConstOrdinal(ctx, Arg, V);
  V := PtrInt(V);
end;

// Where an object is expected and Node is a constant address, not nil: Node cast
// to its class, which is a constant object (see XTree_TypeCast.ConstantObject)
procedure FitConstObject(ctx: TCompilerContext; var Node: XTree_Node; Expected: XType);
var
  V: Int64;
  Settings: TCompilerSettings;
begin
  if not (Expected is XType_Class) or not TryConstPointer(ctx, Node, V) or (V = 0) then Exit;
  Settings := Node.FSettings;
  Node := XTree_TypeCast.Create(Expected, Node, ctx, Node.FDocPos);
  Node.FSettings := Settings;
end;

// TFoo(Pointer(-1)), TFoo(-1): the object that stands for that address, or nil
function XTree_TypeCast.ConstantObject(): Pointer;
var V: Int64;
begin
  Result := nil;
  if (Self.ResType() is XType_Class) and
     (TryConstPointer(ctx, Expression, V) or TryConstOrdinal(ctx, Expression, V)) and (V <> 0) then
    Result := ConstObject(PtrInt(V));
end;

// T(X) of an untyped parameter X: its memory as a T, (^T(@X))^
function XTree_TypeCast.OfUntyped(): XTree_Node;
var PT: XType;
begin
  Result := nil;
  if not (Expression is XTree_Identifier) or not ctx.IsUntyped(SafeResType(Expression)) then Exit;
  PT := XType_Pointer.Create(Self.ResType());
  ctx.AddManagedType(PT);
  Result := XTree_UnaryOp.Create(op_DEREF, XTree_TypeCast.Create(PT,
    XTree_UnaryOp.Create(op_Addr, Expression, ctx, FDocPos), ctx, FDocPos), ctx, FDocPos);
  Result.FSettings := Self.FSettings;
end;

function XTree_TypeCast.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  SourceVar, Address: TXprVar;
  InstrCast: EIntermediate;
  IsReinterpretation: Boolean;
  FromType: XType;
  Place: XTree_Node;

  function TryAssignOverload(const LV, RV: TXprVar): Boolean;
  var
    overload: TXprVar;
    stub0, stub1: XTree_VarStub;
  begin
    if TryConvertSet(Self, LV, RV) then Exit(True);
    Result := False;
    overload := ctx.ResolveMethod(OperatorFuncName(op_Asgn), [LV.VarType, RV.VarType], nil, nil, [], FDocPos);

    // no such overload
    if overload = NullResVar then
      Exit(False);

    // Rewrite as a plain function call using VarStubs for the already-compiled vars.
    stub0 := XTree_VarStub.Create(LV, ctx, FDocPos);
    stub1 := XTree_VarStub.Create(RV, ctx, FDocPos);
    with XTree_Invoke.Create(
      XTree_VarStub.Create(overload, ctx, FDocPos),
      [stub0, stub1], ctx, FDocPos) do
    try
      Compile(Dest, []);
      Result := True;
    finally
      Free;
    end;
  end;

  // Char(v) for a record v with `:=` overloads to Int64 and Double only: by
  // way of the Int64 (Double for a float target), then an ordinary cast
  function TryViaOverload(const Target: TXprVar): Boolean;
  var
    Mid: XType;
    Tmp: TXprVar;
  begin
    Result := False;
    if SourceVar.VarType.BaseType <> xtRecord then Exit;
    if Self.ResType().BaseType in XprFloatTypes then
      Mid := ctx.GetType(xtDouble)
    else if Self.ResType().BaseType in XprOrdinalTypes then
      Mid := ctx.GetType(xtInt64)
    else
      Exit;
    if not Self.ResType().CanAssign(Mid) then Exit;
    Tmp := ctx.GetTempVar(Mid);
    if not TryAssignOverload(Tmp, SourceVar) then Exit;
    Self.Emit(GetInstr(Self.ResType().EvalCode(op_Asgn, Mid), [Target, Tmp]), FDocPos);
    Result := True;
  end;

begin
  if OfUntyped() <> nil then
    Exit(OfUntyped().Compile(Dest, Flags));

  if ConstantObject() <> nil then
  begin
    Result := ctx.RegConst(ConstantObject());
    Result.VarType := Self.ResType();
    Exit;
  end;

  // PChar('l') in Pascal: a text of one character
  if (Expression is XTree_Char) and (Self.ResType() is XType_Pointer) then
    Expression := XTree_String.Create(XTree_Char(Expression).StrValue, ctx, Expression.FDocPos);

  // TPointArray([]), TIntArray([1, 2]): built as that type
  if (Expression is XTree_InitializerList) and
     (Self.ResType() is XType_Array) and not (Self.ResType() is XType_String) then
  begin
    Result := Dest;
    if Result = NullResVar then
      Result := ctx.GetTempVar(Self.ResType());
    Expression.SetResTypeHint(Self.ResType());
    Exit(Expression.Compile(Result, Flags));
  end;

  RetypeUntypedDeref();
  // LongBool(b), Boolean(lb), LongInt(lb), LongBool(5), TName('text')
  FromType := nil;
  if not ((Expression is XTree_InitializerList) or (Expression is XTree_RangeList)) then FromType := Expression.ResType();
  if (FromType <> nil) and not FromType.Equals(Self.ResType()) then
  begin
    if (Self.ResType().BaseType = xtBool) and (FromType is XType_WideBool) then
    begin
      Expression := AsValue(Expression);
      FromType   := Expression.ResType();
    end
    else if (FromType is XType_WideBool) and (Self.ResType().BaseType in XprIntTypes) and not (Self.ResType() is XType_WideBool) and
            (Self.ResType().BaseType <> FromType.BaseType) then
    begin
      Expression := XTree_TypeCast.Create(ctx.GetType(FromType.BaseType), Expression, ctx, Expression.FDocPos);
      Expression.FSettings := Self.FSettings;
      FromType := Expression.ResType();
    end
    else if (Self.ResType() is XType_WideBool) and (FromType.BaseType in XprIntTypes) and not (FromType is XType_WideBool) and
            (Self.ResType().BaseType <> FromType.BaseType) then
    begin
      Expression := XTree_TypeCast.Create(ctx.GetType(Self.ResType().BaseType), Expression, ctx, Expression.FDocPos);
      Expression.FSettings := Self.FSettings;
      FromType := Expression.ResType();
    end;
    // ShortString(AVariant), LongBool(AVariant), Variant(AShortString)
    if Self.ResType().ClassType = XType_Record then
    begin
      Expression := AsValue(Expression);
      FromType   := Expression.ResType();
    end
    else if ((Self.ResType() is XType_ShortString) or (Self.ResType() is XType_WideBool)) and
            (FromType.ClassType = XType_Record) then
    begin
      if Self.ResType() is XType_ShortString then Place := XTree_TypeCast.Create(ctx.GetType(xtAnsiString), Expression, ctx, Expression.FDocPos)
      else                                        Place := XTree_TypeCast.Create(ctx.GetType(xtBool), Expression, ctx, Expression.FDocPos);
      Expression := Place;
      Expression.FSettings := Self.FSettings;
      FromType := Expression.ResType();
    end;
    if ((Self.ResType() is XType_WideBool) and ((FromType is XType_WideBool) or (FromType.BaseType = xtBool))) or
       ((Self.ResType() is XType_ShortString) and
        ((FromType is XType_String) or (FromType is XType_Char) or IsCharArray(Expression) or IsPCharNode(Expression))) then
    begin
      Result := Dest;
      if Result = NullResVar then Result := ctx.GetTempVar(Self.ResType());
      Place := XTree_Assign.Create(op_Asgn, XTree_VarStub.Create(Result, ctx, FDocPos), Expression, ctx, FDocPos);
      Place.FSettings := Self.FSettings;
      Place.Compile(NullResVar, Flags);
      Exit;
    end;
  end;
  // Integer(ASet), TASet(5): the bits, as the other type
  if ctx.CurrentSetting(Self.FSettings).PascalInts and
     not ((Expression is XTree_InitializerList) or (Expression is XTree_RangeList)) and
     (Expression.ResType() <> nil) and
     (((Self.ResType() is XType_Set) and (Expression.ResType().BaseType in XprOrdinalTypes)) or
      ((Expression.ResType() is XType_Set) and (Self.ResType().BaseType in XprOrdinalTypes))) then
  begin
    Result := Dest;
    if Result = NullResVar then
      Result := ctx.GetTempVar(Self.ResType());
    with XTree_Invoke.Create(XTree_Identifier.Create('__bitcast', ctx, FDocPos),
      [XTree_VarStub.Create(Result, ctx, FDocPos), Self.Expression], ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Compile(NullResVar, Flags);
    finally
      Free;
    end;
    Exit;
  end;

  // TIntArray(static): a new dynamic array with a copy of the items
  if (Self.ResType() is XType_Array) and not (Self.ResType() is XType_String) and
     (Expression.ResType() is XType_StaticArray) and
     XType_Array(Self.ResType()).ItemType.Equals(XType_StaticArray(Expression.ResType()).ItemType) then
  begin
    with XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Copy', ctx, FDocPos), [], ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      SelfExpr := XTree_StaticView.Create(Self.Expression, ctx, FDocPos);
      Result := Compile(Dest, Flags);
    finally
      Free;
    end;
    Exit;
  end;

  // TVec([1, 2, 3])
  if (Self.ResType() is XType_StaticArray) and (Expression is XTree_InitializerList) then
  begin
    Result := Dest;
    if Result = NullResVar then
      Result := ctx.GetTempVar(Self.ResType());
    Expression.SetResTypeHint(Self.ResType());
    Result := Expression.Compile(Result, Flags);
    Exit;
  end;

  // a static array: a copy of what Expression is, as it is (same size items)
  if (Self.ResType() is XType_StaticArray) and (Expression.ResType() <> nil) and
     Self.ResType().CanAssign(Expression.ResType()) then
  begin
    Result := Dest;
    // items that are refcounted stay where they are, held by what holds them
    if (Result = NullResVar) and Self.ResType().IsManagedType(ctx) then
    begin
      Result := StaticValue(Expression, Flags);
      Result.VarType := Self.ResType();
      Exit;
    end;
    if Result = NullResVar then
      Result := ctx.GetTempVar(Self.ResType());
    EmitStaticCopy(Self, Result, StaticValue(Expression, Flags), Self.ResType().Size);
    Exit;
  end;

  if Self.ResType() is XType_Record then
  begin
    Result := Dest;
    if Result = NullResVar then
    begin
      Result := ctx.GetTempVar(Self.ResType());
      // (cleared before an `operator :=` writes over it)
      if Self.ResType().IsManagedType(ctx) then
        Self.Emit(GetInstr(icFILL, [Result, Immediate(Self.ResType().Size()), Immediate(0)]), FDocPos);
    end;

    // Variant(5): by its `operator :=`
    if not (Expression is XTree_InitializerList) and (Expression.ResType() <> nil) and
       not (Expression.ResType() is XType_Record) and
       (ctx.ResolveMethod(OperatorFuncName(op_Asgn), [Self.ResType(), Expression.ResType()], nil, nil, [], FDocPos) <> NullResVar) then
    begin
      TryAssignOverload(Result, Expression.Compile(NullResVar, Flags).IfRefDeref(ctx));
      Exit;
    end;

    if (Expression is XTree_InitializerList) or (Expression.ResType() = nil) or
       not (Expression.ResType().BaseType in XprOrdinalTypes) then
    begin
      Expression.SetResTypeHint(Self.ResType());
      Expression.Compile(Result, Flags);
      Exit;
    end;
    // WordRec(w): the same memory, see below
  end;

  // reinterpret constant
  if ((Expression is XTree_Int)) and (Self.ResType().BaseType in XprOrdinalTypes) then
  begin
    XTree_Int(Expression).SetExpectedType(Self.ResType().BaseType);
    SourceVar := Expression.Compile(NullResVar, Flags).IfRefDeref(ctx);
    Result := SourceVar;
    Result.VarType := Self.ResType();
    Exit;
  end;

  if (Self.ResType() is XType_String) and IsCharArray(Expression) then
    Expression := CharArrayAsText(Expression);
  SourceVar := Expression.Compile(NullResVar, Flags).IfRefDeref(ctx);

  // Pascal's string(p), of a PChar: the text it points at
  if Self.FSettings.PascalInts and (Self.ResType() is XType_String) and (SourceVar.VarType is XType_Pointer) and
     not (SourceVar.VarType is XType_Array) and (XType_Pointer(SourceVar.VarType).ItemType <> nil) and
     (XType_Pointer(SourceVar.VarType).ItemType.BaseType in XprCharTypes) then
  begin
    Result := Dest;
    if Result = NullResVar then
    begin
      Result := ctx.GetTempVar(Self.ResType());
      Self.Emit(GetInstr(icFILL, [Result, Immediate(Self.ResType().Size()), Immediate(0)]), FDocPos);
    end;
    if TryAssignOverload(Result, SourceVar) then Exit;
  end;

  // Int64(p), Pointer(i64) where an address has 32 bits: by way of an address-
  // sized integer
  if (SourceVar.VarType.BaseType = xtPointer) and (Self.ResType().BaseType in [xtInt64, xtUInt64]) and
     (Self.ResType().Size > SizeOf(Pointer)) then
    SourceVar.VarType := ctx.GetType(xtUInt32)
  else if (Self.ResType().BaseType = xtPointer) and (SourceVar.VarType.BaseType in [xtInt64, xtUInt64]) and
     (SourceVar.VarType.Size > SizeOf(Pointer)) then
  begin
    Address := ctx.GetTempVar(ctx.GetType(xtUInt32));
    Self.Emit(GetInstr(Address.VarType.EvalCode(op_Asgn, SourceVar.VarType), [Address, SourceVar]), FDocPos);
    SourceVar := Address;
  end;

  // It's a reinterpretation if types are compatible pointers, or if they are
  // non-pointer ordinals of the exact same size.
  IsReinterpretation :=
    ( (Self.ResType() is XType_Pointer) and (SourceVar.VarType is XType_Pointer) ) or
    // Pointer(PtrUInt(p) and mask): an address-sized integer and a plain pointer
    ( (Self.ResType().BaseType = xtPointer) and (SourceVar.VarType.BaseType in XprIntTypes) and
      (SourceVar.VarType.Size = SizeOf(Pointer)) ) or
    // PtrUInt(obj), TFoo(addr): an object reference is its address
    ( (SourceVar.VarType is XType_Class) and (Self.ResType().BaseType in XprIntTypes) and
      (Self.ResType().Size = SizeOf(Pointer)) ) or
    ( (Self.ResType() is XType_Class) and (SourceVar.VarType.BaseType in XprIntTypes) and
      (SourceVar.VarType.Size = SizeOf(Pointer)) ) or
    // TProc(addr), PtrInt(@Proc): a routine's address as an integer or a pointer, and back
    ( (Self.ResType() is XType_Method) and
      ((SourceVar.VarType.BaseType = xtPointer) or
       ((SourceVar.VarType.BaseType in XprIntTypes) and (SourceVar.VarType.Size = SizeOf(Pointer)))) ) or
    (
      (Self.ResType().BaseType in XprOrdinalTypes) and
      (SourceVar.VarType.BaseType in XprOrdinalTypes) and
      (Self.ResType().Size = SourceVar.VarType.Size)
    ) or
    // a record of plain values seen as an ordinal of its size, and back:
    // UInt32(rgba) for record R, G, B, A: UInt8
    (
      (((Self.ResType().BaseType = xtRecord) and (SourceVar.VarType.BaseType in XprOrdinalTypes)) or
       ((SourceVar.VarType.BaseType = xtRecord) and (Self.ResType().BaseType in XprOrdinalTypes))) and
      not SourceVar.VarType.IsManagedType(ctx) and not Self.ResType().IsManagedType(ctx) and
      (Self.ResType().Size = SourceVar.VarType.Size)
    );

  if IsReinterpretation then
  begin
    // Pointer(@Cmp), PtrUInt(@Cmp) of a function with a calling convention
    if (SourceVar.VarType is XType_Method) and (Self.ResType().BaseType in XprIntTypes) then
      SourceVar := ctx.EmitNativePointer(SourceVar, ctx.GetType(xtPointer), Expression.FDocPos)
    else
      SourceVar := ctx.EmitNativePointer(SourceVar, Self.ResType(), Expression.FDocPos);

    // reinterpretation cast
    Result := SourceVar;
    Result.VarType := Self.ResType();
  end
  else
  begin
    // Dynamic conversion cast
    Result := Dest;
    if Result = NullResVar then
    begin
      Result := ctx.GetTempVar(Self.ResType());
      // an `operator :=` lets go of what its target held
      if Self.ResType().IsManagedType(ctx) then
        Self.Emit(GetInstr(icFILL, [Result, Immediate(Self.ResType().Size()), Immediate(0)]), FDocPos);
    end;

    InstrCast := Self.ResType().EvalCode(op_Asgn, SourceVar.VarType);
    // TEnum(n): the integer of another size, converted as the enum's own integer type
    if (Self.ResType() is XType_Enum) and (SourceVar.VarType.BaseType in XprIntTypes) and
       (ctx.GetType(Self.ResType().BaseType) <> nil) and
       ctx.GetType(Self.ResType().BaseType).CanAssign(SourceVar.VarType) then
      Self.Emit(GetInstr(ctx.GetType(Self.ResType().BaseType).EvalCode(op_Asgn, SourceVar.VarType), [Result, SourceVar]), FDocPos)
    else if (not Self.ResType().CanAssign(SourceVar.VarType)) then
    begin
      if not TryAssignOverload(Result, SourceVar) and not TryViaOverload(Result) then
        ctx.RaiseExceptionFmt('Invalid cast: Cannot convert type `%s` to `%s`.',
          [SourceVar.VarType.ToString(), Self.ResType().ToString()], FDocPos);
    end else
      Self.Emit(GetInstr(InstrCast, [Result, SourceVar]), FDocPos);
  end;
end;

function XTree_TypeCast.CompileLValue(Dest: TXprVar): TXprVar;
var
  SourceVar: TXprVar;
begin
  if OfUntyped() <> nil then
    Exit(OfUntyped().CompileLValue(Dest));

  if ConstantObject() <> nil then
    Exit(Self.Compile(NullResVar, []));

  // TPointArray([]) has no place, its value is what is used
  if (Expression is XTree_InitializerList) and (Length(XTree_InitializerList(Expression).Items) = 0) then
    Exit(Self.Compile(NullResVar, []));

  RetypeUntypedDeref();
  if (Self.ResType() is XType_Pointer) or (Self.ResType().BaseType in XprOrdinalTypes) or
     // Double(p^) := x, Double(i64) := x: the same memory seen as a float
     ((Self.ResType().BaseType in XprFloatTypes) and (Expression.ResType() <> nil) and
      (Expression.ResType().Size = Self.ResType().Size)) then
  begin
    SourceVar := Expression.CompileLValue(Dest);
    // TC(Self.R()).Get(..): a call has no place, its value is the subject
    if SourceVar = NullResVar then
      Exit(Self.Compile(NullResVar, []));
    // Int64(r.b) := v of a smaller r.b would write over what lies behind it
    if (Expression.ResType() <> nil) and (Expression.ResType().BaseType <> xtUnknown) and
       (Expression.ResType().Size < Self.ResType().Size) then
      ctx.RaiseExceptionFmt('Cannot write a `%s` (%d bytes) into a `%s` (%d bytes)',
        [Self.ResType().ToString(), Self.ResType().Size, Expression.ResType().ToString(), Expression.ResType().Size], FDocPos);
    Result := SourceVar;
    Result.VarType := Self.ResType();
    Exit;
  end;

  // TName('text'): a copy of its own
  if Self.ResType() is XType_ShortString then Exit(Self.Compile(NullResVar, []));

  // Record cast - allocate a temp and fill it via Compile (which now works correctly)
  if Self.ResType() is XType_Record then
  begin
    // WordRec(w).Hi: a part of w itself
    if (Expression.ResType() <> nil) and (Expression.ResType().BaseType in XprOrdinalTypes) and
       (Expression.ResType().Size = Self.ResType().Size) then
    begin
      Result := Expression.CompileLValue(Dest);
      if Result = NullResVar then Exit(Self.Compile(NullResVar, []));
      Result.VarType := Self.ResType();
      Exit;
    end;
    // TMethod(p^) := m, TFoo(r) := x: r itself, seen as another record of its size
    if (Expression.ResType() <> nil) and (Expression.ResType().BaseType = xtRecord) and
       (Expression.ResType().Equals(Self.ResType()) or
        (FSettings.PascalInts and (Expression.ResType().Size = Self.ResType().Size))) and
       ((Expression is XTree_Identifier) or (Expression is XTree_Field) or (Expression is XTree_Index) or
        (Expression is XTree_TypeCast) or
        ((Expression is XTree_UnaryOp) and (XTree_UnaryOp(Expression).OP = op_DEREF))) then
    begin
      Result := Expression.CompileLValue(Dest);
      if Result = NullResVar then Exit(Self.Compile(NullResVar, []));
      Result.VarType := Self.ResType();
      Exit;
    end;
    Result := ctx.GetTempVar(Self.ResType());
    Self.Compile(Result, []);
    Exit;
  end;

  // All other casts produce non-addressable temporaries
  ctx.RaiseExceptionFmt(
    'Invalid assignment: The result of a `%s` cast is not a variable that can be assigned to.',
    [Self.ResType().ToString()], FDocPos);
  Result := NullResVar;
end;


// ============================================================================
// Class Declaration
//
constructor XTree_ClassDecl.Create(AName, AParentName: string; ATypeDecls, AFields, AMethods: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.ClassDeclName  := AName;
  Self.ParentName     := AParentName;
  Self.TypeDecls      := ATypeDecls;
  Self.Fields         := AFields;
  Self.Methods        := AMethods;
  Self.ClassDeclType  := nil;
end;

function XTree_ClassDecl.ToString(Offset:string=''): string;
var i:Int32;
begin
  Result := Offset + _AQUA_+Self.ClassDeclName+_WHITE_+'(';
  for i:=0 to High(Self.Fields) do
  begin
    Result += LineEnding+Self.Fields[i].ToString(Offset + '  ');
  end;

  for i:=0 to High(Self.Methods) do
  begin
    Result += LineEnding+Self.Methods[i].ToString(Offset + '  ');
  end;
  Result += LineEnding+Offset + ')';
end;

(*
  Builds the class metadata (XType_Class).
  This involves resolving the parent, building the field lists, creating the
  Virtual Method Table (VMT), and registering the new type.
*)
// Does a class's method have the parameters and the result of its interface's?
function SameInterfaceMethod(M: XType_Method; Own: XType): Boolean;
var
  O: XType_Method;
  i: Int32;
begin
  Result := False;
  if not (Own is XType_Method) then Exit;
  O := XType_Method(Own);
  if (O.RealParamcount <> M.RealParamcount) or ((O.ReturnType = nil) <> (M.ReturnType = nil)) then Exit;
  if (M.ReturnType <> nil) and not M.ReturnType.Equals(O.ReturnType) then Exit;
  for i := 1 to M.RealParamcount - 1 do
    if (M.Passing[i] <> O.Passing[i]) or not M.Params[i].Equals(O.Params[i]) then Exit;
  Result := True;
end;

function XTree_ClassDecl.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  ParentType: XType_Class;
  NewClassType, Waiting: XType_Class;
  FieldNames: XStringList;
  FieldTypes: XTypeList;
  FieldInfo: XFieldInfoList;
  Info: TFieldInfo;

  i, j: Int32;
  FieldDecl: XTree_VarDecl;
  MethodNode: XTree_Function;
  typ: XType;
  items: TVMList;

  InitStmts: XNodeArray;
  InitFunc: XTree_Function;
  FieldLeft: XTree_Field;
  AssignStmt: XTree_Assign;
  ChildDefaultsCount: Int32;

  mangledParentName: string;
begin
  // Generic class template - store for later specialization, don't compile yet
  if Length(TypeParams) > 0 then
  begin
    ctx.SetGenericType(Self.ClassDeclName, Self);
    ctx.NoteTemplate(Self);
    Self.GenericNS := ctx.CurrentNamespace;
    Self.GenericUnit := ctx.DeclaringUnit();
    Exit(NullResVar);
  end;

  if IsForwardDecl then
  begin
    typ := ctx.GetType(ClassDeclName);
    if typ is XType_Class then Exit(NullResVar);
    FieldNames.Init([]); FieldTypes.Init([]); FieldInfo.Init([]);
    NewClassType := XType_Class.Create(nil, FieldNames, FieldTypes, FieldInfo);
    NewClassType.Name := ClassDeclName;
    NewClassType.IsForwardShell := True;
    NewClassType.IsInterface := Self.IsInterface;
    ctx.AddClass(ClassDeclName, NewClassType);
    Exit(NullResVar);
  end;

  // Preamble: Compile inner type aliases
  for i := 0 to High(TypeDecls) do
    TypeDecls[i].Compile(NullResVar, Flags);

  // --- Step 1 & 2: Resolve Parent and Build Field Lists ---
  ParentType := nil;
  if ParentName <> '' then
  begin
    // --- Generic Parent Specialization ---
    if Length(ParentExplicitTypes) > 0 then
    begin
      mangledParentName := ParentName;
      for i := 0 to High(ParentExplicitTypes) do
      begin
        ctx.ResolveToFinalType(ParentExplicitTypes[i]); // Ensure they are concrete
        mangledParentName += '_' + TypeArgKey(ParentExplicitTypes[i]);
      end;

      if ctx.GetType(XprCase(mangledParentName)) = nil then
        ctx.SpecializeType(ParentName, mangledParentName, ParentExplicitTypes, FDocPos);

      ParentName := mangledParentName; // Swap name to specialized version
    end;
    // -------------------------------------

    typ := ctx.GetType(ParentName);
    if not (typ is XType_Class) then
      ctx.RaiseExceptionFmt('Parent `%s` is not a class type.', [ParentName], FDocPos);
    ParentType := typ as XType_Class;
  end;

  if (ParentType <> nil) and (ParentType.IsInterface <> Self.IsInterface) then
  begin
    if Self.IsInterface then
      ctx.RaiseExceptionFmt('`%s` is a class: an interface can extend an interface only', [ParentName], FDocPos);
    // class(IFoo): no parent, and IFoo is what it implements
    Insert(ParentName, Self.Interfaces, 0);
    ParentType := nil;
  end;

  // A class without a parent descends from TObject, as in Pascal.
  if (ParentType = nil) and (not Self.IsInterface) and (XprCase(ClassDeclName) <> 'tobject') then
  begin
    typ := ctx.GetType('tobject');
    if typ is XType_Class then
      ParentType := typ as XType_Class;
  end;

  FieldNames.Init([]);
  FieldTypes.Init([]);
  FieldInfo.Init([]);

  ChildDefaultsCount := 0;
  InitStmts := nil;

  // If parent has defaults, prepare an inherited call first
  if (ParentType <> nil) and ParentType.VMT.Contains('!init_defaults') then
  begin
    SetLength(InitStmts, 1);
    InitStmts[0] := XTree_InheritedCall.Create([], ctx, FDocPos);
  end;

  for i := 0 to High(Fields) do
  begin
    FieldDecl := Fields[i] as XTree_VarDecl;
    for j:=0 to FieldDecl.Variables.High do
    begin
      FieldNames.Add(FieldDecl.Variables.Data[j].Name);
      Info.IsPrivate  := FieldDecl.Visibility = fvPrivate;
      Info.IsWritable := not FieldDecl.IsConst;
      Info.Visibility := FieldDecl.Visibility;
      if FieldDecl.UnitWide then Info.UnitDoc := FieldDecl.FDocPos.Document else Info.UnitDoc := '';
      FieldInfo.Add(Info);

      if FieldDecl.VarType <> nil then
      begin
        ctx.ResolveToFinalType(FieldDecl.VarType);
        FieldTypes.Add(FieldDecl.VarType);

        if FieldDecl.VarType = nil then
           ctx.RaiseExceptionFmt('Can not deterimine the type of %s.', [FieldDecl.Variables.Data[j].Name], FieldDecl.FDocPos);
      end
      else if FieldDecl.Expr <> nil then
        FieldTypes.Add(FieldDecl.Expr.ResType())
      else
        ctx.RaiseExceptionFmt('Field `%s` must have an explicit type or an initializer.', [FieldDecl.Variables.Data[j].Name], FieldDecl.FDocPos);

      // Synthesize assignment statement for the default value
      if FieldDecl.Expr <> nil then
      begin
        Inc(ChildDefaultsCount);
        FieldLeft := XTree_Field.Create(
          XTree_Identifier.Create('self', ctx, FieldDecl.FDocPos),
          XTree_Identifier.Create(FieldDecl.Variables.Data[j].Name, ctx, FieldDecl.FDocPos),
          ctx, FieldDecl.FDocPos
        );
        // Deep copy Expr so multiple vars (var x, y := 5) evaluate distinctly
        AssignStmt := XTree_Assign.Create(op_Asgn, FieldLeft, FieldDecl.Expr.Copy(), ctx, FieldDecl.FDocPos);
        SetLength(InitStmts, Length(InitStmts) + 1);
        InitStmts[High(InitStmts)] := AssignStmt;
      end;
    end;
  end;

  // Synthesize the hidden method if this class specifically declared new defaults
  if ChildDefaultsCount > 0 then
  begin
    InitFunc := XTree_Function.Create('!init_defaults', [], [], [], nil,
                                      XTree_ExprList.Create(InitStmts, ctx, FDocPos),
                                      ctx, FDocPos);
    InitFunc.ProcessAnnotations(); // set up anotations

    if (ParentType <> nil) and ParentType.VMT.Contains('!init_defaults') then
      InitFunc.Values.Add('override', True)
    else
      InitFunc.Values.Add('virtual', True);

    SetLength(Methods, Length(Methods) + 1);
    Methods[High(Methods)] := InitFunc;
  end
  else if Length(InitStmts) > 0 then
  begin
    // We pre-allocated the inherited call, but there were no child defaults.
    // The VMT copy mechanism will inherit the parent's !init_defaults naturally.
    InitStmts[0].Free;
  end;

  // --- Step 3 & 4: Create Types and Runtime VMT Shell ---
  typ := ctx.GetType(ClassDeclName);
  if (typ is XType_Class) and XType_Class(typ).IsForwardShell then
  begin
    NewClassType := XType_Class(typ);
    NewClassType.IsForwardShell := False;
    NewClassType.Parent     := ParentType;
    NewClassType.FieldNames := FieldNames;
    NewClassType.FieldTypes := FieldTypes;
    NewClassType.FieldInfo  := FieldInfo;
  end else
    NewClassType := XType_Class.Create(ParentType, FieldNames, FieldTypes, FieldInfo);
  NewClassType.DeclaredIn := FDocPos.Document;
  NewClassType.Name := ClassDeclName;
  NewClassType.IsInterface := Self.IsInterface;
  NewClassType.GUID := UpperCase(Self.GUID);
  NewClassType.IsPascal := FSettings.PascalInts or ((ParentType <> nil) and ParentType.IsPascal);
  ctx.ResolveToFinalType(XType(NewClassType));
  ctx.AddClass(ClassDeclName, NewClassType);
  // now that the class exists: its fields typed as itself, and the fields of
  // earlier classes that were waiting for it (their size is unknown until then)
  for i := 0 to ctx.Intermediate.ClassVMTs.High do
  begin
    Waiting := ctx.Intermediate.ClassVMTs.Data[i].DeclType as XType_Class;
    if (Waiting.FinalFieldCount = 0) and not Waiting.IsForwardShell then
      ctx.ResolveToFinalType(XType(Waiting));
  end;
  ctx.CompleteMethods();

  // an inner alias of the class itself (TSelfType = TDict<K,V>) could not
  // be resolved before the class existed: now it can
  for i := 0 to High(TypeDecls) do
    if (TypeDecls[i] is XTree_TypeDecl) and (XTree_TypeDecl(TypeDecls[i]).TypeDef <> nil) and
       (XTree_TypeDecl(TypeDecls[i]).TypeDef.BaseType = xtUnknown) then
      TypeDecls[i].Compile(NullResVar, Flags);

  // TFoo.TItem names a type declared in TFoo
  for i := 0 to High(TypeDecls) do
  begin
    if TypeDecls[i] is XTree_TypeDecl then
      mangledParentName := XTree_TypeDecl(TypeDecls[i]).Name
    else if TypeDecls[i] is XTree_ClassDecl then
      mangledParentName := XTree_ClassDecl(TypeDecls[i]).ClassDeclName
    else
      Continue;
    if ctx.GetType(mangledParentName) = nil then Continue; // a generic
    NewClassType.NestedNames += XprCase(mangledParentName);
    NewClassType.NestedTypes += ctx.GetType(mangledParentName);
  end;

  // --- Step 5: Build the VMTs ---

  // A. Inherit from the parent with deep copy
  if ParentType <> nil then
    for i:=0 to High(ParentType.VMT.Items) do
      for j:=0 to High(ParentType.VMT.Items[i]) do
      begin
        items := ParentType.VMT.Items[i][j].val;
        items.Data := System.Copy(Items.data);
        NewClassType.VMT.Add(ParentType.VMT.Items[i][j].key, items);
      end;

  // B. Add/Override with this class's methods.
  // XTree_Function.Compile will handle the rest of the VMT for us.
  for i := 0 to High(Methods) do
  begin
    MethodNode := XTree_Function(Methods[i]);
    MethodNode.ProcessAnnotations();
    if MethodNode.isStatic then
    begin
      MethodNode.Name     := '!' + NewClassType.Name + '.' + MethodNode.Name;
      MethodNode.SelfType := nil;
      MethodNode.TypeName := '';
      MethodNode.Compile(NullResVar, Flags);
      Continue;
    end;
    // `new` only calls a constructor, so a plain method named Create would
    // be skipped without a word.
    if (not MethodNode.isConstructor) and (XprCase(MethodNode.Name) = 'create') then
      ctx.RaiseExceptionFmt(
        '`Create` is reserved for constructors in class `%s`: declare it as `constructor Create(...)`',
        [Self.ClassDeclName], MethodNode.FDocPos);
    if MethodNode.isConstructor or (Self.IsInterface and not MethodNode.isProperty) then
      MethodNode.Values.Add('virtual', True);
    MethodNode.Values.Add('!classbody', True); // declared inside the class

    MethodNode.SelfType := NewClassType;
    MethodNode.Compile(NullResVar, Flags);
  end;

  BindInterfaces(NewClassType);
  Result := NullResVar;
end;

// Finds what the new class has for each method of its interfaces
procedure XTree_ClassDecl.BindInterfaces(NewType: XType);
var
  NewClass: XType_Class;
  i: Int32;
  T: XType;
  Done: array of Int32; // the slots that are filled

  procedure Bind(Intf: XType_Class);
  var
    d, j, k, n: Int32;
    M: XType_Method;
    V: TXprVar;
    Entry: TIntfMethod;
    Known: Boolean;
  begin
    for j := 0 to High(Intf.VMT.Items) do
      for k := 0 to High(Intf.VMT.Items[j]) do
        for n := 0 to Intf.VMT.Items[j][k].val.High do
        begin
          M := XType_Method(Intf.VMT.Items[j][k].val.Data[n].MethodDef);
          Entry.Slot := Intf.VMT.Items[j][k].val.Data[n].Index;
          Known := False;
          for d := 0 to High(Done) do
            if Done[d] = Entry.Slot then Known := True;
          if Known then Continue;
          Insert(Entry.Slot, Done, Length(Done));

          V := ctx.ResolveMethod(M.Name, System.Copy(M.Params, 1, Length(M.Params)), NewClass, nil, [], FDocPos, nil, True, True);
          if (V = NullResVar) or not SameInterfaceMethod(M, V.VarType) then
          begin
            // objects are counted without these
            case XprCase(M.Name) of
              '_addref', '_release', 'queryinterface': Continue;
            end;
            ctx.RaiseExceptionFmt('Class `%s` has no method for `%s` of its interface `%s`',
              [ClassDeclName, M.ToString(), Intf.ToString()], FDocPos);
          end;

          Entry.FromSlot := -1;
          Entry.Addr     := 0;
          if XType_Method(V.VarType).ClassMethod then
            Entry.FromSlot := XType_Method(V.VarType).GetVMTIndex()
          else
            Entry.Addr := V.Addr;
          Insert(Entry, NewClass.IntfMethods, Length(NewClass.IntfMethods));
        end;
  end;

begin
  NewClass := XType_Class(NewType);
  Done := nil;
  for i := 0 to High(Interfaces) do
  begin
    T := ctx.GetType(Interfaces[i], FDocPos);
    if not (T is XType_Class) or not XType_Class(T).IsInterface then
      ctx.RaiseExceptionFmt('`%s` is not an interface', [Interfaces[i]], FDocPos);
    Insert(XType_Class(T), NewClass.Interfaces, Length(NewClass.Interfaces));
  end;
  for T in System.Copy(NewClass.Interfaces) do
    Bind(XType_Class(T));
end;



constructor XTree_ClassCreate.Create(AClassTyp: XType; AArgs: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.ClassTyp := AClassTyp;
  Self.Args := AArgs;
end;

constructor XTree_ClassCreate.Create(AClassIdent: String; AArgs: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.ClassTyp := nil;
  Self.ClassIdent := AClassIdent;
  Self.Args := AArgs;
end;

// A generic class with its type arguments given: new TPair<Int, String>(...).
// In the body of a generic they may be type parameters, declared there.
procedure XTree_ClassCreate.SpecializeClass();
var
  mangledName: string;
  Params: XTypeArray;
  i: Int32;
begin
  if (Self.ClassTyp <> nil) or (Length(ExplicitTypeParams) = 0) then Exit;

  Params := System.Copy(ExplicitTypeParams);
  mangledName := ClassIdent;
  for i := 0 to High(Params) do
  begin
    ctx.ResolveToFinalType(Params[i]);
    mangledName += '_' + TypeArgKey(Params[i]);
  end;

  if ctx.GetType(XprCase(mangledName)) = nil then
    ctx.SpecializeType(ClassIdent, mangledName, Params, FDocPos);
  Self.ClassTyp := ctx.GetType(XprCase(mangledName));
end;

// A variable (or field) that holds a class, in place of the class's name
procedure XTree_ClassCreate.FindClassExpr();
var
  Node, Sub: XTree_Node;
  T: XType;
  i: Int32;
begin
  if (ClassExpr = nil) and (ClassTyp = nil) and (ClassIdent <> '') and (ctx.GetType(ClassIdent) = nil) and
     (ctx.TryGetVar('!' + ClassIdent + '.' + RecordCtorName()).VarType = nil) then
  begin
    i := Pos('.', ClassIdent);
    if i > 0 then
      Node := XTree_Field.Create(
        XTree_Identifier.Create(System.Copy(ClassIdent, 1, i - 1), ctx, FDocPos),
        XTree_Identifier.Create(System.Copy(ClassIdent, i + 1, Length(ClassIdent)), ctx, FDocPos), ctx, FDocPos)
    else
      Node := XTree_Identifier.Create(ClassIdent, ctx, FDocPos);
    Node.FSettings := Self.FSettings;
    if (i = 0) and not ctx.TryResolveWith(ClassIdent, FDocPos, Sub) and (ctx.TryGetVar(ClassIdent) = NullResVar) then Exit;
    T := Node.ResType();
    if T is XType_ClassRef then ClassExpr := Node;
  end;
  if ClassExpr = nil then Exit;
  T := XType_ClassRef(ClassExpr.ResType()).ItemType;
  ctx.ResolveToFinalType(T);
  ClassTyp := T;
end;

(*
  Runs the field initializers of the class of Obj, which is known when it runs:
  its hidden method has the same slot in every class, and is not in all.
*)
procedure XTree_ClassCreate.InitDefaults(const Obj, Ref: TXprVar);
var
  Has, SelfVar: TXprVar;
  Skip: Int32;
begin
  with XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + '__class_has_init', ctx, FDocPos),
                           [XTree_VarStub.Create(Ref, ctx, FDocPos)], ctx, FDocPos) do
  try
    FSettings := Self.FSettings;
    Has := Compile(NullResVar, []);
  finally
    Free();
  end;
  Skip := Self.Emit(GetInstr(icJZ, [Has, NullVar]), FDocPos);
  with XTree_VarStub.Create(Obj, ctx, FDocPos) do
  try
    SelfVar := CompileLValue(NullResVar);
  finally
    Free();
  end;
  if SelfVar.Reference then Self.Emit(GetInstr(icPUSHREF, [SelfVar]), FDocPos)
  else                      Self.Emit(GetInstr(icPUSH,    [SelfVar]), FDocPos);
  Self.Emit(GetInstr(icINVOKE_VIRTUAL, [Immediate(VMT_INIT_SLOT), Immediate(1), Immediate(0)]), FDocPos);
  ctx.PatchJump(Skip);
end;

function XTree_ClassCreate.ResType(): XType;
begin
  SpecializeClass();
  FindClassExpr();

  if ClassTyp = nil then
    Result := ctx.GetType(Self.ClassIdent)
  else
    Result := ClassTyp;

  FResType := Result;

  if Result = nil then
    ctx.RaiseExceptionFmt('Undefined class type `%s`', [Self.ClassIdent], FDocPos);

  // TRec.Create(..) of a Pascal record constructor, or of a static function
  // Create of any type that is no class: a call, its result is the T
  if not (Result is XType_Class) and (ctx.TryGetVar('!' + Self.ClassIdent + '.' + RecordCtorName()).VarType <> nil) then
    Exit;
  if IsArrayCreate(Result) then Exit;
  if not (Result is XType_Class) then
    ctx.RaiseExceptionFmt('`new` needs a class type, but `%s` is of kind %s', [Self.ClassIdent, BT2S(Result.BaseType)], FDocPos);
end;

// Pascal's TIntegerDynArray.Create(1, 2, 3): an array of those items
function XTree_ClassCreate.IsArrayCreate(T: XType): Boolean;
begin
  Result := Self.FSettings.PascalInts and (T is XType_Array) and not (T is XType_String) and
            (XprCase(RecordCtorName()) = 'create');
end;

function XTree_ClassCreate.RecordCtorName(): string;
begin
  if CtorName <> '' then Result := CtorName else Result := 'Create';
end;

function XTree_ClassCreate.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  initInvoke:  XTree_Invoke;
  RefVar, Ptr: TXprVar;
begin
  SpecializeClass();
  FindClassExpr();

  if Self.ClassTyp = nil then
    Self.ClassTyp := ctx.GetType(Self.ClassIdent);

  if Self.ClassTyp = nil then
    ctx.RaiseExceptionFmt('Undefined class type `%s`', [Self.ClassIdent], FDocPos);
  if IsArrayCreate(Self.ClassTyp) then
  begin
    with XTree_InitializerList.Create(Self.Args, ctx, FDocPos) do
    try
      FSettings := Self.FSettings;
      SetResTypeHint(Self.ClassTyp);
      TypedAs := Self.ClassTyp;
      Result := Compile(Dest, Flags);
    finally
      Items := nil;
      Free();
    end;
    Exit;
  end;
  if not (Self.ClassTyp is XType_Class) and (ctx.TryGetVar('!' + Self.ClassIdent + '.' + RecordCtorName()).VarType <> nil) then
  begin
    with XTree_Invoke.Create(XTree_Identifier.Create('!' + Self.ClassIdent + '.' + RecordCtorName(), ctx, FDocPos),
                             Self.Args, ctx, FDocPos) do
    try
      FSettings := Self.FSettings;
      Result := Compile(Dest, Flags);
    finally
      Args := nil;
      Free();
    end;
    Exit;
  end;
  if not (Self.ClassTyp is XType_Class) then
    ctx.RaiseExceptionFmt('`new` needs a class type, but `%s` is of kind %s', [Self.ClassIdent, BT2S(Self.ClassTyp.BaseType)], FDocPos);

  // 1. Determine the destination variable for the new object pointer.
  if Dest = NullResVar then
    Result := ctx.GetTempVar(ClassTyp)
  else
    Result := Dest;

  if (ClassExpr = nil) and XType_Class(ClassTyp).IsInterface then
    ctx.RaiseExceptionFmt('`%s` is an interface: make an object of a class that implements it', [ClassTyp.ToString()], FDocPos);

  // 2. Emit the NEW instruction with the ClassID and InstanceSize.
  if ClassExpr <> nil then
  begin
    RefVar := ClassExpr.Compile(NullResVar, []).IfRefDeref(ctx);
    // made in a temporary: what Dest holds is let go by whoever assigns
    Ptr := Result;
    Ptr.VarType := ctx.GetType(xtPointer);
    with XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + '__class_new', ctx, FDocPos),
                             [XTree_VarStub.Create(RefVar, ctx, FDocPos)], ctx, FDocPos) do
    try
      FSettings := Self.FSettings;
      Compile(Ptr, Flags);
    finally
      Free();
    end;
    InitDefaults(Result, RefVar);
  end else
  Self.Emit(GetInstr(icNEW, [Result, Immediate(XType_Class(ClassTyp).ClassID), Immediate(XType_Class(ClassTyp).GetInstanceSize())]), FDocPos);

  if (ClassExpr = nil) and XType_Class(ClassTyp).VMT.Contains('!init_defaults') then
  begin
    initInvoke := XTree_Invoke.Create(
      XTree_Identifier.Create('!init_defaults', ctx, FDocPos),
      [], ctx, FDocPos
    );
    initInvoke.SelfExpr := XTree_VarStub.Create(Result, ctx, FDocPos);
    try
      initInvoke.Compile(NullResVar, Flags);
    finally
      initInvoke.Free;
    end;
  end;

  // 3. Find the 'init' method in the class's compile-time VMT.
  if CtorName = '' then CtorName := 'Create';
  if XType_Class(ClassTyp).VMT.Contains(XprCase(CtorName)) then
  begin
    // 4. Build an XTree_Invoke node on the fly to call the init method.
    initInvoke := XTree_Invoke.Create(
      XTree_Identifier.Create(CtorName, ctx, FDocPos), // Method to call
      Self.Args,                                       // Arguments to pass
      ctx,
      FDocPos
    );
    // The 'self' for the init call is the new object we just created.
    initInvoke.SelfExpr := XTree_VarStub.Create(Result, ctx, FDocPos);

    // 5. Compile the invoke call. This pushes args and calls the method.
    try
      initInvoke.Compile(NullResVar, Flags); // init has no return value
    finally
      initInvoke.Free;
    end;
  end else
  begin
    // Class has no 'create' method. This is only an error if arguments were provided.
    if Length(Args) > 0 then
      ctx.RaiseExceptionFmt('Class `%s` has no "create" method that accepts arguments.', [ClassTyp.Name], FDocPos);
  end;

  // Pascal: the whole object is made now, also what its class adds to Create
  if XType_Class(ClassTyp).VMT.Contains('afterconstruction') then
  begin
    initInvoke := XTree_Invoke.Create(XTree_Identifier.Create('AfterConstruction', ctx, FDocPos), [], ctx, FDocPos);
    initInvoke.SelfExpr := XTree_VarStub.Create(Result, ctx, FDocPos);
    try
      initInvoke.Compile(NullResVar, Flags);
    finally
      initInvoke.Free;
    end;
  end;
end;



//
// ============================================================================
// Dynamic Cast ('as' operator)
//
constructor XTree_DynCast.Create(AExpr: XTree_Node; ATargetType: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Expression := AExpr;
  // We know from the parser that this will be an identifier.
  Self.TargetTypeNode := ATargetType as XTree_Identifier;
end;

function XTree_DynCast.ResType(): XType;
begin
  if FResType = nil then
  begin
    // The result type of the expression is the target type of the cast.
    FResType := ctx.GetType(Self.TargetTypeNode.Name, Self.TargetTypeNode.FDocPos);
    if FResType = nil then
      ctx.RaiseExceptionFmt('Unknown type name `%s` in cast expression.', [Self.TargetTypeNode.Name], Self.TargetTypeNode.FDocPos);
  end;
  Result := FResType;
end;

function XTree_DynCast.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  TargetType: XType_Class;
  SourceVar: TXprVar;
begin
  if ResType() is XType_Method then
  begin
    with XTree_FuncSelect.Create(Self.Expression, ResType(), FContext, FDocPos) do
    try
      Result := Compile(Dest, flags);
    finally
      Free();
    end;
    Exit;
  end;

  // Determine the target type from our ResType method.
  if not (ResType() is XType_Class) then
    ctx.RaiseException('Dynamic cast target must be a class type.', TargetTypeNode.FDocPos);
  TargetType := ResType() as XType_Class;

  // 1. Compile the expression being cast.
  SourceVar := Expression.Compile(NullResVar, Flags).IfRefDeref(ctx);
  if not (SourceVar.VarType is XType_Class) and not (SourceVar.VarType.BaseType = xtPointer) then
    ctx.RaiseExceptionFmt('Only class types can be dynamically cast, got %s', [SourceVar.VarType.ToString()], Expression.FDocPos);

  // 2. Determine the destination variable for the result of the cast.
  if Dest = NullResVar then
    Result := ctx.GetTempVar(TargetType)
  else
    Result := Dest;

  // 3. Emit the DYN_CAST instruction.
  // Args: [DestVar], [SourceVar], [TargetClassID]
  Self.Emit(GetInstr(icDYNCAST, [Result, SourceVar, Immediate(TargetType.ClassID)]), FDocPos);
end;

function XTree_DynCast.CompileLValue(Dest: TXprVar): TXprVar;
begin
  Result := Compile(Dest, []);
end;

function XTree_DynCast.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Expression.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;


// ============================================================================
// Overload selection via 'as func(T): R'
// expr as func(T): R  -  picks the overload of expr whose signature matches.
//
constructor XTree_FuncSelect.Create(AExpr: XTree_Node; ATargetType: XType;
                                     ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Expression := AExpr;
  Self.TargetType := ATargetType;
end;

function XTree_FuncSelect.ResType(): XType;
begin
  Result := TargetType;
end;

function XTree_FuncSelect.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  name:         string;
  candidates:   TXprVarList;
  cand:         TXprVar;
  candMethod:   XType_Method;
  targetMethod: XType_Method;
  i, j, implOff: Int32;
  allMatch:     Boolean;
begin
  if not (Expression is XTree_Identifier) then
    ctx.RaiseException(
      '`as func(...)` overload selection requires a bare function name on the left', FDocPos);

  name := XTree_Identifier(Expression).Name;

  if TargetType is XType_Lambda then
    targetMethod := XType_Lambda(TargetType).FieldTypes.Data[0] as XType_Method
  else if TargetType is XType_Method then
    targetMethod := XType_Method(TargetType)
  else
    ctx.RaiseException(
      '`as` overload selection: right-hand side must be a function type (func(...))', FDocPos);

  candidates := ctx.GetVarList(name);
  Result := NullResVar;

  for i := 0 to candidates.High do
  begin
    cand := candidates.Data[i];
    if not ((cand.VarType is XType_Method) or (cand.VarType is XType_Lambda)) then Continue;

    if cand.VarType is XType_Lambda then
      candMethod := XType_Lambda(cand.VarType).FieldTypes.Data[0] as XType_Method
    else
      candMethod := XType_Method(cand.VarType);

    if candMethod.RealParamcount <> targetMethod.RealParamcount then Continue;

    if ((candMethod.ReturnType = nil) <> (targetMethod.ReturnType = nil)) then Continue;
    if (candMethod.ReturnType <> nil) and
       not candMethod.ReturnType.Equals(targetMethod.ReturnType) then Continue;

    // implOff: cand may have self prepended; target type has no self
    implOff := Length(candMethod.Params) - Length(targetMethod.Params);

    allMatch := True;
    for j := 0 to High(targetMethod.Params) do
    begin
      if (j + implOff < 0) or (j + implOff > High(candMethod.Params)) then
      begin
        allMatch := False;
        Break;
      end;
      if not candMethod.Params[j + implOff].Equals(targetMethod.Params[j]) then
      begin
        allMatch := False;
        Break;
      end;
    end;
    if not allMatch then Continue;

    cand.MemPos := mpGlobal;
    Result := cand;
    Exit;
  end;

  if Result = NullResVar then
    ctx.RaiseExceptionFmt(
      'No overload of `%s` matches the signature `%s`',
      [name, TargetType.ToString()], FDocPos);
end;

function XTree_FuncSelect.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Expression.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_FuncSelect.Copy(): XTree_Node;
begin
  Result := XTree_FuncSelect.Create(Expression.Copy(), TargetType, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;


//
constructor XTree_TypeIs.Create(AExpr: XTree_Node; ATargetType: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Expression := AExpr;
  Self.TargetTypeNode := ATargetType as XTree_Identifier;
end;

function XTree_TypeIs.ResType(): XType;
begin
  // The result of an 'is' operator is always a boolean.
  if FResType = nil then
  begin
    FResType := ctx.GetType(xtBool);
  end;
  Result := FResType;
end;

function XTree_TypeIs.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  TargetType: XType;
  SourceVar: TXprVar;
begin
  TargetType := ctx.GetType(TargetTypeNode.Name);

  // x is C, for a C that holds a class: known when it runs
  if (TargetType = nil) and (SafeResType(TargetTypeNode) is XType_ClassRef) then
  begin
    with XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + '__class_is', ctx, FDocPos),
                             [XTree_TypeCast.Create(ctx.GetType(xtPointer), Expression, ctx, FDocPos), TargetTypeNode], ctx, FDocPos) do
    try
      FSettings := Self.FSettings;
      Result := Compile(Dest, Flags);
    finally
      Free();
    end;
    Exit;
  end;
  if TargetType = nil then
    TargetType := ctx.GetType(TargetTypeNode.Name, TargetTypeNode.FDocPos);

  if TargetType = nil then
    ctx.RaiseExceptionFmt('Unknown type name `%s` in "is" expression.', [TargetTypeNode.Name], TargetTypeNode.FDocPos);

  // A ref parameter / self holds the slot's address: test the object, not the address.
  SourceVar := Expression.Compile(NullResVar, Flags).IfRefDeref(ctx);

  // 2. Determine the destination variable for the boolean result.
  if Dest = NullResVar then
    Result := ctx.GetTempVar(ctx.GetType(xtBool))
  else
    Result := Dest;

  case TargetType.BaseType of
    xtClass:
      begin
        if not (SourceVar.VarType is XType_Class) and not (SourceVar.VarType.BaseType = xtPointer) then
          ctx.RaiseException('Only class types can be checked with the "is" operator against another class.', Expression.FDocPos);

        Self.Emit(GetInstr(icIS, [Result, SourceVar, Immediate(XType_Class(TargetType).ClassID)]), FDocPos);
      end;

    // Future extension that we can do with some type info (RTTI) if we wanna get fancy:
    // This may make further more complex JIT harder to achieve.
    //
    // xtArray:
    //   begin
    //     // Emit a different instruction, e.g., icIS_ARRAY
    //     Self.Emit(GetInstr(icIS_ARRAY, [Result, SourceVar]), FDocPos);
    //   end;
    //
    // xtInt8..xtUInt64: ...
  else
    ctx.RaiseExceptionFmt('The "is" operator is not yet supported for type `%s`.', [TargetType.ToString()], TargetTypeNode.FDocPos);
  end;
end;

function XTree_TypeIs.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Expression.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;



// ============================================================================
// IF Expression
//
constructor XTree_IfExpr.Create(ACond, AThen, AElse: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Condition := ACond;
  Self.ThenExpr  := AThen;
  Self.ElseExpr  := AElse;
end;

function XTree_IfExpr.ToString(offset: string): string;
begin
  Result := offset + _AQUA_+'IfExpr'+_WHITE_+'(' + LineEnding;
  Result += Condition.ToString(offset+'  ') + ', ' + LineEnding;
  Result += ThenExpr.ToString(offset+'  ') + ', ' + LineEnding;
  Result += ElseExpr.ToString(offset+'  ') + LineEnding;
  Result += offset + ')';
end;

(*
  The type of an 'if' expression is determined by its branches.
  The 'then' and 'else' branches MUST have compatible types.
*)
function XTree_IfExpr.ResType(): XType;
var
  thenType, elseType: XType;
begin
  if FResType = nil then
  begin
    thenType := ThenExpr.ResType();
    elseType := ElseExpr.ResType();

    if (thenType = nil) or (elseType = nil) then
      ctx.RaiseException('Both branches of an if-expression must return a value', FDocPos);

    FResType := CommonInferredType(ctx, thenType, elseType);
    if FResType = nil then
       ctx.RaiseExceptionFmt(
        'Incompatible types in branches of if-expression: `%s` and `%s` have no common type',
        [thenType.ToString(), elseType.ToString()], FDocPos);
  end;
  Result := FResType;
end;

function XTree_IfExpr.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  boolVar: TXprVar;
  elseJump, endJump: PtrInt;
  finalType: XType;
  ResultStub: XTree_VarStub;
  hwmBranch: Int32;
begin
  finalType := Self.ResType();

  if Dest = NullResVar then
  begin
    Result := ctx.GetTempVar(finalType);
    if finalType.IsManagedType(ctx) then
      Self.Emit(GetInstr(icFILL, [Result, Immediate(finalType.Size()), Immediate(0)]), FDocPos);
  end
  else
    Result := Dest;

  Condition := AsValue(Condition);
  boolVar := Condition.Compile(NullResVar, Flags);
  if not (boolVar.VarType.BaseType = xtBool) then
    ctx.RaiseExceptionFmt('If expression condition must be a boolean, got `%s`', [boolVar.VarType.ToString], Condition.FDocPos);

  elseJump := Self.Emit(GetInstr(icJZ, [boolVar.IfRefDeref(ctx), NullVar]), Condition.FDocPos);

  // Each branch is an assignment as in the source, which has the refcounts, the conversions,
  // and the copy of a whole record that is behind a reference
  hwmBranch := ctx.TempHighWater();
  ResultStub := XTree_VarStub.Create(Result, ctx, ThenExpr.FDocPos);
  ResultStub.VarDecl.IsTemporary := False;

  with XTree_Assign.Create(op_Asgn, ResultStub,
       ThenExpr, ctx, ThenExpr.FDocPos) do
  try
    FSettings := ctx.CurrentSetting(Self.FSettings);
    Compile(NullResVar, Flags);
  finally
    Free;
  end;
  ResultStub.Free;
  ctx.EmitAbandonedTempCleanup(hwmBranch);

  endJump := Self.Emit(GetInstr(icRELJMP, [NullVar]), ThenExpr.FDocPos);
  ctx.PatchJump(elseJump);

  // Else branch
  hwmBranch := ctx.TempHighWater();
  ResultStub := XTree_VarStub.Create(Result, ctx, ElseExpr.FDocPos);
  ResultStub.VarDecl.IsTemporary := False;
  with XTree_Assign.Create(op_Asgn, ResultStub,
       ElseExpr, ctx, ElseExpr.FDocPos) do
  try
    FSettings := ctx.CurrentSetting(Self.FSettings);
    Compile(NullResVar, Flags);
  finally
    Free;
  end;
  ResultStub.Free;
  ctx.EmitAbandonedTempCleanup(hwmBranch);

  ctx.PatchJump(endJump);
end;

function XTree_IfExpr.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Condition.DelayedCompile(Dest, Flags);
  ThenExpr.DelayedCompile(Dest, Flags);
  ElseExpr.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;


// ============================================================================
// XTree_NamedArg - named/keyword argument node: ArgName := Value
//
constructor XTree_NamedArg.Create(AName: string; AValue: XTree_Node;
                                   ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.ArgName := AName;
  Self.Value   := AValue;
end;

function XTree_NamedArg.ResType(): XType;
begin
  if Value <> nil then Result := Value.ResType()
  else Result := nil;
end;

function XTree_NamedArg.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  // Should never be compiled directly - XTree_Invoke.PushArgsToStack
  // extracts named args and reorders before compiling individual values.
  if Value <> nil then Result := Value.Compile(Dest, Flags)
  else Result := NullResVar;
end;

// ============================================================================
// return statement
//
constructor XTree_Return.Create(AExpr: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Expr := AExpr;
end;

function XTree_Return.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  managed: TXprVarList;
  i, n, hwm: Int32;
  PoppedItems: array of TUnwindInfo;
  TopItem: TUnwindInfo;
begin
  Result := NullResVar;
  hwm := ctx.TempHighWater();

  if Self.Expr <> nil then
  begin
    with XTree_Assign.Create(op_Asgn, nil, nil, ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Left  := XTree_Identifier.Create('result', ctx, FDocPos);
      Right := Self.Expr;
      Compile(NullResVar, Flags);
    finally
      Free();
    end;
  end;

  // unwinding for try-finally
  SetLength(PoppedItems, 0);
  while ctx.UnwindStack.Size > 0 do
  begin
    TopItem := ctx.UnwindStack.Data[ctx.UnwindStack.High];
    if TopItem.Kind = ukFunction then
      break;

    TopItem := ctx.UnwindStack.Pop();
    SetLength(PoppedItems, Length(PoppedItems) + 1);
    PoppedItems[High(PoppedItems)] := TopItem;

    if TopItem.Kind = ukExcept then
    begin
      Self.Emit(GetInstr(icDecTry), FDocPos);
    end
    else if TopItem.Kind = ukFinally then
    begin
      Self.Emit(GetInstr(icDecTry), FDocPos);
      ctx.CompileFinally(TopItem, Flags);
    end
    else if (TopItem.Kind = ukHandler) and not (cfNoCollect in Flags) then
      ctx.EmitHandlerDone(TopItem.ExceptionVar);
  end;

  // restore the UnwindStack
  for i := High(PoppedItems) downto 0 do
    ctx.UnwindStack.Add(PoppedItems[i]);

  if ctx.ResultBox <> NullResVar then
    CompileAssign(Self, XTree_VarStub.Create(ctx.ResultSlot, ctx, FDocPos), XTree_VarStub.Create(ctx.ResultBox, ctx, FDocPos), Flags - [cfFunctionBody]);

  if not (cfNoCollect in Flags) then
  begin
    ctx.EmitAbandonedTempCleanup(hwm);
    ctx.EmitLeaveCleanup(ukFunction);
    ctx.EmitScopeCleanupTo(ctx.FunctionScopeLevel());
  end;

  if ctx.IsInsideFunction() or (cfFunctionBody in Flags) then
  begin
    i := Self.Emit(GetInstr(icDecTry, []), FDocPos);
    if Length(ctx.FunctionDecTrys) > 0 then
    begin
      n := Length(ctx.FunctionDecTrys[High(ctx.FunctionDecTrys)]);
      SetLength(ctx.FunctionDecTrys[High(ctx.FunctionDecTrys)], n + 1);
      ctx.FunctionDecTrys[High(ctx.FunctionDecTrys)][n] := i;
    end;
  end;

  Self.Emit(GetInstr(icRET, []), FDocPos);
end;

function XTree_Return.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName());{$ENDIF}
  if Self.Expr <> nil then // bare `return` / `Exit`
    Self.Expr.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;


// ============================================================================
// break statement
//
constructor XTree_Break.Create(ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
end;

function XTree_Break.ToString(offset: string): string;
begin
  Result := offset + _AQUA_ + 'Break' + _WHITE_;
end;

function XTree_Break.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i: Int32;
  PoppedItems: array of TUnwindInfo;
  TopItem: TUnwindInfo;
begin
  // Labeled break targets a specific enclosing loop.
  // TODO: label-aware loop patching, look up the patch registered under LabelName and emit there.
  // For now, labeled and unlabeled break both exit the innermost loop.
  if LabelName <> '' then
    ctx.RaiseExceptionFmt('Labeled break (%s) is not yet supported...', [LabelName], FDocPos);

  // Unwind try-finally before we jump - ensure finally executes correct
  SetLength(PoppedItems, 0);
  while ctx.UnwindStack.Size > 0 do
  begin
    TopItem := ctx.UnwindStack.Data[ctx.UnwindStack.High];

    // Can now catch illegal breaks here
    if TopItem.Kind = ukFunction then
      ctx.RaiseException('break outside of a loop', FDocPos);

    if TopItem.Kind = ukLoop then
      break; // Stop at loop target!

    TopItem := ctx.UnwindStack.Pop();
    SetLength(PoppedItems, Length(PoppedItems) + 1);
    PoppedItems[High(PoppedItems)] := TopItem;

    if TopItem.Kind = ukExcept then
    begin
      Self.Emit(GetInstr(icDecTry), FDocPos);
    end
    else if TopItem.Kind = ukFinally then
    begin
      Self.Emit(GetInstr(icDecTry), FDocPos);
      ctx.CompileFinally(TopItem, Flags);
    end
    else if (TopItem.Kind = ukHandler) and not (cfNoCollect in Flags) then
      ctx.EmitHandlerDone(TopItem.ExceptionVar);
  end;

  // recovery
  for i := High(PoppedItems) downto 0 do
    ctx.UnwindStack.Add(PoppedItems[i]);

  if not (cfNoCollect in Flags) then ctx.EmitLeaveCleanup(ukLoop);

  // Emit the placeholder opcode. The parent loop's RunPatch will find and replace it.
  Self.Emit(GetInstr(icJBREAK, [NullVar]), FDocPos);
  Result := NullResVar;
end;


// ============================================================================
// continue statement
//
constructor XTree_Continue.Create(ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
end;

function XTree_Continue.ToString(offset: string): string;
begin
  Result := offset + _AQUA_ + 'Continue' + _WHITE_;
end;

function XTree_Continue.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i: Int32;
  PoppedItems: array of TUnwindInfo;
  TopItem: TUnwindInfo;
begin
  // Labeled break targets a specific enclosing loop.
  // TODO: label-aware loop patching, look up the patch registered under LabelName and emit there.
  // For now, labeled and unlabeled break both exit the innermost loop.
  if LabelName <> '' then
    ctx.RaiseExceptionFmt('Labeled continue (%s) is not yet supported...', [LabelName], FDocPos);

  // Unwind try-finally before we jump - ensure finally executes correct
  SetLength(PoppedItems, 0);
  while ctx.UnwindStack.Size > 0 do
  begin
    TopItem := ctx.UnwindStack.Data[ctx.UnwindStack.High];

    // Can now catch illegal breaks here
    if TopItem.Kind = ukFunction then
      ctx.RaiseException('break outside of a loop', FDocPos);

    if TopItem.Kind = ukLoop then
      break; // Stop at loop target!

    TopItem := ctx.UnwindStack.Pop();
    SetLength(PoppedItems, Length(PoppedItems) + 1);
    PoppedItems[High(PoppedItems)] := TopItem;

    if TopItem.Kind = ukExcept then
    begin
      Self.Emit(GetInstr(icDecTry), FDocPos);
    end
    else if TopItem.Kind = ukFinally then
    begin
      Self.Emit(GetInstr(icDecTry), FDocPos);
      ctx.CompileFinally(TopItem, Flags);
    end
    else if (TopItem.Kind = ukHandler) and not (cfNoCollect in Flags) then
      ctx.EmitHandlerDone(TopItem.ExceptionVar);
  end;

  // recovery
  for i := High(PoppedItems) downto 0 do
    ctx.UnwindStack.Add(PoppedItems[i]);

  if not (cfNoCollect in Flags) then ctx.EmitLeaveCleanup(ukLoop);

  // Emit the placeholder opcode. The parent loop's RunPatch will find and replace it.
  Self.Emit(GetInstr(icJCONT, [NullVar]), FDocPos);
  Result := NullResVar;
end;

// ============================================================================
// Function declaration
//
// Todo: Handle differnet types of passing parameters
//
constructor XTree_Function.Create(AName: string; AArgNames: TStringArray; ByRef: TPassArgsBy; AArgTypes: XTypeArray; ARet:XType; AProg: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Name     := AName;
  ArgNames := AArgNames;
  ArgPass  := ByRef;
  ArgTypes := AArgTypes;
  RetType  := ARet;
  ProgramBlock := AProg;

  // Not used in express by default
  IsImplementation := False;
  isForwardDecl    := False;

  IsNested := actx.IsInsideFunction();
  SetLength(TypeName, 0);

  PreCompiled := False;
  FullyCompiled := False;
  Extra := 0;

  InternalFlags := [];

  Self.MiniCTX := nil;
end;

destructor XTree_Function.Destroy();
begin
  Self.MiniCTX.Free();
  inherited;
end;

// Note: Returns the return type a function-call, which
// may not really be what we want, that's the restype of invoke, right?
// but if we do `var a := func` what is this restype.. ugh.
//
function XTree_Function.ResType(): XType;
var
  HasUnknownRet: Boolean;
  RetName: string;
begin
  if FResType = nil then
  begin
    HasUnknownRet := (Self.RetType <> nil) and (Self.RetType.BaseType = xtUnknown);
    if HasUnknownRet then RetName := Self.RetType.Name;

    ctx.ResolveToFinalType(Self.RetType);

    if HasUnknownRet and (Self.RetType = nil) then
      ctx.RaiseException(Format(eUndefinedType, [RetName]) + ctx.UnseenNote(RetName) + DidYouMean(RetName, ctx.VisibleTypeNames()), Self.FDocPos);

    FResType := Self.RetType;
  end;
  Result := inherited;
end;

function XTree_Function.ToString(offset:string=''): string;
var i: Int32;
var selfstr: string;
begin
  selfstr := '';
  if SelfType <> nil then selfstr := SelfType.ToString+'.';
  Result := Offset + _AQUA_ +'Func->'+_WHITE_+selfstr+Self.Name+'(';
  for i:=0 to High(Self.ArgNames) do
  begin
    Result += ArgNames[i];
    if i <> High(Self.ArgNames) then Result += ', '
  end;
  Result += LineEnding;
  Result += Self.ProgramBlock.ToString(Offset + '  ') + LineEnding;
  Result += Offset + ')';
end;

(*
  Approach to ref arg:
  Keeps "Reference" compile-time only

  We store a typed Pointer tagged with Reference for the codegen stage:
    At compile-time, if an argument is by-ref, allocate a local variable as usual,
    But instead of storing the value directly, store a pointer (address) into it,

  Then (when codegen sees Reference it will emit):
    On any use except ASGN: emit a DEREF to Temp, use the Temp for the operation
    On store: emit a specialized store operation that dereferences
*)
function XTree_Function.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  method: XType_Method;

  procedure AddSelf();
  var
    i: Int32;
  begin
    if SelfType = nil then
      SelfType := ctx.GetType(TypeName);

    // add 'self' to the formal parameter list.
    SetLength(ArgTypes, Length(ArgTypes)+1);
    SetLength(ArgPass,  Length(ArgPass)+1);
    SetLength(ArgNames, Length(ArgPass)+1);
    for i:=High(ArgTypes)-1 downto 0 do
    begin
      ArgTypes[i+1] := ArgTypes[i];
      ArgPass[i+1]  := ArgPass[i];
      ArgNames[i+1] := ArgNames[i];
    end;
    ArgNames[0] := 'self';
    ArgPass[0]  := pbRef;
    ArgTypes[0] := SelfType;
  end;

  // A plain method with the signature of an inherited virtual one would be
  // silently bypassed by virtual calls (the base version runs instead).
  procedure CheckHidesVirtual();
  var
    Entries: TVMList;
    i: Int32;
    T: XType;
  begin
    // type methods declared outside the class (func TCat.Speak) are static by design
    if not Self.Values.Contains('!classbody') then Exit;
    T := SelfType;
    ctx.ResolveToFinalType(T);
    if not (T is XType_Class) then Exit;
    if not XType_Class(T).VMT.Get(XprCase(Self.Name), Entries) then Exit;
    // compare as if it were virtual (Equals also matches the ClassMethod flag)
    method.ClassMethod := True;
    try
      for i := 0 to Entries.High do
        if Entries.Data[i].MethodDef.Equals(method) then
          ctx.RaiseExceptionFmt('Method `%s` has the signature of a virtual method in an ancestor class: mark it @override', [Self.Name], FDocPos);
    finally
      method.ClassMethod := False;
    end;
  end;

  procedure ExtendClassVMT();
  var
    ClassT: XType_Class;
    RuntimeVMT: TVirtualMethodTable;
    EntryName: string;
    VMTEntries: TVMList;
    NewEntry, UpdatedEntry: TVMItem;
    i,k: Int32;
    VMTIndex: Int32;
    FoundOverride: Boolean;
  begin
    ClassT := SelfType as XType_Class;
    RuntimeVMT := ctx.Intermediate.ClassVMTs.Data[ClassT.ClassID];
    EntryName := XprCase(Self.Name);
    FoundOverride := False;
    if ClassT.VMT.Get(EntryName, VMTEntries) then
    begin
      // A method or overload group with this name exists. Check for a true override.
      for i := 0 to VMTEntries.High do
      begin
        if VMTEntries.Data[i].MethodDef.Equals(method) then
        begin
          // (AnsiString and UnicodeString are one type in Pascal source, so two
          // overloads of one class can be the same: the last one is it)
          if(not Self.Values.Contains('override')) and (not Self.Values.Contains('reintroduce')) and
            not (ClassT.IsPascal and (XType_Method(VMTEntries.Data[i].MethodDef).Params[0] = ClassT)) then
            ctx.RaiseException('Method attempts to override virtual method implicitly', FDocPos);
          // OVERRIDE
          VMTIndex := VMTEntries.Data[i].Index;
          Self.Extra := VMTIndex; // Store VMT index for DelayedCompile

          RuntimeVMT.Methods[VMTIndex] := -1; // Placeholder for now

          // Update the compile-time VMT entry with our new (but equal) signature.
          UpdatedEntry := VMTEntries.Data[i];
          // the body of a method that the class has declared
          if Self.IsImplementation then
          begin
            method.Visibility := XType_Method(UpdatedEntry.MethodDef).Visibility;
            method.UnitDoc    := XType_Method(UpdatedEntry.MethodDef).UnitDoc;
          end;
          UpdatedEntry.MethodDef := method;
          VMTEntries.Data[i] := UpdatedEntry;

          FoundOverride := True;
          break;
        end;
      end;
    end;

    if not FoundOverride then
    begin
      // (every Pascal class can override these: Express's TObject has none to call)
      if Self.Values.Contains('override') and not Self.Values.Contains('override_rtl') and
         not (ClassT.IsPascal and InStrArray(EntryName,
              ['destroy', 'afterconstruction', 'beforedestruction', 'tostring', 'equals', 'gethashcode'])) then
      begin
        // name what the ancestors have, so a near miss in the signature shows
        EntryName := '';
        if ClassT.VMT.Get(XprCase(Self.Name), VMTEntries) then
          for i := 0 to VMTEntries.High do
            EntryName += LineEnding + '  ancestor has: ' + VMTEntries.Data[i].MethodDef.ToString();
        ctx.RaiseException('There is no method in an ancestor class to be overridden: `' +
          method.ToString() + '`' + EntryName, FDocPos);
      end;

      NewEntry.MethodDef := Method;

      NewEntry.Index := 0;
      if ClassT.IsInterface then
        NewEntry.Index := ctx.NewInterfaceSlot(FDocPos)
      else if Self.Name = '!init_defaults' then
        NewEntry.Index := VMT_INIT_SLOT
      else
      begin
        for i := 0 to ClassT.VMT.RealSize - 1 do
          for k := 0 to High(ClassT.VMT.Items[i]) do
            NewEntry.Index += ClassT.VMT.Items[i][k].val.Size;

        // Update the RUNTIME VMT at the new index.
        if NewEntry.Index >= VMT_INIT_SLOT - ctx.InterfaceSlots then
           ctx.RaiseExceptionFmt('Maximum number of virtual methods exceeded for class `%s`', [ClassT.ToString()], FDocPos);
        ClassT.VirtualCount := NewEntry.Index + 1;
      end;

      RuntimeVMT.Methods[NewEntry.Index] := -1;
      Self.Extra := NewEntry.Index;

      // Add it to the COMPILE-TIME VMT list for this name.
      if not ClassT.VMT.Contains(EntryName) then
      begin
        VMTEntries.Init([NewEntry]);
        ClassT.VMT.Add(EntryName, VMTEntries);
      end else
      begin
        VMTEntries := ClassT.VMT[EntryName];
        VMTEntries.Add(NewEntry);
        ClassT.VMT.AddOrModify(EntryName, VMTEntries);
      end;
    end;
  end;

  // --- Builds the arg from the current scope. ---
  procedure AddImpliedNestedArgs();
  var
    capturedNames: TStringArray;
    capturedVar: TXprVar;
    i, oldLen: Int32;
  begin
    capturedNames := ScanFunctionCaptures(Self, ctx);

    oldLen := Length(ArgTypes);
    SetLength(ArgTypes, oldLen + Length(capturedNames));
    SetLength(ArgNames, oldLen + Length(capturedNames));
    SetLength(ArgPass,  oldLen + Length(capturedNames));
    SetLength(ArgBoxed, oldLen + Length(capturedNames));
    SetLength(ArgKnown, oldLen + Length(capturedNames));

    for i := 0 to High(capturedNames) do
    begin
      capturedVar := ctx.TryGetVar(capturedNames[i]);
      ArgTypes[oldLen + i] := capturedVar.VarType;
      ArgNames[oldLen + i] := capturedNames[i];
      ArgBoxed[oldLen + i] := capturedVar.Boxed;
      if capturedVar.KnownValue and (capturedVar.VarType.BaseType = xtPointer) then
        ArgKnown[oldLen + i] := capturedVar.ConstValue;

      // Methods passed by copy (they're code pointers); everything else by ref
      if capturedVar.VarType is XType_Method then
        ArgPass[oldLen + i] := pbCopy
      else
        ArgPass[oldLen + i] := pbRef;
    end;
  end;

  procedure ValidateTypes();
  var
    i: Int32;
    argTypeName: string;
  begin
    for i:=0 to High(Self.ArgTypes) do
    begin
      argTypeName := '???';
      if Self.ArgTypes[i] <> nil then
        argTypeName := Self.ArgTypes[i].Name;

      ctx.ResolveToFinalType(Self.ArgTypes[i]);
      if Self.ArgTypes[i] = nil then
        ctx.RaiseExceptionFmt('Undefined type "%s" at parameter %d (%s)', [argTypeName, i+1, ArgNames[i]], Self.FDocPos);
    end;
  end;

  // The default of a parameter of a generic, when it is known now
  function ConstDefault(Param: Int32; Node: XTree_Node; out Value: TXprVar): Boolean;
  var
    T: XType;
    V: Int64;
  begin
    T := Self.ArgTypes[Param];
    if (ctx.Generating = 0) or (method.Passing[Param] = pbRef) then Exit(False);
    if (T.BaseType in XprIntTypes + XprBoolTypes + XprFloatTypes) and TryConstOrdinal(ctx, Node, V) then
      Value := ctx.RegConst(Constant(V, T.BaseType))
    else if (Node is XTree_Float) and (T.BaseType in XprFloatTypes) then
      Value := ctx.RegConst(Constant(XTree_Float(Node).Value, T.BaseType))
    else if (Node is XTree_Char) and (T.BaseType = xtAnsiChar) then
      Value := Node.Compile(NullVar, [])
    else if (Node is XTree_String) and (T.BaseType = xtAnsiChar) and (Length(XTree_String(Node).StrValue) = 1) then
      Value := ctx.RegConst(Constant(XTree_String(Node).StrValue[1], xtAnsiChar))
    else if (Node is XTree_String) and (T.BaseType = xtAnsiString) then
      Value := ctx.RegConst(XTree_String(Node).StrValue)     // DefaultArg loads it
    else
      Exit(False);
    Value.VarType := T;
    Result := True;
  end;

var
  i, numRealParameters, impliedOffset, userIdx: Int32;
  defName: string;
  defVal, defCompiled: TXprVar;
  VMTEntries: TVMList;
  k: Int32;
  HostName: Variant;
  HostAddr: Pointer;
begin
  if PreCompiled then
    Exit(methodVar);
  Self.UnitID := ctx.CurrentUnit;

  Self.ProcessAnnotations();

  if IsImplementation then
  begin
    ValidateTypes();

    // Attempt to find the forward declaration that was registered during the Class compile phase
    ctx.ResolveToFinalType(SelfType);
    methodVar := ctx.ResolveMethod(Name, ArgTypes, SelfType, RetType, [], FDocPos, nil, False, True);
    // a method of the type that SelfType is a `type` of is another one
    if ctx.DistinctTypes and (methodVar <> NullResVar) and (SelfType <> nil) and
       (methodVar.VarType is XType_Method) and (Length(XType_Method(methodVar.VarType).Params) > 0) and
       (XType_Method(methodVar.VarType).Params[0].DeclAs <> SelfType.DeclAs) then
      methodVar := NullResVar;
    // nor is a routine for another distinct type
    if ctx.DistinctTypes and (methodVar <> NullResVar) and (methodVar.VarType is XType_Method) then
      for k := 0 to High(ArgTypes) do
        if (methodVar <> NullResVar) and (k + Ord(SelfType <> nil) <= High(XType_Method(methodVar.VarType).Params)) and
           (DistinctName(XType_Method(methodVar.VarType).Params[k + Ord(SelfType <> nil)]) <> DistinctName(ArgTypes[k])) then
          methodVar := NullResVar;
    if methodVar <> NullResVar then
    begin
      Self.MethodVar := methodVar;

      // Inherit the VMT Index from the original class registration
      if (SelfType <> nil) and (SelfType is XType_Class) then
      begin
        if (SelfType as XType_Class).VMT.Get(XprCase(Name), VMTEntries) then
          for k := 0 to VMTEntries.High do
            if VMTEntries.Data[k].MethodDef.Equals(XType_Method(methodVar.VarType)) then
              Self.Extra := VMTEntries.Data[k].Index;
      end;

      // Ensure `self` is mapped, and argument order is updated
      if (TypeName <> '') or (SelfType <> nil) then
        AddSelf();

      PreCompiled := True;
      Self.MiniCTX := ctx.GetMiniContext();
      ctx.DelayedNodes += Self;
      Exit(methodVar);
    end;
  end;


  // Ensure 'self' is mapped, and argument order is updated
  if (TypeName <> '') or (SelfType <> nil) then
    AddSelf();


  if Self.Values.Contains('native') and ((self.ProgramBlock <> nil) and (Length(self.ProgramBlock.List) <> 0)) then
  begin
    ctx.RaiseException('Native methods cannot have a program-block', ProgramBlock.FDocPos);
  end;

  {nested method parameters - implied}
  numRealParameters := Length(Self.ArgTypes);
  // At top level only block-scoped variables are captured (plain globals stay
  // globals); ScanFunctionCaptures filters for that.
  if ctx.IsInsideFunction() or
     ((ctx.NameScopeDepth > 0) and (ctx.DetachedCompile = 0)) then
  begin
    AddImpliedNestedArgs();
  end;
  {...}

  ValidateTypes();

  method := XType_Method.Create(Name, ArgTypes, ArgPass, ResType(), SelfType <> nil);
  method.ParamNames     := Self.ArgNames;
  method.HiddenBoxed    := Self.ArgBoxed;
  method.IsNested       := ctx.IsInsideFunction();
  method.NestingLevel   := CTX.Scope;
  method.ClassMethod    := Self.Values.Contains('virtual') or Self.Values.Contains('override'); //cfClassMethod in Flags;
  if method.ClassMethod and not (SelfType is XType_Class) then
    ctx.RaiseException('`virtual` and `override` only apply to methods of a class', FDocPos);
  method.RealParamcount := numRealParameters;
  if not Self.FSettings.NoCallbacks or Self.Values.Contains('native') then
    method.CallingConvention := Self.CallingConvention;
  method.AccessStyle    := EMethodType.mtMethod;
  method.IsAutocast     := Self.Values.Contains('autocast');
  method.IsCtor         := Self.isConstructor;
  method.Visibility     := Self.Visibility;
  if method.Visibility <> fvPublic then method.UnitDoc := FDocPos.Document;

  // properties need flags:
  if Self.isProperty then
  begin
    if method.ReturnType <> nil then method.AccessStyle := EMethodType.mtRead
    else                             method.AccessStyle := EMethodType.mtWrite;
    method.ReadsField := Self.ReadsField;
  end;

  // Compile default expressions into global vars (evaluated once at definition time).
  // Store NullVar for required params (no default).
  // ArgDefaults from the parser has NO self entry; ParamDefaults[i] maps to
  // the full param array (which includes self at index 0 for type methods).
  // Use impliedOffset to bridge the two index spaces.
  impliedOffset := 0;
  if SelfType <> nil then impliedOffset := 1;

  SetLength(method.ParamDefaults, numRealParameters);
  for i := 0 to numRealParameters - 1 do
  begin
    userIdx := i - impliedOffset;  // index into user-declared ArgDefaults
    if (userIdx >= 0) and
       (userIdx < Length(Self.ArgDefaults)) and
       (Self.ArgDefaults[userIdx] <> nil) then
    begin
      // A generic is made where it is first called, and the code that sets the variable
      // runs there: too late for a call that runs before, or never. A constant needs none.
      if ConstDefault(i, Self.ArgDefaults[userIdx], defVal) then
      begin
        method.ParamDefaults[i] := defVal;
        Continue;
      end;

      defName := '__default_' + Name + '_' + ArgNames[i];
      defVal  := TXprVar.Create(Self.ArgTypes[i], 0);
      ctx.RegGlobalVar(defName, defVal, FDocPos);
      // The default lives in the global frame, but the code that sets it and the
      // calls that read it can run inside a routine (a generic made at a call site):
      // address it as a global from everywhere.
      defVal.MemPos := mpGlobal;

      with XTree_Assign.Create(op_Asgn, XTree_VarStub.Create(defVal, ctx, FDocPos), Self.ArgDefaults[userIdx], ctx, FDocPos) do
      try
        Compile(NullResVar, Flags);
      finally
        Free();
      end;

      //defCompiled := Self.ArgDefaults[userIdx].Compile(NullVar, []);
      //ctx.Emit(GetInstr(icMOV, [defVal, defCompiled]), FDocPos, ctx.FSettings);
      method.ParamDefaults[i] := defVal;
    end
    else
      method.ParamDefaults[i] := NullVar;
  end;

  ctx.AddManagedType(method);
  ctx.ResolveToFinalType(XType(method));

  // Address is resolved after compilation as part of linking
  // this variable will be pushed to a list for late resolution.
  methodVar := TXprVar.Create(method, 0);
  method.IsForward := IsForwardDecl;
  ctx.NoteMethod(method);
  i := ctx.RegMethod(Name, methodVar, FDocPos);
  if ctx.IsInsideFunction() and (SelfType = nil) and (ctx.Generating = 0) and (ctx.DetachedCompile = 0) then
    ctx.NoteNested(i);

  // one of the host's own: called directly, there is no body to compile
  if Self.Values.Get('native', HostName) then
  begin
    HostAddr := ctx.HostNative(VarToStr(HostName), FDocPos);
    if HostAddr <> nil then
    begin
      ctx.Variables.Data[i].Addr   := PtrInt(HostAddr);
      ctx.Variables.Data[i].MemPos := mpHeap;
      methodVar     := ctx.Variables.Data[i];
      FullyCompiled := True;
    end;
  end;

  // If this was a class method, we need to update the compile-time VMT entry
  // with the final, complete method type definition.
  if method.ClassMethod and (SelfType <> nil) then
     ctx.ResolveToFinalType(SelfType);

  if method.ClassMethod and (SelfType <> nil) and (SelfType is XType_Class) then
  begin
    ExtendClassVMT();
  end
  else if SelfType <> nil then
    CheckHidesVirtual();

  Result := methodVar;

  Self.MiniCTX  := ctx.GetMiniContext();
  PreCompiled := True;

  if not IsForwardDecl then
    ctx.DelayedNodes += Self
  else
    Self.FullyCompiled := True; // We are done with this
end;

function XTree_Function.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  arg, ptrVar: TXprVar;
  i, ptrIdx, allocFrame: Int32;
  CreationCTX: TMiniContext;
  SelfClass: XType_Class;
  tmpVar: TXprVar;
  tryExceptPatch, handlerStart, decTryIdx: SizeInt;
  firstVar: Int32;
  SavedTemps: array of Int32;
  SavedNames: TStringArray;
  SavedBox, SavedSlot: TXprVar;

  // FFI state
  isNative: Boolean;
  nativeVal: Variant;

  // What error traces call it: TNode.Get for a method
  function TraceName(): string;
  begin
    Result := Name;
    if Result = '' then Exit('lambda');
    if TypeName <> '' then
      Result := TypeName + '.' + Result
    else if ((SelfType is XType_Record) or (SelfType is XType_Class)) and (SelfType.Name <> '') then
      Result := SelfType.Name + '.' + Result;
  end;

  // Parameters that a lambda uses move into a box. A `ref` parameter is the
  // caller's variable, and stays there; but the object of a method is held.
  procedure BoxCaptured();
  var
    i, k, hwm: Int32;
    V: TXprVar;
  begin
    if Length(ctx.LambdaNames) = 0 then Exit;
    hwm := ctx.TempHighWater();
    for i := 0 to High(ArgNames) do
    begin
      if not HasName(ctx.LambdaNames, XprCase(ArgNames[i])) then Continue;
      V := ctx.GetVar(ArgNames[i], FDocPos);
      if V.Boxed then Continue;
      if (ArgPass[i] = pbRef) and not ((i = 0) and (SelfType is XType_Class) and (XprCase(ArgNames[i]) = 'self')) then Continue;
      k := DeclareVar(Self, ArgNames[i], ArgTypes[i], FDocPos);
      CompileAssign(Self, XTree_VarStub.Create(ctx.Variables.Data[k], ctx, FDocPos), XTree_VarStub.Create(V, ctx, FDocPos));
    end;

    if (Self.ResType() <> nil) and HasName(ctx.LambdaNames, 'result') then
    begin
      ctx.ResultSlot := ctx.GetVar('result', FDocPos);
      ctx.ResultBox  := ctx.Variables.Data[DeclareVar(Self, 'result', Self.ResType(), FDocPos)];
    end;
    ctx.EmitAbandonedTempCleanup(hwm); // an exception in the body does not reach them
  end;

  function FFICall(): TXprVar;
  var
    nativeStr, libName, symName: string;
    p, ABI: Int32;
    Consts: string;
    Addr, Structs: Pointer;
    Resolved: Boolean;
    Import: PXprNativeImport;
  begin
    // nativeVal already resolved in outer scope
    nativeStr := VarToStr(nativeVal);
    p := Pos('::', nativeStr);
    if p > 0 then
    begin
      libName := System.Copy(nativeStr, 1, p - 1);
      symName := System.Copy(nativeStr, p + 2, MaxInt);
    end else
    begin
      libName := nativeStr;
      symName := Self.Name;
    end;

    if not FFILoaded() then
      ctx.RaiseException('FFI module is not loaded!');

    Import := AllocMem(SizeOf(TXprNativeImport));
    if libName = HOST_FFI_LIBRARY then
    begin
      Addr     := ctx.HostImport(symName, FDocPos, ABI, Consts);
      Resolved := XprBuildHostImport(Import^, Addr, XType_Method(Self.MethodVar.VarType), TFFIABI(ABI), Consts, Structs);
    end else
      Resolved := XprResolveImport(Import^, libName, symName,
                                   XType_Method(Self.MethodVar.VarType),
                                   StrToABI(XType_Method(Self.MethodVar.VarType).CallingConvention),
                                   Structs);
    if Structs <> nil then
      ctx.Intermediate.AddNativeImport(Structs); // freed with the others
    if not Resolved then
    begin
      Addr := Import^.Func; // it was found
      FreeMem(Import);
      if Addr <> nil then
        ctx.RaiseExceptionFmt('Cannot call `%s`: it takes or returns a packed record by value', [Self.Name], FDocPos);
      ctx.RaiseExceptionFmt('Could not load "%s" from "%s"',
                            [symName, libName], FDocPos);
    end;

    Import^.Waits := Self.Values.Contains('waits');
    ctx.Intermediate.AddNativeImport(Import);
    ctx.NoteNativeImport(Import, libName, symName, Self.MethodVar.VarType);

    Self.Emit(GetInstr(icFFICALL,
      [Immediate(PtrInt(Import), ctx.GetType(xtPointer)),
       Immediate(Length(ArgTypes)),
       Immediate(Ord(Self.ResType() <> nil))]),
      FDocPos);
    Self.Emit(GetInstr(icRET, []), FDocPos);

    // Patch the frame size - same as normal path
    ctx.PatchArg(allocFrame, ia1, ctx.FrameSize());
    Result := NullResVar;
  end;

begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName(), ', Name: ', name);{$ENDIF}
  if FullyCompiled then Exit(NullResVar);
  tryExceptPatch := -1;
  // of a method that stands outside of its class it was only a name until now
  if SelfType <> nil then ctx.ResolveToFinalType(SelfType);

  Self.PushCompilerSetting();
  ctx.OpenSection(skFunction, Self.UnitID);

  isNative := Self.Values.Get('native', nativeVal);

  Flags += InternalFlags;

  if XType_Method(Self.MethodVar.VarType).ClassMethod then
  begin
    SelfClass := XType_Method(Self.MethodVar.VarType).GetClass() as XType_Class;
    ctx.SetFunction(MethodVar.Addr, SelfClass.ClassID, Self.Extra);
  end
  else
    ctx.SetFunction(MethodVar.Addr);

  Self.Emit(GetInstr(icPASS, [ctx.RegConst(TraceName())]), Self.FDocPos);

  ctx.PushCurrentMethod(Self.MethodVar.VarType);
  CreationCTX := ctx.GetMiniContext();
  ctx.SetMiniContext(MiniCTX);
  // a class that was declared after the header of this one is there now
  for i := 0 to High(ArgTypes) do ctx.ResolveToFinalType(ArgTypes[i]);
  ctx.ResolveToFinalType(RetType);
  ctx.ResolveToFinalType(FResType);
  SavedTemps := ctx.StatementTemps;
  ctx.StatementTemps := nil;
  SavedNames := ctx.LambdaNames;
  SavedBox   := ctx.ResultBox;
  SavedSlot  := ctx.ResultSlot;
  ctx.ResultBox := NullResVar;
  ctx.LambdaNames := LambdaCaptures(ProgramBlock, ctx, False);
  Inc(ctx.FunctionCount);
  SetLength(ctx.FunctionChain, Length(ctx.FunctionChain) + 1);
  ctx.FunctionChain[High(ctx.FunctionChain)] := ctx.FunctionCount;
  try
    // scoping
    ctx.IncScope();

    firstVar   := ctx.TempHighWater();
    allocFrame := Self.Emit(GetInstr(icNEWFRAME, [NullVar]), Self.FDocPos);

    // FFI path exits eary - finally block will clean up
    if isNative then
    begin
      Result := FFICall();
      Exit;
    end;

    for i:=High(ArgTypes) downto 0 do
    begin
      if (ArgPass[i] = pbRef) then
      begin
        // XXX
        ptrVar := ctx.RegVar(ArgNames[i], ctx.GetType(xtPointer), Self.FDocPos, ptrIdx);
        ctx.Variables.Data[ptrIdx].Reference := True;
        ctx.Variables.Data[ptrIdx].VarType   := ArgTypes[i];
        ctx.Variables.Data[ptrIdx].Boxed     := (i <= High(ArgBoxed)) and ArgBoxed[i];
        if (i <= High(ArgKnown)) and (ArgKnown[i] <> 0) then
        begin
          ctx.Variables.Data[ptrIdx].KnownValue := True;
          ctx.Variables.Data[ptrIdx].ConstValue := ArgKnown[i];
        end;
        ptrVar := ctx.Variables.Data[ptrIdx];
        Self.Emit(GetInstr(icPOPH, [ptrVar, Immediate(ptrVar.VarType.Size)]), Self.FDocPos); // the size: for the JIT
      end else
      begin
        // Note: Trigger IncRef here by using a temp, then assigning to var
        //       Instead of caller handled.
        arg := ctx.RegVar(ArgNames[i], ArgTypes[i], Self.FDocPos);
        if arg.IsManaged(ctx) then
        begin
          tmpVar := ctx.GetTempVar(arg.VarType);
          Self.Emit(GetInstr(icPOP, [Immediate(arg.VarType.Size), tmpVar]), FDocPos);

          // Assign triggers refcounting and cleanup, we disable cleanup though
          with XTree_Assign.Create(op_Asgn, nil, nil, ctx, FDocPos) do
          try
            FSettings := ctx.CurrentSetting(Self.FSettings);
            Left  := XTree_VarStub.Create(Arg, ctx, fdocpos);
            Right := XTree_VarStub.Create(tmpVar, ctx, fdocpos);
            Compile(NullResVar, [cfNoCollect]); // we dont need to collect
          finally;
            Free();
          end;
        end else
        begin
          Self.Emit(GetInstr(icPOP, [Immediate(arg.VarType.Size), arg]), FDocPos);
        end;
        InitStaticSlot(Self, arg);
      end;
    end;

    // result variable [reference]
    if Self.ResType() <> nil then
    begin
      ptrVar := ctx.RegVar('result', ctx.GetType(xtPointer), Self.FDocPos, ptrIdx);
      ctx.Variables.Data[ptrIdx].Reference := True;
      ctx.Variables.Data[ptrIdx].VarType   := Self.ResType();
      ptrVar := ctx.Variables.Data[ptrIdx];
      Self.Emit(GetInstr(icPOPH, [ptrVar, Immediate(ptrVar.VarType.Size)]), Self.FDocPos);
    end;

    tryExceptPatch := Self.Emit(GetInstr(icIncTry, [NullVar]), Self.FDocPos);
    SetLength(ctx.FunctionDecTrys, Length(ctx.FunctionDecTrys) + 1);

    if ProgramBlock = nil then
      RaiseException('Found declared function without a body', Self.FDocPos);

    ctx.UnwindStack.Data[ctx.UnwindStack.High].FirstVar := ctx.TempHighWater(); // past the parameters
    BoxCaptured();
    ProgramBlock.Compile(NullResVar, Flags + [cfFunctionBody]);

    with XTree_Return.Create(nil, FContext, ctx.CurrentDocPos()) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Compile(NullResVar, Flags + [cfFunctionBody]);
    finally
      Free();
    end;

    // Exception entry - try frame already popped by VM when jumping here
    ctx.PatchArg(tryExceptPatch, ia1, ctx.CodeSize());
    handlerStart := ctx.CodeSize();
    if not (cfNoCollect in Flags) then
    begin
      ctx.EmitFinalizeScope(Flags);
      ctx.EmitRaisedTempCleanup(firstVar);
    end;

    // Nothing to clean up: the function needs no try frame of its own. An
    // exception then unwinds straight to the caller's handler, which cuts
    // the call stack back to the depth its IncTry recorded. This saves an
    // IncTry and a DecTry on every call.
    if ctx.CodeSize() = handlerStart then
    begin
      ctx.Intermediate.Code.Data[tryExceptPatch].Code  := icERROR;
      ctx.Intermediate.Code.Data[tryExceptPatch].nArgs := 0;
      for i := 0 to High(ctx.FunctionDecTrys[High(ctx.FunctionDecTrys)]) do
      begin
        decTryIdx := ctx.FunctionDecTrys[High(ctx.FunctionDecTrys)][i];
        ctx.Intermediate.Code.Data[decTryIdx].Code  := icERROR;
        ctx.Intermediate.Code.Data[decTryIdx].nArgs := 0;
      end;
    end;
    Self.Emit(GetInstr(icRET_RAISE, []), Self.FDocPos);

    ctx.PatchArg(allocFrame, ia1, ctx.FrameSize());
    ctx.NoteFrameVars(allocFrame, firstVar);
  finally
    if (tryExceptPatch >= 0) and (Length(ctx.FunctionDecTrys) > 0) then
      SetLength(ctx.FunctionDecTrys, Length(ctx.FunctionDecTrys) - 1);
    ctx.DecScope();
    ctx.SetMiniContext(CreationCTX);
    CreationCTX.Free();
    ctx.StatementTemps := SavedTemps;
    ctx.LambdaNames := SavedNames;
    ctx.ResultBox   := SavedBox;
    ctx.ResultSlot  := SavedSlot;
    ctx.PopCurrentMethod();
    ctx.CloseSection();
    Self.PopCompilerSetting();
    FullyCompiled := True;
  end;

  Result := NullResVar;
end;



// ============================================================================
// Generic function magic
//
constructor XTree_GenericFunction.Create(AMethod: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.GenericFunction := AMethod as XTree_Function;
end;

function XTree_GenericFunction.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var Existing: XTree_Node;
begin
  // Register the generic template. TypeParams are already stored on GenericFunction.
  // A generic of the same name declared before stays reachable as an overload.
  if ctx.GenericMap.Get(XprCase(Self.GenericFunction.Name), Existing) and
     (Existing <> Self) and (Self.PrevOverload = nil) then
    Self.PrevOverload := XTree_GenericFunction(Existing);
  ctx.GenericMap[XprCase(Self.GenericFunction.Name)] := Self;
  Self.UnitID := ctx.DeclaringUnit();
  if ctx.SystemDecl then Self.IsSystem := True;
  ctx.NoteTemplate(Self);
  Result := NullResVar;
end;

// n arguments fit: no more than the parameters, the rest with defaults
function XTree_GenericFunction.AcceptsArgCount(n: Int32): Boolean;
var i: Int32;
begin
  Result := False;
  if n > Length(GenericFunction.ArgTypes) then Exit;
  for i := n to High(GenericFunction.ArgTypes) do
    if (i > High(GenericFunction.ArgDefaults)) or (GenericFunction.ArgDefaults[i] = nil) then Exit;
  Result := True;
end;

// the newest overload that takes n arguments, else this one (which then reports)
function XTree_GenericFunction.OverloadFor(n: Int32): XTree_GenericFunction;
var G: XTree_GenericFunction; Guard: Int32;
begin
  G := Self;
  Guard := 0;
  while (G <> nil) and (Guard < 64) do
  begin
    if ctx.UnitInSight(G.UnitID) and G.AcceptsArgCount(n) then Exit(G);
    G := G.PrevOverload;
    Inc(Guard);
  end;
  Result := Self;
end;

// Does each constrained type param (<T:numeric>) fit what the arguments bind it to,
// and is there a typed pointer for each ^T?
// A param that cannot be bound here counts as fitting; CopyMethod reports on it.
function XTree_GenericFunction.ConstraintsFit(ASelfType: XType; const ArgTypes: XTypeArray): Boolean;

  function Bind(Pattern, Concrete: XType; const Key: string): XType;
  begin
    Result := nil;
    if (Pattern = nil) or (Concrete = nil) then Exit;
    if Pattern.BaseType = xtUnknown then
    begin
      if XprCase(Pattern.Name) = Key then Result := Concrete;
      Exit;
    end;
    if (Pattern is XType_Array) and (Concrete is XType_Array) and
       (XType_Array(Pattern).ItemType <> nil) then
      Result := Bind(XType_Array(Pattern).ItemType, XType_Array(Concrete).ItemType, Key)
    else if (Pattern.BaseType = xtPointer) and (Concrete.BaseType = xtPointer) then
      Result := Bind(XType_Pointer(Pattern).ItemType, XType_Pointer(Concrete).ItemType, Key);
  end;

var
  i, j: Int32;
  Key, C: string;
  T: XType;
  F: XTree_Function;
begin
  Result := True;
  F := GenericFunction;
  for j := 0 to Min(High(ArgTypes), High(F.ArgTypes)) do
    if (F.ArgTypes[j] <> nil) and (F.ArgTypes[j].BaseType = xtPointer) and
       (XType_Pointer(F.ArgTypes[j]).ItemType <> nil) and
       (XType_Pointer(F.ArgTypes[j]).ItemType.BaseType = xtUnknown) and (ArgTypes[j] <> nil) and
       ((ArgTypes[j].BaseType <> xtPointer) or (XType_Pointer(ArgTypes[j]).ItemType = nil)) then Exit(False);
  for i := 0 to High(F.TypeParams) do
    begin
      if (i > High(F.TypeConstraints)) or (F.TypeConstraints[i] = '') then Continue;
      C := XprCase(F.TypeConstraints[i]);
      Key := XprCase(F.TypeParams[i]);
      T := nil;
      if (F.SelfType <> nil) and (ASelfType <> nil) then T := Bind(F.SelfType, ASelfType, Key);
      for j := 0 to Min(High(ArgTypes), High(F.ArgTypes)) do
        if T = nil then T := Bind(F.ArgTypes[j], ArgTypes[j], Key);
      if (T = nil) and (ASelfType is XType_Array) then T := XType_Array(ASelfType).ItemType;
      if T = nil then Continue;
      if (C = 'numeric') and not ((T is XType_Numeric) and not (T is XType_Pointer)) then Exit(False);
      if (C = 'array') and not (T is XType_Array) then Exit(False);
      if (C = 'class') and not (T is XType_Class) then Exit(False);
      if (C = 'pointer') and (T.BaseType <> xtPointer) then Exit(False);
    end;
end;

// the newest overload that takes these arguments and whose constraints they meet,
// else the newest that takes as many (which then reports)
function XTree_GenericFunction.OverloadForArgs(ASelfType: XType; const ArgTypes: XTypeArray): XTree_GenericFunction;
var G: XTree_GenericFunction; Guard: Int32; AnySelfFits: Boolean;

  // func array.First<T>: only an array is its self
  function SelfFits(F: XTree_Function): Boolean;
  var C: string;
  begin
    Result := True;
    if (F.SelfType = nil) or (ASelfType = nil) or (F.SelfType.BaseType <> xtUnknown) then Exit;
    C := XprCase(F.SelfType.Name);
    if C = 'array' then Result := ASelfType is XType_Array
    else if C = 'class' then Result := ASelfType is XType_Class
    else if C = 'numeric' then Result := (ASelfType is XType_Numeric) and not (ASelfType is XType_Pointer);
  end;

begin
  // a method call on a self no overload takes: not this generic at all
  if ASelfType <> nil then
  begin
    AnySelfFits := False;
    G := Self;
    Guard := 0;
    while (G <> nil) and (Guard < 64) do
    begin
      if ctx.UnitInSight(G.UnitID) and (G.GenericFunction.SelfType <> nil) and SelfFits(G.GenericFunction) then AnySelfFits := True;
      G := G.PrevOverload;
      Inc(Guard);
    end;
    if not AnySelfFits then Exit(nil);
  end;

  G := Self;
  Guard := 0;
  while (G <> nil) and (Guard < 64) do
  begin
    if ctx.UnitInSight(G.UnitID) and G.AcceptsArgCount(Length(ArgTypes)) and
       ((G.GenericFunction.SelfType <> nil) = (ASelfType <> nil)) and
       SelfFits(G.GenericFunction) and G.ConstraintsFit(ASelfType, ArgTypes) then Exit(G);
    G := G.PrevOverload;
    Inc(Guard);
  end;
  if ASelfType = nil then Exit(OverloadFor(Length(ArgTypes)));

  // arr.Max(1, 2) is no call of the routine Max<T>(x, y)
  Result := nil;
  G := Self;
  Guard := 0;
  while (G <> nil) and (Guard < 64) do
  begin
    if ctx.UnitInSight(G.UnitID) and G.AcceptsArgCount(Length(ArgTypes)) and
       (G.GenericFunction.SelfType <> nil) and SelfFits(G.GenericFunction) then Exit(G);
    G := G.PrevOverload;
    Inc(Guard);
  end;
end;

function XTree_GenericFunction.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := NullResVar; (* nothing *)
end;

// var x:=Function(arg): returntype
// Function(arg): returntype
function XTree_GenericFunction.CopyMethod(ArgTypes: XTypeArray; ASelfType, ARetType: XType;
                                           ExplicitParams: XTypeArray; Docpos: TDocPos): XTree_Function;
var
  i: Int32;
  SubstMap: specialize TDictionary<string, XType>;
  TypeParams: TStringArray;

  // Is this name a legacy constraint (accepts any value, just validates)?
  function IsConstraint(const Name: string): Boolean;
  begin
    Result := (Name = 'type') or (Name = 'array') or
              (Name = 'class') or (Name = 'numeric');
  end;

  // Validate a legacy constraint against a concrete type.
  procedure CheckConstraint(const Name: string; ArgType: XType);
  var
    msg: string;
  begin
    if ArgType = nil then Exit;
    case Name of
      'array':
        if not (ArgType is XType_Array) then
          ctx.RaiseExceptionFmt(
            'Generic constraint <array>: expected an array type, got `%s`',
            [ArgType.ToString()], DocPos);
      'class':
        if not (ArgType is XType_Class) then
          ctx.RaiseExceptionFmt(
            'Generic constraint <class>: expected a class type, got `%s`',
            [ArgType.ToString()], DocPos);
      'numeric':
        begin
          // XType_String/Array/Class/Method all inherit XType_Numeric through
          // XType_Pointer - they must be explicitly excluded.
          // Only plain numeric scalar types (int, float, char, bool) are allowed.
          if (ArgType is XType_Pointer) or           // excludes array/string/class/method/pointer
             not (ArgType is XType_Numeric) then
            ctx.RaiseExceptionFmt(
              'Generic constraint <numeric>: expected a numeric scalar type, got `%s`',
              [ArgType.ToString()], DocPos);
        end;
      'pointer':
        if ArgType.BaseType <> xtPointer then
          ctx.RaiseExceptionFmt(
            'Generic constraint <pointer>: expected a pointer type, got `%s`',
            [ArgType.ToString()], DocPos);
      // 'type' accepts anything - no check needed
    end;
  end;

  // Walk Template vs ArgType to populate SubstMap.
  procedure Learn(Template, ArgType: XType);
  var
    key: string;
    existing: XType;
    TM: XType_Method;
    AM: XType_Method;
    j: Int32;
  begin
    if Template = nil then Exit;
    if ArgType  = nil then Exit;

    if Template.BaseType = xtUnknown then
    begin
      key := XprCase(Template.Name);

      if IsConstraint(key) then
      begin
        CheckConstraint(key, ArgType);
        Exit;
      end;

      // Named type param: record if not yet resolved
      if SubstMap.Get(key, existing) then
      begin
        if existing = nil then
          SubstMap[key] := ArgType;
      end;
      Exit;
    end;

    // array of T from a static array (passed as an open array), array[N] of T
    if ((Template is XType_Array) or (Template is XType_StaticArray)) and (ArgType is XType_StaticArray) then
    begin
      if Template is XType_Array then
        Learn(XType_Array(Template).ItemType, XType_StaticArray(ArgType).ItemType)
      else
        Learn(XType_StaticArray(Template).ItemType, XType_StaticArray(ArgType).ItemType);
      Exit;
    end;

    // array of T → recurse into item type
    if (Template is XType_Array) and (ArgType is XType_Array) then
    begin
      Learn(XType_Array(Template).ItemType, XType_Array(ArgType).ItemType);
      Exit;
    end;

    // ^T → recurse into the pointee
    if (Template.BaseType = xtPointer) and (Template is XType_Pointer) and
       (XType_Pointer(Template).ItemType <> nil) and
       (ArgType.BaseType = xtPointer) and (ArgType is XType_Pointer) and
       (XType_Pointer(ArgType).ItemType <> nil) then
    begin
      Learn(XType_Pointer(Template).ItemType, XType_Pointer(ArgType).ItemType);
      Exit;
    end;

    // func(T): U → recurse into params and return type
    // Handles both XType_Method and XType_Lambda (lambda wraps a method)
    if (Template is XType_Method) and (ArgType is XType_Method) then
    begin
      TM := XType_Method(Template);
      AM := XType_Method(ArgType);
      Learn(TM.ReturnType, AM.ReturnType);
      for j := 0 to High(TM.Params) do
        if j <= High(AM.Params) then
          Learn(TM.Params[j], AM.Params[j]);
      Exit;
    end;

    // Lambda wraps a method at field index 0
    if (Template is XType_Lambda) and (ArgType is XType_Method) then
    begin
      TM := XType_Lambda(Template).FieldTypes.Data[0] as XType_Method;
      Learn(TM, ArgType);
      Exit;
    end;
  end;

  // Resolve a template type using SubstMap.
  function Resolve(Template: XType; FallbackArg: XType): XType;
  var
    key: string;
    concrete, inner, newRet: XType;
    TM: XType_Method;
    newParams: XTypeArray;
    newPassing: TPassArgsBy;
    changed: Boolean;
    j: Int32;
    lam: XType_Lambda;
    newFN: XStringList;
    newFT: XTypeList;
  begin
    if Template = nil then Exit(FallbackArg);

    if Template.BaseType = xtUnknown then
    begin
      key := XprCase(Template.Name);

      if IsConstraint(key) then
        if FallbackArg <> nil then
          Exit(FallbackArg)
        else
          Exit(Template);

      if SubstMap.Get(key, concrete) then
      begin
        if concrete <> nil then Exit(concrete);
        // Unresolved - bind now from fallback (e.g. return type T)
        if FallbackArg <> nil then
        begin
          SubstMap[key] := FallbackArg;
          Exit(FallbackArg);
        end;
      end;

      // An ordinary type: that one, and not whatever the first call passed. The
      // lambda of one call uses other variables than that of the next
      concrete := ctx.GetType(Template.Name);
      if (concrete <> nil) and (concrete.BaseType <> xtUnknown) then Exit(concrete);

      // Not a type param, not a constraint - could be a generic type name
      // used as a self type placeholder (e.g. xtUnknown('TArray') for
      // func TArray<T>.Append). Use the concrete actual type as fallback.
      if FallbackArg <> nil then Exit(FallbackArg);

      Exit(Template); // still unresolved
    end;

    // Recurse into array of T
    if Template is XType_Array then
    begin
      if (FallbackArg is XType_Array) then
        inner := Resolve(XType_Array(Template).ItemType, XType_Array(FallbackArg).ItemType)
      else
        inner := Resolve(XType_Array(Template).ItemType, nil);

      if inner <> XType_Array(Template).ItemType then
      begin
        Result := XType_Array.Create(inner);
        ctx.AddManagedType(Result);
        Exit;
      end;
      Result := Template;
      Exit;
    end;

    // Recurse into ^T
    if (Template.BaseType = xtPointer) and (Template is XType_Pointer) and
       (XType_Pointer(Template).ItemType <> nil) then
    begin
      if (FallbackArg <> nil) and (FallbackArg.BaseType = xtPointer) and
         (FallbackArg is XType_Pointer) then
        inner := Resolve(XType_Pointer(Template).ItemType, XType_Pointer(FallbackArg).ItemType)
      else
        inner := Resolve(XType_Pointer(Template).ItemType, nil);

      if inner <> XType_Pointer(Template).ItemType then
      begin
        Result := XType_Pointer.Create(inner);
        ctx.AddManagedType(Result);
        Exit;
      end;
      Result := Template;
      Exit;
    end;

    // Recurse into func(T): U - substitute T and U inside method types
    if Template is XType_Method then
    begin
      TM := XType_Method(Template);
      newRet := Resolve(TM.ReturnType, nil);
      changed := newRet <> TM.ReturnType;

      SetLength(newParams,  Length(TM.Params));
      SetLength(newPassing, Length(TM.Passing));
      for j := 0 to High(TM.Params) do
      begin
        newParams[j]  := Resolve(TM.Params[j], nil);
        newPassing[j] := TM.Passing[j];
        if newParams[j] <> TM.Params[j] then changed := True;
      end;

      if changed then
      begin
        Result := XType_Method.Create(TM.Name, newParams, newPassing, newRet, TM.TypeMethod);
        XType_Method(Result).ParamNames      := TM.ParamNames;
        XType_Method(Result).RealParamcount  := TM.RealParamcount;
        XType_Method(Result).CallingConvention := TM.CallingConvention;
        XType_Method(Result).ParamDefaults   := TM.ParamDefaults;
        XType_Method(Result).ClassMethod     := TM.ClassMethod;
        XType_Method(Result).AccessStyle     := TM.AccessStyle;
        XType_Method(Result).ReadsField      := TM.ReadsField;
        XType_Method(Result).IsNested        := TM.IsNested;
        XType_Method(Result).NestingLevel    := TM.NestingLevel;
        XType_Method(Result).IsAutocast      := TM.IsAutocast;
        XType_Method(Result).Visibility      := TM.Visibility;
        XType_Method(Result).UnitDoc         := TM.UnitDoc;
        ctx.AddManagedType(Result);
        Exit;
      end;
      Result := Template;
      Exit;
    end;

    // Lambda is a fat function - resolve its inner method type (field 0).
    // Fields 1+ (size: Int, args: closurearray) never contain type params.
    if Template is XType_Lambda then
    begin
      lam := XType_Lambda(Template);
      TM := lam.FieldTypes.Data[0] as XType_Method;
      inner := XType(Resolve(TM, nil));
      if inner <> XType(TM) then
      begin
        newFN.Init([]);
        newFT.Init([]);
        for j := 0 to lam.FieldTypes.High do
        begin
          newFN.Add(lam.FieldNames.Data[j]);
          if j = 0 then newFT.Add(inner)
          else          newFT.Add(lam.FieldTypes.Data[j]);
        end;
        Result := XType_Lambda.Create(newFN, newFT);
        ctx.AddManagedType(Result);
        Exit;
      end;
      Result := Template;
      Exit;
    end;

    Result := Template;
  end;


var
  callsiteArg, elemType,stillUnbound,bound,resolved: XType;
  constraint: string;
  canBind: Boolean;
  declCount, slot: Int32;
  body: XTree_ExprList;
begin
  TypeParams := Self.GenericFunction.TypeParams;

  SubstMap := specialize TDictionary<string, XType>.Create(@HashStr);
  try
    // 1. Pre-populate named type params as unresolved (nil)
    for i := 0 to High(TypeParams) do
      SubstMap[XprCase(TypeParams[i])] := nil;

    // 2. If explicit params were supplied (Method<Int>(...)), bind them directly
    //    and validate against constraints.
    if Length(ExplicitParams) > 0 then
    begin
      if Length(ExplicitParams) <> Length(TypeParams) then
        ctx.RaiseException(
          Format('Generic `%s` expects %d type parameter(s), got %d.',
                 [Self.GenericFunction.Name, Length(TypeParams), Length(ExplicitParams)]),
          DocPos);
      for i := 0 to High(TypeParams) do
      begin
        SubstMap[XprCase(TypeParams[i])] := ExplicitParams[i];
        // Validate constraint if one was declared: <T:numeric>
        if (i <= High(Self.GenericFunction.TypeConstraints)) and
           (Self.GenericFunction.TypeConstraints[i] <> '') then
          CheckConstraint(Self.GenericFunction.TypeConstraints[i], ExplicitParams[i]);
      end;

      // For array extension methods: if a param would be inferred from the
      // element type (it's element-bound), the explicit value must match.
      // e.g. arr.QuickSort<Double> where arr: array of Int is wrong.
      if ASelfType is XType_Array then
      begin
        elemType := XType_Array(ASelfType).ItemType;
        for i := 0 to High(TypeParams) do
        begin
          constraint := '';
          if i <= High(Self.GenericFunction.TypeConstraints) then
            constraint := XprCase(Self.GenericFunction.TypeConstraints[i]);

          // Same canBind logic as step 3a - does this param bind from elem type?
          canBind :=
            (constraint = '')      or
            (constraint = 'type')  or
            ((constraint = 'numeric') and (elemType is XType_Numeric) and not (elemType is XType_Pointer)) or
            ((constraint = 'array')   and (elemType is XType_Array)) or
            ((constraint = 'class')   and (elemType is XType_Class)) or
            ((constraint = 'pointer') and (elemType.BaseType = xtPointer));

          if canBind and not ExplicitParams[i].Equals(elemType) then
            ctx.RaiseExceptionFmt(
              'Explicit type `%s` for `<%s>` conflicts with the array element type `%s`. ' +
              'This parameter is bound to the element type of the array.',
              [ExplicitParams[i].ToString(), TypeParams[i], elemType.ToString()],
              DocPos);
        end;
      end;
    end
    else
    begin
      // 3. Infer: learn from self type and arguments
      // fewer arguments are fine when the rest have defaults
      if (Length(ArgTypes) > Length(Self.GenericFunction.ArgTypes)) then
        ctx.RaiseException('Unmatched generic function: incorrect number of arguments.', DocPos);
      for i := Length(ArgTypes) to High(Self.GenericFunction.ArgTypes) do
        if (i > High(Self.GenericFunction.ArgDefaults)) or
           (Self.GenericFunction.ArgDefaults[i] = nil) then
          ctx.RaiseException('Unmatched generic function: incorrect number of arguments.', DocPos);

      if (Self.GenericFunction.SelfType <> nil) and (ASelfType <> nil) then
        Learn(Self.GenericFunction.SelfType, ASelfType);

      for i := 0 to High(ArgTypes) do
        Learn(Self.GenericFunction.ArgTypes[i], ArgTypes[i]);

      // 3a. For array extension methods, bind any still-unresolved type params
      //     from the self array's element type.
      //     e.g. arr.QuickSort<T:numeric>() - T never appears in arg types,
      //     but the intent is T = element type of arr.
      if (ASelfType is XType_Array) then
      begin
        elemType := XType_Array(ASelfType).ItemType;
        for i := 0 to High(TypeParams) do
        begin
          if SubstMap.Get(XprCase(TypeParams[i]), stillUnbound) and (stillUnbound = nil) then
          begin
            // Verify constraint is satisfied by the element type before binding
            constraint := '';
            if i <= High(Self.GenericFunction.TypeConstraints) then
              constraint := XprCase(Self.GenericFunction.TypeConstraints[i]);
            canBind :=
              (constraint = '')        or
              (constraint = 'type')    or
              ((constraint = 'numeric') and (elemType is XType_Numeric) and not (elemType is XType_Pointer)) or
              ((constraint = 'array')   and (elemType is XType_Array))  or
              ((constraint = 'class')   and (elemType is XType_Class))  or
              ((constraint = 'pointer') and (elemType.BaseType = xtPointer));
            if canBind then
              SubstMap[XprCase(TypeParams[i])] := elemType;
          end;
        end;
      end;

      // 3b. After inference, check that all named type params were resolved.
      //     Params that appear only in the return type can't be inferred.
      for i := 0 to High(TypeParams) do
      begin
        if SubstMap.Get(XprCase(TypeParams[i]), bound) and (bound = nil) then
          ctx.RaiseExceptionFmt(
            'Cannot infer type parameter `%s` for generic `%s`. ' +
            'Specify it explicitly: %s<%s>(...)',
            [TypeParams[i], Self.GenericFunction.Name,
             Self.GenericFunction.Name, TypeParams[i]],
            DocPos);
      end;

      // 3c. Validate constraints against the inferred types.
      for i := 0 to High(TypeParams) do
      begin
        if (i > High(Self.GenericFunction.TypeConstraints)) then Break;
        if Self.GenericFunction.TypeConstraints[i] = '' then Continue;
        if SubstMap.Get(XprCase(TypeParams[i]), bound) and (bound <> nil) then
          CheckConstraint(Self.GenericFunction.TypeConstraints[i], bound);
      end;
    end;

    // 4. Clone the AST
    Result := XTree_Function.Create(
      Self.GenericFunction.Name,
      Self.GenericFunction.ArgNames,
      Self.GenericFunction.ArgPass,
      [],
      Self.GenericFunction.RetType,
      Self.GenericFunction.ProgramBlock.Copy() as XTree_ExprList,
      FContext,
      FDocPos
    );
    Result.SingleExpression := Self.GenericFunction.SingleExpression;
    Result.ArgDefaults      := CopyNodeArray(Self.GenericFunction.ArgDefaults);
    Result.CallingConvention:= Self.GenericFunction.CallingConvention;
    Result.Annotations      := Self.GenericFunction.Annotations;
    Result.FSettings        := Self.GenericFunction.FSettings;
    Result.TypeParams       := TypeParams;
    Result.TypeConstraints  := Self.GenericFunction.TypeConstraints;

    // 4b. Prepend `type T = Int8` declarations for every resolved type param.
    //     XTree_TypeDecl.Compile calls ctx.AddType, so T becomes a real type
    //     for the duration of this specialization's body compilation.
    //     This handles `var tmp: T`, casts, etc. with zero changes to DelayedCompile.
    declCount := 0;
    for i := 0 to High(TypeParams) do
    begin
      if SubstMap.Get(XprCase(TypeParams[i]), resolved) and (resolved <> nil) then
        Inc(declCount);
    end;

    if declCount > 0 then
    begin
      body := Result.ProgramBlock;
      // Shift existing statements right to make room at the front
      OpenNodes(body.List, 0, declCount);
      // Insert one XTree_TypeDecl per resolved param at the front
      slot := 0;
      for i := 0 to High(TypeParams) do
      begin
        if SubstMap.Get(XprCase(TypeParams[i]), resolved) and (resolved <> nil) then
        begin
          body.List[slot] := XTree_TypeDecl.Create(
            TypeParams[i], resolved, FContext, FDocPos);
          Result.TypeArgs += resolved;
          Inc(slot);
        end;
      end;
    end;

    // 5. Resolve SelfType
    Result.SelfType := nil;
    if Self.GenericFunction.SelfType <> nil then
      Result.SelfType := Resolve(Self.GenericFunction.SelfType, ASelfType);

    // 6. Resolve argument types.
    //    Iterate over the TEMPLATE's arg count, not the callsite ArgTypes length.
    //    When called from specialize(...) ArgTypes is empty, but SubstMap already
    //    has all bindings from ExplicitParams
    SetLength(Result.ArgTypes, Length(Self.GenericFunction.ArgTypes));
    for i := 0 to High(Self.GenericFunction.ArgTypes) do
    begin
      callsiteArg := nil;
      if i <= High(ArgTypes) then callsiteArg := ArgTypes[i];
      Result.ArgTypes[i] := Resolve(Self.GenericFunction.ArgTypes[i], callsiteArg);
    end;

    // 7. Resolve return type
    if Self.GenericFunction.RetType <> nil then
    begin
      Result.RetType := Resolve(Self.GenericFunction.RetType, ARetType);
      if Result.RetType = nil then
        ctx.RaiseException(
          'Could not resolve return type for generic `' + Self.GenericFunction.Name + '`', DocPos);
    end;

  finally
    SubstMap.Free;
  end;
end;


// ============================================================================
// specialize FuncName<ConcreteType1, ...>
// In expression: forces specialization of a generic function, returns method ptr.
// In type position: type TA = specialize TMap<Int, String>
//
constructor XTree_Specialize.Create(AFuncName: string; ATypes: XTypeArray;
                                     ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.FuncName             := AFuncName;
  Self.ExplicitTypes        := ATypes;
  Self.IsTypeSpecialization := False;
  Self.ConcreteTypeName     := '';
end;

constructor XTree_Specialize.CreateTypeSpec(AConcreteTypeName, ASourceName: string;
                                             ATypes: XTypeArray;
                                             ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.FuncName             := ASourceName;
  Self.ExplicitTypes        := ATypes;
  Self.IsTypeSpecialization := True;
  Self.ConcreteTypeName     := AConcreteTypeName;
end;

function XTree_Specialize.ResType(): XType;
var
  MethodVar: TXprVar;
begin
  if IsTypeSpecialization then
  begin
    // Return the concrete class/type produced (or already cached)
    Result := ctx.SpecializeType(FuncName, ConcreteTypeName, ExplicitTypes, FDocPos);
    Exit;
  end;

  MethodVar := ctx.ResolveMethod(FuncName, [], nil, nil, ExplicitTypes, FDocPos);
  if MethodVar <> NullResVar then
    Result := MethodVar.VarType
  else
    Result := nil;
end;

function XTree_Specialize.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  MethodVar:    TXprVar;
  ConcreteType: XType;
  mangledName:  string;
  i:            Int32;
  template:     XTree_Node;
begin
  if IsTypeSpecialization then
  begin
    // Specialize the generic type and register it under ConcreteTypeName.
    ConcreteType := ctx.SpecializeType(FuncName, ConcreteTypeName, ExplicitTypes, FDocPos);

    if ConcreteType = nil then
      ctx.RaiseExceptionFmt(
        'specialize: could not specialize generic type `%s`', [FuncName], FDocPos);
    Exit(NullResVar);
  end;

  // Function specialization: try ResolveMethod first.
  MethodVar := ctx.ResolveMethod(FuncName, [], nil, nil, ExplicitTypes, FDocPos);
  if MethodVar <> NullResVar then
  begin
    Result := MethodVar;
    Exit;
  end;

  // Not a generic function - try as a generic TYPE (standalone pre-instantiation).
  // e.g. `specialize TBox<Bool>` in statement position to ensure the type exists.
  // Build a mangled name: TBox_Bool, TMap_Int_String, etc.
  if ctx.GetGenericType(FuncName) <> nil then
  begin
    mangledName := FuncName;
    for i := 0 to High(ExplicitTypes) do
      mangledName += '_' + TypeArgKey(ExplicitTypes[i]);

    ctx.SpecializeType(FuncName, mangledName, ExplicitTypes, FDocPos);
    Exit(NullResVar);
  end;

  ctx.RaiseExceptionFmt(
    'specialize: `%s` is neither a generic function nor a generic type', [FuncName], FDocPos);
  Result := NullResVar;
end;

function XTree_Specialize.Copy(): XTree_Node;
var
  clone: XTree_Specialize;
begin
  if IsTypeSpecialization then
    clone := XTree_Specialize.CreateTypeSpec(
               ConcreteTypeName, FuncName, System.Copy(ExplicitTypes), FContext, FDocPos)
  else
    clone := XTree_Specialize.Create(FuncName, System.Copy(ExplicitTypes), FContext, FDocPos);
  clone.FSettings := Self.FSettings;
  Result := clone;
end;


// ============================================================================
// Lambda / anonymous functions
//
{ XTree_BoundMethod }
var
  BoundMethodCount: Int32 = 0;

constructor XTree_BoundMethod.Create(AObj: XTree_Node; ABoundName: string; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Obj := AObj;
  BoundName := ABoundName;
end;

class function XTree_BoundMethod.TryFrom(Node: XTree_Node; ACTX: TCompilerContext): XTree_BoundMethod;
var T: XType; N: string; Probe: XTree_BoundMethod;
begin
  Result := nil;
  if not ((Node is XTree_Field) and (XTree_Field(Node).Right is XTree_Identifier)) then Exit;
  N := XTree_Identifier(XTree_Field(Node).Right).Name;
  try
    T := XTree_Field(Node).Left.ResType();
  except
    Exit;
  end;
  if T = nil then Exit;
  if (T is XType_Record) and (XType_Record(T).FieldType(N) <> nil) then Exit;
  if (T is XType_Class) and (XType_Class(T).FieldType(N) <> nil) then Exit;
  Probe := XTree_BoundMethod.Create(XTree_Field(Node).Left, N, ACTX, Node.FDocPos);
  Probe.FSettings := Node.FSettings;
  if Probe.FindMethod() = nil then
  begin
    Probe.Obj := nil;
    Probe.Free();
    Exit;
  end;
  Result := Probe;
end;

// the newest method of that name whose self takes obj (the exact type first)
function XTree_BoundMethod.FindMethod(): XType;
var
  List: TXprVarList;
  T: XType;
  M: XType_Method;
  i: Int32;
begin
  if FMethod <> nil then Exit(FMethod);
  Result := nil;
  T := Obj.ResType();
  List := ctx.GetVarList(BoundName);
  for i := List.High downto 0 do
  begin

    if not (List.Data[i].VarType is XType_Method) or (List.Data[i].VarType is XType_Lambda) then Continue;
    M := XType_Method(List.Data[i].VarType);
    if (not M.TypeMethod) or (Length(M.Params) = 0) or (M.AccessStyle <> mtMethod) then Continue;
    if M.Params[0].Equals(T) then
    begin
      Result := M;
      Break;
    end;
    if (Result = nil) and M.Params[0].CanAssign(T) and (T is XType_Class) then
      Result := M;
  end;
  FMethod := Result;
end;

function XTree_BoundMethod.ResType(): XType;
var
  M, Sig: XType_Method;
  Params: XTypeArray;
  Pass: TPassArgsBy;
  i: Int32;
begin
  if FResType = nil then
  begin
    M := XType_Method(FindMethod());
    if M = nil then
      ctx.RaiseExceptionFmt('`%s` is not a method of `%s`', [BoundName, Obj.ResType().ToString()], FDocPos);
    // what a caller sees: the method's parameters after self
    SetLength(Params, M.RealParamcount - 1);
    SetLength(Pass, M.RealParamcount - 1);
    for i := 1 to M.RealParamcount - 1 do
    begin
      Params[i-1] := M.Params[i];
      Pass[i-1]   := M.Passing[i];
    end;
    Sig := XType_Method.Create('', Params, Pass, M.ReturnType, False);
    ctx.AddManagedType(Sig);
    FResType := ctx.NewLambdaType(Sig);
  end;
  Result := FResType;
end;

function XTree_BoundMethod.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  M: XType_Method;
  T, BoxT: XType;
  ArgNames: TStringArray;
  ArgPass: TPassArgsBy;
  ArgTypes: XTypeArray;
  CallArgs: XNodeArray;
  Call: XTree_Invoke;
  Body: XTree_ExprList;
  Fwd: XTree_Function;
  FwdVar, closure: TXprVar;
  closure_node: XTree_VarStub;
  i, n, CURRENT_SCOPE: Int32;
  SetLenCall: XTree_Invoke;

  procedure Put(L, R: XTree_Node);
  begin
    with XTree_Assign.Create(op_Asgn, L, R, ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Compile(NullResVar, Flags);
    finally
      Free();
    end;
  end;

  function ClosureField(const Name: string): XTree_Node;
  begin
    Result := XTree_Field.Create(closure_node, XTree_Identifier.Create(Name, ctx, FDocPos), ctx, FDocPos);
  end;

begin
  ResType();
  M := XType_Method(FindMethod());
  T := Obj.ResType();
  n := M.RealParamcount - 1;

  // 1. the forwarder: func(a1..an; hidden ref __bself: T) => __bself.Method(a1..an)
  SetLength(ArgNames, n + 1);
  SetLength(ArgPass, n + 1);
  SetLength(ArgTypes, n + 1);
  SetLength(CallArgs, n);
  for i := 0 to n - 1 do
  begin
    ArgNames[i] := '__barg' + IntToStr(i);
    ArgPass[i]  := M.Passing[i + 1];
    ArgTypes[i] := M.Params[i + 1];
    CallArgs[i] := XTree_Identifier.Create(ArgNames[i], ctx, FDocPos);
  end;
  ArgNames[n] := '__bself';
  ArgPass[n]  := pbRef;
  ArgTypes[n] := T;

  Call := XTree_Invoke.Create(XTree_Identifier.Create(BoundName, ctx, FDocPos), CallArgs, ctx, FDocPos);
  Call.SelfExpr := XTree_Identifier.Create('__bself', ctx, FDocPos);
  if M.ReturnType <> nil then
    Body := XTree_ExprList.Create(XTree_Assign.Create(op_Asgn, XTree_Identifier.Create('Result', ctx, FDocPos), Call, ctx, FDocPos), ctx, FDocPos)
  else
    Body := XTree_ExprList.Create(XTree_Node(Call), ctx, FDocPos);

  Inc(BoundMethodCount);
  Fwd := XTree_Function.Create('__bound' + IntToStr(BoundMethodCount) + '_' + BoundName,
                               ArgNames, ArgPass, ArgTypes, M.ReturnType, Body, ctx, FDocPos);
  Fwd.FSettings := Self.FSettings;

  // compiled on its own, at global scope, like a generic instance
  CURRENT_SCOPE := ctx.Scope;
  if not ctx.IsInsideFunction(CURRENT_SCOPE) then
    ctx.SyncStackPosMax(GLOBAL_SCOPE, CURRENT_SCOPE);
  ctx.Scope := GLOBAL_SCOPE;
  Inc(ctx.DetachedCompile);
  try
    FwdVar := Fwd.Compile(NullResVar, []);
  finally
    Dec(ctx.DetachedCompile);
  end;
  // Fwd.Compile queued its body in ctx.DelayedNodes
  ctx.Scope := CURRENT_SCOPE;
  if not ctx.IsInsideFunction(CURRENT_SCOPE) then
    for i := 1 to CURRENT_SCOPE do
      ctx.SyncStackPosMax(i, GLOBAL_SCOPE);
  BoxT := ClosureBoxType(ctx, T, FDocPos);
  // __bself is the closure's one hidden argument
  XType_Method(FwdVar.VarType).RealParamcount := n;
  FForwarder := FwdVar;

  // 2. the closure record: method, size = 1, args[0] = a copy of obj
  closure := ctx.GetTempVar(Self.ResType());
  Self.Emit(GetInstr(icFILL, [closure, Immediate(closure.VarType.Size()), Immediate(0)]), FDocPos);
  closure_node := XTree_VarStub.Create(closure, ctx, FDocPos);
  closure_node.VarDecl.IsTemporary := False; // what its fields get is counted

  FwdVar.MemPos := mpGlobal;
  Self.Emit(GetInstr(icCOPY_GLOBAL, [closure, FwdVar]), FDocPos);

  Put(ClosureField('size'), XTree_Int.Create('1', ctx, FDocPos));

  SetLenCall := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'SetLen', ctx, FDocPos),
                                    [XTree_Int.Create('1', ctx, FDocPos)], ctx, FDocPos);
  SetLenCall.SelfExpr := ClosureField('args');
  SetLenCall.FSettings := Self.FSettings;
  SetLenCall.Compile(NullResVar, Flags);

  // the copy lives in an object the closure owns: it may outlive this scope,
  // and goes with the last copy of the closure
  Put(ClosureField('owner'), XTree_ClassCreate.Create(BoxT, [], ctx, FDocPos));
  Put(XTree_Field.Create(XTree_TypeCast.Create(BoxT, ClosureField('owner'), ctx, FDocPos),
                         XTree_Identifier.Create('Item', ctx, FDocPos), ctx, FDocPos), Obj);
  Put(XTree_Index.Create(ClosureField('args'), XTree_Int.Create('0', ctx, FDocPos), ctx, FDocPos),
      XTree_TypeCast.Create(ctx.GetType(xtPointer), ClosureField('owner'), ctx, FDocPos)); // Item is the first field

  Result := closure;
  if Dest <> NullResVar then
  begin
    Self.Emit(GetInstr(icMOV, [Dest, closure]), FDocPos);
    Result := Dest;
  end;
end;

function XTree_BoundMethod.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  if Obj <> nil then Obj.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_BoundMethod.Copy(): XTree_Node;
begin
  Result := XTree_BoundMethod.Create(Obj.Copy(), BoundName, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

constructor XTree_ClosureFunction.Create(AMethod: XTree_Function; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.ClosureFunction := AMethod;
  if ACTX <> nil then ACTX.HasLambdas := True;
end;

function XTree_ClosureFunction.ResType(): XType;
var
  method: XType_Method;
begin
  if Self.FResType = nil then
  begin
    // the underlying function's signature
    // XXX: This is sketchy but should hopefully not cause compilation in the wrong location
    // FIX
    method := (Self.ClosureFunction as XTree_Function).Compile(NullResVar, []).VarType as XType_Method;

    FResType := ctx.NewLambdaType(method);
  end;

  Result := FResType;
end;

function XTree_ClosureFunction.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  MethodPtrVar, closure: TXprVar;
  closure_node: XTree_VarStub;
  method: XType_Method;
  argName: string;
  i, NumCaptured: Int32;
  ArgsFieldNode, SizeFieldNode: XTree_Field;
  SetLenCall: XTree_Invoke;

  function Ident(const Name: string): XTree_Node;
  begin
    Result := XTree_Identifier.Create(Name, FContext, FDocPos);
  end;

  // The object that the captured variable is the Item of
  function BoxOf(const V: TXprVar): XTree_Node;
  var Offset: SizeInt;
  begin
    Result := XTree_TypeCast.Create(ctx.GetType(xtPointer),
      XTree_UnaryOp.Create(op_ADDR, XTree_VarStub.Create(V, FContext, FDocPos), FContext, FDocPos), FContext, FDocPos);
    Offset := XType_Class(ClosureBoxType(ctx, V.VarType, FDocPos)).FieldOffset('item');
    if Offset <> 0 then
      ctx.RaiseExceptionFmt('Internal: a box has its item at %d', [Offset], FDocPos);
    Result := XTree_TypeCast.Create(ctx.GetType('!ClosureOwner'), Result, FContext, FDocPos);
  end;

  // The closure counts the boxes of what it captured, so that it can outlive
  // the routine that made it: the box itself, or a box with a list of them.
  procedure HoldBoxes();
  var
    Boxes: TXprVarList;
    V: TXprVar;
    OwnerT, ListT, EnvT: XType;
    Items: XTree_Node;
    SetLen: XTree_Invoke;
    i: Int32;
  begin
    OwnerT := ctx.GetType('!ClosureOwner');
    if OwnerT = nil then Exit;
    Boxes.Init([]);
    for i := method.RealParamcount to High(method.ParamNames) do
    begin
      V := ctx.TryGetVar(method.ParamNames[i]);
      if V.Boxed then Boxes.Add(V);
    end;
    if Boxes.Size = 0 then Exit;

    if Boxes.Size = 1 then
    begin
      CompileAssign(Self, XTree_Field.Create(closure_node, Ident('owner'), FContext, FDocPos), BoxOf(Boxes.Data[0]), Flags);
      Exit;
    end;

    ListT := XType_Array.Create(OwnerT);
    ctx.AddManagedType(ListT);
    EnvT := ClosureBoxType(ctx, ListT, FDocPos);
    CompileAssign(Self, XTree_Field.Create(closure_node, Ident('owner'), FContext, FDocPos),
                  XTree_ClassCreate.Create(EnvT, [], FContext, FDocPos), Flags);
    Items := XTree_Field.Create(
      XTree_TypeCast.Create(EnvT, XTree_Field.Create(closure_node, Ident('owner'), FContext, FDocPos), FContext, FDocPos),
      Ident('Item'), FContext, FDocPos);
    SetLen := XTree_Invoke.Create(Ident(SYSTEM_NS + 'SetLen'),
      [XTree_Int.Create(IntToStr(Boxes.Size), FContext, FDocPos)], ctx, FDocPos);
    SetLen.SelfExpr := Items;
    SetLen.Compile(NullResVar, Flags);
    for i := 0 to Boxes.High do
      CompileAssign(Self, XTree_Index.Create(Items, XTree_Int.Create(IntToStr(i), FContext, FDocPos), FContext, FDocPos),
                    BoxOf(Boxes.Data[i]), Flags);
  end;

begin
  closure := ctx.GetTempVar(Self.ResType());
  Self.Emit(GetInstr(icFILL, [closure, Immediate(closure.VarType.Size()), Immediate(0)]), FDocPos);
  closure_node := XTree_VarStub.Create(closure, FContext, FDocPos);
  closure_node.VarDecl.IsTemporary := False; // what its fields get is counted

  // write the function into the closurenode
  MethodPtrVar := Self.ClosureFunction.Compile(NullResVar, Flags);
  method := XType_Method(MethodPtrVar.VarType);

  // First arg is always the ptr.
  MethodPtrVar.MemPos := mpGlobal;
  Self.Emit(GetInstr(icCOPY_GLOBAL, [closure, MethodPtrVar]), FDocPos);

  // second arg is always the number of hidden elements (size)
  // for dynamic invoke
  with XTree_Assign.Create(op_Asgn, nil, nil, Ctx, Fdocpos) do
  try
    FSettings := ctx.CurrentSetting(Self.FSettings);
    Left  := XTree_Field.Create(closure_node, XTree_Identifier.Create('size', FContext, FDocPos), FContext, FDocPos);
    Right := XTree_Int.Create(IntToStr(Length(Method.Params)-Method.RealParamcount), FContext, FDocPos);

    Compile(NullResVar, Flags);
  finally
    Free();
  end;

  // lift the varpointers into the record field named args
  // This is an array
  // 1) SetLen(__size)
  // 2) Add args
  NumCaptured := Length(Method.Params)-Method.RealParamcount;
  if NumCaptured > 0 then
  begin
    // A. Get a node representing the '__args' field itself.
    ArgsFieldNode := XTree_Field.Create(closure_node, XTree_Identifier.Create('args', FContext, FDocPos), FContext, FDocPos);
    SizeFieldNode := XTree_Field.Create(closure_node, XTree_Identifier.Create('size', FContext, FDocPos), FContext, FDocPos);

    // B. Generate code to set the length of the array: closure.__args.SetLen(size)
    SetLenCall := XTree_Invoke.Create(
      XTree_Identifier.Create(SYSTEM_NS + 'SetLen', FContext, FDocPos),
      [XTree_VarStub.Create(SizeFieldNode.Compile(NullResVar, Flags), ctx, FDocPos)], // Pass the __size field as the argument
      ctx, FDocPos
    );
    SetLenCall.SelfExpr := ArgsFieldNode; // The array we are calling SetLen on
    try
      SetLenCall.Compile(NullResVar, Flags);
    finally
      SetLenCall.Free;
    end;

    // C. Loop through the captured variables and assign their addresses to the array elements.
    for i := 0 to NumCaptured - 1 do
    begin
      argName := method.ParamNames[method.RealParamcount + i];

      // Create and compile the assignment.
      with XTree_Assign.Create(op_Asgn, nil, nil, ctx, FDocPos) do
      try
        FSettings := ctx.CurrentSetting(Self.FSettings);
        Left  := XTree_Index.Create(ArgsFieldNode, XTree_Int.Create(IntToStr(i), FContext, FDocPos), FContext, FDocPos);
        Right := XTree_UnaryOp.Create(op_ADDR, XTree_Identifier.Create(argName, FContext, FDocPos), FContext, FDocPos);

        Compile(NullResVar, Flags);
      finally
        Free;
      end;
    end;
    HoldBoxes();
  end;

  Result := closure;
end;

function XTree_ClosureFunction.CompileLValue(Dest: TXprVar): TXprVar;
begin
  Result := Self.Compile(Dest, []);
end;

function XTree_ClosureFunction.Copy(): XTree_Node;
begin
  Result := XTree_ClosureFunction.Create(
    Self.ClosureFunction.Copy() as XTree_Function, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

// ============================================================================
// Resolve (record, class) field-lookups
//
constructor XTree_Field.Create(ALeft, ARight: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Left  := ALeft;
  Self.Right := ARight;
end;

function XTree_Field.ToString(Offset:string=''): string;
begin
  Result := Offset + Self.Left.ToString() +'.'+ Right.ToString();
end;

(*
  Field visibility: a public field is for anyone; a protected one for the
  methods of the declaring class and its descendants; a private one for the
  methods of the declaring type alone. A Pascal field that is not `strict`
  is also open to the rest of its file, as in Delphi.
*)
procedure CheckFieldVisible(ctx: TCompilerContext; Left: XTree_Node; const FieldName: string; DocPos: TDocPos);
var
  Owner, S: XType;
  Info: TFieldInfo;
  DeclClass: XType_Class;
  Vis: EFieldVisibility;
  UnitDoc: string;
begin
  DeclClass := nil;
  Owner := Left.ResType();
  if Owner is XType_Class then
  begin
    if not XType_Class(Owner).FieldInfoOf(FieldName, Info, DeclClass) then Exit;
    Vis := Info.Visibility;
    UnitDoc := Info.UnitDoc;
    Owner := DeclClass;
  end
  else if Owner is XType_Record then
  begin
    Vis := XType_Record(Owner).VisibilityOf(FieldName);
    UnitDoc := XType_Record(Owner).UnitDoc;
  end else
    Exit;

  if Vis = fvPublic then Exit;
  // code the compiler made itself is not user code
  if (DocPos.Document = '') or (GInternalFieldAccess > 0) then Exit;
  if (UnitDoc <> '') and SameUnitFile(UnitDoc, DocPos.Document) then Exit;
  if (Vis = fvProtected) and (Owner is XType_Class) and
     ctx.HasOwnDescendant(Left.ResType(), XType_Class(Owner), DocPos.Document) then Exit;
  if ctx.InMethodOf(Owner, Vis = fvProtected) then Exit;
  // `self.x` where self is (a descendant of) the owner: a method, or a
  // lambda made in one, which is compiled outside the method
  if IsSelf(Left) then
  begin
    S := Left.ResType();
    while S <> nil do
    begin
      if (S = Owner) or S.Equals(Owner) then Exit;
      if (Vis = fvProtected) and (S is XType_Class) then S := XType_Class(S).Parent else S := nil;
    end;
  end;

  if Vis = fvProtected then
    ctx.RaiseExceptionFmt('Field `%s` of `%s` is protected: only methods of `%s` and its descendants can use it',
      [FieldName, Owner.ToString(), Owner.ToString()], DocPos)
  else
    ctx.RaiseExceptionFmt('Field `%s` of `%s` is private: only methods of `%s` can use it',
      [FieldName, Owner.ToString(), Owner.ToString()], DocPos);
end;

// TFoo.Name without parentheses, where Name is a static function: the call
function XTree_Field.StaticCall(): XTree_Node;
var StaticName: string;
begin
  if (FStatic = nil) and (Self.Right is XTree_Identifier) and IsTypeName(ctx, Self.Left) then
  begin
    StaticName := ctx.FindStatic(XTree_Identifier(Self.Left).Name, XTree_Identifier(Self.Right).Name);
    if StaticName <> '' then
    begin
      FStatic := XTree_Invoke.Create(XTree_Identifier.Create(StaticName, ctx, FDocPos), [], ctx, FDocPos);
      FStatic.FSettings := Self.FSettings;
    end;
  end;
  Result := FStatic;
end;

// m.Tip, where Tip is a field: no generic func T.Tip<T> is made for the type of m
function HasField(T: XType; const Name: string): Boolean;
begin
  Result := ((T is XType_Class) and (XType_Class(T).FieldOffset(Name) <> -1)) or
            ((T is XType_Record) and (XType_Record(T).FieldOffset(Name) <> -1));
end;

function XTree_Field.ResType(): XType;
var
  invoke: XTree_Invoke;
  EnumType: XType;
  FunctionName: string;
  PropMethod: TXprVar;
begin
  if (Self.FResType <> nil) then
    Exit(inherited);

  // -- Enum member access: EColor.Red -----------------------------------------
  if (Self.Left is XTree_Identifier) and (Self.Right is XTree_Identifier) then
  begin
    EnumType := ctx.EnumOf(XTree_Identifier(Self.Left).Name);
    if EnumType <> nil then
    begin
      FResType := EnumType;
      Exit(inherited);
    end;
  end;

  if StaticCall() <> nil then
  begin
    FResType := FStatic.ResType();
    Exit(inherited);
  end;

  // This handles 'myRecord.field' or 'myRecord.Method()'.
  if Self.Right is XTree_Identifier then
  begin
    FunctionName := XTree_Identifier(Self.Right).Name;

    // 1. Try to resolve as a Property (Read) method first
    if Self.Left.ResType() <> nil then
    begin
      PropMethod := ctx.ResolveMethod(FunctionName, [], Self.Left.ResType(), nil, [], FDocPos, nil, False, HasField(Self.Left.ResType(), FunctionName));
      if (PropMethod <> NullResVar) and (PropMethod.VarType is XType_Method) and
         (XType_Method(PropMethod.VarType).AccessStyle = mtRead) then
      begin
        FResType := XType_Method(PropMethod.VarType).ReturnType;
        Exit(inherited);
      end;
    end;

    // 2. Fallback to normal field access
    if (Self.Left.ResType() is XType_Record) then
      FResType := XType_Record(Self.Left.ResType()).FieldType(FunctionName)
    else if (Self.Left.ResType() is XType_Class) then
      FResType := XType_Class(Self.Left.ResType()).FieldType(FunctionName)
    else
      ctx.RaiseExceptionFmt('Cannot access fields on type `%s`', [Self.Left.ResType().ToString], Self.Left.FDocPos);

    // what a property that can only be written takes
    if FResType = nil then FResType := ctx.WriteOnlyType(FunctionName, Self.Left.ResType());

    if FResType = nil then
      ctx.RaiseException(Format('Unrecognized field or property `%s` on type `%s`', [FunctionName, Self.Left.ResType().ToString()]) +
        DidYouMean(FunctionName, MemberNamesOf(ctx, Self.Left.ResType())), Self.Right.FDocPos);
  end
  else if Self.Right is XTree_Invoke then
  begin
    Invoke := XTree_Invoke(Self.Right);
    Invoke.SelfExpr := Left;
    FResType := Invoke.ResType();
  end
  else
  begin
    WriteFancy(Right.ToString());
    ctx.RaiseException('Unsupported right side in field access expression', FDocPos);
  end;

  Result := inherited;
end;


function XTree_Field.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  Offset: PtrInt;
  leftVar, objectPtr, PropMethod: TXprVar;
  Field: XTree_Identifier;
  invoke: XTree_Invoke;
  EnumType: XType;
  MemberVal: Int64;
begin
  Result := NullResVar;

  // -- Enum member access: EColor.Red -> named constant -----------
  if (Self.Left is XTree_Identifier) and (Self.Right is XTree_Identifier) then
  begin
    EnumType := ctx.EnumOf(XTree_Identifier(Self.Left).Name);
    if EnumType <> nil then
    begin
      Field := Self.Right as XTree_Identifier;
      if not XType_Enum(EnumType).MemberValue(Field.Name, MemberVal) then
        ctx.RaiseExceptionFmt('`%s` is not a member of enum `%s`', [Field.Name, EnumType.Name], Field.FDocPos);

      // Emit as a constant of the storage integer type so the bytecode uses
      // the correct slot width (1, 2, or 4 bytes).
      Result := ctx.RegConst(Constant(MemberVal, XType_Enum(EnumType).BaseType));
      Result.VarType := EnumType;
      Exit;
    end;
  end;

  if StaticCall() <> nil then Exit(FStatic.Compile(Dest, Flags));

  Right.SetResTypeHint(Self.FResTypeHint); // pass on to whatever is right

  // --- PATH 2: Fallback to compiling as record/class member access ---
  if (Self.Right is XTree_Identifier) then
  begin
    Field := Right as XTree_Identifier;

    // 1. Check for Property (Read) Access
    if Self.Left.ResType() <> nil then
    begin
      PropMethod := ctx.ResolveMethod(Field.Name, [], Self.Left.ResType(), nil, [], FDocPos, nil, False, HasField(Self.Left.ResType(), Field.Name));
      if (PropMethod <> NullResVar) and (PropMethod.VarType is XType_Method) and
         (XType_Method(PropMethod.VarType).AccessStyle = mtRead) then
      begin
        with XTree_Invoke.Create(Self.Right, [], FContext, FDocPos) do
        try
          PropertyAccess := True;
          SelfExpr := Self.Left;
          Result := Compile(Dest, Flags);
        finally
          Free;
        end;
        Exit;
      end;
    end;

    // --- CLASS FIELD ACCESS ---
    if (Self.Left.ResType() is XType_Class) then
    begin
      Field   := Right as XTree_Identifier;
      Offset  := XType_Class(Self.Left.ResType()).FieldOffset(Field.Name);

      if Offset = -1 then
        ctx.RaiseExceptionFmt(eSyntaxError, 'Unrecognized fieldname `%s` in class `%s`', [Field.Name, Self.Left.ResType().ToString()], Field.FDocPos);
      CheckFieldVisible(ctx, Self.Left, Field.Name, Field.FDocPos);

      // 1. Compile the 'Left' side to get the variable holding the object pointer.
      leftVar := Self.Left.Compile(NullResVar, Flags);
      leftVar.VarType := ctx.GetType(xtPointer);
      LeftVar := leftVar.IfRefDeref(ctx);

      // 2. DEREFERENCE the object pointer to get the actual address of the object on the heap.
      // We need a temporary variable to hold this heap address.
      objectPtr := ctx.GetTempVar(ctx.GetType(xtPointer));
      Self.Emit(GetInstr(icADD, [LeftVar, ctx.RegConst(Offset), objectPtr]), Self.FDocPos);
      Result := ctx.GetTempVar(Self.ResType());
      Self.Emit(GetInstr(icDREF, [Result, objectPtr, Immediate(Result.VarType.Size)]), FDocPos);

      // Solves classes with array refcounting
      if Result.VarType.IsManagedType(ctx) then
      begin
        Result.IsBorrowedRef := True;
        ctx.Variables.Data[ctx.Variables.High].IsBorrowedRef := True;
      end;
    end

    // --- RECORD FIELD ACCESS ---
    else if (Self.Left.ResType() is XType_Record) then
    begin
      Field   := Right as XTree_Identifier;
      Offset  := XType_Record(Self.Left.ResType()).FieldOffset(Field.Name);
      if Offset = -1 then
        ctx.RaiseExceptionFmt(eSyntaxError, 'Unrecognized fieldname `%s`', [Field.Name], Field.FDocPos);
      CheckFieldVisible(ctx, Self.Left, Field.Name, Field.FDocPos);

      leftVar := Self.Left.CompileLValue(NullResVar);
      // a record that is a value (a call's or a property's result): from a temp
      if leftVar = NullResVar then
        leftVar := Self.Left.Compile(NullResVar, Flags);
      if (LeftVar.Reference) then
      begin
        leftVar.VarType := ctx.GetType(xtPointer);
        objectPtr := ctx.GetTempVar(ctx.GetType(xtPointer));
        objectPtr.Reference := True;
        Self.Emit(GetInstr(icADD, [LeftVar, ctx.RegConst(Offset), objectPtr]), Self.FDocPos);
        Result := objectPtr;
        Result.VarType := Self.ResType();
      end else
      begin
        Result := LeftVar;
        Result.Addr += Offset;
        Result.VarType := Self.ResType();
      end;

      Result.IsTemporary := LeftVar.IsTemporary;

      if Result.VarType.IsManagedType(ctx) then
      begin
        Result.IsBorrowedRef := True;
      end;
    end
    else
      ctx.RaiseExceptionFmt('Cannot access fields on non-record/class type `%s`', [Self.Left.ResType().ToString], Self.Left.FDocPos);

  end else if Right is XTree_Invoke then
  begin
    invoke := XTree_Invoke(Right);
    Invoke.SelfExpr := Self.Left;
    Result := Invoke.Compile(Dest, Flags);
  end else
  begin
    WriteFancy(Right.ToString());
    ctx.RaiseException('Unsupported right side in field access expression', FDocPos);
  end;
end;

function XTree_Field.CompileLValue(Dest: TXprVar): TXprVar;
var
  Offset: PtrInt;
  Field: XTree_Identifier;
  LocalVar, LeftVar, objectPtr: TXprVar;
begin
  // If it wasn't a namespace lookup, proceed with the record L-Value logic.
  if (Self.Left is XTree_Identifier) and (Self.Right is XTree_Identifier) then
    if ctx.EnumOf(XTree_Identifier(Self.Left).Name) <> nil then
      Exit(NullResVar);

  if Self.Right is XTree_Identifier then
  begin
    // --- CLASS FIELD ACCESS ---
    if (Self.Left.ResType() is XType_Class) then
    begin
      Field   := Right as XTree_Identifier;
      Offset  := XType_Class(Self.Left.ResType()).FieldOffset(Field.Name);
      // a read property is a value, not a place
      if (Offset = -1) and (ctx.ResolveMethod(Field.Name, [], Self.Left.ResType(), nil, [], FDocPos) <> NullResVar) then
        Exit(NullResVar);
      if Offset = -1 then
        ctx.RaiseExceptionFmt('Unrecognized fieldname `%s` in class `%s`', [Field.Name, Self.Left.ResType().ToString()], Field.FDocPos);
      CheckFieldVisible(ctx, Self.Left, Field.Name, Field.FDocPos);

      if (not XType_Class(Self.Left.ResType()).IsWritable(Field.Name)) then
      begin
        if (ctx.GetCurrentMethod() <> nil) and
           ( (IsSelf(Left) and IsConstructor(ctx.GetCurrentMethod())) or
             (XprCase(ctx.GetCurrentMethod().Name) = 'default') ) then
        begin
          // nothing - allow writing in constructor
        end
        else if Self.FSettings.PascalInts and (XprCase(Field.Name) = 'message') then
        begin
          // Pascal source may write E.Message, which is a property there
        end
        else
          Exit(NullResVar); // Signal it's not a valid LValue
      end;

      // 1. Compile the 'Left' side to get the variable holding the object pointer.
      //    obj[i].F := x: the object comes from obj's default property, a value
      if (Self.Left is XTree_Index) and XTree_Index(Self.Left).FIsProperty then
        leftVar := Self.Left.Compile(NullResVar, [])
      else
        leftVar := Self.Left.CompileLValue(NullResVar);
      // obj.Prop.F := x: Prop is a read property, its value is the object
      if leftVar = NullResVar then
        leftVar := Self.Left.Compile(NullResVar, []);
      leftVar.VarType := ctx.GetType(xtPointer);
      LocalVar := leftVar.IfRefDeref(ctx);

      // 2. DEREFERENCE the object pointer to get the actual address of the object on the heap.
      // We need a temporary variable to hold this heap address.
      objectPtr := ctx.GetTempVar(ctx.GetType(xtPointer));
      Self.Emit(GetInstr(icADD, [LocalVar, ctx.RegConst(Offset), objectPtr]), Self.FDocPos);

      Result := objectPtr;
      Result.VarType   := Self.ResType();
      Result.Reference := True;
      // the field lives in the heap object, never in a temp
      Result.IsTemporary := False;
    end

    // --- RECORD FIELD ACCESS ---
    else if (Self.Left.ResType() is XType_Record) then
    begin
      Field   := Right as XTree_Identifier;
      Offset := XType_Record(Self.Left.ResType()).FieldOffset(Field.Name);

      // a read property is a value, not a place
      if (Offset = -1) and (ctx.ResolveMethod(Field.Name, [], Self.Left.ResType(), nil, [], FDocPos) <> NullResVar) then
        Exit(NullResVar);
      if Offset = -1 then
        ctx.RaiseExceptionFmt(eSyntaxError, 'Unrecognized fieldname `%s`', [Field.Name], Field.FDocPos);
      CheckFieldVisible(ctx, Self.Left, Field.Name, Field.FDocPos);

      LeftVar := Self.Left.CompileLValue(Dest);
      // a field of a value, obj[i].Name with a default property, is no place either
      if LeftVar = NullResVar then Exit(NullResVar);

      if (LeftVar.Reference) then
      begin
        leftVar.VarType := ctx.GetType(xtPointer);
        objectPtr := ctx.GetTempVar(ctx.GetType(xtPointer));
        objectPtr.Reference := True;
        Self.Emit(GetInstr(icADD, [LeftVar, ctx.RegConst(Offset), objectPtr]), Self.FDocPos);
        Result := objectPtr;
        Result.VarType := Self.ResType();
      end else
      begin
        Result := LeftVar;
        Result.Addr += Offset;
        Result.VarType := Self.ResType();
      end;

      Result.IsTemporary:=LeftVar.IsTemporary;
    end
    // a read property of another type, too
    else if (Right is XTree_Identifier) and
            (ctx.ResolveMethod(XTree_Identifier(Right).Name, [], Self.Left.ResType(), nil, [], FDocPos) <> NullResVar) then
      Exit(NullResVar)
    else
      ctx.RaiseExceptionFmt('Cannot access fields on non-record/class type `%s`', [Self.Left.ResType().ToString], Self.Left.FDocPos);
  end
  else if Self.Right is XTree_Invoke then
  begin
    // Method call result - not directly addressable.
    // Return NullResVar so PushArgsToStack falls back to the spill path,
    // which will call Compile (not CompileLValue) and get the value correctly.
    Result := NullResVar;
  end
  else
    Result := Inherited; // Will raise "Cannot be written to"
end;

function XTree_Field.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}
  Self.Left.DelayedCompile(Dest, Flags);
  Self.Right.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;


// ============================================================================
// Invoke a method
//
// Most tasks, if not all are CALLEE handled, or should eventually be.
// This way callee can be simplified without dealing with forced bullshit from caller.
//
// All passing is technically by reference, but `copy` might cause a temp.
//
constructor XTree_Invoke.Create(AFunc: XTree_Node; ArgList: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Method := AFunc;
  Args   := ArgList;
  SelfExpr := nil;
  SpecializeResType := '';
  PropertyAccess := False;
end;

function XTree_Invoke.RetypeListArgs(var Arguments: XTypeArray; RetType: XType; const ArgNames: TStringArray): TXprVar;
var
  Cands: TXprVarList;
  FT: XType_Method;
  c, i, off, pass: Int32;
  P, SelfT: XType;
  HasList, AllFit: Boolean;

  function IsList(Node: XTree_Node): Boolean;
  begin
    Result := (Node is XTree_InitializerList) or (Node is XTree_RangeList);
  end;

  // a text is cut to a short string, a Bool becomes the sized one
  function Takes(Item, T: XType): Boolean;
  begin
    Result := Item.CanAssign(T) or
              ((Item is XType_ShortString) and
               ((T is XType_ShortString) or (T.BaseType in XprStringTypes + [xtAnsiChar]))) or
              ((Item is XType_WideBool) and ((T is XType_WideBool) or (T.BaseType = xtBool)));
  end;

  // every element of the list can be one of P's items
  function Fits(Node: XTree_Node; P: XType): Boolean;
  var k: Int32; Elems: XNodeArray; Item: XType;
  begin
    Result := False;
    // a record from its fields in order: TestRec([1, 2])
    if (P is XType_Record) and not (P is XType_Set) and not (P is XType_Lambda) and
       (Node is XTree_InitializerList) and (pass = 2) then
    begin
      Elems := XTree_InitializerList(Node).Items;
      if Length(Elems) <> XType_Record(P).FieldTypes.Size then Exit;
      for k := 0 to High(Elems) do
        if IsList(Elems[k]) then
        begin
          if not Fits(Elems[k], XType_Record(P).FieldTypes.Data[k]) then Exit;
        end
        else if (Elems[k].ResType() = nil) or
                not XType_Record(P).FieldTypes.Data[k].CanAssign(Elems[k].ResType()) then Exit;
      Exit(True);
    end;
    // a static array from all its items: TestSArr([1, 2])
    if (P is XType_StaticArray) and (Node is XTree_InitializerList) then
    begin
      Elems := XTree_InitializerList(Node).Items;
      if Length(Elems) <> XType_StaticArray(P).Count then Exit;
      Item := XType_StaticArray(P).ItemType;
      for k := 0 to High(Elems) do
        if IsList(Elems[k]) then
        begin
          if not Fits(Elems[k], Item) then Exit;
        end
        else if (Elems[k].ResType() = nil) or not Takes(Item, Elems[k].ResType()) then Exit;
      Exit(True);
    end;
    // array of const: any items, each becomes a TVarRec
    if (P is XType_Array) and XType_Array(P).TakesAny() and (Node is XTree_InitializerList) then
      Exit(pass > 0);
    if (P is XType_Array) and not (P is XType_String) then Item := XType_Array(P).ItemType
    else if P is XType_Set then Item := XType_Set(P).ElemType
    else Exit;
    if Node is XTree_InitializerList then Elems := XTree_InitializerList(Node).Items
    else if Node is XTree_RangeList then Elems := XTree_RangeList(Node).Lo + XTree_RangeList(Node).Hi
    else Exit;
    for k := 0 to High(Elems) do
    begin
      if Elems[k] = nil then Continue;
      if (P is XType_Set) and (AsSetElem(Elems[k], P) <> Elems[k]) then Continue;
      if IsList(Elems[k]) then
      begin
        if not Fits(Elems[k], Item) then Exit;
      end
      else if Elems[k].ResType() = nil then Exit
      else if P is XType_Set then
      begin
        if not XType_Set(P).ElemAccepts(Elems[k].ResType()) then Exit;
      end
      else if not Takes(Item, Elems[k].ResType()) and
              // an array of Variant: by its `operator :=`
              ((pass = 0) or not (Item is XType_Record) or
               (ctx.ResolveMethod(OperatorFuncName(op_Asgn), [Item, Elems[k].ResType()], nil, nil, [], FDocPos) = NullResVar)) then Exit;
    end;
    Result := True;
  end;

  procedure Untype();
  var k: Int32;
  begin
    for k := 0 to High(Args) do
      if Args[k] is XTree_InitializerList then XTree_InitializerList(Args[k]).TypedAs := nil
      else if Args[k] is XTree_RangeList then Args[k].SetResTypeHint(nil);
  end;

begin
  Result := NullResVar;
  HasList := False;
  for i := 0 to High(Args) do
    if IsList(Args[i]) then HasList := True;
  if not HasList then Exit;

  SelfT := nil;
  if SelfExpr <> nil then SelfT := SelfExpr.ResType();

  // first as arrays and sets, then also as an array of const, then as records:
  // ['a'] is an array of String before that, and [1, 2] one before it is a TPoint
  Cands := ctx.GetVarList(XTree_Identifier(Method).Name);
  for pass := 0 to 2 do
  for c := 0 to Cands.High do
  begin
    P := Cands.Data[c].VarType;
    if P is XType_Lambda then P := XType_Lambda(P).FieldType('method'); // a variable that holds a routine
    if not (P is XType_Method) then Continue;
    FT := XType_Method(P);
    off := 0;
    if SelfT <> nil then
    begin
      if not FT.TypeMethod then Continue;
      off := 1;
    end;
    if Length(Args) + off > FT.RealParamcount then Continue;

    AllFit := True;
    for i := 0 to High(Args) do
      if IsList(Args[i]) and not Fits(Args[i], FT.Params[i + off]) then
        AllFit := False;
    if not AllFit then Continue;

    for i := 0 to High(Args) do
      if IsList(Args[i]) then
      begin
        P := FT.Params[i + off];
        if Args[i] is XTree_InitializerList then
        begin
          if (P is XType_Record) or (P is XType_StaticArray) then XTree_InitializerList(Args[i]).SetResTypeHint(P)
          else XTree_InitializerList(Args[i]).TypedAs := P;
        end else
          Args[i].SetResTypeHint(P);
        Arguments[i] := Args[i].ResType();
      end;

    Result := ctx.ResolveMethod(XTree_Identifier(Method).Name, Arguments, SelfT, RetType,
                                ExplicitTypeParams, Self.FDocPos, ArgNames);
    if Result <> NullResVar then Exit;
  end;

  Untype();
  for i := 0 to High(Args) do
    if IsList(Args[i]) then
      try
        Arguments[i] := Args[i].ResType();
      except
        // [] has no type of its own: it stays the placeholder it was
      end;
end;

// A routine of the host as a value: its address is no code that a function
// value can hold, so that is a function of the program which calls it.
function HostRoutineValue(ctx: TCompilerContext; const V: TXprVar; DocPos: TDocPos): TXprVar;
var
  FT: XType_Method;
  Func: XTree_Function;
  Call: XTree_Invoke;
  Args: XNodeArray;
  Names: TStringArray;
  Body: XTree_ExprList;
  Name: string;
  i, Scope: Int32;
begin
  FT   := XType_Method(V.VarType);
  Name := '%host' + IntToStr(V.Addr);
  Result := ctx.TryGetVar(Name);
  if (Result <> NullResVar) and (Result.VarType <> nil) then
  begin
    if Result.IsGlobal and ctx.IsInsideFunction() then Result.MemPos := mpGlobal;
    Exit;
  end;

  Args  := nil;
  Names := nil;
  SetLength(Args,  Length(FT.Params));
  SetLength(Names, Length(FT.Params));
  for i := 0 to High(Args) do
  begin
    Names[i] := 'arg' + IntToStr(i);
    Args[i]  := XTree_Identifier.Create(Names[i], ctx, DocPos);
  end;
  Call := XTree_Invoke.Create(XTree_VarStub.Create(V, ctx, DocPos), Args, ctx, DocPos);
  if FT.ReturnType <> nil then
    Body := XTree_ExprList.Create(XTree_Return.Create(Call, ctx, DocPos), ctx, DocPos)
  else
    Body := XTree_ExprList.Create(Call, ctx, DocPos);
  Func := XTree_Function.Create(Name, Names, FT.Passing, FT.Params, FT.ReturnType, Body, ctx, DocPos);
  Func.IsNested := False;

  Scope := ctx.Scope;
  if not ctx.IsInsideFunction(Scope) then
    ctx.SyncStackPosMax(GLOBAL_SCOPE, Scope);
  ctx.Scope := GLOBAL_SCOPE;
  Inc(ctx.DetachedCompile);
  try
    Result := Func.Compile(NullResVar, []);
  finally
    Dec(ctx.DetachedCompile);
    ctx.Scope := Scope;
  end;
  ctx.DelayedNodes += Func;
  if not ctx.IsInsideFunction(Scope) then
    for i := 1 to Scope do
      ctx.SyncStackPosMax(i, GLOBAL_SCOPE);
  if Result.IsGlobal and ctx.IsInsideFunction() then Result.MemPos := mpGlobal;
end;

// Bench(@Match, @Match) for Bench(F: TMatch; G: TMatchCached), where Match has
// an overload for either: puts the one that fits in place of the name.
function XTree_Invoke.PickRoutineArgs(Arguments: XTypeArray; RetType: XType; const ArgNames: TStringArray): TXprVar;
var
  Cands, List: TXprVarList;
  c, i, k, off: Int32;
  FT: XType_Method;
  P: XType;
  Picked: array of TXprVar;
  Names: TStringArray;
  Fits: Boolean;
begin
  Result := NullResVar;
  if SelfExpr <> nil then off := 1 else off := 0;
  Names := nil;
  SetLength(Names, Length(Args));
  Fits := False;
  for i := 0 to High(Args) do
  begin
    Names[i] := '';
    if (i > High(ArgNames)) or (ArgNames[i] <> '') then Exit;
    if Args[i] is XTree_Identifier then
      Names[i] := XTree_Identifier(Args[i]).Name
    else if (Args[i] is XTree_UnaryOp) and (XTree_UnaryOp(Args[i]).OP = op_Addr) and XTree_UnaryOp(Args[i]).RoutineIsAddr and
            (XTree_UnaryOp(Args[i]).Left is XTree_Identifier) then
      Names[i] := XTree_Identifier(XTree_UnaryOp(Args[i]).Left).Name;
    if (Names[i] <> '') and (ctx.GetVarList(Names[i]).Size < 2) then
      Names[i] := '';
    Fits := Fits or (Names[i] <> '');
  end;
  if not Fits then Exit;

  Picked := nil;
  SetLength(Picked, Length(Args));
  Cands := ctx.GetVarList(XTree_Identifier(Method).Name);
  for c := 0 to Cands.High do
  begin
    if not (Cands.Data[c].VarType is XType_Method) then Continue;
    FT := XType_Method(Cands.Data[c].VarType);
    if (FT.TypeMethod <> (off = 1)) or (Length(Args) + off > FT.RealParamcount) then Continue;
    Fits := True;
    for i := 0 to High(Args) do
    begin
      Picked[i] := NullResVar;
      if Names[i] = '' then Continue;
      P := FT.Params[i + off];
      if P is XType_Lambda then P := XType_Lambda(P).FieldType('method');
      List := ctx.GetVarList(Names[i]);
      for k := 0 to List.High do
        if (List.Data[k].VarType is XType_Method) and (P is XType_Method) and P.Equals(List.Data[k].VarType) then
          Picked[i] := List.Data[k];
      if Picked[i] = NullResVar then
      begin
        Fits := False;
        Break;
      end;
    end;
    if not Fits then Continue;

    for i := 0 to High(Args) do
      if Names[i] <> '' then Arguments[i] := Picked[i].VarType;
    if SelfExpr <> nil then P := SelfExpr.ResType() else P := nil;
    Result := ctx.ResolveMethod(XTree_Identifier(Method).Name, Arguments, P, RetType,
                                ExplicitTypeParams, Self.FDocPos, ArgNames);
    if Result = NullResVar then Continue;
    for i := 0 to High(Args) do
      if Names[i] <> '' then
      begin
        if Picked[i].MemPos = mpHeap then Picked[i] := HostRoutineValue(ctx, Picked[i], FDocPos);
        Args[i] := XTree_VarStub.Create(Picked[i], ctx, Args[i].FDocPos);
      end;
    Exit;
  end;
end;

// What a loop calls for the last index of a collection: Express's own High of an
// array or string, and the High that a class has
function HighOf(Collection: XType): string;
begin
  Result := 'High';
  if Collection is XType_Array then Result := SYSTEM_NS + Result;
end;

// The type of a node if it can be had without side effects, else nil
var
  GArgsCallNoArgFuncs: Boolean = False;

(*
  Static arrays at a call: Len/High/Low are constants of the type, a call that
  would change the length is an error, and a method of `array of T` called on
  a static array gets the array as that (XTree_StaticView). Runs once.
*)
function XTree_Invoke.StaticRewrite(): Boolean;

  // A variable, field or array item that holds an object: a place whose
  // references are counted. What a pointer leads to can be memory that nobody
  // has filled yet.
  function HoldsObject(Node: XTree_Node): Boolean;
  begin
    Result := (Node is XTree_Identifier) or (Node is XTree_Field) or
              ((Node is XTree_Index) and (SafeResType(XTree_Index(Node).Expr) is XType_Array));
    Result := Result and (SafeResType(Node) is XType_Class);
  end;

  // a routine of the user with this name for such an object
  function HasOwnFor(const AName: string; T: XType): Boolean;
  var
    List: TXprVarList;
    k: Int32;
  begin
    Result := False;
    List := ctx.GetVarList(AName);
    for k := 0 to List.High do
      if (List.Data[k].VarType is XType_Method) and not XType_Method(List.Data[k].VarType).TypeMethod and
         (Length(XType_Method(List.Data[k].VarType).Params) > 0) and
         XType_Method(List.Data[k].VarType).Params[0].Equals(T) then
        Exit(True);
  end;

  // Sized booleans and short strings: the built-in routines that change a short
  // string do that in place, and the others take the value, a Bool or a String,
  // as does a routine that has no parameter for the type itself.
  function FitStoredArgs(const AName: string): Boolean;

    // a routine of the name has a parameter k that is of T's kind, or untyped
    function Taken(const AName: string; k: Int32; T: XType): Boolean;
    var
      List: TXprVarList;
      M: XType_Method;
      P: XType;
      i: Int32;
    begin
      Result := False;
      List := ctx.GetVarList(AName);
      for i := 0 to List.High do
      begin
        M := MethodOf(List.Data[i].VarType);
        if M = nil then Continue;
        if k + Ord(M.TypeMethod) > High(M.Params) then Continue;
        P := M.Params[k + Ord(M.TypeMethod)];
        if (P <> nil) and ((P.ClassType = T.ClassType) or ctx.IsUntyped(P)) then Exit(True);
      end;
    end;

  var
    k: Int32;
    Types: XTypeArray;
    Stored: Boolean;
    First: XType;
  begin
    Result := False;
    if (SelfExpr <> nil) and not IsTypeName(ctx, SelfExpr) and (SafeResType(SelfExpr) is XType_ShortString) and
       (ctx.ResolveMethod(AName, [], SafeResType(SelfExpr), nil, [], FDocPos, nil, True, True) = NullResVar) then
      SelfExpr := AsValue(SelfExpr);
    if SelfExpr <> nil then Exit;

    Types  := nil;
    Stored := False;
    SetLength(Types, Length(Args));
    for k := 0 to High(Args) do
    begin
      if not ((Args[k] is XTree_Identifier) and IsTypeName(ctx, Args[k])) then Types[k] := SafeResType(Args[k]);
      if (Types[k] is XType_ShortString) or (Types[k] is XType_WideBool) then Stored := True;
    end;
    if not Stored or (CastType() <> nil) then Exit;

    First := Types[0];
    if First is XType_ShortString then
      case AName of
        'length', 'len':
          if Length(Args) = 1 then
            FStaticNode := XTree_TypeCast.Create(ctx.GetType(xtInt), XTree_Index.Create(
              XTree_TypeCast.Create(ctx.GetType('PByte'), XTree_UnaryOp.Create(op_Addr, Args[0], ctx, FDocPos), ctx, FDocPos),
              XTree_Int.Create('0', ctx, FDocPos), ctx, FDocPos), ctx, FDocPos);
        'setlength', 'setlen':
          if Length(Args) = 2 then FStaticNode := ShortStringCall('__shortsetlen', Args[0], [Args[1]]);
        'delete', 'delete1':
          if Length(Args) = 3 then FStaticNode := ShortStringCall('__shortdelete', Args[0], [Args[1], Args[2]]);
      end;
    if (AName = 'insert') or (AName = 'insert1') then
      if (Length(Args) = 3) and (Types[1] is XType_ShortString) then
        FStaticNode := ShortStringCall('__shortinsert', Args[1], [AsValue(Args[0]), Args[2]]);
    if (AName = 'high') or (AName = 'low') then
      if (Length(Args) = 1) and (First is XType_WideBool) then
        FStaticNode := XTree_TypeCast.Create(First, XTree_Bool.Create(BoolToStr(AName = 'high', 'True', 'False'), ctx, FDocPos), ctx, FDocPos);
    if FStaticNode <> nil then
    begin
      FStaticNode.FSettings := Self.FSettings;
      Exit(True);
    end;

    case AName of
      'high', 'low', 'ord', 'sizeof', 'addr', 'default', 'typeinfo', 'move', 'fillchar', 'fillbyte',
      'initialize', 'finalize', 'swap': Exit;
    end;
    // (short strings count from 1, whatever strings do)
    if (AName = 'copy') and (First is XType_ShortString) and (Length(Args) = 3) then
      Method := XTree_Identifier.Create('copy1', ctx, Method.FDocPos);
    for k := 0 to High(Args) do
      if ((Types[k] is XType_ShortString) or (Types[k] is XType_WideBool)) and not Taken(XTree_Identifier(Method).Name, k, Types[k]) then
        Args[k] := AsValue(Args[k]);
  end;

var
  Name: string;
  Target: XTree_Node;
  T: XType_StaticArray;
  NArgs, i: Int32;
  Cands: TXprVarList;
  Concrete: Boolean;
  Bound: Int64;
  BoundNode: XTree_Int;
  ET: XType;
  CtorEntries: TVMList;
begin
  if not FStaticChecked then
  begin
    FStaticChecked := True;
    if not (Method is XTree_Identifier) then Exit(False);
    Name := XprCase(PlainName(XTree_Identifier(Method).Name));

    // Lape: '%d'.Format([5]), the values are in a list
    if (Name = 'format') and FSettings.PascalInts and (SelfExpr <> nil) and (Length(Args) = 1) and
       (Args[0] is XTree_InitializerList) and (SelfExpr.ResType() is XType_String) then
      Args := XTree_InitializerList(Args[0]).Items;

    // Pascal: Move(FItems[i + 1], FItems[i], n * SizeOf(TFoo)) closes a gap in
    // an array of objects, which needs no more in FPC. The copy is one of
    // references here: what is written over gives one up, what is there twice
    // has two. FillChar(FItems[i], n, 0) gives them up.
    if FSettings.PascalInts and (SelfExpr = nil) and (Length(Args) = 3) and
       (((Name = 'move') and HoldsObject(Args[0]) and HoldsObject(Args[1])) or
        ((Name = 'fillchar') and HoldsObject(Args[0]) and ConstIntValue(Args[2], Bound) and (Bound = 0))) and
       not HasOwnFor(Name, SafeResType(Args[0])) then
    begin
      if Name = 'move' then
        FStaticNode := XTree_Invoke.Create(XTree_Identifier.Create('__moveobjects', ctx, FDocPos), Args, ctx, FDocPos)
      else
        FStaticNode := XTree_Invoke.Create(XTree_Identifier.Create('__clearobjects', ctx, FDocPos), [Args[0], Args[1]], ctx, FDocPos);
      FStaticNode.FSettings := Self.FSettings;
      Exit(True);
    end;

    if FitStoredArgs(Name) then Exit(True);

    // TFoo.TItems(x): a cast to a type that is declared in TFoo
    if (SelfExpr is XTree_Identifier) and (Length(Args) = 1) and
       (ctx.TryGetVar(XTree_Identifier(SelfExpr).Name).VarType = nil) and
       (ctx.GetType(XTree_Identifier(SelfExpr).Name + '.' + XTree_Identifier(Method).Name) <> nil) then
    begin
      FStaticNode := XTree_TypeCast.Create(
        ctx.GetType(XTree_Identifier(SelfExpr).Name + '.' + XTree_Identifier(Method).Name), Args[0], ctx, FDocPos);
      FStaticNode.FSettings := Self.FSettings;
      Exit(True);
    end;

    // TFoo.CreateFmt(..) for a named constructor of class TFoo: a new TFoo
    if (SelfExpr is XTree_Identifier) and (Name <> 'create') and
       (ctx.TryGetVar(XTree_Identifier(SelfExpr).Name).VarType = nil) and
       (ctx.GetType(XTree_Identifier(SelfExpr).Name) is XType_Class) then
    begin
      Concrete := False;
      if XType_Class(ctx.GetType(XTree_Identifier(SelfExpr).Name)).VMT.Get(Name, CtorEntries) then
        for i := 0 to CtorEntries.High do
          if (CtorEntries.Data[i].MethodDef is XType_Method) and XType_Method(CtorEntries.Data[i].MethodDef).IsCtor then
            Concrete := True;
      if Concrete then
      begin
        FStaticNode := XTree_ClassCreate.Create(XTree_Identifier(SelfExpr).Name, Args, ctx, FDocPos);
        XTree_ClassCreate(FStaticNode).CtorName := XTree_Identifier(Method).Name;
        FStaticNode.FSettings := Self.FSettings;
        Exit(True);
      end;
    end;

    // TFooClass(x.ClassType).Create(..): an object of the class it holds
    if (SelfExpr <> nil) and not ((SelfExpr is XTree_Identifier) and (ctx.TryGetVar(XTree_Identifier(SelfExpr).Name).VarType = nil)) and
       (SafeResType(SelfExpr) is XType_ClassRef) then
    begin
      ET := XType_ClassRef(SelfExpr.ResType()).ItemType;
      ctx.ResolveToFinalType(ET);
      Concrete := Name = 'create';
      if (ET is XType_Class) and XType_Class(ET).VMT.Get(Name, CtorEntries) then
        for i := 0 to CtorEntries.High do
          if (CtorEntries.Data[i].MethodDef is XType_Method) and XType_Method(CtorEntries.Data[i].MethodDef).IsCtor then
            Concrete := True;
      if Concrete then
      begin
        FStaticNode := XTree_ClassCreate.Create('', Args, ctx, FDocPos);
        XTree_ClassCreate(FStaticNode).ClassExpr := SelfExpr;
        XTree_ClassCreate(FStaticNode).CtorName  := XTree_Identifier(Method).Name;
        FStaticNode.FSettings := Self.FSettings;
        Exit(True);
      end;
    end;

    // High(TBigArray): the bounds of a static array type, by its name
    if (SelfExpr = nil) and (Length(Args) = 1) and (Args[0] is XTree_Identifier) and
       ((Name = 'high') or (Name = 'low') or (Name = 'length') or (Name = 'len')) and
       (ctx.TryGetVar(XTree_Identifier(Args[0]).Name).VarType = nil) and
       (ctx.GetType(XTree_Identifier(Args[0]).Name) is XType_StaticArray) then
    begin
      T := XType_StaticArray(ctx.GetType(XTree_Identifier(Args[0]).Name));
      case Name of
        'high': FStaticNode := XTree_Int.Create(IntToStr(T.Hi), ctx, FDocPos);
        'low':  FStaticNode := XTree_Int.Create(IntToStr(T.Lo), ctx, FDocPos);
      else      FStaticNode := XTree_Int.Create(IntToStr(T.Count), ctx, FDocPos);
      end;
      FStaticNode.FSettings := Self.FSettings;
      Exit(True);
    end;

    // Low(TEnum), High(TEnum): its first and last member, as a constant of it
    if (SelfExpr = nil) and (Length(Args) = 1) and (Args[0] is XTree_Identifier) and
       ((Name = 'high') or (Name = 'low')) and
       (ctx.TryGetVar(XTree_Identifier(Args[0]).Name).VarType = nil) and
       (ctx.GetType(XTree_Identifier(Args[0]).Name) is XType_Enum) and
       (ctx.GetType(XTree_Identifier(Args[0]).Name).SubOf = nil) and
       (Length(XType_Enum(ctx.GetType(XTree_Identifier(Args[0]).Name)).MemberValues) > 0) then
    begin
      ET := ctx.GetType(XTree_Identifier(Args[0]).Name);
      Bound := XType_Enum(ET).MemberValues[0];
      for i := 1 to High(XType_Enum(ET).MemberValues) do
        if ((Name = 'high') and (XType_Enum(ET).MemberValues[i] > Bound)) or
           ((Name = 'low') and (XType_Enum(ET).MemberValues[i] < Bound)) then
          Bound := XType_Enum(ET).MemberValues[i];
      FStaticNode := XTree_Invoke.Create(
        XTree_Identifier.Create(XTree_Identifier(Args[0]).Name, ctx, FDocPos),
        [XTree_Int.Create(IntToStr(Bound), ctx, FDocPos)], ctx, FDocPos);
      FStaticNode.FSettings := Self.FSettings;
      Exit(True);
    end;

    // Low(x), High(x) of an enum variable x, as of its type
    if (Length(Args) = 1) and (SelfExpr = nil) and ((Name = 'high') or (Name = 'low')) and
       not ((Args[0] is XTree_Identifier) and (ctx.TryGetVar(XTree_Identifier(Args[0]).Name).VarType = nil)) and
       (SafeResType(Args[0]) is XType_Enum) and (Length(XType_Enum(SafeResType(Args[0])).MemberValues) > 0) then
    begin
      ET := SafeResType(Args[0]);
      if ET.SubOf <> nil then
      begin
        Bound := ET.RangeHi;
        if Name = 'low' then Bound := ET.RangeLo;
      end else
      begin
        Bound := XType_Enum(ET).MemberValues[0];
        for i := 1 to High(XType_Enum(ET).MemberValues) do
          if ((Name = 'high') and (XType_Enum(ET).MemberValues[i] > Bound)) or
             ((Name = 'low') and (XType_Enum(ET).MemberValues[i] < Bound)) then
            Bound := XType_Enum(ET).MemberValues[i];
      end;
      FStaticNode := XTree_TypeCast.Create(ET, XTree_Int.Create(IntToStr(Bound), ctx, FDocPos), ctx, FDocPos);
      FStaticNode.FSettings := Self.FSettings;
      Exit(True);
    end;

    // Low(TColor), High(TColor), for TColor = Int32: a constant of the type
    if (SelfExpr = nil) and (Length(Args) = 1) and (Args[0] is XTree_Identifier) and
       ((Name = 'high') or (Name = 'low')) and
       (ctx.TryGetVar(XTree_Identifier(Args[0]).Name).VarType = nil) then
    begin
      ET := ctx.GetType(XTree_Identifier(Args[0]).Name);
      if ET is XType_WideBool then
      begin
        FStaticNode := XTree_TypeCast.Create(ET, XTree_Bool.Create(BoolToStr(Name = 'high', 'True', 'False'), ctx, FDocPos), ctx, FDocPos);
        FStaticNode.FSettings := Self.FSettings;
        Exit(True);
      end;
      if (ET <> nil) and (((ET.BaseType in XprIntTypes + [xtAnsiChar, xtUnicodeChar]) and not (ET is XType_Enum) and not (ET is XType_Pointer)) or (ET.SubOf <> nil)) then
      begin
        if ET.SubOf <> nil then
        begin
          Bound := ET.RangeHi;
          if Name = 'low' then Bound := ET.RangeLo;
        end
        else if ET.BaseType in XprUnsignedInts + [xtAnsiChar, xtUnicodeChar] then
        begin
          Bound := 0;
          if Name = 'high' then Bound := Int64(High(UInt64) shr (64 - 8 * ET.Size()));
        end else
        begin
          Bound := High(Int64) shr (64 - 8 * ET.Size());
          if Name = 'low' then Bound := -Bound - 1;
        end;
        BoundNode := XTree_Int.Create(IntToStr(Bound), ctx, FDocPos);
        // -1 is all 64 bits set, also where an Int has 32
        if (ET.BaseType = xtUInt64) and (Bound < 0) then
        begin
          BoundNode.Expected   := xtUInt64;
          BoundNode.IsUnsigned := True;
        end;
        FStaticNode := XTree_Invoke.Create(
          XTree_Identifier.Create(XTree_Identifier(Args[0]).Name, ctx, FDocPos),
          [BoundNode], ctx, FDocPos);
        FStaticNode.FSettings := Self.FSettings;
        Exit(True);
      end;
    end;

    // {$zerobasedstrings off}: Low(s) is 1 and High(s) its length
    if FSettings.OneBasedStrings and ((Name = 'high') or (Name = 'low')) then
    begin
      Target := nil;
      if (SelfExpr <> nil) and (Length(Args) = 0) then Target := SelfExpr;
      if (SelfExpr = nil)  and (Length(Args) = 1) then Target := Args[0];
      if (Target <> nil) and (SafeResType(Target) <> nil) and (SafeResType(Target).BaseType in XprStringTypes) then
      begin
        if Name = 'low' then
          FStaticNode := XTree_Int.Create('1', ctx, FDocPos)
        else
        begin
          FStaticNode := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Len', ctx, FDocPos), [], ctx, FDocPos);
          XTree_Invoke(FStaticNode).SelfExpr := Target;
        end;
        FStaticNode.FSettings := Self.FSettings;
        Exit(True);
      end;
    end;

    Target := nil;
    NArgs := Length(Args);
    if (SelfExpr <> nil) and (SafeResType(SelfExpr) is XType_StaticArray) then
      Target := SelfExpr
    else if (SelfExpr = nil) and (Length(Args) >= 1) and (Args[0] <> nil) and
            not (Args[0] is XTree_NamedArg) and
            (Name <> 'sizeof') and (Name <> 'addr') and (Name <> 'default') and
            (SafeResType(Args[0]) is XType_StaticArray) then
    begin
      Target := Args[0];
      NArgs := Length(Args) - 1;
    end;

    if Target <> nil then
    begin
      T := XType_StaticArray(Target.ResType());

      // a routine declared for the static type itself is the one that is meant:
      // Clear(var X: TFixed) is not the built-in Clear
      Concrete := False;
      Cands := ctx.GetVarList(Name);
      for i := 0 to Cands.High do
        if (Cands.Data[i].VarType is XType_Method) and
           (XType_Method(Cands.Data[i].VarType).TypeMethod = (Target = SelfExpr)) and
           (Length(XType_Method(Cands.Data[i].VarType).Params) > 0) and
           XType_Method(Cands.Data[i].VarType).Params[0].Equals(T) and
           (DistinctName(XType_Method(Cands.Data[i].VarType).Params[0]) = DistinctName(T)) then
          Concrete := True;

      if (NArgs = 0) and (not Concrete) then
        case Name of
          'len', 'length': FStaticNode := XTree_Int.Create(IntToStr(T.Count), ctx, FDocPos);
          'high':          FStaticNode := XTree_Int.Create(IntToStr(T.Hi), ctx, FDocPos);
          'low':           FStaticNode := XTree_Int.Create(IntToStr(T.Lo), ctx, FDocPos);
        end;

      if (FStaticNode = nil) and (not Concrete) then
        case Name of
          'setlen', 'setlength', 'append', 'extend', 'insert', 'delete', 'deleterange',
          'remove', 'pop', 'clear', '__appendrange__':
            ctx.RaiseExceptionFmt('Cannot change the length of a static array (`%s`)', [T.ToString()], FDocPos);
        end;

      // a.M(): `array of T`'s method, unless the static type has its own M.
      // Copy(a, 1, 2) of Pascal is an `array of T` too, whatever a's length
      if (FStaticNode = nil) and ((Target = SelfExpr) or ((Name = 'copy') and FSettings.PascalInts)) then
      begin
        if Concrete or (Name = 'collect') then
          // as it is
        else if Target = SelfExpr then
          SelfExpr := XTree_StaticView.Create(SelfExpr, ctx, SelfExpr.FDocPos)
        else
          Args[0] := XTree_StaticView.Create(Args[0], ctx, Args[0].FDocPos);
      end;
    end;

    if FStaticNode <> nil then
      FStaticNode.FSettings := Self.FSettings;
  end;
  Result := FStaticNode <> nil;
end;

// Another try for arguments that can be more than one type: in Pascal a
// literal and an array of characters are a PChar where only that fits,
// StrLen('text'), and the array is a String after that. In Express 'a' is a
// Char where only that fits. Which of them is what shows by trying: 'l' in
// StrScan('hello', 'l') stays a Char.
function XTree_Invoke.ResolveWithPChars(out Func: TXprVar; out FuncType: XType): Boolean;
const
  MOST = 4;
var
  Which: array[0..MOST-1] of Int32;
  n: Int32;

  function Candidate(Arg: XTree_Node): Boolean;
  begin
    if Self.FSettings.PascalInts then
      Result := (Arg is XTree_String) or (Arg is XTree_Char) or IsCharArray(Arg) or IsPlainAddress(Arg)
    else
      Result := OneCharText(Arg);
  end;

  function Changed(Arg: XTree_Node; ArraysAsText: Boolean): XTree_Node;
  begin
    if SafeResType(Arg) is XType_ShortString then Exit(AsValue(Arg));
    if not Self.FSettings.PascalInts then
      Exit(XTree_Char.Create(XTree_String(Arg).StrValue, ctx, Arg.FDocPos));
    if IsCharArray(Arg) then
    begin
      if ArraysAsText then Exit(CharArrayAsText(Arg));
      Exit(CharArrayAsPChar(Arg));
    end;
    if IsPlainAddress(Arg) then
    begin
      Result := XTree_TypeCast.Create(ctx.GetType('Pointer'), Arg, ctx, Arg.FDocPos);
      Result.FSettings := Self.FSettings;
      Exit;
    end;
    Result := XTree_Invoke.Create(XTree_Identifier.Create('PChar', ctx, FDocPos),
      [XTree_String.Create(XTree_Const(Arg).StrValue, ctx, FDocPos)], ctx, Arg.FDocPos);
    Result.FSettings := Self.FSettings;
  end;

  function TryAll(ArraysAsText: Boolean): Boolean;
  var
    Saved: XNodeArray;
    i, Mask: Int32;
  begin
    Result := False;
    for Mask := 1 to (1 shl n) - 1 do
    begin
      Saved := System.Copy(Args);
      for i := 0 to n - 1 do
        if Mask and (1 shl i) <> 0 then
          Args[Which[i]] := Changed(Saved[Which[i]], ArraysAsText);
      Result := ResolveMethodInner(Func, FuncType);
      if Result then Exit;
      Args := Saved;
    end;
  end;

var
  i: Int32;
  HasArray: Boolean;
begin
  n := 0;
  HasArray := False;
  for i := 0 to High(Args) do
    if (n < MOST) and Candidate(Args[i]) then
    begin
      if IsCharArray(Args[i]) then HasArray := True;
      Which[n] := i;
      Inc(n);
    end;
  if n = 0 then Exit(False);
  Result := TryAll(False) or (HasArray and TryAll(True));
end;

// The arguments of a call through a value, where there is no overload to look
// for: a list is what the parameter is, and so is Pascal's @x and 'text' where
// a pointer is taken.
procedure XTree_Invoke.FitArgs(Callee: XType; Offset: Int32);
var
  FuncType: XType_Method;
  i: Int32;
  P: XType;
  IsPtr: Boolean;
begin
  FuncType := Callee as XType_Method;
  for i := 0 to Min(High(Args), High(FuncType.Params) - Offset) do
  begin
    P := FuncType.Params[i + Offset];
    if (Args[i] is XTree_InitializerList) and (P is XType_Array) and (XTree_InitializerList(Args[i]).TypedAs = nil) then
      XTree_InitializerList(Args[i]).TypedAs := P;

    if not Self.FSettings.PascalInts then Continue;
    IsPtr := (P is XType_Pointer) and (P.BaseType = xtPointer);
    if IsPtr and IsPlainAddress(Args[i]) and not P.Equals(Args[i].ResType()) then
      Args[i] := XTree_TypeCast.Create(P, Args[i], ctx, Args[i].FDocPos)
    else if IsPtr and ((Args[i] is XTree_String) or (Args[i] is XTree_Char)) then
      Args[i] := XTree_Invoke.Create(XTree_Identifier.Create('PChar', ctx, FDocPos),
        [XTree_String.Create(XTree_Const(Args[i]).StrValue, ctx, FDocPos)], ctx, Args[i].FDocPos)
    else
      Continue;
    Args[i].FSettings := Self.FSettings;
  end;
end;

(*
  A static array passed where no overload takes it is passed as `array of T`
  (an open array, as FPC does), if that then resolves.
*)
function XTree_Invoke.ResolveMethod(out Func: TXprVar; out FuncType: XType): Boolean;
var
  Plain: string;
  ArgTypes: XTypeArray;
  StaticName: string;
  Found: TXprVar;
  SavedSelf, SavedMethod: XTree_Node;
  Saved: XNodeArray;
  SavedNamed: XNodeArray;
  i: Int32;
  Changed: Boolean;
begin
  // {$zerobasedstrings off}: the parser took a bare Insert(a, b, c) for the
  // string routine, but the object has a method of that name
  if (SelfExpr = nil) and (Method is XTree_Identifier) and Self.FSettings.OneBasedStrings and (ctx.WithStack.High >= 0) then
  begin
    Plain := XprCase(XTree_Identifier(Method).Name);
    if (Plain = 'insert1') or (Plain = 'delete1') or (Plain = 'copy1') then
    begin
      SetLength(Plain, Length(Plain) - 1);
      ArgTypes := nil;
      for i := 0 to High(Args) do ArgTypes += SafeResType(Args[i]);
      for i := ctx.WithStack.High downto 0 do
        if ctx.ResolveMethod(Plain, ArgTypes, ctx.WithStack.Data[i].ObjVar.VarType, nil, [], FDocPos, nil, False, True) <> NullVar then
        begin
          Method := XTree_Identifier.Create(Plain, ctx, Method.FDocPos);
          Break;
        end;
    end;
  end;

  // in Pascal a class function of Self's class hides a routine of the name
  if (SelfExpr = nil) and (Method is XTree_Identifier) and Self.FSettings.PascalInts and
     (ctx.TryGetVar('self').VarType is XType_Class) then
  begin
    StaticName := ctx.FindStatic('', XTree_Identifier(Method).Name, ctx.TryGetVar('self').VarType);
    if StaticName <> '' then
    begin
      // unless an ordinary method of the name takes these arguments:
      // Synchronize(@Tell) beside a class procedure Synchronize(Thread, Method)
      ArgTypes := nil;
      for i := 0 to High(Args) do ArgTypes += SafeResType(Args[i]);
      Found := ctx.ResolveMethod(XTree_Identifier(Method).Name, ArgTypes, ctx.TryGetVar('self').VarType, nil, [], FDocPos, nil, False, True);
      if not ((Found.VarType is XType_Method) and XType_Method(Found.VarType).TypeMethod) then
        Method := XTree_Identifier.Create(StaticName, ctx, Method.FDocPos);
    end;
  end;

  Result := ResolveMethodInner(Func, FuncType);
  // a call through a field: its lists are what the parameters are
  if Result and (Func = NullResVar) and (FuncType is XType_Method) then
    FitArgs(FuncType, 0);
  if Result then Exit;

  // TRec.Make(...), of the type or on a value of it: a static method (and a
  // record's constructor) is a plain function named !TRec.Make. A method calls
  // those of its own class by their name alone.
  if Method is XTree_Identifier then
  begin
    StaticName := '';
    if SelfExpr = nil then
    begin
      if ctx.TryGetVar('self').VarType is XType_Class then
        StaticName := ctx.FindStatic('', XTree_Identifier(Method).Name, ctx.TryGetVar('self').VarType);
    end
    else if IsTypeName(ctx, SelfExpr) then
      StaticName := ctx.FindStatic(XTree_Identifier(SelfExpr).Name, XTree_Identifier(Method).Name)
    else if SafeResType(SelfExpr) <> nil then
      StaticName := ctx.FindStatic('', XTree_Identifier(Method).Name, SafeResType(SelfExpr));

    if StaticName <> '' then
    begin
      SavedSelf := SelfExpr;
      SavedMethod := Method;
      Method := XTree_Identifier.Create(StaticName, ctx, Method.FDocPos);
      SelfExpr := nil;
      Result := ResolveMethod(Func, FuncType);
      if Result then Exit;
      Method.Free;
      Method := SavedMethod;
      SelfExpr := SavedSelf;
    end;
  end;

  // obj.Count as an argument: the value of a call, where no overload took
  // the bound method (which is what addr() is for)
  if not GArgsCallNoArgFuncs and
     not ((Method is XTree_Identifier) and (XprCase(XTree_Identifier(Method).Name) = 'addr')) then
  begin
    GArgsCallNoArgFuncs := True;
    try
      Result := ResolveMethod(Func, FuncType);
    finally
      GArgsCallNoArgFuncs := False;
    end;
    if Result then Exit;
  end;
  if Length(Args) = 0 then Exit;

  Saved := System.Copy(Args);
  SavedNamed := nil;
  SetLength(SavedNamed, Length(Args));
  Changed := False;
  for i := 0 to High(Args) do
  begin
    SavedNamed[i] := nil;
    if Args[i] = nil then Continue;
    if Args[i] is XTree_NamedArg then
    begin
      if SafeResType(XTree_NamedArg(Args[i]).Value) is XType_StaticArray then
      begin
        SavedNamed[i] := XTree_NamedArg(Args[i]).Value;
        XTree_NamedArg(Args[i]).Value := XTree_StaticView.Create(SavedNamed[i], ctx, SavedNamed[i].FDocPos);
        Changed := True;
      end;
    end
    else if SafeResType(Args[i]) is XType_StaticArray then
    begin
      Args[i] := XTree_StaticView.Create(Args[i], ctx, Args[i].FDocPos);
      Changed := True;
    end;
  end;
  if not Changed then
    Exit(ResolveWithPChars(Func, FuncType));

  Result := ResolveMethodInner(Func, FuncType);
  if not Result then
  begin
    Args := Saved;
    for i := 0 to High(Args) do
      if SavedNamed[i] <> nil then
        XTree_NamedArg(Args[i]).Value := SavedNamed[i];
    Result := ResolveWithPChars(Func, FuncType);
  end;
end;

function XTree_Invoke.ResolveMethodInner(out Func: TXprVar; out FuncType: XType): Boolean;

  function NoRequiredArgs(M: XType_Method): Boolean;
  var k: Int32;
  begin
    Result := True;
    for k := Ord(M.TypeMethod) to High(M.Params) do
      if (k > High(M.ParamDefaults)) or (M.ParamDefaults[k] = NullVar) then
        Exit(False);
  end;

  // obj.Size where Size is a read property: its value, not a bound method
  function IsPropertyRead(F: XTree_Field): Boolean;
  var
    LT: XType;
    PM: TXprVar;
  begin
    Result := False;
    if not (F.Right is XTree_Identifier) then Exit;
    LT := SafeResType(F.Left);
    if LT = nil then Exit;
    PM := ctx.ResolveMethod(XTree_Identifier(F.Right).Name, [], LT, nil, [], F.FDocPos);
    Result := (PM <> NullResVar) and (PM.VarType is XType_Method) and
              ((XType_Method(PM.VarType).AccessStyle = mtRead) or
               // a second try: a function without arguments is called (Pascal)
               (GArgsCallNoArgFuncs and (XType_Method(PM.VarType).ReturnType <> nil)));
  end;

  function HidesFields(const V: TXprVar): Boolean;
  begin
    Result := (V.VarType <> nil) and not ((V.VarType is XType_Method) and XType_Method(V.VarType).TypeMethod);
  end;

  // Method is a property of the type whose value is a routine: that is called
  function HoldsRoutine(Subject: XType): Boolean;
  var Getter: TXprVar;
  begin
    Result := False;
    if not Self.FSettings.PascalInts or not ((Subject is XType_Class) or (Subject is XType_Record)) then Exit;
    Getter := ctx.ResolveMethod(XTree_Identifier(Method).Name, [], Subject, nil, [], FDocPos);
    Result := (Getter.VarType is XType_Method) and (XType_Method(Getter.VarType).AccessStyle = mtRead) and
              ((XType_Method(Getter.VarType).ReturnType is XType_Lambda) or
               (XType_Method(Getter.VarType).ReturnType is XType_Method));
  end;

var
  i: Int32;
  arguments: XTypeArray;
  ArgNames: TStringArray;
  rettype, fieldType, selfResType, innerMethod: XType;

  // Pascal: a number has the smallest type that holds it, so between
  // Hex(x: Byte) and Hex(x: Int64) the first is the one for Hex(255)
  procedure FitLiterals();
  var
    k: Int32;
    Value: Int64;
    Typ: EExpressBaseType;
    Small: XTypeArray;
    Better: TXprVar;
    SelfTyp: XType;

    function Fits(F: TXprVar; Index: Int32; const Types: TBaseTypeSet): Boolean;
    var P: Int32;
    begin
      P := Index + Ord(XType_Method(F.VarType).TypeMethod);
      Result := (P <= High(XType_Method(F.VarType).Params)) and
                (XType_Method(F.VarType).Params[P].BaseType in Types) and
                not (XType_Method(F.VarType).Params[P] is XType_Enum);
    end;

  begin
    Small := nil;
    for k := 0 to High(Args) do
      if (Args[k] is XTree_UnaryOp) and (XTree_UnaryOp(Args[k]).OP = op_Sub) and (XTree_UnaryOp(Args[k]).Left is XTree_Int) and
         not XTree_Int(XTree_UnaryOp(Args[k]).Left).IsUnsigned then
        Args[k] := XTree_Int.Create('-' + XTree_Int(XTree_UnaryOp(Args[k]).Left).StrValue, ctx, Args[k].FDocPos);
    for k := 0 to High(Args) do
      if (Args[k] is XTree_Int) and not XTree_Int(Args[k]).IsUnsigned and
         (Args[k].ResType().BaseType = xtInt64) and Fits(Func, k, [xtInt64]) then
      begin
        Value := XTree_Int(Args[k]).Value;
        if (Value < Low(Int32)) or (Value > High(UInt32)) then Continue
        else if (Value >= -128)   and (Value <= 127)   then Typ := xtInt8
        else if (Value >= 0)      and (Value <= 255)   then Typ := xtUInt8
        else if (Value >= -32768) and (Value <= 32767) then Typ := xtInt16
        else if (Value >= 0)      and (Value <= 65535) then Typ := xtUInt16
        else if Value <= High(Int32)                   then Typ := xtInt32
        else                                                Typ := xtUInt32;
        if Small = nil then Small := System.Copy(arguments);
        Small[k] := ctx.GetType(Typ);
      end;
    if (Small = nil) or (ctx.GetVarList(XTree_Identifier(Method).Name).Size <= 1) then Exit;

    SelfTyp := nil;
    if SelfExpr <> nil then SelfTyp := SelfExpr.ResType();
    try
      Better := ctx.ResolveMethod(XTree_Identifier(Method).Name, Small, SelfTyp, rettype, ExplicitTypeParams, FDocPos, ArgNames);
    except
      Exit; // several fit as well as each other
    end;
    if not (Better.VarType is XType_Method) then Exit;
    for k := 0 to High(Args) do
      if (Small[k] <> arguments[k]) and not Fits(Better, k, XprIntTypes) then Exit;

    for k := 0 to High(Args) do
      if Small[k] <> arguments[k] then
        XTree_Int(Args[k]).SetExpectedType(XType_Method(Better.VarType).Params[k + Ord(XType_Method(Better.VarType).TypeMethod)].BaseType);
    Func := Better;
  end;

var
  methType: XType;
  inner: XType;
  FieldNode: XTree_Node;
  IsSys: Boolean;
begin
  // create_callback(f, cdecl): that names a convention, no variable
  if (SelfExpr = nil) and (Length(Args) = 2) and (Args[1] is XTree_Identifier) and (Method is XTree_Identifier) and
     (XprCase(PlainName(XTree_Identifier(Method).Name)) = 'create_callback') and
     (ctx.TryGetVar(XTree_Identifier(Args[1]).Name) = NullResVar) then
  begin
    Func     := NullResVar;
    FuncType := nil;
    Exit(False);
  end;
  Result := False;

  // `TFoo.Create(...)` on the class itself (not an instance) has no object
  // to construct into: it used to resolve to nothing and crash the compiler.
  if (SelfExpr is XTree_Identifier) and (Method is XTree_Identifier) and
     (XprCase(XTree_Identifier(Method).Name) = 'create') and
     (ctx.TryGetVar(XTree_Identifier(SelfExpr).Name).VarType = nil) and
     (ctx.GetType(XTree_Identifier(SelfExpr).Name) is XType_Class) then
    ctx.RaiseExceptionFmt('Constructors must be called with `new`: write `new %s(...)`, not `%s.Create(...)`',
      [XTree_Identifier(SelfExpr).Name, XTree_Identifier(SelfExpr).Name], FDocPos);

  arguments := [];
  SetLength(arguments, Length(Self.Args));

  rettype := nil;
  if SpecializeResType <> '' then
    rettype := ctx.GetType(SpecializeResType);

  if retType = nil then
    retType := Self.FResTypeHint;

  // points.IndexOf([1, 2]): what is looked for is an item, a record here.
  // points.Equals([]), points.Equals([[1, 2], [3, 4]]): another array of the same type
  if (SelfExpr <> nil) and (Method is XTree_Identifier) and (Length(Args) = 1) and
     (Args[0] is XTree_InitializerList) then
  begin
    selfResType := SelfExpr.ResType();
    case XprCase(PlainName(XTree_Identifier(Method).Name)) of
      'equals', 'difference', 'symdifference', 'intersection':
        if (selfResType is XType_Array) and
           ((Length(XTree_InitializerList(Args[0]).Items) = 0) or
            ((XType_Array(selfResType).ItemType is XType_Record) and
             (XTree_InitializerList(Args[0]).Items[0] is XTree_InitializerList))) then
          XTree_InitializerList(Args[0]).TypedAs := selfResType;
      'indexof', 'indicesof', 'contains':
        if (selfResType is XType_Array) and (XType_Array(selfResType).ItemType is XType_Record) and
           (XType_Record(XType_Array(selfResType).ItemType).FieldNames.Size =
            Length(XTree_InitializerList(Args[0]).Items)) then
          Args[0].SetResTypeHint(XType_Array(selfResType).ItemType);
    end;
  end;

  ArgNames := nil;
  SetLength(ArgNames, Length(Self.Args));
  for i:=0 to High(Args) do
  begin
    ArgNames[i] := '';
    if Args[i] = nil then
      Arguments[i] := nil   // positional pass/default - treated as wildcard
    else if Args[i] is XTree_NamedArg then
    begin
      // Overload resolution places named args by name (ArgNames); the actual
      // reordering into parameter slots happens at Compile time.
      ArgNames[i] := XTree_NamedArg(Args[i]).ArgName;
      if XTree_NamedArg(Args[i]).Value <> nil then
        Arguments[i] := XTree_NamedArg(Args[i]).Value.ResType()
      else
        Arguments[i] := nil;
    end
    else if (Self.Args[i] is XTree_InitializerList) and
            (XTree_InitializerList(Self.Args[i]).TypedAs = nil) and (Self.Args[i].FResTypeHint = nil) then
    begin
      // a list with no type of its own ([], or [[1, 2], Box(..)]): RetypeListArgs
      // gives it the parameter's
      try
        if Length(XTree_InitializerList(Self.Args[i]).Items) = 0 then Arguments[i] := nil
        else Arguments[i] := Self.Args[i].ResType();
      except
        Arguments[i] := nil;
      end;
      if Arguments[i] = nil then
      begin
        Arguments[i] := XType.Create(xtUnknown);
        ctx.AddManagedType(Arguments[i]);
      end;
    end
    else if (Self.Args[i] is XTree_Field) and (XTree_Field(Self.Args[i]).FResType = nil) and
            not IsPropertyRead(XTree_Field(Self.Args[i])) and
            not ((Self.Args[i] is XTree_FieldOrCall) and (XTree_FieldOrCall(Self.Args[i]).AsCall() <> nil)) and
            (XTree_BoundMethod.TryFrom(Self.Args[i], ctx) <> nil) then
      // obj.Method as an argument (addr(obj.Method)): typed as the bound closure
      Arguments[i] := XTree_BoundMethod.TryFrom(Self.Args[i], ctx).ResType()
    else
      Arguments[i] := Self.Args[i].ResType();
  end;

  // --- WITH STACK RESOLUTION ---
  // Iterate top-down to prioritize latest bound with subjects
  // (system::Copy is no method of a subject)
  IsSys := (Method is XTree_Identifier) and IsSystemName(XTree_Identifier(Method).Name);
  if (SelfExpr = nil) and (Method is XTree_Identifier) and not IsSys then
  begin
    for i := ctx.WithStack.High downto 0 do
    begin
      Func := ctx.ResolveMethod(
        XTree_Identifier(Method).Name, Arguments,
        ctx.WithStack.Data[i].ObjVar.VarType, rettype,
        ExplicitTypeParams, Self.FDocPos, ArgNames, True
      );

      // only a method of the subject's type binds it as Self: a free (generic)
      // function can also match with the subject as its first argument
      if (Func <> NullVar) and not ((Func.VarType is XType_Method) and XType_Method(Func.VarType).TypeMethod) then
        Func := NullVar;

      if Func <> NullVar then
      begin
        // We found a match! Bind this WithStack object as `Self`
        SelfExpr := XTree_VarStub.Create(ctx.WithStack.Data[i].ObjVar, ctx, FDocPos);
        break;
      end;
    end;
  end;
  // ----------------------------------------------

  if not(Self.Method is XTree_Identifier) then
  begin
    // Non-identifier method: e.g. (Decr as func(Double): Double)(z)
    // Method is an expression that evaluates to a callable.
    // Resolve FuncType from ResType() and leave Func = NullResVar
    // Same signal used for field-stored lambdas; Compile handles it.
    methType := Self.Method.ResType();
    if methType = nil then
      ctx.RaiseException('Cannot determine type of method expression', Self.Method.FDocPos);

    if methType is XType_Lambda then
    begin
      inner := XType_Lambda(methType).FieldType('method');
      if not (inner is XType_Method) then
        ctx.RaiseException('Lambda field ''method'' is not an XType_Method', FDocPos);
      FuncType := inner as XType_Method;
    end
    else if methType is XType_Method then
      FuncType := XType_Method(methType)
    else
      ctx.RaiseException('Method expression does not resolve to a callable type', Self.Method.FDocPos);

    Func   := NullResVar;
    Result := True;
    Exit;
  end;

  // ctx.RaiseException(..) where ctx is a function without arguments (a
  // method of Self): the object it returns
  if (SelfExpr is XTree_Identifier) and (SafeResType(SelfExpr) is XType_Method) and
     (XType_Method(SafeResType(SelfExpr)).ReturnType <> nil) and
     NoRequiredArgs(XType_Method(SafeResType(SelfExpr))) then
  begin
    SelfExpr := XTree_Invoke.Create(SelfExpr, [], ctx, SelfExpr.FDocPos);
    SelfExpr.FSettings := Self.FSettings;
    // a read property (ctx of XTree_Node) is read the same way
    XTree_Invoke(SelfExpr).PropertyAccess := True;
  end;

  if SelfExpr <> nil then
  begin
    if SelfExpr.ResType = nil then
      ctx.RaiseException('Self expression has no type', SelfExpr.FDocPos);

    ctx.WritesProperty := PropertyWrite;
    try
      Func := ctx.ResolveMethod(XTree_Identifier(Method).Name, Arguments, SelfExpr.ResType(), rettype, ExplicitTypeParams, SelfExpr.FDocPos, ArgNames);
    finally
      ctx.WritesProperty := False;
    end;
  end
  else
    Func := ctx.ResolveMethod(XTree_Identifier(Method).Name, Arguments, nil, rettype, ExplicitTypeParams, Self.FDocPos, ArgNames);

  if Self.FSettings.PascalInts and (Func.VarType is XType_Method) then
    FitLiterals();

  // System.Format('%d', [1]): a list for a parameter of Express's own routine
  if (Func = NullResVar) and IsSys then
    Func := RetypeListArgs(Arguments, rettype, ArgNames);

  // system::SetLen(arr, 5) is arr.system::SetLen(5)
  if IsSys and (Func = NullResVar) and (SelfExpr = nil) and (Length(Args) > 0) and
     (Args[0] <> nil) and (ArgNames[0] = '') and (Arguments[0] <> nil) and
     (Arguments[0].BaseType <> xtUnknown) then
  begin
    Func := ctx.ResolveMethod(XTree_Identifier(Method).Name, System.Copy(Arguments, 1), Arguments[0], rettype,
                              ExplicitTypeParams, Self.FDocPos, System.Copy(ArgNames, 1));
    if Func <> NullResVar then
    begin
      SelfExpr  := Args[0];
      Args      := System.Copy(Args, 1);
      Arguments := System.Copy(Arguments, 1);
      ArgNames  := System.Copy(ArgNames, 1);
    end;
  end;

  // A list literal takes its type from the parameter it is passed to:
  // Test([1, 2]) for Test(a: array of Int32), and [1..3] as an array or a set.
  if (Func = NullResVar) and (Method is XTree_Identifier) then
    Func := RetypeListArgs(Arguments, rettype, ArgNames);

  // @Match with several Match: the one that the parameter takes
  if (Func = NullResVar) and (Method is XTree_Identifier) then
    Func := PickRoutineArgs(Arguments, rettype, ArgNames);

  // the same for a method of a with subject: Run(4, []) inside `with x do`
  if (Func = NullResVar) and (SelfExpr = nil) and (Method is XTree_Identifier) and not IsSys then
    for i := ctx.WithStack.High downto 0 do
    begin
      SelfExpr := XTree_VarStub.Create(ctx.WithStack.Data[i].ObjVar, ctx, FDocPos);
      Func := RetypeListArgs(Arguments, rettype, ArgNames);
      if (Func <> NullResVar) and (Func.VarType is XType_Method) and XType_Method(Func.VarType).TypeMethod then
        Break;
      Func := NullResVar;
      SelfExpr := nil;
    end;

  // a field of a with subject (Self in a Pascal method) that holds a
  // routine, called bare: HashFunc(key)
  if (Func = NullResVar) and (SelfExpr = nil) and (Method is XTree_Identifier) and not IsSys and
     (Self.FSettings.PascalInts or not HidesFields(ctx.TryGetVar(XTree_Identifier(Method).Name))) then
    for i := ctx.WithStack.High downto 0 do
    begin
      // what a routine declares itself hides the fields of its Self
      if ctx.WithStack.Data[i].Implicit and HidesFields(ctx.TryGetVar(XTree_Identifier(Method).Name)) and
         not ctx.TryGetVar(XTree_Identifier(Method).Name).IsGlobal then Continue;
      selfResType := ctx.WithStack.Data[i].ObjVar.VarType;
      fieldType := nil;
      if selfResType is XType_Record then
        fieldType := XType_Record(selfResType).FieldType(XTree_Identifier(Method).Name)
      else if selfResType is XType_Class then
        fieldType := XType_Class(selfResType).FieldType(XTree_Identifier(Method).Name);
      if (fieldType is XType_Method) or (fieldType is XType_Lambda) or
         ((fieldType = nil) and HoldsRoutine(selfResType)) then
      begin
        SelfExpr := XTree_VarStub.Create(ctx.WithStack.Data[i].ObjVar, ctx, FDocPos);
        Break;
      end;
    end;

  // fallback for field stored function pointers
  if (Func = NullResVar) and (SelfExpr <> nil) and
     (Method is XTree_Identifier) then
  begin
    fieldType := nil;
    selfResType := SelfExpr.ResType();

    if selfResType is XType_Record then
      fieldType := XType_Record(selfResType).FieldType(XTree_Identifier(Method).Name)
    else if selfResType is XType_Class then
      fieldType := XType_Class(selfResType).FieldType(XTree_Identifier(Method).Name);

    if (fieldType = nil) and HoldsRoutine(selfResType) then
    begin
      Method := XTree_Field.Create(SelfExpr, Method, ctx, FDocPos);
      Method.FSettings := Self.FSettings;
      SelfExpr := nil;
      Exit(ResolveMethodInner(Func, FuncType));
    end;

    if (fieldType <> nil) and
       ((fieldType is XType_Method) or (fieldType is XType_Lambda)) then
    begin
      // Set FuncType so ResType() and Compile() know what to expect
      // Leave Func = NullResVar as signal for Compile to do field access
      if fieldType is XType_Lambda then
      begin
        innerMethod := XType_Lambda(fieldType).FieldType('method');
        if not (innerMethod is XType_Method) then
          ctx.RaiseException('Lambda field ''method'' is not an XType_Method', FDocPos);
        FuncType := innerMethod as XType_Method;
      end
      else
        FuncType := fieldType as XType_Method;

      Result := True;
      Exit;
    end;
  end;

  if Func.VarType is XType_Lambda then
    FuncType := XType_Lambda(Func.VarType).FieldType('method') as XType_Method
  else
    FuncType := Func.VarType;

  Result := FuncType <> nil;
end;

function XTree_Invoke.ToString(offset:string=''): string;
var i: Int32;
begin
  if Method is XTree_Identifier then
  begin
    Result := Offset + System.Copy(Self.ClassName(), 7, Length(Self.ClassName())-6)+'('+XTree_Identifier(Method).Name+'(';
    for i:=0 to High(Args) do Result += Args[i].ToString() +', ';
    Result +='))';
  end else
  begin
    Result := Offset + System.Copy(Self.ClassName(), 7, Length(Self.ClassName())-6)+'(';
    for i:=0 to High(Args) do Result += Args[i].ToString() +', ';
    Result +=')';

  end;
end;

function XTree_Invoke.InfoString(funcType: XType): string;
begin
  if Method is XTree_Identifier then
    Result := XTree_Identifier(Method).Name
  else
    Result := funcType.ToString();
end;

function XTree_Invoke.ResType(): XType;
var
  funcType: XType;
  func: TXprVar;
  ErrorArgs: string; ArgCount: Int32;
  MagicNode: XTree_Node;
begin

  if FResType = nil then
  begin
    if StaticRewrite() then
    begin
      FResType := FStaticNode.ResType();
      Exit(FResType);
    end;

    if(Method is XTree_Identifier) and (Length(Args) = 1) and (CastType() <> nil) then
    begin
      FResType := CastType();
      Exit(FResType);
    end;

    if Self.ResolveMethod(Func, funcType) then
    begin
      if funcType is XType_Method then
        FResType := XType_Method(funcType).ReturnType
      else if funcType is XType_Lambda then
        FResType := (XType_Lambda(funcType).FieldType('method') as XType_Method).ReturnType
      else
        ctx.RaiseException('Resolved function has unexpected type', FDocPos);
    end else
    begin
      // magic method
      if (Method is XTree_Identifier) and (SelfExpr = nil) and
         (MagicMethods.Get(XprCase(PlainName(XTree_Identifier(Method).Name)), MagicNode)) then
      begin
        XTree_Invoke(MagicNode).Args     := Self.Args;
        XTree_Invoke(MagicNode).Method   := Self.Method;
        XTree_Invoke(MagicNode).SelfExpr := Self.SelfExpr;
        XTree_Invoke(MagicNode).FContext := Self.FContext;
        XTree_Invoke(MagicNode).FDocPos  := Self.FDocPos;
        XTree_Invoke(MagicNode).FResType := nil;
        XTree_Invoke(MagicNode).FResTypeHint := nil;
        FResType := MagicNode.ResType();
        Exit(FResType);
      end;

      // Failed
      ErrorArgs := '';
      for ArgCount:=0 to High(Args) do
      begin
        if Args[ArgCount] = nil then
          ErrorArgs += '<default>,'
        else if Args[ArgCount] is XTree_NamedArg then
          ErrorArgs += XTree_NamedArg(Args[ArgCount]).ArgName + ': ' + Args[ArgCount].ResType().ToString + ','
        else if (Args[ArgCount] is XTree_InitializerList) and (SafeResType(Args[ArgCount]) = nil) then
          ErrorArgs += '[],'
        else
          ErrorArgs += Args[ArgCount].ResType().ToString + ',';
      end;

      if Method is XTree_Identifier then
      begin
        if SelfExpr <> nil then
          ctx.RaiseException(NoMatchMessage(ctx, XTree_Identifier(Method).Name, SelfExpr.ResType(), Args), FDocPos)
        else
          ctx.RaiseException(NoMatchMessage(ctx, XTree_Identifier(Method).Name, nil, Args), FDocPos);
      end else
        ctx.RaiseException('Cannot resolve the function to call (' + ErrorArgs + ')', FDocPos);
    end;
  end;
  Result := inherited;
end;


// The default of a parameter, as an argument. Its value is made once and shared
// by all calls, so an array, which the function may write to, is passed as a copy.
function XTree_Invoke.DefaultArg(FuncType: XType; Param: Int32): XTree_Node;
var Default: XTree_Node; M: XType_Method;
begin
  M := FuncType as XType_Method;
  if (M.ParamDefaults[Param].MemPos = mpConst) and (M.ParamDefaults[Param].VarType is XType_String) then
    Exit(XTree_TextStub.Create(M.ParamDefaults[Param], ctx, FDocPos));
  Default := XTree_VarStub.Create(M.ParamDefaults[Param], ctx, FDocPos);
  // `= nil` of a procedure type: an array that is empty
  if (M.ParamDefaults[Param].VarType is XType_Pointer) and (M.ParamDefaults[Param].VarType.BaseType = xtPointer) and
     (M.Params[Param] is XType_Array) then
  begin
    Result := Default;
    Exit;
  end;
  if (M.Passing[Param] = pbRef) or not (M.Params[Param] is XType_Array) or
     (M.Params[Param] is XType_String) then Exit(Default);
  Result := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Copy', ctx, FDocPos), [], ctx, FDocPos);
  XTree_Invoke(Result).SelfExpr := Default;
  Result.FSettings := Self.FSettings;
end;

function XTree_Invoke.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  Func: TXprVar;
  FuncType: XType_Method;
  SelfVar: TXprVar;

  // If this is reached, we KNOW the overload MUST exist.
  // The method has been resolved, it would not resolve otherwise.
  function ResolveArgumentWithOperatorOverload(RV: TXprVar; Expected: XType): TXprVar;
  var
    overload, LV: TXprVar;
    stub0, stub1: XTree_VarStub;
  begin
    LV := ctx.GetTempVar(Expected);
    if (Expected is XType_String) and (RV.VarType is XType_ShortString) then
      Self.Emit(GetInstr(icFILL, [LV, Immediate(Expected.Size()), Immediate(0)]), FDocPos);
    if TryConvertSet(Self, LV, RV) then Exit(LV);

    // Undefined restype
    overload := ctx.ResolveMethod(
      OperatorFuncName(op_Asgn),
      [LV.VarType, RV.VarType],
      nil, nil, [], FDocPos
    );

    if overload = NullResVar then
      ctx.RaiseException('Failed to invoke method through overload cast', FDocPos);

    // Rewrite as a plain function call using VarStubs for the already-compiled vars.
    stub0 := XTree_VarStub.Create(LV, ctx, FDocPos);
    stub1 := XTree_VarStub.Create(RV, ctx, FDocPos);
    with XTree_Invoke.Create(
      XTree_VarStub.Create(overload, ctx, FDocPos),
      [stub0, stub1], ctx, FDocPos) do
    try
      Compile(Dest, []);
    finally
      Free;
    end;

    Result := LV;
  end;

  procedure PushArgsToStack();
  var
    i, k, paramIndex, impliedArgs, positionalSlot, namedIdx: Int32;
    initialArg, finalArg, tempVal, wrapper, methodField, codeIdx, funcArg: TXprVar;
    expectedType: XType;
    resolvedArgs: XNodeArray;
    namedArg: XTree_NamedArg;
  begin
    SelfVar     := NullVar;
    impliedArgs := 0;

    // -- self --------------------------------------------------------------
    if SelfExpr <> nil then
    begin
      impliedArgs := 1;
      SelfVar := SelfExpr.CompileLValue(NullVar);
      if SelfVar = NullResVar then
      begin
        tempVal := SelfExpr.Compile(NullResVar, Flags);
        tempVal := tempVal.IfRefDeref(ctx);
        with XTree_VarStub.Create(tempVal, ctx, SelfExpr.FDocPos) do
        try
          SelfVar := CompileLValue(NullResVar);
        finally
          Free;
        end;
      end;
      // x.Item.Leave(), TFoo(x.Data).Leave(): `self` is not the field that the
      // object was read from, the method may well set that to nil
      if SelfVar.Reference and not (SelfExpr is XTree_Identifier) and (SelfExpr.ResType() is XType_Class) then
      begin
        tempVal := ctx.GetTempVar(ctx.GetType(xtPointer));
        SelfVar.VarType := tempVal.VarType;
        Self.Emit(GetInstr(icMOV, [tempVal, SelfVar.IfRefDeref(ctx)]), FDocPos);
        SelfVar := tempVal;
        SelfVar.VarType := SelfExpr.ResType();
      end;
      if SelfVar.Reference then Self.Emit(GetInstr(icPUSHREF, [SelfVar]), FDocPos)
      else                      Self.Emit(GetInstr(icPUSH,    [SelfVar]), FDocPos);
    end;

    // -- Pass 1: build resolvedArgs[0..RealParamcount-1] -------------------
    resolvedArgs := nil;
    SetLength(resolvedArgs, FuncType.RealParamcount - impliedArgs);
    for k := 0 to High(resolvedArgs) do resolvedArgs[k] := nil;

    positionalSlot := 0;
    for k := 0 to High(Args) do
    begin
      if (Args[k] <> nil) and (Args[k] is XTree_NamedArg) then
      begin
        namedArg := XTree_NamedArg(Args[k]);
        namedIdx := -1;
        for i := 0 to FuncType.RealParamcount - 1 do
          if XprCase(FuncType.ParamNames[i + impliedArgs]) = XprCase(namedArg.ArgName) then
          begin
            namedIdx := i;
            Break;
          end;
        if namedIdx < 0 then
          ctx.RaiseExceptionFmt('Unknown parameter `%s`', [namedArg.ArgName], FDocPos);
        // Store the namedArg node itself as sentinel; unwrapped in pass 2
        resolvedArgs[namedIdx] := namedArg;
      end
      else
      begin
        if positionalSlot < Length(resolvedArgs) then
        begin
          resolvedArgs[positionalSlot] := Args[k]; // nil = use default
          Inc(positionalSlot);
        end;
      end;
    end;

    // -- Pass 2: unwrap named-arg sentinels --------------------------------
    for k := 0 to High(resolvedArgs) do
      if (resolvedArgs[k] <> nil) and (resolvedArgs[k] is XTree_NamedArg) then
        resolvedArgs[k] := XTree_NamedArg(resolvedArgs[k]).Value; // may be nil=pass

    // -- Pass 3: fill nil slots from ParamDefaults -------------------------
    for k := 0 to High(resolvedArgs) do
    begin
      if resolvedArgs[k] = nil then
      begin
        if (k + impliedArgs < Length(FuncType.ParamDefaults)) and
           (FuncType.ParamDefaults[k + impliedArgs] <> NullVar) then
          resolvedArgs[k] := DefaultArg(FuncType, k + impliedArgs)
        else
          ctx.RaiseExceptionFmt('Required parameter `%s` not provided',
            [FuncType.ParamNames[k + impliedArgs]], FDocPos);
      end;
    end;

    // -- Push resolved args ------------------------------------------------
    for i := 0 to High(resolvedArgs) do
    begin
      paramIndex   := i + impliedArgs;

      // a static array where `array of T` is expected: passed as that, in place
      if (FuncType.Params[paramIndex] is XType_Array) and
         (SafeResType(resolvedArgs[i]) is XType_StaticArray) and not (SafeResType(resolvedArgs[i]) is XType_ShortString) then
        resolvedArgs[i] := XTree_StaticView.Create(resolvedArgs[i], ctx, resolvedArgs[i].FDocPos);

      FitVariantLiteral(resolvedArgs[i], FuncType.Params[paramIndex]);
      FitConstObject(ctx, resolvedArgs[i], FuncType.Params[paramIndex]);

      // we might need it as l-value (index for example)
      if (FuncType.Passing[paramIndex] = pbRef){ and (resolvedArgs[i] is XTree_Index)} then
      begin
        initialArg := resolvedArgs[i].CompileLValue(NullResVar);
        // a value (Pascal constref 'abc'): passed by reference to a copy
        if (initialArg = NullResVar) and
           ((resolvedArgs[i] is XTree_Const) or ctx.IsUntyped(FuncType.Params[paramIndex])) then
        begin
          initialArg := ctx.GetTempVar(resolvedArgs[i].ResType());
          resolvedArgs[i].Compile(initialArg, Flags);
        end;
      end else
        initialArg := resolvedArgs[i].Compile(NullVar, Flags);

      //initialArg   := resolvedArgs[i].Compile(NullVar, Flags);
      if initialArg = NullResVar then
      begin
        ctx.RaiseExceptionFmt('Argument %d compiled to NullResVar in call to `%s`', [i, self.InfoString(FuncType)], FDocPos);
      end;

      finalArg     := initialArg;
      expectedType := FuncType.Params[paramIndex];

      // Auto-wrap func → lambda if needed
      // (nil: one without code)
      if (expectedType is XType_Lambda) and
         ((initialArg.VarType is XType_Method) or (initialArg.VarType.BaseType = xtPointer)) and
         not (initialArg.VarType is XType_Lambda) then
      begin
        wrapper := ctx.GetTempVar(expectedType);
        Self.Emit(GetInstr(icFILL, [wrapper,
          Immediate(wrapper.VarType.Size()), Immediate(0)]), FDocPos);
        funcArg := initialArg.IfRefDeref(ctx);
        methodField := wrapper;
        methodField.VarType := ctx.GetType(xtPointer);
        codeIdx := funcArg;
        codeIdx.VarType := ctx.GetType(xtPointer);
        Self.Emit(GetInstr(icMOV, [methodField, codeIdx, Immediate(SizeOf(Pointer))]), FDocPos);
        finalArg := wrapper;
      end
      else if FuncType.Passing[paramIndex] = pbCopy then
      begin
        finalArg := ctx.EmitNativePointer(initialArg, expectedType, resolvedArgs[i].FDocPos);
        finalArg := ctx.EmitUpcastIfNeeded(finalArg, expectedType, True);
      end;

      // Check if we need to dynamic cast through a less preferred operator overload path
      // For powerful operator overloading
      if not (expectedType.CanAssign(finalArg.VarType) or ctx.IsUntyped(expectedType)) then
      begin
        finalArg := ResolveArgumentWithOperatorOverload(finalArg, expectedType);
      end;

      if finalArg.Reference then Self.Emit(GetInstr(icPUSHREF, [finalArg]), FDocPos)
      else                        Self.Emit(GetInstr(icPUSH,    [finalArg]), FDocPos);
    end;

    if not (func.VarType is XType_Lambda) then
    begin
      // implicit captured args
      for i := FuncType.RealParamcount to High(FuncType.Params) do
      begin
        with XTree_Identifier.Create(FuncType.ParamNames[i], FContext, FDocPos) do
        try
          FSettings := ctx.CurrentSetting(Self.FSettings);
          finalArg := Compile(NullResVar, Flags);
        finally
          Free();
        end;
        if (i <= High(FuncType.HiddenBoxed)) and FuncType.HiddenBoxed[i] and not finalArg.Boxed then
          ctx.RaiseExceptionFmt('`%s` uses a variable `%s` that another of that name hides here', [FuncType.Name, FuncType.ParamNames[i]], FDocPos);
        if finalArg.Reference then Self.Emit(GetInstr(icPUSHREF, [finalArg]), FDocPos)
        else                       Self.Emit(GetInstr(icPUSH,    [finalArg]), FDocPos);
      end;
    end else
    begin
      if Func <> NullResVar then
        Self.Emit(GetInstr(icPUSH_CLOSURE, [Func]), FDocPos)
      else
        Self.Emit(GetInstr(icPUSH_CLOSURE, [Self.Method.Compile(NullResVar, Flags)]), FDocPos);
    end;
  end;

  function TryTypeCast(IntrinsicName: string): TXprVar;
  var vType: XType;
  begin
    Result := NullResVar;
    vType := CastType();
    if vType <> nil then
    begin
      if Length(Args) <> 1 then
        ctx.RaiseExceptionFmt('Typecast expects exactly one argument, but got %d.', [Length(Args)], FDocPos);

      with XTree_TypeCast.Create(vType, Self.Args[0], FContext, FDocPos) do
      try
        FSettings := ctx.CurrentSetting(Self.FSettings);
        Result := Compile(Dest, Flags);
      finally
        Free;
      end;
      Exit; // We are done.
    end;
  end;

  // TChild(x) and x as TChild name the same reference as x
  function WithoutCasts(Node: XTree_Node): XTree_Node;
  begin
    Result := Node;
    while True do
      if Result is XTree_TypeCast then
        Result := XTree_TypeCast(Result).Expression
      else if Result is XTree_DynCast then
        Result := XTree_DynCast(Result).Expression
      else if (Result is XTree_Invoke) and (XTree_Invoke(Result).SelfExpr = nil) and
              (Length(XTree_Invoke(Result).Args) = 1) and (XTree_Invoke(Result).Method is XTree_Identifier) and
              (ctx.GetType(XTree_Identifier(XTree_Invoke(Result).Method).Name) is XType_Class) then
        Result := XTree_Invoke(Result).Args[0]
      else
        Exit;
  end;

  // No place to put nil in: a property that is only read, and a field of a
  // record that a property or a call returned, Items[i].Obj.Free()
  function InValue(Node: XTree_Node): Boolean;
  var
    Rec: XTree_Node;
    Owner: XType;
    Name: string;
  begin
    Result := False;
    if not (Node is XTree_Field) then Exit;
    Rec   := XTree_Field(Node).Left;
    Owner := Rec.ResType();
    if XTree_Field(Node).Right is XTree_Identifier then
    begin
      Name := XTree_Identifier(XTree_Field(Node).Right).Name;
      if ((Owner is XType_Class) and (XType_Class(Owner).FieldOffset(Name) = -1)) or
         ((Owner is XType_Record) and (XType_Record(Owner).FieldOffset(Name) = -1)) then
        Exit(ctx.ResolveMethod(Name, [Node.ResType()], Owner, nil, [], FDocPos) = NullVar);
    end;
    if not (Owner is XType_Record) then Exit;
    if Rec is XTree_Index then
    begin
      Rec.ResType();
      Exit(XTree_Index(Rec).FIsProperty);
    end;
    Result := (Rec is XTree_Invoke) or ((Rec is XTree_Field) and (XTree_Field(Rec).Right is XTree_Invoke)) or InValue(Rec);
  end;

  // Pascal: the Destroy of the object runs here. The result is its address, nil
  // if no reference is left (__object_destroy, system/internals.xpr).
  function DestroyNow(Node: XTree_Node): TXprVar;
  var Call: XTree_Invoke;
  begin
    Call := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + '__object_destroy', ctx, FDocPos),
      [XTree_TypeCast.Create(ctx.GetType(xtPointer), Node, ctx, FDocPos)], ctx, FDocPos);
    Call.FSettings := ctx.CurrentSetting(Self.FSettings);
    Result := Call.Compile(NullResVar, Flags);
  end;

  // Reading it twice does the same as once
  function IsPlace(Node: XTree_Node): Boolean;
  var Part: XTree_Node;
  begin
    if Node is XTree_Field then
      Result := (XTree_Field(Node).Right is XTree_Identifier) and IsPlace(XTree_Field(Node).Left) and not InValue(Node)
    else if Node is XTree_Index then
    begin
      Result := not XTree_Index(Node).FIsProperty and IsPlace(XTree_Index(Node).Expr) and
                ((Length(XTree_Index(Node).Indices) = 1) or (XTree_Index(Node).Expr.ResType() is XType_StaticArray));
      for Part in XTree_Index(Node).Indices do
        Result := Result and ((Part is XTree_Const) or (Part is XTree_BinaryOp) or IsPlace(Part));
    end
    else if Node is XTree_UnaryOp then
      Result := (XTree_UnaryOp(Node).OP = op_DEREF) and IsPlace(XTree_UnaryOp(Node).Left)
    else
      Result := (Node is XTree_Identifier) or (Node is XTree_VarStub);
  end;

  // x.Free of a Pascal class. Destroy still finds the object where it is, and
  // may move or drop the item that it is, so x is looked at again after it.
  procedure DestroyAndLetGo(Target: XTree_Node);
  var
    Obj: TXprVar;
    Left: XTree_VarStub;
    Items: XType;
    Let: XTree_Node;

    function When(Cond, Then_: XTree_Node): XTree_Node;
    begin
      Result := XTree_If.Create([Cond], [Then_], nil, ctx, FDocPos);
      Result.FSettings := ctx.CurrentSetting(Self.FSettings);
    end;

    function Plain(Node: XTree_Node): XTree_Node;
    begin
      Result := Node;
      Result.FSettings := ctx.CurrentSetting(Self.FSettings);
    end;

  begin
    Obj := DestroyNow(SelfExpr);
    if not ((Target is XTree_Identifier) or (Target is XTree_Field) or (Target is XTree_Index)) then Exit;
    if not IsPlace(Target) then Exit;

    Left := XTree_VarStub.Create(Obj, ctx, FDocPos);
    Let  := Plain(XTree_Assign.Create(op_Asgn, Target, XTree_Pointer.Create('nil', ctx, FDocPos), ctx, FDocPos));
    Let  := When(Plain(XTree_BinaryOp.Create(op_EQ,
                   Plain(XTree_TypeCast.Create(ctx.GetType(xtPointer), Target, ctx, FDocPos)), Left, ctx, FDocPos)), Let);
    if Target is XTree_Index then
    begin
      Items := XTree_Index(Target).Expr.ResType();
      if (Items is XType_Array) and not (Items is XType_StaticArray) then
        Let := When(Plain(XTree_BinaryOp.Create(op_LT, XTree_Index(Target).Indices[0],
                     Plain(XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Len', ctx, FDocPos),
                       [XTree_Index(Target).Expr], ctx, FDocPos)), ctx, FDocPos)), Let);
    end;
    Let := When(Plain(XTree_BinaryOp.Create(op_NEQ, Left, XTree_Pointer.Create('nil', ctx, FDocPos), ctx, FDocPos)), Let);
    Let.Compile(NullResVar, Flags);
  end;

  // Pascal's bare Free: of a `with` subject, or of the object whose method this
  // is, which holds no counted reference to itself. False: some other Free.
  function BareFree(): Boolean;
  var
    i: Int32;
    Subject: TXprVar;
  begin
    Result := False;
    for i := ctx.WithStack.High downto 0 do
    begin
      Subject := ctx.WithStack.Data[i].ObjVar;
      if not (Subject.VarType is XType_Class) then Exit; // a record's own Free
      Result := True;
      if XType_Class(Subject.VarType).IsPascal then DestroyNow(XTree_VarStub.Create(Subject, ctx, FDocPos));
      if ctx.WithStack.Data[i].Implicit then Exit;
      if Subject.IsTemporary then
      begin
        // `with T.Create do`: released here, not again where the `with` ends
        if Subject.IsBorrowedRef or Subject.Reference then Exit;
        ctx.EmitCollect(Subject);
        Self.Emit(GetInstr(icFILL, [Subject, Immediate(Subject.VarType.Size()), Immediate(0)]), FDocPos);
        Exit;
      end;
      with XTree_Assign.Create(op_Asgn, XTree_VarStub.Create(Subject, ctx, FDocPos),
                               XTree_Pointer.Create('nil', ctx, FDocPos), ctx, FDocPos) do
      try
        FSettings := ctx.CurrentSetting(Self.FSettings);
        Compile(NullResVar, Flags);
      finally
        Free();
      end;
      Exit;
    end;
  end;

  // x.Free() gives up the reference that x holds: x := nil. The body of Free
  // runs when the last reference goes (__object_free, system/internals.xpr).
  // Pascal: Destroy too, on anything but self, and it runs at once.
  function GivesUpReference(): Boolean;
  var
    SelfType: XType;
    Target: XTree_Node;
    IsPascal: Boolean;
    LetGo: XTree_Invoke;
    Check, Field: XTree_Node;
  begin
    Result := False;
    if (Length(Args) > 0) or not (Method is XTree_Identifier) then Exit;
    if SelfExpr = nil then
      Exit(FSettings.PascalInts and IsDestructor(Method) and BareFree());
    if not (IsDestructor(Method) or (XprCase(XTree_Identifier(Method).Name) = 'destroy')) then Exit;

    SelfType := SelfExpr.ResType();
    if not (SelfType is XType_Class) then Exit;
    IsPascal := XType_Class(SelfType).IsPascal;
    if not (IsPascal or IsDestructor(Method)) then Exit;

    // Self is no counted reference: the object goes when its owners let go
    if IsPascal and IsSelf(SelfExpr) then
    begin
      if IsDestructor(Method) then DestroyNow(SelfExpr);
      Exit(IsDestructor(Method));
    end;

    Result := True;
    Target := SelfExpr;
    if IsPascal then Target := WithoutCasts(SelfExpr);
    // the object that a property gives is let go by the field that has it
    Field := nil;
    if IsPascal then Field := PropertyField(ctx, Target);
    if Field <> nil then Target := Field;
    if IsSelf(SelfExpr) then
      ctx.RaiseException('`self` holds no reference to give up: call `Free` on the variable or field that refers to the object', FDocPos);

    // a class whose objects belong to another one leaves its owner here
    if XType_Class(SelfType).VMT.Contains('__letgo__') then
    begin
      LetGo := XTree_Invoke.Create(XTree_Identifier.Create('__letgo__', ctx, FDocPos), [], ctx, FDocPos);
      LetGo.SelfExpr  := SelfExpr;
      LetGo.FSettings := ctx.CurrentSetting(Self.FSettings);
      Check := XTree_If.Create([XTree_BinaryOp.Create(op_NEQ, SelfExpr, XTree_Pointer.Create('nil', ctx, FDocPos), ctx, FDocPos)],
                               [LetGo], nil, ctx, FDocPos);
      Check.FSettings := LetGo.FSettings;
      Check.Compile(NullResVar, Flags);
    end;

    // (a TObject variable of Pascal source can have a Pascal object)
    if IsPascal or (FSettings.PascalInts and (XType_Class(SelfType).Parent = nil)) then
    begin
      if Field <> nil then Inc(GInternalFieldAccess);
      try
        DestroyAndLetGo(Target);
      finally
        if Field <> nil then Dec(GInternalFieldAccess);
      end;
      Exit;
    end;

    if ((Target is XTree_Identifier) or (Target is XTree_Field) or (Target is XTree_Index)) and not InValue(Target) then
      with XTree_Assign.Create(op_Asgn, Target, XTree_Pointer.Create('nil', ctx, FDocPos), ctx, FDocPos) do
      try
        FSettings := ctx.CurrentSetting(Self.FSettings);
        if Field <> nil then Inc(GInternalFieldAccess);
        Compile(NullResVar, Flags);
      finally
        if Field <> nil then Dec(GInternalFieldAccess);
        Free();
      end
    else
      SelfExpr.Compile(NullResVar, Flags); // a temporary: released as any other
  end;

var
  totalSlots: UInt16;
  MagicNode: XTree_Node;
  debug_name_id: TXprVar;
  err_str: string;
  i: Int32;
  Import: PXprNativeImport;
  Structs: Pointer;
  Held: TXprVar;
  Changeable: Boolean;
  paramOffset, expectedArgs: Int32;
begin
  if StaticRewrite() then
    Exit(FStaticNode.Compile(Dest, Flags));

  Result := NullResVar;
  Func   := NullResVar;
  SelfVar := NullVar;

  // --- Might be a type cast or a magic intrinsic
  // --- These must take priority
  if (Length(Args) = 1) and (SelfExpr = nil) and (Method is XTree_Identifier) then
  begin
    Result := TryTypeCast(XTree_Identifier(Method).Name);
    if Result <> NullResVar then Exit;
  end;

  if GivesUpReference() then Exit;

  debug_name_id := NullVar;

  // --- Regular functions
  if (Method is XTree_Identifier) then
  begin
    debug_name_id := ctx.RegConst(PlainName(XTree_Identifier(Self.Method).Name));

    self.ResolveMethod(Func, XType(FuncType));
    // a property or field that holds a routine: Method is that value now
    if not (Method is XTree_Identifier) then
      Exit(Self.Compile(Dest, Flags));

    // should we deny access?
    // (what the compiler writes itself may meet a property of the program's, such
    // as Simba's String.High, and then reads it)
    if (FuncType <> nil) and (FuncType.AccessStyle in [mtRead, mtWrite]) and (not PropertyAccess) and
       ((FDocPos.Document <> '__internal__') or (Length(Args) > 0)) and
       // Lape: `Target.Width;` reads it, for what the getter does
       not (ctx.NominalMethods and (FuncType.AccessStyle = mtRead) and (Length(Args) = 0)) then
      ctx.RaiseExceptionFmt('Property "%s" cannot be invoked', [XTree_Identifier(Self.Method).Name], FDocPos);

    // --- Field stored function pointer
    // --- reroute
    if (Func = NullResVar) and (FuncType <> nil) and
       (SelfExpr <> nil) and (Method is XTree_Identifier) then
    begin
      with XTree_Field.Create(SelfExpr, Method, ctx, FDocPos) do
      try
        FSettings := ctx.CurrentSetting(Self.FSettings);
        Func := Compile(NullResVar, Flags);
      finally
        Free;
      end;

      SelfExpr := nil;
    end;

  end else
  begin
    Func := Method.Compile(NullVar, Flags);

    if Func.VarType is XType_Lambda then
      FuncType := XType_Lambda(Func.VarType).FieldType('method') as XType_Method
    else if Func.VarType is XType_Method then
      FuncType := XType_Method(Func.VarType)
    else
      FuncType := nil;

    // Validate argument count and types for expression-based calls (e.g. FuncSelect, Inherited).
    if FuncType <> nil then
    begin
      paramOffset := 0;
      if SelfExpr <> nil then paramOffset := 1;
      expectedArgs := FuncType.RealParamcount - paramOffset;

      // missing trailing arguments that have defaults (inherited Create)
      while (Length(Args) < expectedArgs) and
            (Length(Args) + paramOffset < Length(FuncType.ParamDefaults)) and
            (FuncType.ParamDefaults[Length(Args) + paramOffset] <> NullVar) do
        Args += DefaultArg(FuncType, Length(Args) + paramOffset);

      if Length(Args) <> expectedArgs then
        ctx.RaiseExceptionFmt('Expected %d argument(s), got %d',
          [expectedArgs, Length(Args)], FDocPos);

      FitArgs(FuncType, paramOffset);
      for i := 0 to High(Args) do
        if (Args[i] <> nil) and
           not FuncType.Params[i + paramOffset].CanAssign(Args[i].ResType()) and
           // (an `operator :=` marked autocast makes it one)
           (ctx.GetConversionCost(Args[i].ResType(), FuncType.Params[i + paramOffset]) < 0) then
          ctx.RaiseExceptionFmt('Cannot pass `%s` as `%s` (argument %d)',
            [Args[i].ResType().ToString(), FuncType.Params[i + paramOffset].ToString(), i+1], FDocPos);
    end;
  end;

  // --- No regular function matched, check magic intrinsics
  if (Func = NullResVar) and (Method is XTree_Identifier) and (SelfExpr = nil) then
  begin
    if MagicMethods.Get(XprCase(PlainName(XTree_Identifier(Method).Name)), MagicNode) then
    begin
      XTree_Invoke(MagicNode).Args     := Self.Args;
      XTree_Invoke(MagicNode).Method   := Self.Method;
      XTree_Invoke(MagicNode).SelfExpr := Self.SelfExpr;
      XTree_Invoke(MagicNode).FContext := Self.FContext;
      XTree_Invoke(MagicNode).FDocPos  := Self.FDocPos;
      XTree_Invoke(MagicNode).FResType := nil;
      XTree_Invoke(MagicNode).FResTypeHint := nil;

      Result := XTree_Invoke(MagicNode).Compile(Dest, Flags);
      XTree_Invoke(MagicNode).FContext := nil; // dont hold!
      Exit;
    end;
  end;

  if Func = NullResVar then
  begin
    if SelfExpr <> nil then
      err_str := NoMatchMessage(ctx, XTree_Identifier(Method).Name, SelfExpr.ResType(), Self.Args)
    else
      err_str := NoMatchMessage(ctx, XTree_Identifier(Method).Name, nil, Self.Args);

    ctx.RaiseException(err_str, FDocPos);
  end;


  if not((func.VarType is XType_Method) or (func.VarType is XType_Lambda)) then
    ctx.RaiseException('Cannot invoke an identifier that is not a function', FDocPos);

  // A `ref` parameter or a function's own `Result` holds the address of the
  // closure or function pointer, not the value: load it before the call, or
  // PUSH_CLOSURE and INVOKE read the pointer slot as if it were the value.
  Changeable := Func.Reference or Func.IsBorrowedRef or Func.IsGlobal or
                (not (Method is XTree_Identifier) and not Func.IsTemporary);
  if Func.Reference then
    Func := Func.IfRefDeref(ctx);

  // What a closure captured belongs to it, and the routine can set the field or
  // variable that holds it: `self.OnClick := nil`, or a window that closes itself.
  // So the call has a reference of its own, let go at the end of the statement.
  if Changeable and (Func.VarType is XType_Lambda) then
  begin
    Held := ctx.GetTempVar(Func.VarType);
    Self.Emit(GetInstr(icFILL, [Held, Immediate(Held.VarType.Size()), Immediate(0)]), FDocPos);
    Held.IsTemporary := False; // for the assignment: it does not count for a temporary
    with XTree_Assign.Create(op_Asgn, XTree_VarStub.Create(Held, ctx, FDocPos),
                             XTree_VarStub.Create(Func, ctx, FDocPos), ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Compile(NullResVar, Flags);
    finally
      Free();
    end;
    Held.IsTemporary := True;
    Func := Held;
  end;

  if (func.VarType is XType_Lambda) and (XType(FuncType) is XType_Lambda) then
    FuncType := XType_Lambda(XType(FuncType)).FieldType('method') as XType_Method;

  // Ord(c), Chr(i): a cast, no call
  if (SelfExpr = nil) and (Length(Args) = 1) and (Func.MemPos = mpHeap) and XprIsCast(Pointer(PtrInt(Func.Addr))) and
     (Args[0] <> nil) and (Args[0].ResType() <> nil) and
     ((Args[0].ResType().BaseType = FuncType.Params[0].BaseType) or
      // the whole of a UTF-16 unit
      ((Args[0].ResType().BaseType = xtUnicodeChar) and (FuncType.Params[0].BaseType = xtAnsiChar))) then
  begin
    with XTree_TypeCast.Create(FuncType.ReturnType, Args[0], ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Result := Compile(Dest, Flags);
    finally
      Free();
    end;
    Exit;
  end;

  // res, stackptr, args
  if (FuncType.ReturnType <> nil) then
  begin
    Result := Dest;
    if Dest = NullResVar then
      Result := ctx.GetTempVar(FuncType.ReturnType);

    // Lape's host functions fill in an object that is there already:
    // PImage(PPointer(Result)^)^ := ..
    if ctx.NominalMethods and (Func.MemPos = mpHeap) and (Result.VarType is XType_Class) and
       (FuncType.BaseType <> xtExternalMethod) and not FuncType.ClassMethod then
      Self.Emit(GetInstr(icNEW, [Result, Immediate(XType_Class(Result.VarType).ClassID),
                                 Immediate(XType_Class(Result.VarType).GetInstanceSize())]), FDocPos)
    else if Result.VarType.IsManagedType(ctx) then
      Self.Emit(GetInstr(icFILL, [Result, Immediate(Result.VarType.Size()), Immediate(0)]), FDocPos)
    else
      ctx.VarToDefault(Result);

    Self.Emit(GetInstr(icPUSH, [Result]), FDocPos);
  end;

  PushArgsToStack();

  //totalSlots := Length(Args);
  //if (FuncType.ReturnType <> nil) then
  //  Inc(totalSlots);
  //if SelfExpr <> nil then
  //  Inc(totalSlots);
  totalSlots := Length(FuncType.Params) + Ord(FuncType.ReturnType <> nil);

  if (FuncType.BaseType = xtExternalMethod) then
  begin
    // Dynamic FFI path.
    // PushArgsToStack() already did the right thing:
    // Now push the function pointer itself last, so the interpreter
    // can pop it before dispatching to XprCallImport.
    // (a global routine variable, read inside a function: from the globals)
    if Func.IsGlobal then Func.MemPos := mpGlobal;
    Self.Emit(GetInstr(icPUSH, [Func]), FDocPos);

    Import := AllocMem(SizeOf(TXprNativeImport));
    if not XprBuildImportCIF(Import^, FuncType, StrToABI(FuncType.CallingConvention), Structs) then
    begin
      FreeMem(Import);
      if Structs <> nil then FreeMem(Structs);
      ctx.RaiseException('Cannot call it: it takes or returns a packed record by value', FDocPos);
    end;
    if Structs <> nil then
      ctx.Intermediate.AddNativeImport(Structs); // freed with the others
    ctx.Intermediate.AddNativeImport(Import);
    ctx.NoteNativeImport(Import, '', '', FuncType);

    Self.Emit(GetInstr(icFFICALL_DYN,
      [Immediate(PtrInt(Import), ctx.GetType(xtPointer)),
       Immediate(FuncType.RealParamcount),
       Immediate(Ord(FuncType.ReturnType <> nil))]),
      FDocPos);
  end
  else if FuncType.ClassMethod then
  begin
    Self.Emit(GetInstr(icINVOKE_VIRTUAL, [Immediate(FuncType.GetVMTIndex()), Immediate(totalSlots), Immediate(Ord(FuncType.ReturnType <> nil))]), FDocPos);
  end else if Func.MemPos = mpHeap then
    Self.Emit(GetInstr(icINVOKEX, [Func, Immediate(totalSlots), Immediate(Ord(FuncType.ReturnType <> nil))]), FDocPos)
  else
  begin
    if Func.IsGlobal then Func.MemPos := mpGlobal;
    Self.Emit(GetInstr(icINVOKE, [Func, debug_name_id]), FDocPos);
  end;

end;


function XTree_Invoke.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i:Int32;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}

  for i:=0 to High(Self.Args) do
    if Self.Args[i] <> nil then  // nil = pass/default slot, nothing to delay-compile
      Self.Args[i].DelayedCompile(Dest, Flags);

  Self.Method.DelayedCompile(Dest, Flags);
  if SelfExpr <> nil then
    Self.SelfExpr.DelayedCompile(Dest, Flags);

  Result := NullResVar;
end;


// The type a call by the name of a type casts to, or nil. In Pascal the
// program's own routine of that name hides the type: Word(s), Text(n)
function XTree_Invoke.CastType(): XType;
var V: TXprVar;
begin
  Result := ctx.GetType(XTree_Identifier(Method).Name);
  if (Result = nil) or not Self.FSettings.PascalInts then Exit;
  V := ctx.TryGetVar(XTree_Identifier(Method).Name);
  if (V.VarType is XType_Method) and not XType_Method(V.VarType).TypeMethod and
     SameXprName(PlainName(XType_Method(V.VarType).Name), PlainName(XTree_Identifier(Method).Name)) and
     not ctx.IsSystemGlobal(XTree_Identifier(Method).Name) then
    Result := nil;
end;

function XTree_Invoke.CompileLValue(Dest: TXprVar): TXprVar;
var vType: XType;
begin
  if StaticRewrite() and (FStaticNode is XTree_TypeCast) then
    Exit(FStaticNode.CompileLValue(Dest));

  // Type cast path
  if (Length(Args) = 1) and (SelfExpr = nil) and (Method is XTree_Identifier) then
  begin
    vType := CastType();
    if vType <> nil then
    begin
      with XTree_TypeCast.Create(vType, Self.Args[0], FContext, FDocPos) do
      try
        FSettings := ctx.CurrentSetting(Self.FSettings);
        Result := CompileLValue(Dest);
      finally
        Free;
      end;
      Exit;
    end;
  end;

  // A function call returning a record is addressable - the return value
  // lives on the stack and can be used as an lvalue for field access.
  if (Self.ResType() is XType_Record) or (Self.ResType() is XType_StaticArray) then
  begin
    Result := Self.Compile(Dest, []);
    Exit;
  end;

  // Not addressable - return NullResVar so PushArgsToStack can spill to temp
  Result := NullResVar;
end;


//-------
constructor XTree_InheritedCall.Create(AArgs: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Args := AArgs;
  Self.ResolvedParentMethod := NullVar; // This will still be useful for ResType

end;

function XTree_InheritedCall.ResType(): XType;

  function HasListArg(): Boolean;
  var i: Int32;
  begin
    for i := 0 to High(Self.Args) do
      if Self.Args[i] is XTree_InitializerList then Exit(True);
    Result := False;
  end;

var
  Subject: TXprVar;
  Lookup: XTree_Invoke;
  Found: XType;
  CurrentMethod, ParentMethodDef: XType_Method;
  CurrentClass, ParentClass: XType_Class;
  ArgList: XTypeArray;
  i: Int32;
begin
  if FResType <> nil then
  begin
    Result := FResType;
    Exit;
  end;
  if FNoParent then Exit(nil);

  CurrentMethod := ctx.GetCurrentMethod() as XType_Method;
  if CurrentMethod = nil then
    ctx.RaiseException('Internal error [43534517]', FDocPos);

  // If the method hasn't been resolved yet, do it now.
  if (ResolvedParentMethod = NullVar) then
  begin
    // a method that is not virtual may call its parent's as well
    if CurrentMethod.ClassMethod or
       (CurrentMethod.TypeMethod and (Length(CurrentMethod.Params) > 0) and (CurrentMethod.Params[0] is XType_Class)) then
    begin
      CurrentClass := CurrentMethod.Params[0] as XType_Class;
      ParentClass := CurrentClass.Parent;
      if ParentClass = nil then
        ctx.RaiseException('`inherited` called in a base class that has no parent.', FDocPos);

      if InhMethod = '' then InhMethod := CurrentMethod.Name;
      // [] and [a, b] are what the parent's method takes
      if HasListArg() then
      begin
        Subject := NullVar;
        Subject.VarType := CurrentClass.Parent;
        Lookup := XTree_Invoke.Create(XTree_Identifier.Create(InhMethod, ctx, FDocPos), Self.Args, ctx, FDocPos);
        Lookup.FSettings := Self.FSettings;
        Lookup.SelfExpr  := XTree_VarStub.Create(Subject, ctx, FDocPos);
        if not Lookup.ResolveMethod(Self.ResolvedParentMethod, Found) then Self.ResolvedParentMethod := NullVar;
      end else
      begin
        SetLength(ArgList, Length(Self.Args));
        for i:=0 to High(ArgList) do
          ArgList[i] := Self.Args[i].ResType();
        Self.ResolvedParentMethod := ctx.ResolveMethod(InhMethod, ArgList, CurrentClass.Parent, nil, [], FDocPos);
      end;
      // Destroy of a Pascal class goes on with the Free of its Express ancestor
      if (Self.ResolvedParentMethod = NullVar) and (XprCase(InhMethod) = 'destroy') and (Length(ArgList) = 0) then
        Self.ResolvedParentMethod := ctx.ResolveMethod('Free', [], CurrentClass.Parent, nil, [], FDocPos);

      // (an ancestor's Create with parameters is not TObject's Create without)
      if (Self.ResolvedParentMethod = NullVar) and
         ((XprCase(InhMethod) = 'create') or (XprCase(InhMethod) = 'destroy')) and (Length(Args) = 0) then
      begin
        FNoParent := True;
        Exit(nil);
      end;
      if Self.ResolvedParentMethod = NullVar then
        ctx.RaiseExceptionFmt('No parent method with a matching signature for `%s` was found.', [InhMethod], FDocPos);
    end else
    begin
      ctx.RaiseException('`inherited` can only be used inside a class method.', FDocPos);
    end;
  end;

  ParentMethodDef := ResolvedParentMethod.VarType as XType_Method;
  FResType := ParentMethodDef.ReturnType;
  Result := FResType;
end;

function XTree_InheritedCall.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  InvokeNode: XTree_Invoke;
  MethodStub: XTree_VarStub;
  wasClassMethod: Boolean;
begin
  // Resolve the parent method to call. ResType does all the heavy lifting and caching.
  Self.ResType();
  if FNoParent then Exit(NullResVar);

  MethodStub := XTree_VarStub.Create(Self.ResolvedParentMethod, ctx, FDocPos);
  InvokeNode := XTree_Invoke.Create(MethodStub, Self.Args, ctx, FDocPos);
  InvokeNode.SelfExpr := XTree_Identifier.Create('self', FContext, FDocPos);
  // The flag is on the parent's shared method type: put it back even when
  // the call fails to compile, or every later virtual call to it is wrong.
  wasClassMethod := XType_method(MethodStub.VarDecl.VarType).ClassMethod;
  XType_method(MethodStub.VarDecl.VarType).ClassMethod := False;
  try
    Result := InvokeNode.Compile(Dest, Flags);
  finally
    XType_method(MethodStub.VarDecl.VarType).ClassMethod := wasClassMethod;
    InvokeNode.Free;
  end;
end;

function XTree_InheritedCall.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i: Int32;
begin
  // An inherited call itself has no delayed logic, but its arguments might.
  for i := 0 to High(Args) do
    Args[i].DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;


// ============================================================================
// Simple index operation
//
// ============================================================================
// XTree_PtrStep
//
constructor XTree_PtrStep.Create(AExpr: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Expr := AExpr;
end;

function XTree_PtrStep.ToString(Offset:string=''): string;
begin
  Result := Offset + 'PtrStep(' + Expr.ToString() + ')';
end;

function XTree_PtrStep.ResType(): XType;
begin
  Result := ctx.GetType(xtInt);
end;

function XTree_PtrStep.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var T: XType;
begin
  T := Expr.ResType();
  if (T is XType_Pointer) and not (T is XType_Array) and (XType_Pointer(T).ItemType <> nil) then
    Result := ctx.RegConst(Int64(XType_Pointer(T).ItemType.Size()))
  else
    Result := ctx.RegConst(Int64(1));
end;

function XTree_PtrStep.Copy(): XTree_Node;
begin
  Result := XTree_PtrStep.Create(Expr.Copy(), FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

// ============================================================================
// XTree_StaticView
// ============================================================================

constructor XTree_StaticView.Create(AExpr: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Expr := AExpr;
end;

function XTree_StaticView.ToString(Offset:string=''): string;
begin
  Result := Offset + 'StaticView(' + Expr.ToString() + ')';
end;

function XTree_StaticView.ResType(): XType;
begin
  if FResType = nil then
    FResType := XType_StaticArray(Expr.ResType()).DynType(ctx);
  Result := FResType;
end;

function XTree_StaticView.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  T: XType_StaticArray;
  V, D, H: TXprVar;
  InPlace: Boolean;
begin
  T := Expr.ResType() as XType_StaticArray;
  InPlace := False;
  V := StaticValue(Expr, Flags);

  // a plain variable has the header in front of it (see RegVar)
  InPlace := IsStaticInPlace(Expr, V);

  if not InPlace then
  begin
    D := ctx.GetTempVar(T);
    EmitStaticCopy(Self, D, V, T.Size);
    if T.IsManagedType(ctx) then
      ctx.EmitIncref(D); // released with the other temps of the statement
    V := D;
  end;

  // the header: refcount -1 (not owned, never freed or resized in place), High
  H := V;
  H.VarType := ctx.GetType(xtInt);
  H.Addr := V.Addr - 2 * SizeOf(SizeInt);
  Self.Emit(GetInstr(icMOV, [H, ctx.RegConst(Int64(-1))]), FDocPos);
  H.Addr := V.Addr - SizeOf(SizeInt);
  Self.Emit(GetInstr(icMOV, [H, ctx.RegConst(Int64(T.Count - 1))]), FDocPos);

  Result := ctx.GetTempVar(Self.ResType());
  Self.Emit(GetInstr(icADDR, [Result, V, Immediate(T.Size)]), FDocPos);
  if Dest <> NullResVar then
  begin
    Self.Emit(GetInstr(icMOV, [Dest, Result]), FDocPos);
    Result := Dest;
  end;
end;

function XTree_StaticView.CompileLValue(Dest: TXprVar): TXprVar;
begin
  Result := Self.Compile(NullResVar, []);
end;

function XTree_StaticView.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Expr.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_StaticView.Copy(): XTree_Node;
begin
  Result := XTree_StaticView.Create(Expr.Copy(), FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;


constructor XTree_Index.Create(AExpr: XTree_Node; const AIndices:array of XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
var i:Int32;
begin
  inherited Create(ACTX, DocPos);

  Self.Expr  := AExpr;

  SetLength(Self.Indices, Length(AIndices));
  for i := 0 to High(AIndices) do Self.Indices[i] := AIndices[i];

  Self.ForceTypeSize := 0;
end;

constructor XTree_Index.Create(AExpr, AIndex: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Expr    := AExpr;
  Self.Indices := [AIndex];

  Self.ForceTypeSize := 0;

  Self.FIsProperty := False;
end;

function XTree_Index.ToString(Offset:string=''): string;
begin
  Result := Offset + 'Index('+Self.Expr.ToString() +', indices..)';
end;

function XTree_Index.GetIndicesTypes(): XTypeArray;
var i: Int32;
begin
  SetLength(Result, Length(Indices));
  for i:=0 to High(Indices) do
  begin
    if Indices[i] = nil then
      ctx.RaiseException('Array index cannot be empty', FDocPos);
    Result[i] := Indices[i].ResType();
  end;
end;

function XTree_Index.ResType(): XType;
var
  exprType: XType;
  i: Int32;
  func: TXprVar;
  IsArrayProp: Boolean;
  FunctionName: string;
  PropSelfType: XType;
  OfSubject: XTree_Node;
begin
  if (Self.FResType <> nil) then
    Exit(inherited);

  // a[i + 1] of an array: no index needs the bits past 32 that Pascal's sum has
  if FSettings.PascalInts then
    for i := 0 to High(Indices) do
      if (Indices[i] is XTree_BinaryOp) and (XTree_BinaryOp(Indices[i]).OP in [op_ADD, op_SUB]) and
         (XTree_BinaryOp(Indices[i]).Right is XTree_Int) and (TryResType(Expr) is XType_Array) then
        XTree_BinaryOp(Indices[i]).ToInt32 := True;

  // -- Array property ---------------------------------------------------------
  // Class.Prop[x,y]

  IsArrayProp := False;
  FunctionName := '';
  PropSelfType := nil;

  if (Self.Expr is XTree_Identifier) and
     ctx.TryResolveWithIndexed(XTree_Identifier(Self.Expr).Name, GetIndicesTypes(), FDocPos, OfSubject) then
  begin
    OfSubject.FSettings := Self.Expr.FSettings;
    Self.Expr := OfSubject;
  end;

  if Self.Expr is XTree_Identifier then
  begin
    FunctionName := XTree_Identifier(Self.Expr).Name;
    PropSelfType := nil;
    IsArrayProp := True;
  end
  else if (Self.Expr is XTree_Field) and (XTree_Field(Self.Expr).Right is XTree_Identifier) then
  begin
    FunctionName := XTree_Identifier(XTree_Field(Self.Expr).Right).Name;
    PropSelfType := XTree_Field(Self.Expr).Left.ResType();
    IsArrayProp := True;
  end;

  if IsArrayProp and not NamesValue(ctx, FunctionName, PropSelfType) then
  begin
    func := ctx.ResolveMethod(
      FunctionName,
      GetIndicesTypes(),
      PropSelfType,
      nil, [],
      FDocPos
    );

    if (func <> NullResVar) and (func.VarType is XType_Method) and (XType_Method(func.VarType).AccessStyle = mtRead) then
    begin
      Self.FResType := XType_Method(func.VarType).ReturnType;
      Self.FIsProperty := True;
      Exit(inherited);
    end;
  end;

  // Early resolve will error for the above properties
  // Properties are fake fields.
  exprType := Self.Expr.ResType();


  // -- Array default property -------------------------------------------------
  // Class[x,y], and a record that has an `__index__`
  // This single rewrite solves both read and write properties. But can only do
  // so in the presence of a read property
  if (exprType is XType_Class) or
     ((exprType is XType_Record) and (ctx.ResolveMethod('__index__', GetIndicesTypes(), exprType, nil, [], FDocPos) <> NullResVar)) then
  begin
    func := ctx.ResolveMethod( '__index__', GetIndicesTypes(), exprType, nil, [], FDocPos);

    // Rewrite Self.Expr, let it compile using the existing paths.
    // Direct index on a class can ONLY ever mean a property invoke to __index__
    // Any errorhandling will be handled by the correct tree nodes, not here.
    Self.Expr := XTree_Field.Create(Self.Expr, XTree_Identifier.Create('__index__', FContext, FDocPos), FContext, FDocPos);

    if (func <> NullResVar) and (func.VarType is XType_Method) and (XType_Method(func.VarType).AccessStyle in [mtRead, mtWrite]) then
    begin
      Self.FResType := XType_Method(func.VarType).ReturnType;
      Self.FIsProperty := True;
    end else
      Self.FResType := nil;

    Exit(inherited);
  end;


  // -- Regular index ----------------------------------------------------------
  for i := 0 to High(Self.Indices) do
  begin
    if exprType = nil then
      Exit(nil); // Prevent AV if the field/expr type could not be resolved

    if exprType is XType_StaticArray then
    begin
      exprType := XType_StaticArray(exprType).ItemType;
      Continue;
    end;

    if (not (exprType is XType_Array)) and (not (exprType.BaseType = xtPointer)) then
      ctx.RaiseExceptionFmt('Cannot index into non-array type `%s`', [exprType.ToString], Self.Expr.FDocPos);

    case exprType.BaseType of
      xtArray, xtAnsiString, xtUnicodeString:
        exprType := XType_Array(exprType).ItemType;
      xtPointer:
        exprType := XType_Pointer(exprType).ItemType;
    end;

    if exprType = nil then
    begin
      if Self.Expr.ResType() <> nil then
        ctx.RaiseExceptionFmt('Item type is nil for indexable type `%s`', [Self.Expr.ResType().ToString], Self.Expr.FDocPos)
      else
        ctx.RaiseException('Item type is nil for indexable type', Self.Expr.FDocPos);
    end;
  end;

  FResType := exprType;
  Exit(inherited);
end;

(*
  a[i] on a static array: base + (i - Lo) * ItemSize, with Lo folded into the
  base address, so a 0-based array costs exactly what a dynamic one does. A
  literal index on a variable is only an offset, like a record field.
*)
function XTree_Index.CompileStatic(Dest: TXprVar; Flags: TCompilerFlags; LValue: Boolean): TXprVar;
var
  T: XType_StaticArray;
  ArrVar, IndexVar, BaseVar, AddressVar, HdrVar: TXprVar;
  ItemSize: SizeInt;
  K: Int64;
  Checked: Boolean;
begin
  T := XType_StaticArray(Expr.ResType());
  ItemSize := T.ItemType.Size();

  ArrVar := StaticValue(Expr, Flags);
  if ArrVar = NullResVar then
    ctx.RaiseException('Left expression compiled to NullResVar', Expr.FDocPos);

  // -- a[3]: known at compile time ---------------------------------------------
  if StaticConstIndex(Indices[0], K) then
  begin
    if (K < T.Lo) or (K > T.Hi) then
      ctx.RaiseExceptionFmt('Index %d is out of range for `%s` (%d..%d)', [K, T.ToString(), T.Lo, T.Hi], Indices[0].FDocPos);

    if not ArrVar.Reference then
    begin
      Result := ArrVar;
      Result.Addr += (K - T.Lo) * ItemSize;
      Result.VarType := T.ItemType;
      if not LValue then Result.IsBorrowedRef := T.ItemType.IsManagedType(ctx);
      Exit;
    end;

    AddressVar := StaticBasePtr(Self, ArrVar, (K - T.Lo) * ItemSize);
  end else
  // -- a[i] ----------------------------------------------------------------------
  begin
    if not (Indices[0].ResType() is XType_Ordinal) then
      ctx.RaiseExceptionFmt('Static array index must be ordinal, got `%s`', [Indices[0].ResType().ToString()], Indices[0].FDocPos);
    // a Char or Bool index is unsigned: widen it (as an Int8 it would sign-extend)
    if Indices[0].ResType().BaseType in [xtBool, xtAnsiChar, xtUnicodeChar] then
      Indices[0] := XTree_TypeCast.Create(ctx.GetType(xtInt), Indices[0], ctx, Indices[0].FDocPos);

    Checked := ctx.CurrentSetting(Self.FSettings).RangeChecks;
    if Checked then
    begin
      // the 0-based index, bounded by a header that holds the item count
      if T.Lo <> 0 then
        with XTree_BinaryOp.Create(op_SUB, Indices[0], XTree_Int.Create(IntToStr(T.Lo), ctx, FDocPos), ctx, FDocPos) do
        try
          FSettings := ctx.CurrentSetting(Self.FSettings);
          IndexVar := Compile(NullResVar, Flags).IfRefDeref(ctx);
        finally
          Left := nil;
          Free;
        end
      else
        IndexVar := Indices[0].Compile(NullResVar, Flags).IfRefDeref(ctx);

      HdrVar := ctx.GetTempVar(ctx.GetType(xtPointer));
      Self.Emit(GetInstr(icMOV, [HdrVar, ctx.RegConst(StaticRangeHeader(T.Count))]), FDocPos);
      ctx.EmitRangeCheck(HdrVar, IndexVar, ctx.TryGetVar('__G_RangeExceptionTemplate'), FDocPos);
      BaseVar := StaticBasePtr(Self, ArrVar, 0);
    end else
    begin
      IndexVar := Indices[0].Compile(NullResVar, Flags).IfRefDeref(ctx);
      if HasStaticSlot(Expr, ArrVar) then
        BaseVar := StaticSlotVar(ctx, ArrVar)   // set at the declaration
      else
        BaseVar := StaticBasePtr(Self, ArrVar, -T.Lo * ItemSize);
    end;

    AddressVar := ctx.GetTempVar(ctx.GetType(xtPointer));
    Self.Emit(GetInstr(icFMA, [IndexVar, Immediate(ItemSize), BaseVar, AddressVar]), FDocPos);
  end;

  AddressVar.Reference := False;
  AddressVar.VarType   := T.ItemType;
  if LValue then
  begin
    Result := AddressVar;
    Result.Reference   := True;
    Result.IsTemporary := ArrVar.IsTemporary;
  end
  else if T.ItemType is XType_StaticArray then
  begin
    // a row read as a value: keep it a reference, readers copy what they need
    Result := AddressVar;
    Result.Reference := True;
  end else
    Result := AddressVar.Deref(ctx, Dest);
end;

// {$zerobasedstrings off}: s[i] on a string is s[i - 1] underneath
procedure XTree_Index.AdjustOneBased();
var T: XType;
begin
  if FOneBasedDone or not SourceIndex or not FSettings.OneBasedStrings or (Length(Indices) <> 1) then Exit;
  // an indexed property (obj.Items[i]) has no type of its own: not a string
  T := SafeResType(Expr);
  if (T = nil) or not (T.BaseType in XprStringTypes) then Exit;
  FOneBasedDone := True;
  Indices[0] := XTree_BinaryOp.Create(op_SUB, Indices[0], XTree_Int.Create('1', FContext, FDocPos), FContext, FDocPos);
  Indices[0].FSettings := Self.FSettings;
end;

function XTree_Index.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  ArrVar, IndexVar, AddressVar: TXprVar;
  Index, Nested: XTree_Node;
  ItemSize, i: Int32;
  CurrentType: XType;
  func: TXprVar;
begin
  AdjustOneBased();
  if (Self.ResType() = nil) then
  begin
    if Self.Expr.ResType() <> nil then
      ctx.RaiseExceptionFmt('Index target must be indexable, got `%s`', [Self.Expr.ResType().ToString], FDocPos)
    else
      ctx.RaiseException('Index target type could not be resolved', FDocPos);
  end;

  // ensure restype is computed!
  Self.ResType();

  if FIsProperty then
  begin
    // Field.Foo[1,2,3]
    if (Self.Expr is XTree_Field) and (XTree_Field(Self.Expr).Right is XTree_Identifier) then
    begin
      with XTree_Invoke.Create(XTree_Field(Self.Expr).Right, Self.Indices, FContext, FDocPos) do
      try
        PropertyAccess := True;
        SelfExpr := XTree_Field(Self.Expr).Left;
        Result := Compile(Dest, Flags);
      finally
        Free;
      end;
      Exit;
    end
    // Foo[1,2,3] (... questionable..)
    else if Self.Expr is XTree_Identifier then
    begin
      with XTree_Invoke.Create(Self.Expr, Self.Indices, FContext, FDocPos) do
      try
        PropertyAccess := True;
        SelfExpr := nil;
        Result := Compile(Dest, Flags);
      finally
        Free;
      end;
      Exit;
    end;
  end;

  // -- a[i, j] on arrays is a[i][j]; only the first index was read here
  if Length(Indices) > 1 then
  begin
    Nested := XTree_Index.Create(Expr, Indices[0], FContext, FDocPos);
    Nested.FSettings := Self.FSettings;
    for i := 1 to High(Indices) - 1 do
    begin
      Nested := XTree_Index.Create(Nested, Indices[i], FContext, FDocPos);
      Nested.FSettings := Self.FSettings;
    end;
    Nested := XTree_Index.Create(Nested, Indices[High(Indices)], FContext, FDocPos);
    Nested.FSettings := Self.FSettings;
    Exit(Nested.Compile(Dest, Flags));
  end;

  if Expr.ResType() is XType_StaticArray then
    Exit(CompileStatic(Dest, Flags, False));

  // -- Indices[x] ---------------------
  Index  := Indices[0];
  ArrVar := Expr.Compile(NullResVar, Flags);
  if ArrVar = NullResVar then
    ctx.RaiseException('Left expression compiled to NullResVar', Expr.FDocPos);

  IndexVar := Index.Compile(NullResVar, Flags);
  if IndexVar = NullResVar then
    ctx.RaiseException('Index expression compiled to NullResVar', Index.FDocPos);

  ArrVar   := ArrVar.IfRefDeref(ctx);
  IndexVar := IndexVar.IfRefDeref(ctx);

  if ForceTypeSize = 0 then
  begin
    case Expr.ResType().BaseType of
      xtArray, xtAnsiString, xtUnicodeString:
        ItemSize := XType_Array(Expr.ResType()).ItemType.Size();
      xtPointer:
        begin
          if XType_Pointer(Expr.ResType()).ItemType <> nil then
            ItemSize := XType_Pointer(Expr.ResType()).ItemType.Size()
          else
            ItemSize := 1;
        end;
    end;
  end else
    ItemSize := ForceTypeSize;

  AddressVar := ctx.GetTempVar(ctx.GetType(EExpressBaseType.xtPointer));

  // ForceTypeSize marks an intrinsic's header read (High at [-1], refcount
  // at [-2]): those indexes are negative on purpose and never range-checked
  if (ArrVar.VarType is XType_Array) and (ForceTypeSize = 0) and ctx.CurrentSetting(Self.FSettings).RangeChecks then
    ctx.EmitRangeCheck(ArrVar, IndexVar, ctx.TryGetVar('__G_RangeExceptionTemplate'), FDocPos);

  Self.Emit(GetInstr(icFMA, [IndexVar, Immediate(ItemSize), ArrVar, AddressVar]), FDocPos);

  AddressVar.Reference := False;
  AddressVar.VarType   := ResType();

  // Single index: original exit path — byte-for-byte identical to before
  if High(Self.Indices) = 0 then
  begin
    Result := AddressVar.Deref(ctx, Dest);
    Exit;
  end;

  // -- Additional indices: chain using previous address as base ---------------
  // Peel one type level from the first index to get the intermediate base type.
  case Expr.ResType().BaseType of
    xtArray, xtAnsiString, xtUnicodeString:
      CurrentType := XType_Array(Expr.ResType()).ItemType;
    xtPointer:
      CurrentType := XType_Pointer(Expr.ResType()).ItemType;
    else CurrentType := ResType();
  end;
  AddressVar.VarType := CurrentType;
  ArrVar := AddressVar.IfRefDeref(ctx);  // load the inner pointer for next level

  for i := 1 to High(Self.Indices) do
  begin
    if Self.Indices[i] = nil then
      ctx.RaiseException('Array index cannot be empty', FDocPos);

    IndexVar := Self.Indices[i].Compile(NullResVar, Flags);
    if IndexVar = NullResVar then
      ctx.RaiseException('Index expression compiled to NullResVar', Self.Indices[i].FDocPos);
    IndexVar := IndexVar.IfRefDeref(ctx);

    case CurrentType.BaseType of
      xtArray, xtAnsiString, xtUnicodeString:
        ItemSize := XType_Array(CurrentType).ItemType.Size();
      xtPointer:
        if XType_Pointer(CurrentType).ItemType <> nil then
          ItemSize := XType_Pointer(CurrentType).ItemType.Size()
        else
          ItemSize := 1;
      else ItemSize := 1;
    end;

    AddressVar := ctx.GetTempVar(ctx.GetType(EExpressBaseType.xtPointer));

    if (ArrVar.VarType is XType_Array) and (ForceTypeSize = 0) and ctx.CurrentSetting(Self.FSettings).RangeChecks then
      ctx.EmitRangeCheck(ArrVar, IndexVar, ctx.TryGetVar('__G_RangeExceptionTemplate'), FDocPos);

    Self.Emit(GetInstr(icFMA, [IndexVar, Immediate(ItemSize), ArrVar, AddressVar]), FDocPos);

    // Peel one more type level
    case CurrentType.BaseType of
      xtArray, xtAnsiString, xtUnicodeString:
        CurrentType := XType_Array(CurrentType).ItemType;
      xtPointer:
        CurrentType := XType_Pointer(CurrentType).ItemType;
    end;

    AddressVar.Reference := False;
    AddressVar.VarType   := CurrentType;

    if i < High(Self.Indices) then
      ArrVar := AddressVar.IfRefDeref(ctx)  // load pointer for next level
    else
      Result := AddressVar.Deref(ctx, Dest); // final: deref for read
  end;
end;

function XTree_Index.CompileLValue(Dest: TXprVar): TXprVar;
var
  ArrVar, LocalVar, IndexVar, AddressVar: TXprVar;
  ItemSize, i: Int32;
  CurrentType: XType;
  Nested: XTree_Node;
  HasStatic: Boolean;
begin
  // a property read (c.Item[k], obj[k] by a default property) is a value,
  // not a place
  if (Self.FResType = nil) then
    try Self.ResType(); except end;
  if Self.FIsProperty then Exit(NullResVar);
  AdjustOneBased();
  // a static array anywhere in a[i, j, ..]: one level at a time
  if Length(Indices) > 1 then
  begin
    HasStatic := False;
    CurrentType := Expr.ResType();
    for i := 0 to High(Indices) do
    begin
      if CurrentType is XType_StaticArray then
      begin
        HasStatic := True;
        Break;
      end;
      if CurrentType is XType_Array then CurrentType := XType_Array(CurrentType).ItemType
      else if CurrentType is XType_Pointer then CurrentType := XType_Pointer(CurrentType).ItemType
      else Break;
      if CurrentType = nil then Break;
    end;
    if HasStatic then
    begin
      Nested := XTree_Index.Create(Expr, Indices[0], FContext, FDocPos);
      Nested.FSettings := Self.FSettings;
      for i := 1 to High(Indices) do
      begin
        Nested := XTree_Index.Create(Nested, Indices[i], FContext, FDocPos);
        Nested.FSettings := Self.FSettings;
      end;
      Exit(Nested.CompileLValue(Dest));
    end;
  end;

  if Expr.ResType() is XType_StaticArray then
    Exit(CompileStatic(Dest, [], True));

  // -- Indices[x]: -------------------------------------
  ArrVar   := Expr.CompileLValue(NullResVar);
  // not addressable (a call returning an array): index the value it returns
  if ArrVar = NullResVar then
    ArrVar := Expr.Compile(NullResVar, []);
  IndexVar := Indices[0].Compile(NullResVar, []);

  // a write into a string literal copies it first
  if Expr.ResType().BaseType = xtAnsiString then
    Self.Emit(GetInstr(icUNIQUE_LIT, [ArrVar, Immediate(Ord(ArrVar.Reference))]), FDocPos);

  LocalVar := ArrVar.IfRefDeref(ctx);
  IndexVar := IndexVar.IfRefDeref(ctx);

  if ForceTypeSize = 0 then
  begin
    case Expr.ResType().BaseType of
      xtArray, xtAnsiString, xtUnicodeString:
        ItemSize := XType_Array(Expr.ResType()).ItemType.Size();
      xtPointer:
        ItemSize := XType_Pointer(Expr.ResType()).ItemType.Size();
      else
        ItemSize := 1;
    end;
  end else
    ItemSize := ForceTypeSize;

  AddressVar := ctx.GetTempVar(ctx.GetType(EExpressBaseType.xtPointer));

  if (LocalVar.VarType is XType_Array) and ctx.CurrentSetting(Self.FSettings).RangeChecks then
    ctx.EmitRangeCheck(LocalVar, IndexVar, ctx.TryGetVar('__G_RangeExceptionTemplate'), FDocPos);

  Self.Emit(GetInstr(icFMA, [IndexVar, Immediate(ItemSize), LocalVar, AddressVar]), FDocPos);

  AddressVar.Reference := False;
  AddressVar.VarType   := ResType();

  // Single index: original exit path
  if High(Self.Indices) = 0 then
  begin
    Result             := AddressVar;
    Result.Reference   := True;
    // the item lives in the heap, also of an array that a call or a property gives
    Result.IsTemporary := False;
    Exit;
  end;

  // -- Additional indices: chain --------------------------
  case Expr.ResType().BaseType of
    xtArray, xtAnsiString, xtUnicodeString:
      CurrentType := XType_Array(Expr.ResType()).ItemType;
    xtPointer:
      CurrentType := XType_Pointer(Expr.ResType()).ItemType;
    else CurrentType := ResType();
  end;
  AddressVar.Reference := True;   // it IS a reference; we need the load
  AddressVar.VarType   := CurrentType;
  if CurrentType.BaseType = xtAnsiString then
    Self.Emit(GetInstr(icUNIQUE_LIT, [AddressVar, Immediate(1)]), FDocPos);
  LocalVar := AddressVar.IfRefDeref(ctx);  // emits the LOAD of the inner ptr

  for i := 1 to High(Self.Indices) do
  begin
    IndexVar := Self.Indices[i].Compile(NullResVar, []);
    IndexVar := IndexVar.IfRefDeref(ctx);

    case CurrentType.BaseType of
      xtArray, xtAnsiString, xtUnicodeString:
        ItemSize := XType_Array(CurrentType).ItemType.Size();
      xtPointer:
        if XType_Pointer(CurrentType).ItemType <> nil then
          ItemSize := XType_Pointer(CurrentType).ItemType.Size()
        else
          ItemSize := 1;
      else
        ItemSize := 1;
    end;

    AddressVar := ctx.GetTempVar(ctx.GetType(EExpressBaseType.xtPointer));

    if (LocalVar.VarType is XType_Array) and ctx.CurrentSetting(Self.FSettings).RangeChecks then
      ctx.EmitRangeCheck(LocalVar, IndexVar, ctx.TryGetVar('__G_RangeExceptionTemplate'), FDocPos);

    Self.Emit(GetInstr(icFMA, [IndexVar, Immediate(ItemSize), LocalVar, AddressVar]), FDocPos);

    case CurrentType.BaseType of
      xtArray, xtAnsiString, xtUnicodeString:
        CurrentType := XType_Array(CurrentType).ItemType;
      xtPointer:
        CurrentType := XType_Pointer(CurrentType).ItemType;
    end;

    AddressVar.Reference := False;
    AddressVar.VarType   := CurrentType;

    if i < High(Self.Indices) then
    begin
      AddressVar.Reference := True;
      if CurrentType.BaseType = xtAnsiString then
        Self.Emit(GetInstr(icUNIQUE_LIT, [AddressVar, Immediate(1)]), FDocPos);
      LocalVar := AddressVar.IfRefDeref(ctx);
    end;
  end;

  Result             := AddressVar;
  Result.Reference   := True;
  Result.IsTemporary := False;
end;

function XTree_Index.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i: Int32;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}

  Self.Expr.DelayedCompile(Dest, Flags);
  for i:=0 to High(Self.Indices) do
    Self.Indices[i].DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

// ============================================================================
// IF statement
//    if (condition) then <stmts> end
//    if (condition) then <stmts> [elif (condition) ..] else <stmts> end
//    if (condition) <stmt>
//    if (condition) <stmt> [elif (condition) ..] else <stmt>

// NOT ALLOWED: if (condition) <stmt> else <stmts> end

(*
  Creates an IF statement node.
  AConds: Array of condition expressions.
  ABodys: Array of statement lists corresponding to each condition.
  AElseBody: Optional list of statements for the ELSE branch.
*)
constructor XTree_If.Create(AConds, ABodys: XNodeArray; AElseBody: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Conditions := AConds;
  Self.Bodys      := ABodys;
  Self.ElseBody   := AElseBody;
end;

(*
  Returns a string representation of the IF statement for debugging or logging.
*)
function XTree_If.ToString(Offset:string=''): string;
begin
  Result := Offset + _AQUA_+'If'+_WHITE_+'(' + LineEnding;
  if (Length(Self.Conditions) > 0) and (Self.Conditions[0] <> nil) then
    Result += Self.Conditions[0].ToString(Offset+'  ')+ ', ' + LineEnding;
  if (Length(Self.Bodys) > 0) and (Self.Bodys[0] <> nil) then
    Result += Self.Bodys[0].ToString(Offset+'  ')+ ', ' + LineEnding;
  if Self.ElseBody <> nil then
    Result += Self.ElseBody.ToString(Offset+'  ') + LineEnding;
  Result += Offset + ')';
end;

(*
  Compiles the IF statement.
  Generates intermediate code for evaluating each condition and
  jumping to the corresponding body or skipping to the next condition/else branch.
*)
function XTree_If.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i: Int32;
  nextCondJumps: array of PtrInt;
  hwm: Int32;
  boolVar: TXprVar;
  skipRestJump: PtrInt;
begin
  if (Self.Conditions = nil) or (Length(Self.Conditions) = 0) then
    ctx.RaiseException(eSyntaxError, 'If statement must have at least one condition', FDocPos);
  if ((Self.Bodys = nil) or (Length(Self.Bodys) = 0)) and (Self.ElseBody = nil) then
    ctx.RaiseException(eSyntaxError, 'If statement must have at least one body', FDocPos);
  //if Length(Self.Conditions) <> Length(Self.Bodys) then
  //  ctx.RaiseException('Mismatched number of conditions and bodies in If statement', FDocPos);

  Self.ProcessAnnotations();

  SetLength(nextCondJumps, Length(Self.Conditions));

  // Process each condition in turn
  for i := 0 to High(Self.Conditions) do
  begin
    if Self.Conditions[i] = nil then
      ctx.RaiseExceptionFmt('Condition at index %d is nil in If statement', [i], FDocPos);

    // Compile the condition
    hwm := ctx.TempHighWater();
    Self.Conditions[i] := AsValue(Self.Conditions[i]);
    boolVar := Self.Conditions[i].Compile(NullResVar, Flags);
    if boolVar = NullResVar then
      ctx.RaiseExceptionFmt('Condition at index %d did not compile to a valid result', [i], Self.Conditions[i].FDocPos);
    if not (boolVar.VarType.BaseType = xtBool) then
      ctx.RaiseExceptionFmt('If condition must be a boolean, got `%s`', [boolVar.VarType.ToString], Self.Conditions[i].FDocPos);

    // release what the condition made: the next one may not run
    boolVar := boolVar.IfRefDeref(ctx);
    if not (cfNoCollect in Flags) then
      ctx.EmitAbandonedTempCleanup(hwm);

    // Emit jump if false → skip to next condition check
    nextCondJumps[i] := Self.Emit(
      GetInstr(icJZ, [boolVar, NullVar]),
      Self.Conditions[i].FDocPos
    );

    if (Length(Self.Bodys) > i) and (Self.Bodys[i] <> nil) then
    begin
      Self.PushCompilerSetting();
      CompileBranch(Self.Bodys[i], Flags);
      Self.PopCompilerSetting();
    end;

    // After executing this body, skip the rest of the if-chain
    if (i < High(Self.Conditions)) or (Self.ElseBody <> nil) then
    begin
      skipRestJump := Self.Emit(
        GetInstr(icRELJMP, [NullVar]),
        Self.Conditions[i].FDocPos
      );
      ctx.PatchJump(nextCondJumps[i]);
      nextCondJumps[i] := skipRestJump;
    end else
      ctx.PatchJump(nextCondJumps[i]);
  end;


  if Self.ElseBody <> nil then
  begin
    Self.PushCompilerSetting();
    CompileBranch(Self.ElseBody, Flags);
    Self.PopCompilerSetting();
  end;

  for i:=0 to High(nextCondJumps) do
    if nextCondJumps[i] <> 0 then
      ctx.PatchJump(nextCondJumps[i]);


  Result := NullResVar;
end;

(*
  Performs delayed compilation for all child nodes (conditions, bodies, else body)
  within the IF statement.
*)
function XTree_If.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i: Int32;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}

  for i:=0 to High(Self.Conditions) do
    if Self.Conditions[i] <> nil then
      Self.Conditions[i].DelayedCompile(Dest, Flags);

  for i:=0 to High(Self.Bodys) do
    if Self.Bodys[i] <> nil then
      Self.Bodys[i].DelayedCompile(Dest, Flags);

  if Self.ElseBody <> nil then
    Self.ElseBody.DelayedCompile(Dest, Flags);

  Result := NullResVar;
end;





// ============================================================================
// case statement
//    switch case-condition of
//      case 1:
//        ..
//      case 2,3,4:
//        ..
//      else:
//        ..
//    end;

constructor XTree_Case.Create(AExpression: XTree_Node; ABranches: TCaseBranchArray; AElseBody: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
var i,j: Int32;
begin
  inherited Create(ACTX, DocPos);
  Self.Expression := AExpression;
  Self.Branches := ABranches;
  Self.ElseBody := AElseBody;
end;

function XTree_Case.ToString(offset: string): string;
begin
  // A simple representation for debugging.
  Result := offset + _AQUA_ + 'Case' + _WHITE_ + ' of (' + Expression.ToString() + ')';
end;

(*
  A switch is compiled one of three ways:

  * Jump table, when every label is an ordinal constant and they are dense
    enough. One dispatch, whatever the number of cases:

        JTABLE  subject, low, count
        RELJMP  -> body for low          (count slots, one per value)
        ...
        RELJMP  -> body for low+count-1
        RELJMP  -> else / end            (the default slot)
        body 0;  RELJMP -> end
        ...
        else body
      end:

    A value without a case gets the default slot. The slots are plain
    RELJMPs, so every pass that moves code relocates them as any jump; the
    emitter only has to keep them in place (see Fuse).

  * Binary search over the sorted label ranges, when they are constant but
    sparse: about log2(n) compares instead of n.

  * An if-chain, otherwise (strings, floats, labels that are not constant,
    only a few cases), first matching case wins.

  Labels are values or ranges (lo..hi, an XTree_InRanges with no Left).
*)
function XTree_Case.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
const
  JUMP_TABLE_MIN_VALUES  = 4;    // fewer values: compares are as fast
  JUMP_TABLE_MAX_SPAN    = 1024; // slots in one table
  JUMP_TABLE_SPAN_FACTOR = 8;    // at most this many slots per label range
  BSEARCH_MIN_RANGES     = 4;    // fewer ranges: the if-chain is as good
  BSEARCH_LINEAR         = 3;    // ranges tested one by one at a leaf
type
  TCaseRange = record Lo, Hi: Int64; Branch: Int32; end;
var
  SwitchVar: TXprVar;
  Ranges: array of TCaseRange;

  function Stub(V: TXprVar): XTree_Node;
  begin
    Result := XTree_VarStub.Create(V, ctx, FDocPos);
  end;

  procedure CompileAsIf;
  var
    Conditions: XNodeArray;
    Bodys: XNodeArray;
    IfChainAST: XTree_If;
    i, j: Int32;
    Branch: TCaseBranch;
    Lbl, Condition, SubCondition: XTree_Node;
  begin
    Conditions := nil;
    Bodys := nil;

    SetLength(Conditions, Length(Branches));
    SetLength(Bodys, Length(Branches));

    for i := 0 to High(Branches) do
    begin
      Branch := Branches[i];
      Condition := nil;

      // Build the condition
      for j := 0 to Branch.Labels.High do
      begin
        Lbl := Branch.Labels.Data[j];
        if (Lbl is XTree_InRanges) and (XTree_InRanges(Lbl).Left = nil) then
          SubCondition := XTree_InRanges.Create(Stub(SwitchVar),
            XTree_InRanges(Lbl).Lo, XTree_InRanges(Lbl).Hi, ctx, FDocPos)
        else
          SubCondition := XTree_BinaryOp.Create(op_EQ, Stub(SwitchVar), Lbl, ctx, FDocPos);
        if Condition = nil then
          Condition := SubCondition
        else
          Condition := XTree_BinaryOp.Create(op_OR, Condition, SubCondition, ctx, FDocPos);
      end;

      Conditions[i] := Condition;
      Bodys[i] := Branch.Body;
    end;

    if Length(Conditions) = 0 then
    begin
      if Self.ElseBody <> nil then
        CompileBranch(Self.ElseBody, Flags);
      Exit;
    end;

    // simple with chained if..
    IfChainAST := XTree_If.Create(
      Conditions,
      Bodys,
      Self.ElseBody as XTree_ExprList,
      ctx, FDocPos
    );

    try
      IfChainAST.Compile(NullResVar, Flags);
    finally
      IfChainAST.Free;
    end;
  end;

  // The value of an ordinal constant label. Anything else is compiled, and
  // only accepted if that emitted no code and gave a constant.
  function LabelValue(N: XTree_Node; out V: Int64): Boolean;
  var
    R: TXprVar;
    Mark: Int32;
    C: TConstant;
  begin
    Result := False;
    V := 0;
    if N = nil then Exit;
    if ConstIntValue(N, V) then Exit(True);
    if N is XTree_Bool then begin V := Ord(XTree_Bool(N).Value); Exit(True); end;
    if N is XTree_Char then begin V := Ord(XTree_Char(N).Value); Exit(True); end;
    if (N is XTree_String) and (Length(XTree_String(N).StrValue) = 1) and
       (SwitchVar.VarType.BaseType in XprCharTypes) then
    begin
      V := Ord(XTree_String(N).StrValue[1]);
      Exit(True);
    end;
    if not ((N is XTree_Identifier) or (N is XTree_Field)) then Exit;

    Mark := ctx.Intermediate.Code.Size;
    R := N.Compile(NullResVar, Flags);
    if ctx.Intermediate.Code.Size <> Mark then
    begin
      // not a constant after all: take back what it emitted
      ctx.Intermediate.Code.FTop     := Mark - 1;
      ctx.Intermediate.DocPos.FTop   := Mark - 1;
      ctx.Intermediate.Settings.FTop := Mark - 1;
      Exit;
    end;
    // a bare enum member (Pascal): a constant variable of the enum's type
    // named after the member
    if (R.MemPos <> mpConst) and (N is XTree_Identifier) and R.NonWriteable and
       (R.VarType is XType_Enum) and XType_Enum(R.VarType).MemberValue(XTree_Identifier(N).Name, V) then
      Exit(True);
    if (R.MemPos <> mpConst) or (R.VarType = nil) or not (R.VarType.BaseType in XprOrdinalTypes) or
       not ctx.GetConst(R.Addr, C) then Exit;

    Result := ConstantOrdinal(C, V);
  end;

  // Every label as a range of constants, sorted, adjacent ones of the same
  // case merged. False when a label is not constant or two labels overlap
  // (the if-chain then keeps first-match-wins).
  function CollectRanges(): Boolean;
  var
    i, j, k, n: Int32;
    Lbl: XTree_Node;
    R, T: TCaseRange;
  begin
    Result := False;
    Ranges := nil;
    for i := 0 to High(Branches) do
      for j := 0 to Branches[i].Labels.High do
      begin
        Lbl := Branches[i].Labels.Data[j];
        if (Lbl is XTree_InRanges) and (XTree_InRanges(Lbl).Left = nil) then
        begin
          if Length(XTree_InRanges(Lbl).Lo) <> 1 then Exit;
          if not LabelValue(XTree_InRanges(Lbl).Lo[0], R.Lo) then Exit;
          if XTree_InRanges(Lbl).Hi[0] = nil then
            R.Hi := R.Lo
          else if not LabelValue(XTree_InRanges(Lbl).Hi[0], R.Hi) then Exit;
          if R.Hi < R.Lo then continue; // an empty range matches nothing
        end else
        begin
          if not LabelValue(Lbl, R.Lo) then Exit;
          R.Hi := R.Lo;
        end;
        R.Branch := i;
        SetLength(Ranges, Length(Ranges) + 1);
        Ranges[High(Ranges)] := R;
      end;

    // insertion sort on Lo, the lists are short
    for i := 1 to High(Ranges) do
    begin
      T := Ranges[i];
      k := i - 1;
      while (k >= 0) and (Ranges[k].Lo > T.Lo) do
      begin
        Ranges[k + 1] := Ranges[k];
        Dec(k);
      end;
      Ranges[k + 1] := T;
    end;

    n := 0;
    for i := 0 to High(Ranges) do
    begin
      if (n > 0) and (Ranges[i].Lo <= Ranges[n - 1].Hi) then Exit; // overlap
      if (n > 0) and (Ranges[i].Branch = Ranges[n - 1].Branch) and
         (Ranges[n - 1].Hi < High(Int64)) and (Ranges[i].Lo = Ranges[n - 1].Hi + 1) then
        Ranges[n - 1].Hi := Ranges[i].Hi
      else
      begin
        Ranges[n] := Ranges[i];
        Inc(n);
      end;
    end;
    SetLength(Ranges, n);
    Result := True;
  end;

  // The subject as a plain Int64 (or Int32, which JTABLE reads as it is)
  function Subject(Allow32: Boolean): TXprVar;
  begin
    Result := SwitchVar.IfRefDeref(ctx);
    if (Result.VarType.BaseType = xtInt64) or
       (Allow32 and (Result.VarType.BaseType = xtInt32)) then
      Exit;
    Result := ctx.GetTempVar(ctx.GetType(xtInt64));
    Self.Emit(GetInstr(icMOV, [Result, SwitchVar.IfRefDeref(ctx)]), FDocPos);
  end;

  // Bodies follow the dispatch, each ending in a jump to the end. Jumps
  // to a body are patched once its start is known: Pending[i] goes to
  // Branch PendingTo[i], -1 for the default (the else body, or the end).
  procedure CompileBodies(const Pending, PendingTo: array of Int32);
  var
    i: Int32;
    Starts: array of PtrInt;
    EndJumps: array of PtrInt;
    DefaultAt: PtrInt;
  begin
    SetLength(Starts, Length(Branches));
    SetLength(EndJumps, Length(Branches));
    for i := 0 to High(Branches) do
    begin
      Starts[i] := ctx.CodeSize();
      if Branches[i].Body <> nil then
        CompileBranch(Branches[i].Body, Flags);
      EndJumps[i] := Self.Emit(GetInstr(icRELJMP, [NullVar]), FDocPos);
    end;

    DefaultAt := ctx.CodeSize();
    if Self.ElseBody <> nil then
      CompileBranch(Self.ElseBody, Flags);

    for i := 0 to High(EndJumps) do
      ctx.PatchJump(EndJumps[i]);

    for i := 0 to High(Pending) do
      if PendingTo[i] < 0 then
        ctx.PatchJump(Pending[i], DefaultAt)
      else
        ctx.PatchJump(Pending[i], Starts[PendingTo[i]]);
  end;

  procedure CompileAsTable(MinV: Int64; Span: Int32);
  var
    Subj: TXprVar;
    Slots, SlotTo: array of Int32;
    i, k: Int32;
  begin
    Subj := Subject(True);
    Self.Emit(GetInstr(icJTABLE, [Subj, Immediate(MinV), Immediate(Span)]), FDocPos);

    SetLength(Slots, Span + 1);
    SetLength(SlotTo, Span + 1);
    for k := 0 to Span do
    begin
      Slots[k] := Self.Emit(GetInstr(icRELJMP, [NullVar]), FDocPos);
      SlotTo[k] := -1;
    end;
    for i := 0 to High(Ranges) do
      for k := Ranges[i].Lo - MinV to Ranges[i].Hi - MinV do
        SlotTo[k] := Ranges[i].Branch;

    CompileBodies(Slots, SlotTo);
  end;

  procedure CompileAsSearch;
  var
    Subj, Flag: TXprVar;
    Pending, PendingTo: array of Int32;

    procedure AddPending(At, Branch: Int32);
    begin
      SetLength(Pending, Length(Pending) + 1);
      SetLength(PendingTo, Length(PendingTo) + 1);
      Pending[High(Pending)] := At;
      PendingTo[High(PendingTo)] := Branch;
    end;

    // Flag := Subj <op> V
    procedure Test(Op: EIntermediate; V: Int64);
    begin
      Self.Emit(GetInstr(Op, [Subj, ctx.RegConst(Constant(V, xtInt64)), Flag]), FDocPos);
    end;

    procedure Search(a, b: Int32);
    var k, m: Int32; Skip, ToLeft: PtrInt;
    begin
      if b - a < BSEARCH_LINEAR then
      begin
        for k := a to b do
          if Ranges[k].Lo = Ranges[k].Hi then
          begin
            Test(icEQ, Ranges[k].Lo);
            AddPending(Self.Emit(GetInstr(icJNZ, [Flag, NullVar]), FDocPos), Ranges[k].Branch);
          end else
          begin
            Test(icLT, Ranges[k].Lo);
            Skip := Self.Emit(GetInstr(icJNZ, [Flag, NullVar]), FDocPos);
            Test(icLTE, Ranges[k].Hi);
            AddPending(Self.Emit(GetInstr(icJNZ, [Flag, NullVar]), FDocPos), Ranges[k].Branch);
            ctx.PatchJump(Skip);
          end;
        AddPending(Self.Emit(GetInstr(icRELJMP, [NullVar]), FDocPos), -1);
        Exit;
      end;

      m := (a + b + 1) div 2;
      Test(icLT, Ranges[m].Lo);
      ToLeft := Self.Emit(GetInstr(icJNZ, [Flag, NullVar]), FDocPos);
      Search(m, b);
      ctx.PatchJump(ToLeft);
      Search(a, m - 1);
    end;

  begin
    Pending := nil;
    PendingTo := nil;
    Subj := Subject(False);
    Flag := ctx.GetTempVar(ctx.GetType(xtBool));
    Search(0, High(Ranges));
    CompileBodies(Pending, PendingTo);
  end;

var
  i: Int32;
  Covered, Span: Int64;
begin
  // Comple the expression only ONCE!
  SwitchVar := Expression.Compile(NullResVar, Flags);
  if SwitchVar = NullResVar then
    ctx.RaiseException('Switch expression failed to compile', Expression.FDocPos);

  // read through a reference once, not in every compare
  if (SwitchVar.VarType <> nil) and (SwitchVar.VarType.BaseType in XprOrdinalTypes) then
    SwitchVar := SwitchVar.IfRefDeref(ctx);

  if (SwitchVar.VarType = nil) or not (SwitchVar.VarType.BaseType in XprOrdinalTypes) or
     not CollectRanges() or (Length(Ranges) = 0) then
  begin
    CompileAsIf();
    Exit(NullResVar);
  end;

  Covered := 0;
  for i := 0 to High(Ranges) do
    Covered := Covered + Min(Ranges[i].Hi - Ranges[i].Lo, JUMP_TABLE_MAX_SPAN) + 1;

  if (Ranges[High(Ranges)].Hi - Ranges[0].Lo < JUMP_TABLE_MAX_SPAN) and
     (Ranges[0].Lo > Low(Int32)) and (Ranges[High(Ranges)].Hi < High(Int32)) then
    Span := Ranges[High(Ranges)].Hi - Ranges[0].Lo + 1
  else
    Span := High(Int64);

  if (Covered >= JUMP_TABLE_MIN_VALUES) and (Span <= JUMP_TABLE_MAX_SPAN) and
     (Span <= JUMP_TABLE_SPAN_FACTOR * Length(Ranges)) then
    CompileAsTable(Ranges[0].Lo, Span)
  else if Length(Ranges) >= BSEARCH_MIN_RANGES then
    CompileAsSearch()
  else
    CompileAsIf();

  Result := NullResVar;
end;

function XTree_Case.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i: Int32;
begin
  Expression.DelayedCompile(Dest, Flags);
  for i := 0 to High(Branches) do
    Branches[i].Body.DelayedCompile(Dest, Flags);
  if ElseBody <> nil then
    ElseBody.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

// ============================================================================
// WHILE loop
//    while (condition) do <stmts> end
//    while (condition) <stmt>
//
(*
  Creates a WHILE loop node.
  ACond: The condition expression for the loop.
  ABody: The statement list to be executed as long as the condition is true.
*)
constructor XTree_While.Create(ACond: XTree_Node; ABody: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Condition := ACond;
  Self.Body      := ABody;
end;

(*
  Returns a string representation of the WHILE loop for debugging or logging.
*)
function XTree_While.ToString(Offset:string=''): string;
begin
  Result := Offset + _AQUA_+'While'+_WHITE_+'(' + LineEnding;
  if Self.Condition <> nil then
    Result += Self.Condition.ToString(Offset + '  ') + ', ' + LineEnding;
  if Self.Body <> nil then
    Result += Self.Body.ToString(Offset + '  ') + LineEnding;
  Result += Offset + ')';
end;

(*
  Compiles the WHILE loop.
  Generates intermediate code for evaluating the condition,
  looping back to the condition, and exiting the loop when the condition is false.
*)
function XTree_While.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  loopStart, loopEnd: PtrInt;
  boolVar: TXprVar;
  hwm: Int32;
begin
  if Self.Condition = nil then
    ctx.RaiseException(eSyntaxError, 'While loop condition cannot be empty', FDocPos);
  if Self.Body = nil then
    ctx.RaiseException(eSyntaxError, 'While loop body cannot be empty', FDocPos);

  Self.ProcessAnnotations();
  Self.PushCompilerSetting();

  // Mark the start of the patching scope for this loop.
  ctx.PreparePatch();

  // The 'continue' target is the beginning of the condition check.
  loopStart := ctx.CodeSize();
  hwm := ctx.TempHighWater();
  Condition := AsValue(Condition);
  boolVar := Condition.Compile(NullResVar, Flags);
  if boolVar = NullResVar then
    ctx.RaiseException('While loop condition failed to compile', Condition.FDocPos);
  if not (boolVar.VarType.BaseType = xtBool) then
    ctx.RaiseExceptionFmt('While loop condition must be a boolean, got `%s`', [boolVar.VarType.ToString], Condition.FDocPos);

  boolVar := boolVar.IfRefDeref(ctx);
  if not (cfNoCollect in Flags) then ctx.EmitAbandonedTempCleanup(hwm); // every pass makes its own

  // Emit the jump that will exit the loop.
  loopEnd := Self.Emit(GetInstr(icJZ, [boolVar, NullVar]), Condition.FDocPos);

  // Compile the loop body. Any 'break' or 'continue' nodes inside
  // will emit their respective placeholder opcodes.
  ctx.PushLoopScope();
  Body.Compile(NullVar, Flags - [cfFunctionBody]);
  ctx.PopLoopScope();

  // Emit the jump that brings execution back to the top of the loop.
  Self.Emit(GetInstr(icRELJMP, [ctx.RelAddr(loopStart)]), FDocPos);

  // Patch the main exit jump to point to the instruction after the loop.
  ctx.PatchJump(loopEnd);

  // Now, run the patcher for all placeholders generated within our scope.
  ctx.RunPatch(icJCONT, loopStart);
  ctx.RunPatch(icJBREAK, ctx.CodeSize());

  // Clean up the patching scope.
  ctx.PopPatch();

  Result := NullResVar;
  Self.PopCompilerSetting();
end;

(*
  Performs delayed compilation for the condition and body of the WHILE loop.
*)
function XTree_While.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}

  if Self.Condition <> nil then
    Self.Condition.DelayedCompile(Dest, Flags);
  if Self.Body <> nil then
    Self.Body.DelayedCompile(Dest, Flags);

  Result := NullResVar;
end;

// ============================================================================
// Pass / emit legal no op.
//
function XTree_Pass.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Self.Emit(GetInstr(icPASS), FDocPos);
  Result := NullResVar;
end;

function XTree_ProgramStart.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  // the bodies too: a name in them is the host's, whatever the program declares
  CompilePrelude(ctx);
  Result := NullResVar;
end;

function XTree_Pass.Copy(): XTree_Node;
begin
  Result := XTree_Pass.Create(FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;


// ============================================================================
// TRY-EXCEPT
//    raise Exception(args);
//
constructor XTree_Raise.Create(AExceptionObject: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.ExceptionObject := AExceptionObject;
end;

function XTree_Raise.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  ExceptionVar: TXprVar;
  ExType: XType;
  MessageType: XType;
  MessageOffset: PtrInt;
  IsBorrowed: Boolean;
  hwm, i: Int32;
  V: TXprVar;
begin
  // Bare `raise`: re-raise the exception the innermost except handler caught.
  if ExceptionObject = nil then
  begin
    if ctx.HandlerExceptionVars.Size = 0 then
      ctx.RaiseException('A bare `raise` re-raises the current exception, so it is only allowed inside an except handler', FDocPos);
    with XTree_Raise.Create(XTree_VarStub.Create(ctx.HandlerExceptionVars.Data[ctx.HandlerExceptionVars.High], ctx, FDocPos), ctx, FDocPos) do
    try
      Compile(NullResVar, Flags);
    finally
      Free();
    end;
    Exit(NullResVar);
  end;

  ExType := ExceptionObject.ResType();

  if ExType = nil then
    ctx.RaiseException('Cannot raise an expression that has no value. Raised objects should inherit from Exception.', FDocPos);

  if AllowText and ((ExType is XType_String) or (ExType is XType_Char)) then
  begin
    ExceptionObject := XTree_ClassCreate.Create('Exception', [ExceptionObject], ctx, FDocPos);
    ExceptionObject.FSettings := Self.FSettings;
    ExType := ExceptionObject.ResType();
  end;

  if not (ExType is XType_Class) then
    ctx.RaiseExceptionFmt('Cannot raise a non-class type `%s`. Raised objects should inherit from Exception.',
      [ExType.ToString()], FDocPos);

  MessageType   := (ExType as XType_Class).FieldType('message');
  MessageOffset := (ExType as XType_Class).FieldOffset('message');

  if MessageType = nil then
    ctx.RaiseExceptionFmt('Class `%s` cannot be raised: no `Message` field found in class or its ancestors.',
      [ExType.ToString()], FDocPos);

  if not (MessageType is XType_String) then
    ctx.RaiseExceptionFmt('Class `%s` cannot be raised: `Message` field must be of type String, got `%s`.',
      [ExType.ToString(), MessageType.ToString()], FDocPos);

  if MessageOffset <> 0 then
    ctx.RaiseExceptionFmt('Class `%s` cannot be raised: `Message` field must be at offset 0 (got %d). Declare it as the first field of the root exception class.',
      [ExType.ToString(), MessageOffset], FDocPos);

  hwm := ctx.TempHighWater();

  // in case we created a class or rather if we did NOT, incref!
  ExceptionVar := ExceptionObject.Compile(NullResVar, Flags);
  // A ref operand (ref param, field, element) is borrowed: take a reference.
  IsBorrowed := ExceptionVar.Reference or ExceptionVar.IsBorrowedRef or not ExceptionVar.IsTemporary;
  ExceptionVar := ExceptionVar.IfRefDeref(ctx);
  if IsBorrowed then
    Self.Emit(GetInstr(icINCLOCK, [ExceptionVar]), FDocPos);

  // Code after RAISE never runs, so the statement's temporaries (such as a
  // concatenated message) must be released now. The exception object itself
  // is handed to RAISE and is skipped.
  for i := hwm to ctx.Variables.High do
  begin
    V := ctx.Variables.Data[i];
    if (V.MemPos = ExceptionVar.MemPos) and (V.Addr = ExceptionVar.Addr) then
    begin
      ctx.Variables.Data[i].IsBorrowedRef := True; // nor is it this function's after that
      Continue;
    end;
    if (not V.IsTemporary) or V.Reference or V.IsBorrowedRef then Continue;
    if (V.VarType = nil) or not V.VarType.IsManagedType(ctx) then Continue;
    ctx.EmitCollect(V);
    ctx.Variables.Data[i].IsBorrowedRef := True;
  end;

  Self.Emit(GetInstr(icRAISE, [ExceptionVar]), FDocPos);
  Result := NullResVar;
end;

function XTree_Raise.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  if ExceptionObject <> nil then
    ExceptionObject.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;



// ============================================================================
// TRY-EXCEPT
//    try <stmts> except <stmts> end
//
(*
  Creates a TRY-EXCEPT block node.
  ATryBody: The list of statements to execute within the try block.
  AExceptBody: The list of statements to execute if an exception occurs in the try block.
*)
constructor XTree_Try.Create(ATryBody: XTree_ExprList; AHandlers: TExceptionHandlerArray; AElseBody: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.TryBody   := ATryBody;
  Self.Handlers  := AHandlers;
  Self.ElseBody  := AElseBody;
end;

function XTree_Try.ToString(offset: string): string;
begin
  // You can expand this later to show all the handlers for better debugging.
  Result := offset + _AQUA_ + 'Try' + _WHITE_ + '(...)';
end;

function XTree_Try.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  HandlerLogicStart, EndOfTryBlockJump: PtrInt;
  ExceptionTempVar: TXprVar;
  Conditions: XNodeArray;
  Bodys: XNodeArray;
  i, j: Int32;
  ThenNode: XTree_ExprList;
  HandlerChainAST: XTree_If;
  ErrorIdent: XTree_Identifier;
  ExceptionBase: XType;
  EffectiveElseBody: XTree_Node;   // Dont mutate Self
  Unwind: TUnwindInfo;
begin
  HandlerLogicStart := Self.Emit(GetInstr(icIncTry, [NullVar]), FDocPos);

  // a break, continue or return in the body has to pop the handler
  Unwind := Default(TUnwindInfo);
  Unwind.Kind      := ukExcept;
  Unwind.FirstVar  := ctx.TempHighWater();
  Unwind.WithDepth := ctx.WithStack.Size;
  ctx.UnwindStack.Add(Unwind);
  try
    TryBody.Compile(NullVar, Flags);
  finally
    ctx.UnwindStack.Pop();
  end;
  Self.Emit(GetInstr(icDecTry), TryBody.FDocPos);
  EndOfTryBlockJump := Self.Emit(GetInstr(icRELJMP, [NullVar]), FDocPos);
  ctx.PatchArg(HandlerLogicStart, ia1, ctx.CodeSize());

  ExceptionBase := ctx.GetType('Exception');
  if ExceptionBase = nil then
    ctx.RaiseException('No exception handlers are implemented, declare `type Exception = class`');

  ErrorIdent := XTree_Identifier.Create('!E', FContext, FDocPos);
  ctx.RegVar('!E', ExceptionBase, FDocPos);

  ExceptionTempVar := ErrorIdent.Compile(NullResVar, Flags);
  Self.Emit(GetInstr(icGET_EXCEPTION, [ExceptionTempVar]), FDocPos);
  if not (cfNoCollect in Flags) then
    ctx.EmitRaisedTempCleanup(Unwind.FirstVar);

  SetLength(Conditions, Max(1, Length(Self.Handlers)));
  SetLength(Bodys,      Max(1, Length(Self.Handlers)));

  for i := 0 to High(Handlers) do
  begin
    if Handlers[i].ExceptionType = nil then
      ctx.RaiseException('Exception handler has no exception type', Handlers[i].Body.FDocPos);
    if Handlers[i].ExceptionType.BaseType = xtUnknown then
      Handlers[i].ExceptionType := ctx.GetType(Handlers[i].ExceptionType.Name, Handlers[i].Body.FDocPos);

    Conditions[i] := XTree_TypeIs.Create(
      ErrorIdent,
      XTree_Identifier.Create(Handlers[i].ExceptionType.Name, ctx, Handlers[i].Body.FDocPos),
      ctx, Handlers[i].Body.FDocPos
    );

    ThenNode := XTree_ExprList.Create(ctx, FDocPos);
    ThenNode.List += XTree_VarDecl.Create(
      Handlers[i].VarName,
      XTree_DynCast.Create(
        ErrorIdent,
        XTree_Identifier.Create(Handlers[i].ExceptionType.Name, ctx, Handlers[i].Body.FDocPos),
        ctx, Handlers[i].Body.FDocPos
      ),
      Handlers[i].ExceptionType,
      False,
      ctx, Handlers[i].Body.FDocPos
    );

    if Handlers[i].Body is XTree_ExprList then
    begin
      for j := 0 to High(XTree_ExprList(Handlers[i].Body).List) do
        ThenNode.List += XTree_ExprList(Handlers[i].Body).List[j];
    end
    else if Handlers[i].Body <> nil then
      ThenNode.List += Handlers[i].Body;

    Bodys[i] := ThenNode;
  end;

  if Length(Handlers) = 0 then
  begin
    Conditions[0] := XTree_Bool.Create('false', ctx, FDocPos);
    Bodys[0]      := nil;
  end;

  // Use a local - never mutate Self.ElseBody.
  // Self.ElseBody = nil means "re-raise by default"; build the node locally
  // so repeated compilation (generics, etc.) always sees the original nil.
  if Self.ElseBody <> nil then
    EffectiveElseBody := Self.ElseBody
  else
    EffectiveElseBody := XTree_ExprList.Create([
      XTree_Raise.Create(XTree_VarStub.Create(ExceptionTempVar, ctx, FDocPos), ctx, FDocPos)
    ], ctx, FDocPos);

  HandlerChainAST := XTree_If.Create(
    Conditions,
    Bodys,
    EffectiveElseBody as XTree_ExprList,
    ctx,
    FDocPos
  );

  // a bare `raise` in a handler (or the default else) re-raises this one
  ctx.HandlerExceptionVars.Add(ExceptionTempVar);
  Unwind.Kind         := ukHandler;
  Unwind.ExceptionVar := ExceptionTempVar;
  ctx.UnwindStack.Add(Unwind);
  try
    HandlerChainAST.Compile(NullResVar, Flags);
  finally
    ctx.UnwindStack.Pop();
    ctx.HandlerExceptionVars.Pop();
    HandlerChainAST.Free;

    // Free the locally-created else body if we built it ourselves
    if Self.ElseBody = nil then
      EffectiveElseBody.Free;
  end;

  ctx.PatchJump(EndOfTryBlockJump);
  Self.Emit(GetInstr(icUNSET_EXCEPTION), FDocPos);

  Result := NullResVar;
end;

function XTree_Try.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i: Int32;
begin
  TryBody.DelayedCompile(Dest, Flags);
  for i := 0 to High(Handlers) do
    Handlers[i].Body.DelayedCompile(Dest, Flags);
  if ElseBody <> nil then
    ElseBody.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;


// ============================================================================
// TRY-FINALLY
//    try <body> finally <cleanup>
//
// FinallyBody must execute on *both* the normal and the exceptional path.
//   Emit the body inside a try region, then:
//   Normal path  : icDecTry -> FinallyBody -> jump past handler
//   Exception path: icGET_EXCEPTION -> FinallyBody (copy) -> icRAISE (re-raise)
//
constructor XTree_TryFinally.Create(ATryBody: XTree_ExprList;
    AFinallyBody: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.TryBody     := ATryBody;
  Self.FinallyBody := AFinallyBody;
end;

function XTree_TryFinally.ToString(offset: string): string;
begin
  Result := offset + _AQUA_ + 'TryFinally' + _WHITE_ + '(' + LineEnding;
  if TryBody <> nil then
    Result += TryBody.ToString(offset + '  ') + ', ' + LineEnding;
  if FinallyBody <> nil then
    Result += FinallyBody.ToString(offset + '  ') + LineEnding;
  Result += offset + ')';
end;

function XTree_TryFinally.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  HandlerStart, NormalPathJump: PtrInt;
  ExceptionBase: XType;
  ExVar:         TXprVar;
  ErrorIdent:    XTree_Identifier;
  FinallyExceptionPath: XTree_ExprList;
  uniqueSuffix, varName: string;
  Unwind: TUnwindInfo;
begin
  if TryBody = nil then
    ctx.RaiseException(eSyntaxError, 'try-finally: body cannot be empty', FDocPos);
  if FinallyBody = nil then
    ctx.RaiseException(eSyntaxError, 'try-finally: finally clause cannot be empty', FDocPos);

  // ------------------------------------------------------------------
  // Set up exception handler; handler address is patched below.
  // ------------------------------------------------------------------
  // The second operand marks the handler as a finally: Halt runs it on its way out
  HandlerStart := Self.Emit(GetInstr(icIncTry, [NullVar, Immediate(1)]), FDocPos);

  // Compile the guaranteed body.
  Unwind.Kind := ukFinally;
  Unwind.FinallyBody := FinallyBody;
  Unwind.FirstVar := ctx.TempHighWater();
  Unwind.WithDepth := ctx.WithStack.Size;
  ctx.UnwindStack.Add(Unwind);
  try
    TryBody.Compile(NullVar, Flags);
  finally
    ctx.UnwindStack.Pop();
  end;

  // Normal exit: pop the handler guard.
  Self.Emit(GetInstr(icDecTry), TryBody.FDocPos);

  // Jump past the exception path; will be patched to the normal-path finally.
  NormalPathJump := Self.Emit(GetInstr(icRELJMP, [NullVar]), FDocPos);

  // ------------------------------------------------------------------
  // Exception path
  // ------------------------------------------------------------------
  ctx.PatchArg(HandlerStart, ia1, ctx.CodeSize());
  //Self.Emit(GetInstr(icDecTry), FDocPos);

  ExceptionBase := ctx.GetType('Exception');
  if ExceptionBase = nil then
    ctx.RaiseException(
      'try-finally requires an Exception base type; declare `type Exception = class`',
      FDocPos);

  // Use a unique name so nested try-finally blocks don't collide.
  uniqueSuffix := '_' + IntToStr(ctx.CodeTotal());
  varName := '!EFin' + uniqueSuffix;

  ErrorIdent := XTree_Identifier.Create(varName, FContext, FDocPos);
  ctx.RegVar(varName, ExceptionBase, FDocPos);
  ExVar := ErrorIdent.Compile(NullResVar, Flags);
  Self.Emit(GetInstr(icGET_EXCEPTION, [ExVar]), FDocPos);

  // Run a copy of FinallyBody on the exception path so we don't double-declare
  // any locals that the normal path already declared.
  FinallyExceptionPath := FinallyBody.Copy() as XTree_ExprList;
  Unwind.Kind         := ukHandler;
  Unwind.ExceptionVar := ExVar;
  ctx.UnwindStack.Add(Unwind);
  try
    FinallyExceptionPath.Compile(NullVar, Flags);
  finally
    ctx.UnwindStack.Pop();
    FinallyExceptionPath.Free;
  end;

  // Re-raise so the exception continues propagating up the call stack.
  // (RAISE takes a reference with it, and the variable keeps its own)
  Self.Emit(GetInstr(icINCLOCK, [ExVar]), FDocPos);
  Self.Emit(GetInstr(icRAISE, [ExVar]), FDocPos);

  // ------------------------------------------------------------------
  // Normal path finally
  // ------------------------------------------------------------------
  ctx.PatchJump(NormalPathJump);
  FinallyBody.Compile(NullVar, Flags);

  Result := NullResVar;
end;

function XTree_TryFinally.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}
  if TryBody     <> nil then TryBody.DelayedCompile(Dest, Flags);
  if FinallyBody <> nil then FinallyBody.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_TryFinally.Copy(): XTree_Node;
var N: XTree_TryFinally;
begin
  N := XTree_TryFinally.Create(
    TryBody.Copy()     as XTree_ExprList,
    FinallyBody.Copy() as XTree_ExprList,
    FContext, FDocPos
  );
  N.FSettings := Self.FSettings;
  Result := N;
end;
//    for (pre_expr; condition; post_expr) do <stmts> end
//    for (pre_expr; condition; post_expr) <stmt>
//
// PS: Expressions and statements can be empty - for example to achieve inf loop
(*
  Creates a FOR loop node, supporting C-style for loops.
  AEntryStmt: Optional initial statement executed once before the loop begins.
  ACondition: Optional condition expression; loop continues as long as true.
  ALoopStmt: Optional statement executed after each iteration of the loop body.
  ABody: The statement list to be executed in each loop iteration.
*)
constructor XTree_For.Create(AEntryStmt, ACondition, ALoopStmt: XTree_Node; ABody: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  Inherited Create(ACTX, DocPos);

  Self.EntryStmt := AEntryStmt;
  Self.Condition := ACondition;
  Self.LoopStmt  := ALoopStmt;
  Self.Body      := ABody;
end;

(*
  Returns a string representation of the FOR loop for debugging or logging.
*)
function XTree_For.ToString(Offset:string=''): string;
begin
  Result := Offset + _AQUA_+'For'+_WHITE_+'(' + LineEnding;
  if Self.EntryStmt <> nil then
    Result += Self.EntryStmt.ToString(Offset + '  ') + ', ' + LineEnding;
  if Self.Condition <> nil then
    Result += Self.Condition.ToString(Offset + '  ') + ', ' + LineEnding;
  if Self.LoopStmt <> nil then
    Result += Self.LoopStmt.ToString(Offset + '  ') + ', ' + LineEnding;
  if Self.Body <> nil then
    Result += Self.Body.ToString(Offset + '  ') + LineEnding;
  Result += Offset + ')';
end;

(*
  Compiles the FOR loop.
  Generates intermediate code for the entry statement, condition check,
  body execution, loop statement execution, and the jump back to the condition.
*)
function XTree_For.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  loopStart, loopEnd, continueTarget: PtrInt;
  boolVar: TXprVar;
  hwm, i: Int32;
begin
  if Self.Body = nil then
    ctx.RaiseException(eSyntaxError, 'For loop body cannot be empty', FDocPos);

  Self.ProcessAnnotations();
  Self.PushCompilerSetting();

  // Mark the start of the patching scope for this loop.
  ctx.PreparePatch();

  // Compile the initializer statement, if it exists.
  if EntryStmt <> nil then
    EntryStmt.Compile(NullVar, Flags);

  // Mark the top of the loop for the final jump and condition check.
  loopStart := ctx.CodeSize();
  loopEnd := 0; // Initialize to 0, indicating no jump yet.

  // Compile the condition, if it exists.
  if Condition <> nil then
  begin
    hwm := ctx.TempHighWater();
    Condition := AsValue(Condition);
    boolVar := Condition.Compile(NullResVar, Flags);
    if boolVar = NullResVar then
      ctx.RaiseException('For loop condition failed to compile', Condition.FDocPos);
    if not (boolVar.VarType.BaseType = xtBool) then
      ctx.RaiseExceptionFmt('For loop condition must be a boolean, got `%s`', [boolVar.VarType.ToString], Condition.FDocPos);

    boolVar := boolVar.IfRefDeref(ctx);
    if not (cfNoCollect in Flags) then ctx.EmitAbandonedTempCleanup(hwm); // every pass makes its own

    // Emit the jump that will exit the loop.
    loopEnd := Self.Emit(GetInstr(icJZ, [boolVar, NullVar]), Condition.FDocPos);
  end;

  // Compile the loop body.
  ctx.PushLoopScope();
  Body.Compile(NullVar, Flags - [cfFunctionBody]);
  ctx.PopLoopScope();

  // Mark the position of the increment statement. This is the 'continue' target.
  continueTarget := ctx.CodeSize();
  if EntryStmt is XTree_VarDecl then
    for i := 0 to XTree_VarDecl(EntryStmt).Variables.High do
      RenewBox(Self, XTree_VarDecl(EntryStmt).Variables.Data[i].Name, Flags);
  if LoopStmt <> nil then
    CompileBranch(LoopStmt, Flags);

  // Emit the jump that brings execution back to the top of the loop.
  Self.Emit(GetInstr(icRELJMP, [ctx.RelAddr(loopStart)]), FDocPos);

  // If there was a condition, patch its exit jump.
  if loopEnd <> 0 then
    ctx.PatchJump(loopEnd);

  // Run the patcher for all placeholders generated within our scope.
  // - 'continue' jumps to the increment statement.
  // - 'break' jumps to the instruction immediately after the loop.
  ctx.RunPatch(icJCONT, continueTarget);
  ctx.RunPatch(icJBREAK, ctx.CodeSize());

  // Clean up the patching scope.
  ctx.PopPatch();
  Self.PopCompilerSetting();

  Result := NullResVar;
end;


(*
  Performs delayed compilation for the entry statement, condition, body, and loop statement
  of the FOR loop.
*)
function XTree_For.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}

  if EntryStmt <> nil then Self.EntryStmt.DelayedCompile(Dest, Flags);
  if Condition <> nil then Self.Condition.DelayedCompile(Dest, Flags);

  Self.Body.DelayedCompile(Dest, Flags);

  if LoopStmt <> nil then Self.LoopStmt.DelayedCompile(Dest, Flags);

  Result := NullResVar;
end;



// ============================================================================
// FOR-ITEM-IN-ARRAY loop
//
constructor XTree_ForIn.Create(AItemVar: XTree_Node; ACollection: XTree_Node; ADeclareIdent: Byte; ABody: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  Self.FContext := ACTX;
  Self.FDocPos  := DocPos;
  Self.ItemVar := AItemVar;
  Self.Collection := ACollection;
  Self.DeclareIdent:=ADeclareIdent;
  Self.Body := ABody;
end;

function XTree_ForIn.ToString(offset: string): string;
begin
  Result := offset + _AQUA_+'ForIn'+_WHITE_+'(' + LineEnding;
  Result += Self.ItemVar.ToString(offset+'  ') + ' in ' + Self.Collection.ToString('') + ',' + LineEnding;
  Result += Self.Body.ToString(Offset+'  ') + LineEnding;
  Result += offset + ')';
end;

function XTree_ForIn.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  // A for-in loop itself has no delayed logic, but its children might.
  Self.Collection.DelayedCompile(Dest, Flags);
  Self.Body.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;


// ============================================================================
// FOR-TO / FOR-DOWNTO loop <Pascal-style counted range>
//    for i := lo to hi [by step] do <body> end
//    for i := lo downto hi [by step] do <body> end
//
// Desugared into an XTree_For C-style.
// The upper bound is cached in a compiler-generated, matching Pascal semantics.
constructor XTree_ForTo.Create(ALoopVar: XTree_Node; AStart, AEnd, AStep: XTree_Node;
    AIsDownTo, ADeclareIdent: Boolean; ABody: XTree_ExprList;
    ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.LoopVar      := ALoopVar;
  Self.StartExpr    := AStart;
  Self.EndExpr      := AEnd;
  Self.StepExpr     := AStep;
  Self.IsDownTo     := AIsDownTo;
  Self.DeclareIdent := ADeclareIdent;
  Self.Body         := ABody;
end;

function XTree_ForTo.ToString(offset: string): string;
const
  Direction: array[Boolean] of string = ('to', 'downto');
begin
  Result := offset + _AQUA_ + 'ForTo' + _WHITE_ + '(' + LineEnding;
  if LoopVar  <> nil then Result += LoopVar.ToString(offset + '  ')  + ' := ' + LineEnding;
  if StartExpr <> nil then Result += StartExpr.ToString(offset + '  ') + ' ' + Direction[IsDownTo] + ' ' + LineEnding;
  if EndExpr   <> nil then Result += EndExpr.ToString(offset + '  ')   + LineEnding;
  if StepExpr  <> nil then Result += ', step: ' + StepExpr.ToString(offset + '  ') + LineEnding;
  if Body      <> nil then Result += Body.ToString(offset + '  ')      + LineEnding;
  Result += offset + ')';
end;

function XTree_ForTo.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  uniqueSuffix, endVarName, loopVarName, goVarName: string;
  endVarDecl, goVarDecl: XTree_VarDecl;
  entryStmt:    XTree_Node;
  condition:    XTree_Node;
  increment:    XTree_Node;
  stepNode:     XTree_Node;
  forLoop:      XTree_For;
  cmpOp, stepOp: EOperator;
begin
  if LoopVar = nil then
    ctx.RaiseException(eSyntaxError, 'for-to: loop variable cannot be nil', FDocPos);
  if StartExpr = nil then
    ctx.RaiseException(eSyntaxError, 'for-to: start expression cannot be nil', FDocPos);
  if EndExpr = nil then
    ctx.RaiseException(eSyntaxError, 'for-to: end expression cannot be nil', FDocPos);
  if Body = nil then
    ctx.RaiseException(eSyntaxError, 'for-to: body cannot be empty', FDocPos);
  if not (LoopVar is XTree_Identifier) then
    ctx.RaiseException(eSyntaxError, 'for-to: loop variable must be an identifier', LoopVar.FDocPos);

  Self.ProcessAnnotations();
  Self.PushCompilerSetting();

  uniqueSuffix := '_' + IntToStr(ctx.CodeTotal());
  loopVarName  := XTree_Identifier(LoopVar).Name;
  endVarName   := '!forto_end' + uniqueSuffix;

  // Cache the upper bound once: var !forto_end_N := EndExpr
  endVarDecl := XTree_VarDecl.Create(endVarName, EndExpr, nil, False, ctx, FDocPos);

  // Entry: declare or assign the counter
  if DeclareIdent then
    entryStmt := XTree_VarDecl.Create(loopVarName, StartExpr, nil, False, ctx, FDocPos)
  else
    entryStmt := XTree_Assign.Create(op_Asgn, LoopVar, StartExpr, ctx, FDocPos);

  // Condition: i <= end  (to)  or  i >= end  (downto)
  if IsDownTo then cmpOp := op_GTE else cmpOp := op_LTE;
  condition := XTree_BinaryOp.Create(cmpOp,
    XTree_Identifier.Create(loopVarName, ctx, FDocPos),
    XTree_Identifier.Create(endVarName,  ctx, FDocPos),
    ctx, FDocPos);

  // Step: explicit or implicit ±1
  if StepExpr <> nil then
    stepNode := StepExpr
  else
    stepNode := XTree_Int.Create('1', ctx, FDocPos);

  if IsDownTo then stepOp := op_sub else stepOp := op_add;

  // Increment: i := i +/- step
  increment := XTree_Assign.Create(op_Asgn,
    XTree_Identifier.Create(loopVarName, ctx, FDocPos),
    XTree_BinaryOp.Create(stepOp,
      XTree_Identifier.Create(loopVarName, ctx, FDocPos),
      stepNode,
      ctx, FDocPos),
    ctx, FDocPos);

  // Without a step the counter never steps past the end: `i <> end` decides
  // whether there is another round before it moves. for b := 255 downto 0
  // with b a Byte (or an enum down to its first member) has no value below
  // the end to stop at, and `i >= end` held for ever.
  goVarDecl := nil;
  if StepExpr = nil then
  begin
    goVarName := '!forto_go' + uniqueSuffix;
    goVarDecl := XTree_VarDecl.Create(goVarName, XTree_Bool.Create('True', ctx, FDocPos), nil, False, ctx, FDocPos);
    condition := XTree_BinaryOp.Create(op_AND,
      XTree_Identifier.Create(goVarName, ctx, FDocPos), condition, ctx, FDocPos);
    increment := XTree_ExprList.Create([
      XTree_Assign.Create(op_Asgn,
        XTree_Identifier.Create(goVarName, ctx, FDocPos),
        XTree_BinaryOp.Create(op_NEQ,
          XTree_Identifier.Create(loopVarName, ctx, FDocPos),
          XTree_Identifier.Create(endVarName,  ctx, FDocPos), ctx, FDocPos),
        ctx, FDocPos),
      XTree_If.Create([XTree_Identifier.Create(goVarName, ctx, FDocPos)], [increment], nil, ctx, FDocPos)
    ], ctx, FDocPos);
  end;

  forLoop := XTree_For.Create(entryStmt, condition, increment, Body, ctx, FDocPos);
  try
    endVarDecl.Compile(NullResVar, Flags);
    if goVarDecl <> nil then goVarDecl.Compile(NullResVar, Flags);
    forLoop.Compile(NullResVar, Flags);
  finally
    endVarDecl.Free;
    if goVarDecl <> nil then goVarDecl.Free;
    forLoop.Free;
  end;

  Result := NullResVar;
  Self.PopCompilerSetting();
end;

function XTree_ForTo.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}
  if StartExpr <> nil then StartExpr.DelayedCompile(Dest, Flags);
  if EndExpr   <> nil then EndExpr.DelayedCompile(Dest, Flags);
  if StepExpr  <> nil then StepExpr.DelayedCompile(Dest, Flags);
  if Body      <> nil then Body.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_ForTo.Copy(): XTree_Node;
var N: XTree_ForTo;
var nzStep: XTree_Node;
begin
  nzStep := nil;
  if StepExpr <> nil then nzStep := StepExpr.Copy();
  N := XTree_ForTo.Create(
    LoopVar.Copy(),
    StartExpr.Copy(),
    EndExpr.Copy(),
    nzStep,
    IsDownTo, DeclareIdent,
    Body.Copy() as XTree_ExprList,
    FContext, FDocPos);
  N.FSettings := Self.FSettings;
  Result := N;
end;

(*
  It doesn't emit bytecode directly.
  Instead, it builds an equivalent C-style XTree_For node and then compiles that.
  This is the "desugaring" process.
*)
function XTree_ForIn.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  // Nodes for the generated C-style for loop
  colVarDecl, highVarDecl, indexVarDecl: XTree_VarDecl;
  forLoopCondition, forLoopIncrement: XTree_Node;
  forLoop: XTree_For;
  itemAssignment: XTree_Node;
  newBody: XTree_ExprList;

  // Names for compiler-generated internal variables
  colVarName, highVarName, indexVarName: string;

  // Type information
  collectionType: XType;
  itemType: XType;
  refItemVar: TXprVar;
  _ptrIdx, i: Int32;
  uniqueSuffix: string;
  members: XNodeArray;
  enumFunc: TXprVar;
  enumType: XType;
  enumerated: XTree_Invoke; // !col := x.GetEnumerator()
  lo, hi: Int64;

  function CallOf(Target: XTree_Node; const Name: string): XTree_Invoke;
  begin
    Result := XTree_Invoke.Create(XTree_Identifier.Create(Name, ctx, FDocPos), [], ctx, FDocPos);
    Result.SelfExpr  := Target;
    Result.FSettings := Self.FSettings;
  end;

  function ItemExpr(): XTree_Node;
  begin
    Result := XTree_Identifier.Create(colVarName, ctx, Self.Collection.FDocPos);
    if enumerated <> nil then
      Result := XTree_Field.Create(Result, XTree_Identifier.Create('Current', ctx, FDocPos), ctx, FDocPos)
    else
      Result := XTree_Index.Create(Result, XTree_Identifier.Create(indexVarName, ctx, FDocPos), ctx, FDocPos);
    Result.FSettings := Self.FSettings;
  end;

begin
  Self.ProcessAnnotations();
  Self.PushCompilerSetting();

  // --- Type Checking --------
  // for e in TEnum: the members, in the order they are declared.
  // for b in Boolean, for i in T with T = 1..9: the values, in order
  collectionType := nil;
  if (Self.Collection is XTree_Identifier) and
     (ctx.TryGetVar(XTree_Identifier(Self.Collection).Name).VarType = nil) then
    collectionType := ctx.GetType(XTree_Identifier(Self.Collection).Name);
  if (collectionType <> nil) and (collectionType.BaseType in XprOrdinalTypes + [xtBool]) and
     OrdinalBounds(collectionType, lo, hi) and (hi - lo in [0..255]) then
  begin
    members := nil;
    if collectionType is XType_Enum then
    begin
      for i := 0 to High(XType_Enum(collectionType).MemberValues) do
        if (XType_Enum(collectionType).MemberValues[i] >= lo) and (XType_Enum(collectionType).MemberValues[i] <= hi) then
          members += [XTree_Int.Create(IntToStr(XType_Enum(collectionType).MemberValues[i]), ctx, FDocPos)];
    end else
      for i := lo to hi do
        members += [XTree_Int.Create(IntToStr(i), ctx, FDocPos)];
    for i := 0 to High(members) do
      members[i] := XTree_Invoke.Create(Self.Collection.Copy(), [members[i]], ctx, FDocPos);
    Self.Collection := XTree_InitializerList.Create(members, ctx, Self.Collection.FDocPos);
  end;
  Self.Collection := AsValue(Self.Collection);
  collectionType := Self.Collection.ResType();

  // a set is walked through its elements in order: s.ToArray()
  if collectionType is XType_Set then
  begin
    itemAssignment := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'ToArray', ctx, FDocPos), [], ctx, Self.Collection.FDocPos);
    XTree_Invoke(itemAssignment).SelfExpr := Self.Collection;
    Self.Collection := itemAssignment;
    collectionType := Self.Collection.ResType();
  end;

  // a static array is walked as `array of T`, in place
  if collectionType is XType_StaticArray then
  begin
    Self.Collection := XTree_StaticView.Create(Self.Collection, ctx, Self.Collection.FDocPos);
    collectionType := Self.Collection.ResType();
  end;

  // for x in obj: what its GetEnumerator returns has MoveNext and Current
  enumerated := nil;
  if (collectionType is XType_Class) or ((collectionType is XType_Record) and not (collectionType is XType_Set)) then
  begin
    enumerated := CallOf(Self.Collection, 'GetEnumerator');
    if not enumerated.ResolveMethod(enumFunc, enumType) then enumerated := nil;
  end;

  if (enumerated = nil) and not((collectionType is XType_Array) or (collectionType is XType_Class)) then // Also covers XType_String
    ctx.RaiseExceptionFmt('Cannot iterate over non-array type `%s` in a for-in loop.',
      [collectionType.ToString()], Self.Collection.FDocPos);

  // resolve the vartype of the item
  if enumerated <> nil then
    itemType := nil
  else if collectionType is XType_Array then
    itemType := (collectionType as XType_Array).ItemType
  else if collectionType is XType_Class then
  begin
    // classes can be resolved through a simple index-restype test
    // should error if it doesn't act as an iterable
    with XTree_Index.Create(Self.Collection, XTree_Int.Create('0', ctx, FDocPos), ctx, FDocPos) do
    try
      itemType := ResType();
      if (itemType = nil) or (ItemType.BaseType = xtUnknown) then
        ctx.RaiseExceptionFmt('Class %s has no read property, define __index__(ordinal):type',
          [collectionType.ToString()], collection.FDocPos);
    finally
      Free();
    end;
  end;

  uniqueSuffix := '_' + IntToStr(ctx.CodeTotal());
  colVarName   := '!col' + uniqueSuffix;
  highVarName  := '!h'   + uniqueSuffix;
  indexVarName := '!i'   + uniqueSuffix;

  ctx.PushNameScope();
  try
    if enumerated <> nil then
    begin
      Self.Collection := enumerated;
      colVarDecl := XTree_VarDecl.Create(colVarName, enumerated, nil, False, ctx, FDocPos);
      colVarDecl.Compile(NullResVar, Flags);
      colVarDecl.Free;
      itemType := ItemExpr().ResType();
      if itemType = nil then
        ctx.RaiseExceptionFmt('`%s` is no enumerator: it has no Current', [enumerated.ResType().ToString()], Self.Collection.FDocPos);
      forLoopCondition := CallOf(XTree_Identifier.Create(colVarName, ctx, Self.Collection.FDocPos), 'MoveNext');
      forLoopIncrement := nil;
      indexVarDecl     := nil;
    end else
    begin

    // Evaluate collection expression ONCE into !col_N
    colVarDecl := XTree_VarDecl.Create(colVarName, Self.Collection, nil, False, ctx, FDocPos);

    // --- Build the AST for: `var !high := !col.High()` ---
    highVarDecl := XTree_VarDecl.Create(
      highVarName,
      XTree_Invoke.Create(
        XTree_Identifier.Create(HighOf(collectionType), ctx, Self.Collection.FDocPos),
        [], ctx, Self.Collection.FDocPos
      ),
      nil, False, ctx, FDocPos
    );
    XTree_Invoke(highVarDecl.Expr).SelfExpr := XTree_Identifier.Create(colVarName, ctx, Self.Collection.FDocPos);
    // (!i counts from 0, also where s[i] of the source counts from 1)
    highVarDecl.Expr.FSettings.OneBasedStrings := False;

    // Entry: `var !i := 0`
    indexVarDecl := XTree_VarDecl.Create(
      indexVarName,
      XTree_Int.Create('0', ctx, FDocPos),
      nil, False, ctx, FDocPos
    );

    // Condition: `!i <= !h`
    forLoopCondition := XTree_BinaryOp.Create(
      op_LTE,
      XTree_Identifier.Create(indexVarName, ctx, FDocPos),
      XTree_Identifier.Create(highVarName, ctx, FDocPos),
      ctx, FDocPos
    );

    // Increment: `!i += 1`
    forLoopIncrement := XTree_Assign.Create(op_Asgn,
      XTree_Identifier.Create(indexVarName, ctx, FDocPos),
      XTree_BinaryOp.Create(
        op_add,
        XTree_Identifier.Create(indexVarName, ctx, FDocPos),
        XTree_Int.Create('1', ctx, FDocPos),
        ctx, Self.Collection.FDocPos
      ),
      ctx, FDocPos
    );

    end;

    // `var expr := !col[!i]`
    if DeclareIdent = 1 then
    begin
      if Self.ItemVar is XTree_Identifier then
      begin
        itemAssignment := XTree_VarDecl.Create(
          XTree_Identifier(Self.ItemVar).Name,
          ItemExpr(),
          itemType,
          False, ctx, Self.ItemVar.FDocPos
        );
      end else if Self.ItemVar is XTree_Destructure then
      begin
        itemAssignment := XTree_DestructureDecl.Create(
          XTree_Destructure(Self.ItemVar),
          ItemExpr(),
          ctx, Self.ItemVar.FDocPos
        );
      end else
        ctx.RaiseException('Illegal var declaration in for loop', FDocPos);
    end else
    // `ref ident := !col[!i]`
    if DeclareIdent = 2 then
    begin
      if not(Self.ItemVar is XTree_Identifier) then
        ctx.RaiseException('Reference variable in for-in-loop must be an identifier', Self.ItemVar.FDocPos);

      refItemVar := ctx.RegVar(XTree_Identifier(Self.ItemVar).Name, ctx.GetType(xtPointer), FDocPos, _ptrIdx);
      itemAssignment := XTree_Assign.Create(op_Asgn,
        XTree_VarStub.Create(refItemVar, ctx, FDocPos),
        XTree_UnaryOp.Create(op_Addr,
          ItemExpr(),
          ctx, FDocPos
        ),
        ctx, FDocPos
      );

      // all future uses are reference uses
      ctx.Variables.Data[_ptrIdx].Reference := True;
      ctx.Variables.Data[_ptrIdx].VarType   := ItemType;
    end else
    begin
      itemAssignment := XTree_Assign.Create(op_asgn,
        Self.ItemVar,
        ItemExpr(),
        ctx, Self.ItemVar.FDocPos
      );
    end;

    // Create the new body, starting with our assignment, then adding the user's code.
    newBody := XTree_ExprList.Create(ctx, FDocPos);

    SetLength(newBody.List, Length(Self.Body.List)+1);
    for i := 0 to High(Self.Body.List) do newBody.List[i + 1] := Self.Body.List[i];

    newBody.List[0] := itemAssignment;

    forLoop := XTree_For.Create(
      indexVarDecl,
      forLoopCondition,
      forLoopIncrement,
      newBody,
      ctx, FDocPos
    );

    try
      if enumerated = nil then
      begin
        colVarDecl.Compile(NullResVar, Flags);
        highVarDecl.Compile(NullResVar, Flags);
      end;
      forLoop.Compile(NullResVar, Flags);
      // the enumerator holds on to what it walks: done with it
      if (enumerated <> nil) and (enumerated.ResType() is XType_Class) then
        with XTree_Assign.Create(op_Asgn, XTree_Identifier.Create(colVarName, ctx, FDocPos),
                                 XTree_Pointer.Create('nil', ctx, FDocPos), ctx, FDocPos) do
        try
          FSettings := ctx.CurrentSetting(Self.FSettings);
          Compile(NullResVar, Flags);
        finally
          Free();
        end;
    finally
      if enumerated = nil then
      begin
        colVarDecl.Free;
        highVarDecl.Free;
      end;
      forLoop.Free;
    end;
  finally
    ctx.PopNameScope();
  end;

  Result := NullResVar;
  Self.PopCompilerSetting();
end;


// ============================================================================
// REPEAT-UNTIL loop
//
constructor XTree_Repeat.Create(ACond: XTree_Node; ABody: XTree_ExprList; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Condition := ACond;
  Self.Body      := ABody;
end;

function XTree_Repeat.ToString(offset: string): string;
begin
  Result := Offset + _AQUA_+'Repeat'+_WHITE_+'(' + LineEnding;
  if Self.Body <> nil then
    Result += Self.Body.ToString(Offset + '  ') + ', ' + LineEnding;
  if Self.Condition <> nil then
    Result += Self.Condition.ToString(Offset + '  ') + LineEnding;
  Result += Offset + ')';
end;

function XTree_Repeat.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  loopStart, continueTarget: PtrInt;
  boolVar: TXprVar;
  hwm: Int32;
begin
  if Self.Condition = nil then
    ctx.RaiseException(eSyntaxError, 'Repeat..Until loop condition cannot be empty', FDocPos);
  if Self.Body = nil then
    ctx.RaiseException(eSyntaxError, 'Repeat..Until loop body cannot be empty', FDocPos);

  // Mark the start of the patching scope for this loop.
  ctx.PreparePatch();

  // Mark the top of the loop. This is where we will jump back to.
  loopStart := ctx.CodeSize();

  // Compile the loop body.
  ctx.PushLoopScope();
  Body.Compile(NullVar, Flags - [cfFunctionBody]);
  ctx.PopLoopScope();

  // The 'continue' target is the address of the condition check.
  continueTarget := ctx.CodeSize();
  hwm := ctx.TempHighWater();
  Condition := AsValue(Condition);
  boolVar := Condition.Compile(NullResVar, Flags);
  if boolVar = NullResVar then
    ctx.RaiseException('Repeat..Until condition failed to compile', Condition.FDocPos);
  if not (boolVar.VarType.BaseType = xtBool) then
    ctx.RaiseExceptionFmt('Repeat..Until condition must be a boolean, got `%s`', [boolVar.VarType.ToString], Condition.FDocPos);

  boolVar := boolVar.IfRefDeref(ctx);
  if not (cfNoCollect in Flags) then ctx.EmitAbandonedTempCleanup(hwm); // every pass makes its own

  // Emit the conditional jump. The loop continues if the condition is FALSE (zero).
  Self.Emit(GetInstr(icJZ, [boolVar, ctx.RelAddr(loopStart)]), Condition.FDocPos);

  // Now that the entire loop is emitted, run the patcher.
  ctx.RunPatch(icJCONT, continueTarget);
  ctx.RunPatch(icJBREAK, ctx.CodeSize());

  // Clean up the patching scope.
  ctx.PopPatch();

  Result := NullResVar;
end;

function XTree_Repeat.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}
  if Self.Body <> nil then
    Self.Body.DelayedCompile(Dest, Flags);
  if Self.Condition <> nil then
    Self.Condition.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;


// ============================================================================
// WITH statement <Pascal/Delphi scope-injecting form>
//    with subject [, subject2 ...] do <body> end
//
// A stack lives in CTX of existing "with"-subjects.
constructor XTree_With.Create(ASubjects: XNodeArray; ABody: XTree_ExprList;
    ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Subjects := ASubjects;
  Self.Body     := ABody;
end;

function XTree_With.ToString(offset: string): string;
var i: Int32;
begin
  Result := offset + _AQUA_ + 'With' + _WHITE_ + '(' + LineEnding;
  for i := 0 to High(Subjects) do
    if Subjects[i] <> nil then
      Result += Subjects[i].ToString(offset + '  ') + ', ' + LineEnding;
  if Body <> nil then
    Result += Body.ToString(offset + '  ') + LineEnding;
  Result += offset + ')';
end;

function XTree_With.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i, hwm: Int32;
  WithRec: TWithRecord;
  SubjVar: TXprVar;
  Cast: XTree_TypeCast;
  Held: array of TXprVar;

  // `with o do o := nil`: the object is there until the end. A variable of its
  // own refers to it, which an exception releases too.
  function Hold(Subject: TXprVar): TXprVar;
  begin
    if (not (Subject.VarType is XType_Class)) or (Subject.IsTemporary and not Subject.Reference) or
       Self.ImplicitSelf or (cfNoCollect in Flags) or
       // Pascal's `with o do Free` frees what o refers to
       ctx.CurrentSetting(Self.FSettings).PascalInts then Exit(Subject);
    Result := ctx.RegVar('%with' + IntToStr(ctx.Variables.Size), Subject.VarType, FDocPos);
    with XTree_Assign.Create(op_Asgn, XTree_VarStub.Create(Result, ctx, FDocPos),
                             XTree_VarStub.Create(Subject, ctx, FDocPos), ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Compile(NullResVar, []);
    finally
      Free();
    end;
    SetLength(Held, Length(Held) + 1);
    Held[High(Held)] := Result;
  end;

  // A record in a field, Obj.Rec, or bare in a method: the field itself, and
  // not what a property gives
  function RecordField(Node: XTree_Node): XTree_Node;
  var
    Owner: XType;
    Name: string;
  begin
    Result := nil;
    if (Node is XTree_Identifier) and not ctx.TryResolveWith(XTree_Identifier(Node).Name, Node.FDocPos, Node) then Exit;
    if not (Node is XTree_Field) or not (XTree_Field(Node).Right is XTree_Identifier) then Exit;
    Owner := XTree_Field(Node).Left.ResType();
    Name  := XTree_Identifier(XTree_Field(Node).Right).Name;
    if not (((Owner is XType_Class)  and (XType_Class(Owner).FieldOffset(Name) <> -1)) or
            ((Owner is XType_Record) and (XType_Record(Owner).FieldOffset(Name) <> -1) and
             ((XTree_Field(Node).Left is XTree_Identifier) or (XTree_Field(Node).Left is XTree_VarStub) or
              (XTree_Field(Node).Left is XTree_Index) or
              ((XTree_Field(Node).Left is XTree_UnaryOp) and (XTree_UnaryOp(XTree_Field(Node).Left).OP = op_DEREF)) or
              (RecordField(XTree_Field(Node).Left) <> nil)))) then Exit;
    if Node.ResType() is XType_Record then Result := Node;
  end;

begin
  Held := nil;
  if Body = nil then
    ctx.RaiseException(eSyntaxError, 'with: body cannot be empty', FDocPos);

  // Capture the Temp High-Water mark first, so that we can safely clean up the
  // `with` variables after the block
  hwm := ctx.TempHighWater();

  // rvaluate each subject expression and load it onto the contexts WithStack
  for i := 0 to High(Subjects) do
  begin
    if Subjects[i] <> nil then
    begin
      // with a[i] do / with p^ do: work on the element itself, not a copy
      SubjVar := NullResVar;
      if (Subjects[i] is XTree_Index) or
         ((Subjects[i] is XTree_UnaryOp) and (XTree_UnaryOp(Subjects[i]).OP = op_DEREF)) or
         ((Subjects[i] is XTree_TypeCast) and (Subjects[i].ResType() is XType_Record)) then
        SubjVar := Subjects[i].CompileLValue(NullResVar)
      // with TFoo(p^) do
      else if (Subjects[i] is XTree_Invoke) and (XTree_Invoke(Subjects[i]).SelfExpr = nil) and
              (Length(XTree_Invoke(Subjects[i]).Args) = 1) and
              (XTree_Invoke(Subjects[i]).Method is XTree_Identifier) and
              (XTree_Invoke(Subjects[i]).CastType() is XType_Record) then
      begin
        Cast := XTree_TypeCast.Create(XTree_Invoke(Subjects[i]).CastType(), XTree_Invoke(Subjects[i]).Args[0], ctx, Subjects[i].FDocPos);
        Cast.FSettings := Subjects[i].FSettings;
        SubjVar := Cast.CompileLValue(NullResVar);
      end
      else if RecordField(Subjects[i]) <> nil then
        SubjVar := RecordField(Subjects[i]).CompileLValue(NullResVar);
      if SubjVar = NullResVar then
        SubjVar := Subjects[i].Compile(NullResVar, Flags);
      WithRec.ObjVar := Hold(SubjVar);
      WithRec.Implicit := Self.ImplicitSelf;
      ctx.WithStack.Add(WithRec);
    end;
  end;

  try
    Body.Compile(NullVar, Flags);
  finally
    for i := 0 to High(Subjects) do
      if Subjects[i] <> nil then
        ctx.WithStack.Pop();
  end;

  for i := High(Held) downto 0 do
    ctx.EmitFinalizeVar(Held[i], True);

  // finalize references that scoped into the with statement
  if not (cfNoCollect in Flags) then
    ctx.EmitAbandonedTempCleanup(hwm);

  Result := NullResVar;
end;

function XTree_With.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i: Int32;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}
  for i := 0 to High(Subjects) do
    if Subjects[i] <> nil then
      Subjects[i].DelayedCompile(Dest, Flags);
  if Body <> nil then
    Body.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_With.Copy(): XTree_Node;
var N: XTree_With;
begin
  N := XTree_With.Create(CopyNodeArray(Subjects), Body.Copy() as XTree_ExprList,
                         FContext, FDocPos);
  N.FSettings := Self.FSettings;
  N.ImplicitSelf := Self.ImplicitSelf;
  Result := N;
end;


// ============================================================================
// LABEL <jump target>
//   label_name:
//
// Records the current code offset in the compiler context's label table so
// that XTree_Goto nodes can be back- or forward-patched.
//
// The list of statements that a label is in puts it in ctx.Labels.
//
constructor XTree_Label.Create(AName: string; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.LabelName := AName;
end;

function XTree_Label.ToString(offset: string): string;
begin
  Result := offset + _AQUA_ + 'Label' + _WHITE_ + '(' + _GREEN_ + LabelName + _WHITE_ + ':)';
end;

function XTree_Label.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i, k: Int32;
begin
  k := High(ctx.Labels);
  while (k >= 0) and ((ctx.Labels[k].Name <> XprCase(LabelName)) or (ctx.Labels[k].Address >= 0)) do Dec(k);
  if k < 0 then
    ctx.RaiseExceptionFmt('Label `%s` cannot stand here, or it is defined twice', [LabelName], FDocPos);

  ctx.Labels[k].Address := ctx.CodeSize();
  Inc(ctx.BasicBlockID);
  for i := 0 to High(ctx.Labels[k].Jumps) do
    ctx.PatchJump(ctx.Labels[k].Jumps[i], ctx.Labels[k].Address);
  // so that the jump has a statement to lead to, at the end of a routine too
  Self.Emit(GetInstr(icPASS), FDocPos);
  Result := NullResVar;
end;

function XTree_Label.Copy(): XTree_Node;
var N: XTree_Label;
begin
  N := XTree_Label.Create(LabelName, FContext, FDocPos);
  N.FSettings := Self.FSettings;
  Result := N;
end;


// ============================================================================
// GOTO <unconditional jump to a label>
//   goto label_name
//
// The label is in the same list of statements or in one around it, of the same
// routine, so the way there only leaves statements: their handlers, finally
// blocks and temporaries are dealt with as for a break. A jump to a label that
// comes later is patched there.
constructor XTree_Goto.Create(AName: string; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.LabelName := AName;
end;

function XTree_Goto.ToString(offset: string): string;
begin
  Result := offset + _AQUA_ + 'Goto' + _WHITE_ + '(' + _GREEN_ + LabelName + _WHITE_ + ')';
end;

function XTree_Goto.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i, k: Int32;
  Jump: PtrInt;
  Left: array of TUnwindInfo;
  Item: TUnwindInfo;
begin
  Result := NullResVar;
  k := High(ctx.Labels);
  while (k >= 0) and (ctx.Labels[k].Name <> XprCase(LabelName)) do Dec(k);
  if k >= 0 then
    for i := ctx.Labels[k].UnwindSize to ctx.UnwindStack.High do
      if ctx.UnwindStack.Data[i].Kind = ukFunction then begin k := -1; Break; end;
  if k < 0 then
    ctx.RaiseExceptionFmt('No label `%s` in this block of statements or in one around it', [LabelName], FDocPos);

  Left := nil;
  while ctx.UnwindStack.Size > ctx.Labels[k].UnwindSize do
  begin
    Item := ctx.UnwindStack.Pop();
    SetLength(Left, Length(Left) + 1);
    Left[High(Left)] := Item;
    case Item.Kind of
      ukExcept:
        Self.Emit(GetInstr(icDecTry), FDocPos);
      ukFinally:
        begin
          Self.Emit(GetInstr(icDecTry), FDocPos);
          ctx.CompileFinally(Item, Flags);
        end;
      ukHandler:
        if not (cfNoCollect in Flags) then ctx.EmitHandlerDone(Item.ExceptionVar);
    end;
  end;
  for i := High(Left) downto 0 do
    ctx.UnwindStack.Add(Left[i]);

  if not (cfNoCollect in Flags) then ctx.EmitTempCleanup(ctx.Labels[k].FirstVar);

  if ctx.Labels[k].Address >= 0 then
    Self.Emit(GetInstr(icRELJMP, [ctx.RelAddr(ctx.Labels[k].Address)]), FDocPos)
  else
  begin
    Jump := Self.Emit(GetInstr(icRELJMP, [NullVar]), FDocPos);
    SetLength(ctx.Labels[k].Jumps, Length(ctx.Labels[k].Jumps) + 1);
    ctx.Labels[k].Jumps[High(ctx.Labels[k].Jumps)] := Jump;
  end;
end;

function XTree_Goto.Copy(): XTree_Node;
var N: XTree_Goto;
begin
  N := XTree_Goto.Create(LabelName, FContext, FDocPos);
  N.FSettings := Self.FSettings;
  Result := N;
end;


// ============================================================================
// Operators

(*
  Creates a unary operation node.
  Operation: The unary operator (e.g., op_Add, op_Sub, op_Addr, op_DEREF).
  ALeft: The single operand for the unary operation.
*)
constructor XTree_UnaryOp.Create(Operation: EOperator; ALeft: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Left := ALeft;
  Self.OP   := Operation;
end;

(*
  Returns a string representation of the unary operation for debugging or logging.
  Note: The modification of OP for op_Sub should not happen in ToString.
*)
function XTree_UnaryOp.ToString(Offset:string=''): string;
begin
  Result := Offset + _LBLUE_+'UnaryOp'+_WHITE_+'(';
  REsult += _GREEN_+OperatorToStr(OP)+_WHITE_ +', ';
  if Self.Left <> nil then
    Result += Self.Left.ToString()
  else
    Result += '<nil>';
  Result += ')';
  // if OP = op_Sub then OP := op_USUB; // This line causes a side effect and should be removed or moved.
end;

(*
  Determines the resulting type of the unary operation.
  Handles pointer address-of, dereferencing, and unary plus/minus.
*)
function XTree_UnaryOp.ResType(): XType;
var
  leftType: XType;
  Wide: EExpressBaseType;
  k: Int32;

  // the name is that of no variable, only perhaps of methods
  function NoVariable(const Name: string): Boolean;
  var T: XType;
  begin
    T := ctx.TryGetVar(Name).VarType;
    Result := (T = nil) or ((T is XType_Method) and XType_Method(T).TypeMethod);
  end;

  // the name is only routines (no variable of the name hides them)
  function NamesRoutine(const Name: string): Boolean;
  var
    List: TXprVarList;
    i: Int32;
  begin
    List := ctx.GetVarList(Name);
    Result := List.High >= 0;
    for i := 0 to List.High do
      if not (List.Data[i].VarType is XType_Method) or XType_Method(List.Data[i].VarType).TypeMethod or
         XType_Method(List.Data[i].VarType).ClassMethod or
         // a variable's type has the name of the type, a routine's that of the routine
         (XprCase(PlainName(XType_Method(List.Data[i].VarType).Name)) <> XprCase(PlainName(Name))) then
        Exit(False);
  end;

begin
  if FResType = nil then
  begin
    if Self.Left = nil then
      ctx.RaiseException('Left operand of unary operator cannot be nil', FDocPos);

    if (OP = op_Addr) and (FBound = nil) and RoutineIsAddr and
       (Self.Left is XTree_Identifier) and NamesRoutine(XTree_Identifier(Self.Left).Name) then
      FBound := Self.Left;
    if (OP = op_Addr) and (FBound = nil) then
      FBound := XTree_BoundMethod.TryFrom(Self.Left, ctx);
    // with a do f := @Method: of a, or else of what is around it, Self at last
    if (OP = op_Addr) and (FBound = nil) and RoutineIsAddr and (Self.Left is XTree_Identifier) and
       NoVariable(XTree_Identifier(Self.Left).Name) then
      for k := ctx.WithStack.High downto 0 do
      begin
        leftType := ctx.WithStack.Data[k].ObjVar.VarType;
        if (leftType is XType_Record) and (XType_Record(leftType).FieldType(XTree_Identifier(Self.Left).Name) <> nil) then Break;
        if (leftType is XType_Class) and (XType_Class(leftType).FieldType(XTree_Identifier(Self.Left).Name) <> nil) then Break;
        FBound := XTree_BoundMethod.TryFrom(XTree_Field.Create(
          XTree_VarStub.Create(ctx.WithStack.Data[k].ObjVar, ctx, FDocPos), Self.Left, ctx, FDocPos), ctx);
        if FBound <> nil then Break;
      end;
    // Delphi: @ of a procedure variable (a field HashFunc) is its value
    if (OP = op_Addr) and (FBound = nil) and ProcVarIsAddr and
       ((Self.Left.ResType() is XType_Lambda) or
        ((Self.Left.ResType() is XType_Method) and
         not XType_Method(Self.Left.ResType()).ClassMethod)) then
      FBound := Self.Left;
    // Lape: p[2]^ is the item two after p^, which p[2] is as well. (An array is
    // an XType_Pointer too, and a[2]^ is what the pointer in it points at.)
    if (OP = op_DEREF) and (FBound = nil) and FSettings.LapeMode and (Self.Left is XTree_Index) then
    begin
      leftType := SafeResType(XTree_Index(Self.Left).Expr);
      if (leftType is XType_Pointer) and (leftType.BaseType = xtPointer) then
        FBound := Self.Left;
    end;
    if FBound <> nil then
    begin
      FResType := FBound.ResType();
      Exit(FResType);
    end;

    if OP in [op_NOT, op_INV] then Self.Left := AsValue(Self.Left);
    leftType := Self.Left.ResType();
    if leftType = nil then
      ctx.RaiseExceptionFmt('Left operand of unary operator has no resolved type', [OperatorToStr(OP)], Self.Left.FDocPos);

    // operator - (x: TVec): TVec
    if (leftType is XType_Record) and (OP in [op_Add, op_Sub, op_NOT, op_INV]) and
       (ctx.ResolveMethod(OperatorFuncName(OP), [leftType], nil, nil, [], FDocPos) <> NullResVar) then
    begin
      FBound := XTree_Invoke.Create(XTree_Identifier.Create(OperatorFuncName(OP), ctx, FDocPos), [Self.Left], ctx, FDocPos);
      FBound.FSettings := Self.FSettings;
      FResType := FBound.ResType();
      Exit(FResType);
    end;

    case op of
      op_Addr:
        begin
          if ctx.IsUntyped(leftType) then
            FResType := ctx.GetType(xtPointer)
          else
          begin
            FResType := XType_Pointer.Create(leftType);
            ctx.AddManagedType(FResType);
          end;
        end;

      op_DEREF:
        begin
          if not (leftType is XType_Pointer) then
            ctx.RaiseExceptionFmt('Cannot dereference non-pointer type `%s`', [leftType.ToString], Self.Left.FDocPos);

          FResType := (leftType as XType_Pointer).ItemType;

          // Pascal's p^ of an untyped p is untyped memory, passed as Move(p^, q^, n):
          // it reads as its first byte
          if (FResType = nil) and FSettings.PascalInts and (leftType.BaseType = xtPointer) then
            FResType := ctx.GetType(xtUInt8);

          if FResType = nil then
            ctx.RaiseExceptionFmt('Cannot dereference an untyped pointer. Use a cast first.', [leftType.ToString], Self.Left.FDocPos);
        end;

      op_Add, op_Sub: // Unary plus/minus
        begin
          if not ((leftType is XType_Ordinal) or (leftType is XType_Float)) then
            ctx.RaiseExceptionFmt('Unary plus/minus only applicable to numeric types, got `%s`', [leftType.ToString], Self.Left.FDocPos);
          // Pascal: -n has a sign, and the bits of a pointer or more
          if (OP = op_Sub) and FSettings.PascalInts and (leftType.BaseType in XprIntTypes) and not (leftType is XType_Enum) and
             not (Self.Left is XTree_Int) then
          begin
            Wide := xtInt;
            if leftType.Size() = 8 then Wide := xtInt64
            else if leftType.Size() < 4 then Wide := xtInt32
            else if SizeOf(Pointer) = 4 then Wide := leftType.BaseType;
            if leftType.BaseType <> Wide then
            begin
              Self.Left := XTree_TypeCast.Create(ctx.GetType(Wide), Self.Left, ctx, Self.Left.FDocPos);
              Self.Left.FSettings := Self.FSettings;
              leftType := Self.Left.ResType();
            end;
          end;
          FResType := leftType;
        end;

      op_NOT:
        begin
          FResType := ctx.GetType(xtBool);
        end;

      op_INV:
        begin
          if not(leftType is XType_Ordinal) then
            ctx.RaiseExceptionFmt('`bitwise not` only applicable to ordinal types, got `%s`', [leftType.ToString], Self.Left.FDocPos);
          FResType := leftType;
        end;

      op_INCREF, op_DECREF:
          FResType := Left.ResType();
      else
        ctx.RaiseExceptionFmt('Unary operator `%s` not supported for type `%s`', [OperatorToStr(OP), leftType.ToString], FDocPos);
    end;
  end;
  Result := inherited; // This should be FResType instead of inherited
end;

(*
  Compiles the unary operation, generating intermediate code.
  Handles address-of, dereferencing, and converts unary minus into a binary subtraction.
*)
function XTree_UnaryOp.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;

  // The field that a property reads without a method, as a place, or NullResVar
  function FieldOfProperty(Node: XTree_Node): TXprVar;
  var Field: XTree_Node;
  begin
    Field := PropertyField(ctx, Node);
    if Field = nil then Exit(NullResVar);
    Inc(GInternalFieldAccess); // the field is private, the property is not
    try
      Result := Field.CompileLValue(NullResVar);
    finally
      Dec(GInternalFieldAccess);
    end;
  end;

var
  LeftVar: TXprVar;
  NewLeft, NewRight: XTree_Node; // NewRight is already 'Left'
  leftType: XType;
  resVarIdx: Int32;
begin
  if Self.Left = nil then
    ctx.RaiseException('Left operand of unary operator cannot be nil during compilation', FDocPos);

  Self.ResType();
  if FBound <> nil then
    Exit(FBound.Compile(Dest, Flags));

  Result := Dest;
  if Result = NullResVar then
  begin
    Result := ctx.GetTempVar(ResType()); // ResType() will perform type checking
    resVarIdx := ctx.Variables.High();
  end;

  leftType := Self.Left.ResType(); // This should already be resolved and checked by ResType()

  case op of
    op_Add:
      Exit(Left.Compile(Dest, Flags)); // Unary plus is a no-op at bytecode level

    op_Addr:
      begin
        LeftVar := Left.CompileLValue(NullResVar);
        // Pascal: @Obj.Prop is the address of the field that Prop reads
        if (LeftVar = NullResVar) and Self.FSettings.PascalInts then
          LeftVar := FieldOfProperty(Left);

        if LeftVar = NullResVar then
          ctx.RaiseException('Left operand for address-of operator compiled to NullResVar', Left.FDocPos);

        if not LeftVar.Reference then
          Self.Emit(GetInstr(OP2IC(OP), [Result, LeftVar]), FDocPos)
        else
        begin
          Result := LeftVar;
          Result.VarType := Self.ResType();
        end;

        Result.Reference := False;
      end;

    op_DEREF:
      begin
        LeftVar := Left.Compile(NullResVar, Flags).IfRefDeref(ctx);

        if LeftVar = NullResVar then
          ctx.RaiseException('Left operand for dereference operator compiled to NullResVar', Left.FDocPos);

        if not (LeftVar.VarType is XType_Pointer) then
          ctx.RaiseExceptionFmt('Cannot dereference non-pointer variable `%s`', [LeftVar.VarType.ToString], Left.FDocPos);

        if (Dest = NullResVar) and Result.VarType.IsManagedType(ctx) then
        begin
          Result.IsBorrowedRef := True;
          ctx.Variables.Data[resVarIdx].IsBorrowedRef := True;
        end;

        Self.Emit(GetInstr(icDREF, [Result, LeftVar, Immediate(Result.VarType.Size)]), FDocPos);
        Result.Reference := False;
      end;

    op_NOT:
      begin
       NewRight := XTree_Bool.Create('False', ctx, FDocPos);

       with XTree_BinaryOp.Create(op_EQ, Left, NewRight, ctx, FDocPos) do
       try
         FSettings := ctx.CurrentSetting(Self.FSettings);
         Result := Compile(Dest, Flags);
       finally
         Free();
       end;
     end;

    op_Sub: // Unary minus: represented as 0 - operand
      begin
        if (leftType is XType_Ordinal) then
          NewLeft := XTree_Int.Create('0', ctx, FDocPos)
        else if (leftType is XType_Float) then
          NewLeft := XTree_Float.Create('0', ctx, FDocPos)
        else
          ctx.RaiseExceptionFmt('Unary minus not supported for type `%s`', [leftType.ToString], Left.FDocPos);

        // Create a temporary BinaryOp to compile the subtraction
        with XTree_BinaryOp.Create(op_SUB, NewLeft, Left, ctx, FDocPos) do
        try
          FSettings := ctx.CurrentSetting(Self.FSettings);
          Result := Compile(Dest, Flags);
        finally
          Free();
        end;
      end;

    op_INV: // Bitwise NOT (~): rewritten as operand XOR -1
      begin
        leftType := Self.Left.ResType();
        if not (leftType.BaseType in XprIntTypes) then
          ctx.RaiseExceptionFmt('Bitwise NOT operator (~) can only be applied to Int32 types, got `%s`.', [leftType.ToString()], FDocPos);

        // all ones of the operand's width: -1 does not fit an unsigned type,
        // and would widen `not b` (b a UInt8) to an Int64
        case BaseIntType(leftType.BaseType) of
          xtUInt8:  NewRight := XTree_Int.Create('255', ctx, FDocPos);
          xtUInt16: NewRight := XTree_Int.Create('65535', ctx, FDocPos);
          xtUInt32: NewRight := XTree_Int.Create('4294967295', ctx, FDocPos);
        else
          NewRight := XTree_Int.Create('-1', ctx, FDocPos);
        end;
        XTree_Int(NewRight).SetExpectedType(leftType.BaseType);

        // Create and compile a temporary BinaryOp node for the XOR operation.
        with XTree_BinaryOp.Create(op_XOR, Self.Left, NewRight, ctx, FDocPos) do
        try
          FSettings := ctx.CurrentSetting(Self.FSettings);
          Result := Compile(Dest, Flags);
        finally
          Free;
        end;
      end;

      op_INCREF:
        begin
          Result := Left.Compile(NullResVar, Flags);
          Self.Emit(GetInstr(icINCLOCK, [Result]), FDocPos);
        end;

      op_DECREF:
        Self.Emit(GetInstr(icDECLOCK, [Left.Compile(NullResVar, Flags)]), FDocPos);
    else
      ctx.RaiseExceptionFmt('Compilation for unary operator `%s` not implemented', [OperatorToStr(OP)], FDocPos);
  end;
end;

(*
  Performs delayed compilation for the left operand of the unary operation.
*)
function XTree_UnaryOp.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}

  if Self.Left <> nil then
    Self.Left.DelayedCompile(Dest, Flags);

  Result := NullResVar;
end;

function XTree_UnaryOp.CompileLValue(Dest: TXprVar): TXprVar;
var
  LeftVar: TXprVar;
begin
  if Self.Left = nil then
    ctx.RaiseException('Left operand of unary operator cannot be nil during compilation', FDocPos);

  // @obj.Method is a closure: its temporary is where it lives
  ResType();
  if (FBound <> nil) and (OP = op_DEREF) then
    Exit(FBound.CompileLValue(Dest));
  if FBound <> nil then
    Exit(FBound.Compile(NullResVar, []));

  Result := Dest;
  // (what a pointer points at stays where it is: no room for it in the frame,
  // it can be an `array [0..MaxInt div 8] of Pointer`)
  if (Result = NullResVar) and (OP <> op_DEREF) then Result := ctx.GetTempVar(ResType());

  if op = op_DEREF then
  begin
    // only the pointer's value is needed; a computed pointer (a cast, a call,
    // arithmetic) is not addressable itself
    if (Left is XTree_TypeCast) or (Left is XTree_Invoke) or
       (Left is XTree_UnaryOp) or (Left is XTree_BinaryOp) then
      LeftVar := Left.Compile(NullResVar, []).IfRefDeref(ctx)
    else
      LeftVar := Left.CompileLValue(NullResVar);
    // obj.List^[i]: a read property is a value
    if LeftVar = NullResVar then
      LeftVar := Left.Compile(NullResVar, []);
    LeftVar := LeftVar.IfRefDeref(ctx);

    if not (LeftVar.VarType is XType_Pointer) then
      ctx.RaiseExceptionFmt('Cannot dereference non-pointer variable `%s`', [LeftVar.VarType.ToString], Left.FDocPos);

    Result := LeftVar;
    Result.Reference := True;
    Result.VarType := ResType();
    // the place it points at is not a temporary, even when the pointer is
    // (PAnsiString(@buf[0])^ := s must count s up and the old value down)
    Result.IsTemporary := False;
  end else
    Result := inherited;
end;


(*
  Creates a binary operation node.
  Operation: The binary operator (e.g., op_Add, op_Sub, op_EQ, op_AND).
  ALeft: The left operand of the binary operation.
  ARight: The right operand of the binary operation.
*)
constructor XTree_BinaryOp.Create(Operation:EOperator; ALeft, ARight: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Left := ALeft;
  Self.Right:= ARight;
  Self.OP   := Operation;
end;

(*
  Returns a string representation of the binary operation for debugging or logging.
*)
function XTree_BinaryOp.ToString(Offset:string=''): string;
begin
  Result := Offset + _LBLUE_+'Operator'+_WHITE_+'(';
  if Self.Left <> nil then
    Result += Self.Left.ToString()  + ', '
  else
    Result += '<nil>, ';
  if Self.Right <> nil then
    Result += Self.Right.ToString() + ', '
  else
    Result += '<nil>, ';
  REsult += _GREEN_+OperatorToStr(OP)+_WHITE_;
  Result += ')';
end;

function XTree_BinaryOp.RedefineConstant(A,B: XTree_Node): Boolean;
begin
  Result := False; // Default to false
  if (A <> nil) and (B <> nil) and (A is XTree_Const) and
     (B.ResType() <> nil) and (A.ResType() <> nil) and (B.ResType() <> A.ResType()) then
  begin
    Result := XTree_Const(A).SetExpectedType(B.ResType.BaseType);
  end;
end;

procedure XTree_BinaryOp.NodeTypeHint(A,B: XTree_Node);
begin
  if (A.ResType() <> nil) then
    B.SetResTypeHint(A.ResType());

  if (B.ResType() <> nil) then
    A.SetResTypeHint(B.ResType());
end;


(*
  Determines the resulting type of the binary operation based on the operands' types and the operator.
*)
function XTree_BinaryOp.IsTextTimes(): Boolean;
begin
  Result := (OP = op_MUL) and FSettings.LapeMode and
            (Left.ResType() <> nil) and (Left.ResType().BaseType in XprCharTypes) and
            (Right.ResType() <> nil) and (Right.ResType().BaseType in XprIntTypes) and
            not (Right.ResType().BaseType in XprCharTypes);
end;

// Pascal: a whole number put in a Variant has the smallest type that holds it
procedure FitVariantLiteral(Node: XTree_Node; Target: XType);
var
  Value: Int64;
  Typ: EExpressBaseType;
begin
  if not (Target is XType_Record) or (Node = nil) or (Target <> Node.FContext.GetType('Variant')) then Exit;
  if (Node is XTree_UnaryOp) and (XTree_UnaryOp(Node).OP = op_Sub) then Node := XTree_UnaryOp(Node).Left;
  if not (Node is XTree_Int) or XTree_Int(Node).IsUnsigned or (Node.ResType().BaseType <> xtInt64) then Exit;
  Value := XTree_Int(Node).Value;
  if      Value <= High(Int8)   then Typ := xtInt8
  else if Value <= High(UInt8)  then Typ := xtUInt8
  else if Value <= High(Int16)  then Typ := xtInt16
  else if Value <= High(UInt16) then Typ := xtUInt16
  else if Value <= High(Int32)  then Typ := xtInt32
  else if Value <= High(UInt32) then Typ := xtUInt32
  else Exit;
  XTree_Int(Node).SetExpectedType(Typ);
end;

// The declared `operator` that takes these two, or NullResVar
function XTree_BinaryOp.OperatorFor(AOP: EOperator; L, R: XType): TXprVar;
begin
  Result := NullResVar;
  if OperatorFuncName(AOP) = '' then Exit;
  if WordDiv and (AOP = op_DIV) then
    Result := ctx.ResolveMethod(DIV_OPERATOR, [L, R], nil, nil, [], FDocPos);
  if Result = NullResVar then
    Result := ctx.ResolveMethod(OperatorFuncName(AOP), [L, R], nil, nil, [], FDocPos);
  if (Result = NullResVar) and (AOP = op_DIV) then
    Result := ctx.ResolveMethod(DIV_OPERATOR, [L, R], nil, nil, [], FDocPos);
end;

// A String (or Char) and a UnicodeString (or WideChar): an operator that
// is declared for them goes first (Pascal has them, system/variant.pas)
function MixedText(A, B: XType): Boolean;
const
  TEXT = XprStringTypes + XprCharTypes;
  WIDE = [xtUnicodeString, xtUnicodeChar];
begin
  Result := (A <> nil) and (B <> nil) and (A.BaseType in TEXT) and (B.BaseType in TEXT) and
            ((A.BaseType in XprStringTypes) or (B.BaseType in XprStringTypes)) and
            ((A.BaseType in WIDE) <> (B.BaseType in WIDE));
end;

function XTree_BinaryOp.ResType(): XType;
var
  leftType, rightType: XType;
  divisor: Int64;
  Size: SizeInt;

  function TryBinaryOverload(OP: EOperator; const Left, Right: XType): XType;
  var
    overload: TXprVar;
  begin
    Result := nil;
    overload := OperatorFor(OP, Left, Right);
    if overload <> NullResVar then
      Result := XType_Method(overload.VarType).ReturnType;
  end;

  procedure TypeEmptyList(List, Other: XTree_Node);
  begin
    if (List is XTree_InitializerList) and (Length(XTree_InitializerList(List).Items) = 0) and
       not (Other is XTree_InitializerList) and
       (Other.ResType() is XType_Set) then
      XTree_InitializerList(List).TypedAs := Other.ResType();
    if (List is XTree_InitializerList) and (Length(XTree_InitializerList(List).Items) = 0) and
       not (Other is XTree_InitializerList) and
       (Other.ResType() is XType_Array) and not (Other.ResType() is XType_String) then
      XTree_InitializerList(List).TypedAs := Other.ResType();
  end;

  // arr + [1, 2]: the list is an array of arr's type. For an array of arrays or
  // of records it may be one more item, if it has no lists or items in it
  procedure TypeAddedList();
  var
    T, First: XType;
    List: XTree_InitializerList;
  begin
    if not (Right is XTree_InitializerList) or (Left is XTree_InitializerList) then Exit;
    T := Left.ResType();
    if not (T is XType_Array) or (T is XType_String) or (T.BaseType <> xtArray) then Exit;
    List := XTree_InitializerList(Right);
    if (List.TypedAs <> nil) then Exit;
    if (Length(List.Items) > 0) and
       ((XType_Array(T).ItemType is XType_Array) or (XType_Array(T).ItemType is XType_Record)) and
       not (XType_Array(T).ItemType is XType_String) then
    begin
      First := nil;
      if not (List.Items[0] is XTree_InitializerList) then First := List.Items[0].ResType();
      if (First <> nil) and not First.Equals(XType_Array(T).ItemType) then
        T := XType_Array(T).ItemType;
    end;
    List.TypedAs := T;
  end;

  // Lape: 3 / 2 is 1.5. An `operator /` for the two types goes first
  procedure WidenRealDiv();
  var
    L, R: XType;
  begin
    L := Left.ResType();
    R := Right.ResType();
    if (L = nil) or (R = nil) then Exit;
    if not (L.BaseType in XprIntTypes) or not (R.BaseType in XprIntTypes) then Exit;
    if ((L is XType_Enum) or (R is XType_Enum)) and (TryBinaryOverload(OP, L, R) <> nil) then Exit;
    Left := XTree_TypeCast.Create(ctx.GetType(xtDouble), Left, ctx, Left.FDocPos);
  end;

  // Pascal computes with integers as FPC does. The small ones go to 32 bits, and
  // a sum, a difference or a product to those of a pointer: n - 1 is -1 for a
  // LongWord of 0 (`for i := 0 to n - 1` does not run then), and a * b of two
  // LongInts fits. A side that can be negative makes it signed. A shift keeps the
  // width of what it shifts.
  procedure WidenInts();
  const
    SUMS = [op_ADD, op_SUB, op_MUL];
    BITS = [op_AND, op_OR, op_BND, op_BOR, op_XOR];
  var
    L, R: XType;
    V: Int64;

    function IsPlainInt(T: XType): Boolean;
    begin
      Result := (T <> nil) and (T.BaseType in XprIntTypes) and not (T is XType_Enum);
    end;

    // (a literal takes the type of the other side. SmallHasSign: 1 is an Int32)
    function NoSign(Node: XTree_Node; T: XType; SmallHasSign: Boolean = False): Boolean;
    var V: Int64;
    begin
      if ConstIntValue(Node, V) then
        Result := (V > High(Int32)) or ((V >= 0) and not (SmallHasSign and (SizeOf(Pointer) = 8)))
      else
        Result := T.BaseType in XprUnsignedInts;
    end;

    function IsLongWord(Node: XTree_Node; T: XType): Boolean;
    begin
      Result := (T.BaseType = xtUInt32) and not (Node is XTree_Int);
    end;

    procedure Convert(var Node: XTree_Node; Typ: EExpressBaseType);
    begin
      if (Node is XTree_Int) or (Node.ResType().BaseType = Typ) then Exit;
      Node := XTree_TypeCast.Create(ctx.GetType(Typ), Node, ctx, Node.FDocPos);
      Node.FSettings := Self.FSettings;
    end;

    procedure Both(Typ: EExpressBaseType);
    begin
      Convert(Left, Typ);
      Convert(Right, Typ);
    end;

  begin
    if not (OP in SUMS + BITS + [op_DIV, op_MOD, op_SHL, op_SHR] + ComparisonOps) then Exit;
    L := Left.ResType();
    R := Right.ResType();
    if not (IsPlainInt(L) and IsPlainInt(R)) or ((Left is XTree_Int) and (Right is XTree_Int)) then Exit;

    if OP in [op_SHL, op_SHR] then
    begin
      if L.Size < 4 then
      begin
        Convert(Left, xtInt32);
        L := Left.ResType();
      end;
      if (R.Size > 4) or (R.BaseType in XprUnsignedInts <> (L.BaseType in XprUnsignedInts)) then
        Convert(Right, L.BaseType);
      Exit;
    end;

    if ((L.Size = 8) and not (Left is XTree_Int)) or ((R.Size = 8) and not (Right is XTree_Int)) then
    begin
      // a UInt64 with an Int64, or divided by or into what has a sign
      if (NoSign(Left, L) <> NoSign(Right, R)) and
         ((OP in [op_DIV, op_MOD]) or ((L.BaseType = xtInt64) and not ConstIntValue(Left, V)) or
          ((R.BaseType = xtInt64) and not ConstIntValue(Right, V))) then
      begin
        if L.BaseType = xtUInt64 then Convert(Left, xtInt64);
        if R.BaseType = xtUInt64 then Convert(Right, xtInt64);
      end;
      Exit;
    end;
    if OP in ComparisonOps then Exit;

    // the low half of a sum is the same in 32 bits
    if ToInt32 and (OP in SUMS) then
    begin
      if not (IsLongWord(Left, L) or IsLongWord(Right, R)) then Both(xtInt32);
      Exit;
    end;

    if IsLongWord(Left, L) or IsLongWord(Right, R) then
    begin
      if (OP = op_SUB) or not (NoSign(Left, L, OP in SUMS) and NoSign(Right, R, OP in SUMS)) then
        Both(xtInt64)
      else if (OP in SUMS) and (SizeOf(Pointer) = 8) then
        Both(xtUInt64);
      Exit;
    end;

    if (OP = op_MUL) and (SizeOf(Pointer) = 4) and NoSign(Left, L) and NoSign(Right, R) then
      Both(xtUInt32)
    else if OP in SUMS then
      Both(xtInt)
    else if ((L.BaseType in XprUnsignedInts) <> (R.BaseType in XprUnsignedInts)) or
            (ConstIntValue(Left, V) and (V < 0)) or (ConstIntValue(Right, V) and (V < 0)) then
      Both(xtInt32);
  end;

  // Handler = @Cmp compares native pointers: Cmp as the pointer that it was
  // when it was assigned to Handler. A check for nil needs none.
  function AsNativePointer(Node, Other: XTree_Node): XTree_Node;
  var
    T, OtherT: XType;
  begin
    Result := Node;
    T      := Node.ResType();
    OtherT := Other.ResType();
    if (T = nil) or (OtherT = nil) or (T.BaseType <> xtMethod) or not (T is XType_Method) or
       (Other is XTree_Const) then Exit;
    if (OtherT.BaseType = xtExternalMethod) or
       ((OtherT.BaseType = xtPointer) and (XType_Method(T).CallingConvention <> '')) then
      Result := XTree_TypeCast.Create(OtherT, Node, ctx, Node.FDocPos);
  end;

begin
  if Self.Left = nil then
    ctx.RaiseException('Left operand of binary operator cannot be nil', FDocPos);
  if Self.Right = nil then
    ctx.RaiseException('Right operand of binary operator cannot be nil', FDocPos);

  if (FResType = nil) then
  begin
    // Pascal: p - q is how many items they are apart
    if (OP = op_SUB) and Self.FSettings.PascalInts and
       (Left.ResType()  is XType_Pointer) and (Left.ResType().BaseType  = xtPointer) and
       (Right.ResType() is XType_Pointer) and (Right.ResType().BaseType = xtPointer) then
    begin
      Size := 1;
      if XType_Pointer(Left.ResType()).ItemType <> nil then Size := XType_Pointer(Left.ResType()).ItemType.Size();
      Left  := XTree_TypeCast.Create(ctx.GetType(xtInt), Left, ctx, Left.FDocPos);
      Right := XTree_TypeCast.Create(ctx.GetType(xtInt), Right, ctx, Right.FDocPos);
      Left.FSettings  := Self.FSettings;
      Right.FSettings := Self.FSettings;
      if Size > 1 then
      begin
        Left := XTree_BinaryOp.Create(op_SUB, Left, Right, ctx, FDocPos);
        Left.FSettings := Self.FSettings;
        Right := XTree_Int.Create(IntToStr(Size), ctx, FDocPos);
        OP := op_DIV;
        WordDiv := True;
      end;
    end;

    Left  := AsValue(Left);
    Right := AsValue(Right);

    // Pascal: an array of characters, compared or added as text
    if OP in [op_ADD, op_EQ, op_NEQ, op_LT, op_GT, op_LTE, op_GTE] then
    begin
      if IsCharArray(Left)  then Left  := CharArrayAsText(Left);
      if IsCharArray(Right) then Right := CharArrayAsText(Right);
    end;

    // arr = []: an empty array of arr's type
    if OP in [op_EQ, op_NEQ] then
    begin
      TypeEmptyList(Left, Right);
      TypeEmptyList(Right, Left);
      Left  := AsNativePointer(Left, Right);
      Right := AsNativePointer(Right, Left);
      FitConstObject(ctx, Left, Right.ResType());
      FitConstObject(ctx, Right, Left.ResType());
    end;
    if OP = op_ADD then TypeAddedList();
    if RealDiv then WidenRealDiv();
    if FSettings.PascalInts then WidenInts();
    if Left.ResType() is XType_Record then FitVariantLiteral(Right, Left.ResType());
    if Right.ResType() is XType_Record then FitVariantLiteral(Left, Right.ResType());
    NodeTypeHint(Left, Right);
    RedefineConstant(Left, Right);
    RedefineConstant(Right, Left);

    if Right.ResType() is XType_Set then Left  := AsSetElem(Left,  Right.ResType());
    if Left.ResType()  is XType_Set then Right := AsSetElem(Right, Left.ResType());
    leftType  := Left.ResType();
    rightType := Right.ResType();

    if leftType = nil then
      ctx.RaiseExceptionFmt('Left operand type could not be resolved for operator `%s`', [OperatorToStr(OP)], Left.FDocPos);

    if rightType = nil then
      ctx.RaiseExceptionFmt('Right operand type could not be resolved for operator `%s`', [OperatorToStr(OP)], Right.FDocPos);


    // --- Pascal-style `and`/`or` duality: on integers they are bitwise ---
    if (OP = op_AND) and (leftType.BaseType in XprIntTypes) and (rightType.BaseType in XprIntTypes) then
      Self.OP := op_BND
    else if (OP = op_OR) and (leftType.BaseType in XprIntTypes) and (rightType.BaseType in XprIntTypes) then
      Self.OP := op_BOR;
    // ---------------------------------

    // Lape: 'a' * 3 is what `operator *` for text makes of it, if there is one
    if IsTextTimes() then
      FResType := TryBinaryOverload(OP, leftType, rightType);
    if FResType = nil then
      FResType := leftType.ResType(OP, rightType, FContext);
    if FResType = nil then
      FResType := TryBinaryOverload(OP, leftType, rightType);
    // else one is converted: a sum is what the string on its left is
    if (FResType = nil) and MixedText(leftType, rightType) then
    begin
      if OP in [op_EQ, op_NEQ] then
        FResType := ctx.GetType(xtBool)
      else if (OP = op_ADD) and (leftType is XType_String) then
        FResType := leftType
      else if OP = op_ADD then
        FResType := rightType;
    end;

    // Pascal computes + - * of small integers in a LongInt: b - 1 with b a
    // Byte of 0 is -1, not 255 (for i := 0 to n - 1 would run 256 times)
    if FSettings.PascalInts and (OP in [op_ADD, op_SUB, op_MUL]) and (FResType <> nil) and
       (FResType.BaseType in XprIntTypes) and (FResType.Size < 4) and
       (BaseIntType(leftType.BaseType) in XprIntTypes) and (BaseIntType(rightType.BaseType) in XprIntTypes) and
       not (leftType is XType_Enum) and not (rightType is XType_Enum) then
      FResType := ctx.GetType(xtInt32);

    // x in arr  ->  arr.Contains(x)
    InViaContains := False;
    if (FResType = nil) and (OP = op_IN) and (rightType is XType_Array) and
       not ((rightType.BaseType in XprStringTypes) and (leftType.BaseType in XprStringTypes)) and
       (leftType.CanAssign(XType_Array(rightType).ItemType) or
        XType_Array(rightType).ItemType.CanAssign(leftType)) then
    begin
      InViaContains := True;
      FResType := ctx.GetType(xtBool);
    end;

    // sets: x in s is s.Contains(x); + - * <= >= are the set's intrinsics
    if (OP = op_IN) and (rightType is XType_Set) and XType_Set(rightType).ElemAccepts(leftType) then
    begin
      InViaContains := True;
      FResType := ctx.GetType(xtBool);
    end
    else if (leftType is XType_Set) and (FResType <> nil) then
    begin
      ViaSetOp := '';
      ViaSetOpOnRight := False;
      case OP of
        op_ADD: if rightType is XType_Set then ViaSetOp := '__setunion__' else ViaSetOp := '__setwith__';
        op_SUB: if rightType is XType_Set then ViaSetOp := '__setdiff__'  else ViaSetOp := '__setwithout__';
        op_MUL: ViaSetOp := '__setinter__';
        op_LTE: ViaSetOp := '__setsubset__';
        op_GTE: begin ViaSetOp := '__setsubset__'; ViaSetOpOnRight := True; end;
        // of one size they are compared as records are
        op_EQ:  if XType_Set(leftType).Converts(rightType) then ViaSetOp := '__setequal__';
        op_NEQ: if XType_Set(leftType).Converts(rightType) then ViaSetOp := '__setdiffer__';
      end;
    end;

    // a static array in an expression is what `array of T` would be there
    if (FResType = nil) and ((leftType is XType_StaticArray) or (rightType is XType_StaticArray)) then
    begin
      if leftType  is XType_StaticArray then Left  := XTree_StaticView.Create(Left,  ctx, Left.FDocPos);
      if rightType is XType_StaticArray then Right := XTree_StaticView.Create(Right, ctx, Right.FDocPos);
      Exit(Self.ResType());
    end;

    if FResType = nil then
      ctx.RaiseExceptionFmt(eNotCompatible3, [OperatorToStr(OP), leftType.ToString(), rightType.ToString()], FDocPos);

    HintMixedSignedness(leftType, rightType);
    HintConstantCompare(leftType, rightType);

    // an integer division by a literal 0 always raises when it runs. Only a
    // warning: a test can mean it, to see the exception.
    if (OP in [op_DIV, op_MOD]) and (leftType.BaseType in XprIntTypes) and
       ConstIntValue(Right, divisor) and (divisor = 0) then
      Self.Warning('Division by zero: the divisor is the constant 0, so this raises when it runs');
  end;
  Result := FResType; // Should return FResType not inherited
end;

// Signed and unsigned operands of the same or smaller signed width are
// compared and computed as unsigned, so -1 < UInt32(1) is False. This stays
// legal, but it is rarely what was meant, so say so. A literal is left out:
// it takes the type of the other side.
// `b < 300` with b a UInt8, `u >= 0` with u unsigned: the constant lies
// outside what the other side can hold, so the answer never changes.
procedure XTree_BinaryOp.HintConstantCompare(LeftType, RightType: XType);
var
  C, Lo, Hi: Int64;
  HasHi, Always, Never: Boolean;
  CmpOp: EOperator;
  VarType: XType;
begin
  if not (OP in [op_EQ, op_NEQ, op_LT, op_LTE, op_GT, op_GTE]) then Exit;

  CmpOp := OP;
  if ConstIntValue(Right, C) and not (Left is XTree_Const) then
    VarType := LeftType
  else if ConstIntValue(Left, C) and not (Right is XTree_Const) then
  begin
    // `300 > b` reads as `b < 300`
    VarType := RightType;
    case OP of
      op_LT:  CmpOp := op_GT;
      op_LTE: CmpOp := op_GTE;
      op_GT:  CmpOp := op_LT;
      op_GTE: CmpOp := op_LTE;
    end;
  end else
    Exit;
  if (VarType = nil) or not IntTypeRange(VarType.BaseType, Lo, Hi, HasHi) then Exit;

  Always := False;
  Never  := False;
  case CmpOp of
    op_LT:  begin Always := HasHi and (Hi < C);  Never := Lo >= C; end;
    op_LTE: begin Always := HasHi and (Hi <= C); Never := Lo > C;  end;
    op_GT:  begin Always := Lo > C;  Never := HasHi and (Hi <= C); end;
    op_GTE: begin Always := Lo >= C; Never := HasHi and (Hi < C);  end;
    op_EQ:  Never  := (C < Lo) or (HasHi and (C > Hi));
    op_NEQ: Always := (C < Lo) or (HasHi and (C > Hi));
  end;
  if not (Always or Never) then Exit;

  if HasHi then
    Self.Hint(Format('Comparison is always %s: a `%s` holds %d..%d',
      [BoolToStr(Always, 'true', 'false'), VarType.ToString(), Lo, Hi]))
  else
    Self.Hint(Format('Comparison is always %s: a `%s` is never negative',
      [BoolToStr(Always, 'true', 'false'), VarType.ToString()]));
end;

procedure XTree_BinaryOp.HintMixedSignedness(LeftType, RightType: XType);
var
  sgn, uns: XType;
begin
  if not (OP in [op_ADD, op_SUB, op_MUL, op_DIV, op_MOD,
                 op_EQ, op_NEQ, op_LT, op_LTE, op_GT, op_GTE]) then Exit;
  if (Left is XTree_Const) or (Right is XTree_Const) then Exit;

  if (LeftType.BaseType in XprSignedInts) and (RightType.BaseType in XprUnsignedInts) then
  begin sgn := LeftType; uns := RightType; end
  else if (RightType.BaseType in XprSignedInts) and (LeftType.BaseType in XprUnsignedInts) then
  begin sgn := RightType; uns := LeftType; end
  else Exit;

  // a wider signed side holds every value of the unsigned one: no surprise
  if XprTypeSize[sgn.BaseType] > XprTypeSize[uns.BaseType] then Exit;

  Self.Hint(Format('Mixing signed `%s` and unsigned `%s` in `%s`: the signed side is treated as unsigned, so negative values become large. Cast one side to make it explicit',
    [sgn.ToString(), uns.ToString(), OperatorToStr(OP)]));
end;


(*
  Compiles the binary operation, generating intermediate code.
  Handles type promotion for arithmetic operations and short-circuiting for logical AND/OR.
*)
// Node.ResType(), or nil where it cannot be told yet

// The size of a typed pointer's item, for Pascal's p + n; 0 for any other type
function PascalPtrItemSize(T: XType): SizeInt;
begin
  Result := 0;
  if (T is XType_Pointer) and not (T is XType_Array) and (XType_Pointer(T).ItemType <> nil) and
     (XType_Pointer(T).ItemType.BaseType <> xtUnknown) then
    Result := XType_Pointer(T).ItemType.Size();
end;

function XTree_BinaryOp.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  LeftVar, RightVar: TXprVar;
  Instr: EIntermediate;
  CommonTypeVar: XType;
  ItemSize: SizeInt;
  SavedRight: XTree_Node;

  function TryBinaryOverload(OP: EOperator; const LV, RV: TXprVar; Dest: TXprVar): TXprVar;
  var
    overload: TXprVar;
    stub0, stub1: XTree_VarStub;
  begin
    Result := NullResVar;
    overload := OperatorFor(OP, LV.VarType, RV.VarType);
    if overload = NullResVar then Exit;

    // Rewrite as a plain function call using VarStubs for the already-compiled vars.
    stub0 := XTree_VarStub.Create(LV, ctx, FDocPos);
    stub1 := XTree_VarStub.Create(RV, ctx, FDocPos);
    with XTree_Invoke.Create(
      XTree_VarStub.Create(overload, ctx, FDocPos),
      [stub0, stub1], ctx, FDocPos) do
    try
      Result := Compile(Dest, []);
    finally
      Free;
    end;
  end;

  // A string or character as a string of the type given
  function TextAs(V: TXprVar; Target: XType): TXprVar;
  var
    Own: XType;
    Convert: string;
  begin
    if V.VarType.BaseType in [xtUnicodeString, xtUnicodeChar] then
      Own := ctx.GetType(xtUnicodeString)
    else
      Own := ctx.GetType(xtAnsiString);
    Result := ctx.EmitUpcastIfNeeded(V, Own, False);
    if Own.BaseType = Target.BaseType then Exit;

    if Target.BaseType = xtUnicodeString then Convert := 'ToUTF16' else Convert := 'ToUTF8';
    with XTree_Invoke.Create(XTree_Identifier.Create(Convert, ctx, FDocPos), [], ctx, FDocPos) do
    try
      SelfExpr := XTree_VarStub.Create(Result, ctx, FDocPos);
      Result   := Compile(NullResVar, Flags).IfRefDeref(ctx);
    finally
      Free();
    end;
  end;

  function DoShortCircuitOp(): TXprVar;
  var
    Instr: EIntermediate;
    PatchPos: PtrInt;
    LVar, RVar: TXprVar;
    hwm: Int32;
  begin
    if Dest = NullResVar then Result := ctx.GetTempVar(ctx.GetType(xtBool))
    else                      Result := Dest;

    // eval lhs
    LVar := Left.Compile(NullResVar, Flags);
    if LVar = NullResVar then
      ctx.RaiseException('Left operand of short-circuit operation compiled to NullResVar', Left.FDocPos);
    LVar := LVar.IfRefDeref(ctx);

    if not (LVar.VarType.BaseType = xtBool) then
      ctx.RaiseExceptionFmt('Short-circuit operator requires boolean operand, got `%s`', [LVar.VarType.ToString()], Left.FDocPos);

    // move left's value into result
    if (Result.MemPos <> LVar.MemPos) or (Result.Addr <> LVar.Addr) then
      Self.Emit(GetInstr(icMOV, [Result, LVar]), FDocPos);

    if OP = op_AND then Instr := icJZ
    else {op_OR}        Instr := icJNZ;

    // emit the test and the jump placeholder
    PatchPos := Self.Emit(GetInstr(Instr, [Result, NullVar]), FDocPos);

    // conditional evaluate rhs([dest:=result])
    hwm := ctx.TempHighWater();
    RVar := Right.Compile(Result, Flags);
    if RVar = NullResVar then
      ctx.RaiseException('Right operand of short-circuit operation compiled to NullResVar', Right.FDocPos);
    RVar := RVar.IfRefDeref(ctx);

    if not (RVar.VarType.BaseType = xtBool) then
      ctx.RaiseExceptionFmt('Short-circuit operator requires boolean operand, got `%s`', [RVar.VarType.ToString()], Right.FDocPos);

    // Right.Compile ignored given dest, move it (constants and ident for example)
    if (Result.MemPos <> RVar.MemPos) or (Result.Addr <> RVar.Addr) then
      Self.Emit(GetInstr(icMOV, [Result, RVar]), FDocPos);

    // Release the right side's temporaries where they are made: when it is
    // skipped, their slots hold nothing, or what an earlier pass of a loop left.
    if not (cfNoCollect in Flags) then
      ctx.EmitAbandonedTempCleanup(hwm);

    // patch the jump destination to point here
    ctx.PatchJump(PatchPos);
  end;

  // frees an or-chain of x = item compares without freeing x or the items
  procedure DetachInChain(N: XTree_Node);
  begin
    if N = nil then Exit;
    if XTree_BinaryOp(N).OP = op_OR then
    begin
      DetachInChain(XTree_BinaryOp(N).Left);
      DetachInChain(XTree_BinaryOp(N).Right);
    end;
    XTree_BinaryOp(N).Left  := nil;
    XTree_BinaryOp(N).Right := nil;
    N.Free;
  end;

var
  funcstr: string;
  LeftTemp, RightTemp: XTree_Node;
  InChain, InNode: XTree_Node;
  i: Int32;
begin
  Assert(not(OP in AssignOps), 'Assignment does not belong here, dont come again!');

  if Self.Left = nil then
    ctx.RaiseException('Left operand of binary operator cannot be nil during compilation', FDocPos);
  if Self.Right = nil then
    ctx.RaiseException('Right operand of binary operator cannot be nil during compilation', FDocPos);


  // Pascal: p + n and p - n of a typed pointer step n items, not n bytes
  if FSettings.PascalInts and (OP in [op_ADD, op_SUB]) and not FScaledPtr then
  begin
    ItemSize := PascalPtrItemSize(TryResType(Left));
    if (ItemSize > 1) and (TryResType(Right) is XType_Ordinal) and
       not (TryResType(Right) is XType_Pointer) then
    begin
      SavedRight := Right;
      Right := XTree_BinaryOp.Create(op_MUL, SavedRight,
                 XTree_Int.Create(IntToStr(ItemSize), FContext, FDocPos), FContext, FDocPos);
      FScaledPtr := True;
      FResType := nil;
      try
        Result := Self.Compile(Dest, Flags);
      finally
        XTree_BinaryOp(Right).Right.Free;
        XTree_BinaryOp(Right).Left := nil;
        XTree_BinaryOp(Right).Right := nil;
        Right.Free;
        Right := SavedRight;
        FScaledPtr := False;
      end;
      Exit;
    end;
  end;

  // ---------------------------------------------------------------------------
  RedefineConstant(Left, Right);
  RedefineConstant(Right, Left);

  NodeTypeHint(Left, Right);

  ResType();
  // ---------------------------------------------------------------------------
  // short circuit logical operators
  if OP in [op_AND, op_OR] then
  begin
    // `operator and` of a record (a Variant): both sides are its arguments
    if ((Left.ResType() is XType_Record) or (Right.ResType() is XType_Record)) and
       (ctx.ResolveMethod(OperatorFuncName(OP), [Left.ResType(), Right.ResType()], nil, nil, [], FDocPos) <> NullResVar) then
      with XTree_Invoke.Create(XTree_Identifier.Create(OperatorFuncName(OP), ctx, FDocPos), [Left, Right], ctx, FDocPos) do
      try
        FSettings := Self.FSettings;
        Exit(Compile(Dest, []));
      finally
        Free;
      end;
    Exit(DoShortCircuitOp());
  end;

  // a set operator: ask the set
  if ViaSetOp <> '' then
  begin
    if ViaSetOpOnRight then
      LeftTemp := XTree_Invoke.Create(XTree_Identifier.Create(ViaSetOp, ctx, FDocPos), [Left], ctx, FDocPos)
    else
      LeftTemp := XTree_Invoke.Create(XTree_Identifier.Create(ViaSetOp, ctx, FDocPos), [Right], ctx, FDocPos);
    with XTree_Invoke(LeftTemp) do
    try
      if ViaSetOpOnRight then SelfExpr := Self.Right else SelfExpr := Self.Left;
      Result := Compile(Dest, Flags);
    finally
      SelfExpr := nil;
      Args := nil;
      Free;
    end;
    Exit;
  end;

  // x in [a, b, c] with literal or named items and an ordinal x: compare
  // x with each item (or-ed, short circuit) instead of building an array
  // and calling Contains on every run. That allocated and freed a dynamic
  // array per test: about 180x slower, and a JIT trace ends at the call.
  if InViaContains and (Right is XTree_InitializerList) and
     (Length(XTree_InitializerList(Right).Items) > 0) and
     (Length(XTree_InitializerList(Right).Items) <= 16) and
     (Left.ResType() <> nil) and (Left.ResType().BaseType in XprOrdinalTypes) then
  begin
    LeftTemp := nil;
    for i := 0 to High(XTree_InitializerList(Right).Items) do
      if not ((XTree_InitializerList(Right).Items[i] is XTree_Const) or
              (XTree_InitializerList(Right).Items[i] is XTree_Identifier)) or
         (XTree_InitializerList(Right).Items[i].ResType() = nil) or
         not (XTree_InitializerList(Right).Items[i].ResType().BaseType in XprOrdinalTypes) then
      begin
        LeftTemp := Self; // not every item qualifies: keep Contains
        Break;
      end;

    if LeftTemp = nil then
    begin
      // x once: an identifier is read as it is, anything else goes to a temp
      if Left is XTree_Identifier then
        LeftTemp := Left
      else
        LeftTemp := XTree_VarStub.Create(Left.Compile(NullResVar, Flags).IfRefDeref(ctx), ctx, FDocPos);

      InChain := nil;
      for i := High(XTree_InitializerList(Right).Items) downto 0 do
      begin
        InNode := XTree_BinaryOp.Create(op_EQ, LeftTemp, XTree_InitializerList(Right).Items[i], ctx, FDocPos);
        if InChain = nil then InChain := InNode
        else InChain := XTree_BinaryOp.Create(op_OR, InNode, InChain, ctx, FDocPos);
      end;

      try
        Result := InChain.Compile(Dest, Flags);
      finally
        // the chain borrows x and the items: unhook them before freeing it
        DetachInChain(InChain);
        if LeftTemp <> Left then LeftTemp.Free;
      end;
      Exit;
    end;
  end;

  // x in arr: no operator or overload took it, so ask the array
  if InViaContains then
  begin
    with XTree_Invoke.Create(
      XTree_Identifier.Create('Contains', ctx, FDocPos), [Left], ctx, FDocPos) do
    try
      SelfExpr := Self.Right;
      Result := Compile(Dest, Flags);
    finally
      SelfExpr := nil;
      Args := nil;
      Free;
    end;
    Exit;
  end;


  // ---------------------------------------------------------------------------
  // a record operator the program declares (operator = (L, R: TXprVar)) comes
  // before the built-in field by field comparison
  if ((Left.ResType() is XType_Record) and not (Left.ResType() is XType_Lambda)) or
     ((Right.ResType() is XType_Record) and not (Right.ResType() is XType_Lambda)) or IsTextTimes() or
     MixedText(Left.ResType(), Right.ResType()) then
  begin
    funcstr := OperatorFuncName(OP);
    if (funcstr <> '') and
       (ctx.ResolveMethod(funcstr, [Left.ResType(), Right.ResType()], nil, nil, [], FDocPos) <> NullResVar) then
    begin
      LeftVar  := Left.Compile(NullResVar, Flags).IfRefDeref(ctx);
      RightVar := Right.Compile(NullResVar, Flags).IfRefDeref(ctx);
      Result := TryBinaryOverload(OP, LeftVar, RightVar, Dest);
      if Result <> NullResVar then Exit;
    end;
  end;

  // ---------------------------------------------------------------------------
  // array = array, and array != array
  // this includes strings, fall back to internal method
  if (OP in [op_EQ, op_NEQ]) and
     (((Left.ResType().BaseType in [xtAnsiString, xtUnicodeString, xtArray]) and
       (Right.ResType().BaseType = Left.ResType().BaseType)) or
      ((Left.ResType().BaseType = xtRecord) and not (Left.ResType() is XType_Lambda) and
       Left.ResType().Equals(Right.ResType()))) then
  begin
    if OP = op_EQ then funcstr := '__eq__'
    else               funcstr := '__neq__';

    with XTree_Invoke.Create(
      XTree_Identifier.Create(funcstr, ctx, FDocPos),
      [Right], ctx, FDocPos) do
    try
      SelfExpr := Left;
      Result := Compile(Dest, Flags);
    finally
      Free;
    end;
    Exit();
  end;


  // ---------------------------------------------------------------------------
  // lambda = nil, and lambda != nil
  // implicitly compare the 'method' function pointer field.
  // XType_Lambda is a record whose field[0] ('method') is the function pointer;
  // a nil check on the whole lambda is a nil check on that pointer.
  LeftTemp  := Left;
  RightTemp := Right;

  // swap order (nil = lambda) and (lambda = nil)
  if ((Right.ResType() is XType_Lambda)) and (Left.ResType() is XType_Pointer) and
     (XType_Pointer(Left.ResType()).ItemType = nil) then
  begin
    LeftTemp := Right;
    RightTemp := Left;
  end;

  if (OP in [op_EQ, op_NEQ]) and
     (LeftTemp.ResType() is XType_Lambda) and (RightTemp.ResType() is XType_Pointer) and
     (XType_Pointer(RightTemp.ResType()).ItemType = nil) then
  begin
    with XTree_BinaryOp.Create(OP,
        XTree_Field.Create(
          LeftTemp,
          XTree_Identifier.Create('method', ctx, FDocPos),
          ctx, FDocPos
        ), RightTemp, ctx, FDocPos) do
    try
      Result := Compile(Dest, Flags);
    finally
      Free();
    end;
    Exit;
  end;


  // ---------------------------------------------------------------------------
  // Determine the result variable.
  Result := Dest;
  if Dest = NullResVar then
  begin
    Result := ctx.GetTempVar(Self.ResType()); // Self.ResType() will handle type errors

    // dont really like this, but it solves some unexpected problems
    // we check on vartype as we always want to zero fill anything complex
    if Result.VarType.IsManagedType(ctx) then
      Self.Emit(GetInstr(icFILL, [Result, Immediate(Result.VarType.Size), Immediate(0)]), FDocPos);
  end;

  if Left.ResType() = nil then
    ctx.RaiseException('Cannot infer type from Left operand', FDocPos);
  if Right.ResType() = nil then
    ctx.RaiseException('Cannot infer type from Right operand', FDocPos);


  // ---------------------------------------------------------------------------
  // String/Char concatenation and comparison - promote chars to strings
  // first (a char compared to a string used to compare raw bits)
  if ((OP = op_ADD) or
      ((OP in [op_EQ, op_NEQ]) and
       ((Left.ResType().BaseType in XprStringTypes) or (Right.ResType().BaseType in XprStringTypes)))) and
     (Left.ResType().BaseType in XprStringTypes + XprCharTypes) and
     (Right.ResType().BaseType in XprStringTypes + XprCharTypes) then
  begin
    // (a sum has the type of the string on the left, a comparison is done in
    // UTF-16 when one side is)
    if OP = op_ADD then
    begin
      if Left.ResType() is XType_String       then CommonTypeVar := Left.ResType()
      else if Right.ResType() is XType_String then CommonTypeVar := Right.ResType()
      else                                         CommonTypeVar := Self.ResType();
    end
    else if (Left.ResType().BaseType in [xtUnicodeString, xtUnicodeChar]) or
            (Right.ResType().BaseType in [xtUnicodeString, xtUnicodeChar]) then
      CommonTypeVar := ctx.GetType(xtUnicodeString)
    else
      CommonTypeVar := ctx.GetType(xtAnsiString);

    LeftVar  := Left.Compile(NullResVar, Flags).IfRefDeref(ctx);
    RightVar := Right.Compile(NullResVar, Flags).IfRefDeref(ctx);
    LeftVar  := TextAs(LeftVar,  CommonTypeVar);
    RightVar := TextAs(RightVar, CommonTypeVar);

    // comparisons go through the normal string = string path
    if OP <> op_ADD then
    begin
      with XTree_BinaryOp.Create(OP,
             XTree_VarStub.Create(LeftVar,  ctx, FDocPos),
             XTree_VarStub.Create(RightVar, ctx, FDocPos), ctx, FDocPos) do
      try
        FSettings := Self.FSettings;
        Exit(Compile(Dest, Flags));
      finally
        Free;
      end;
    end;

    Instr := LeftVar.VarType.EvalCode(op_ADD, RightVar.VarType);
    if Instr = icNOOP then
      ctx.RaiseExceptionFmt(eNotCompatible3,
        [OperatorToStr(OP), BT2S(Left.ResType.BaseType), BT2S(Right.ResType.BaseType)], FDocPos);

    Self.Emit(GetInstr(Instr, [LeftVar, RightVar, Result]), FDocPos);
    Exit;
  end;

  // ---------------------------------------------------------------------------
  // Handle arithmetic operations with type promotion
  if OP in ArithOps+LogicalOps then
  begin
     // Determine common arithmetic type
    CommonTypeVar := ctx.GetType(CommonArithmeticCast(Left.ResType().BaseType, Right.ResType().BaseType));
    // Pascal compares a signed and an unsigned integer as Int64: 0 <= -1 is False
    if FSettings.PascalInts and (OP in ComparisonOps) and
       (BaseIntType(Left.ResType().BaseType) in XprIntTypes) and
       (BaseIntType(Right.ResType().BaseType) in XprIntTypes) and
       ((BaseIntType(Left.ResType().BaseType) in XprSignedInts) <> (BaseIntType(Right.ResType().BaseType) in XprSignedInts)) and
       (Left.ResType().Size < 8) and (Right.ResType().Size < 8) then
      CommonTypeVar := ctx.GetType(xtInt64);
    // Pascal: small integer arithmetic is done in a LongInt (see ResType)
    if FSettings.PascalInts and (OP in [op_ADD, op_SUB, op_MUL]) and (CommonTypeVar <> nil) and
       (CommonTypeVar.BaseType in XprIntTypes) and (CommonTypeVar.Size < 4) and
       (BaseIntType(Left.ResType().BaseType) in XprIntTypes) and (BaseIntType(Right.ResType().BaseType) in XprIntTypes) and
       not (Left.ResType() is XType_Enum) and not (Right.ResType() is XType_Enum) then
      CommonTypeVar := ctx.GetType(xtInt32);

    // Compile left operand and cast if needed
    LeftVar := Left.Compile(NullResVar, Flags);
    if LeftVar = NullResVar then
      ctx.RaiseException('Left operand failed to compile for arithmetic operation', Left.FDocPos);

    // Compile right operand and cast if needed
    RightVar := Right.Compile(NullResVar, Flags);
    if RightVar = NullResVar then
      ctx.RaiseException('Right operand failed to compile for arithmetic operation', Right.FDocPos);

    // validate compatibility. CommonTypeVar is nil when the common base type
    // has no single type (two classes, two arrays): compare those as they are.
    if (CommonTypeVar <> nil) and (Left.ResType().ResType(OP, Right.ResType(), FContext) <> nil) then
    begin
      // do after compile both sides
      LeftVar  := ctx.EmitUpcastIfNeeded(LeftVar.IfRefDeref(ctx), CommonTypeVar, False);
      RightVar := ctx.EmitUpcastIfNeeded(RightVar.IfRefDeref(ctx), CommonTypeVar, False);
    end else
    begin
      // two classes (f.Rec.Obj = t): compared by value, not by the field's address
      LeftVar  := LeftVar.IfRefDeref(ctx);
      RightVar := RightVar.IfRefDeref(ctx);
    end;
  end
  else
  begin
    // Non-arithmetic operations.
    LeftVar := Left.Compile(NullResVar, Flags);
    if LeftVar = NullResVar then
      ctx.RaiseException('Left operand failed to compile for binary operation', Left.FDocPos);

    RightVar := Right.Compile(NullResVar, Flags);
    if RightVar = NullResVar then
      ctx.RaiseException('Right operand failed to compile for binary operation', Right.FDocPos);

    // Ensure operands are values on the stack, not references.
    LeftVar  := LeftVar.IfRefDeref(ctx);
    RightVar := RightVar.IfRefDeref(ctx);
  end;

  Assert(LeftVar.VarType  <> nil);
  Assert(RightVar.VarType <> nil);


  // ---------------------------------------------------------------------------
  // Emit the binary operation. This logic remains the same.
  // Check the operand types as written too: the arithmetic upcast above can
  // turn one side of a pointer-like comparison (obj = nil) into an Int64.
  Instr := LeftVar.VarType.EvalCode(OP, RightVar.VarType);
  if (Instr <> icNOOP) and
     ((LeftVar.VarType.ResType(OP, RightVar.VarType, FContext) <> nil) or
      (Left.ResType().ResType(OP, Right.ResType(), FContext) <> nil)) then
    Self.Emit(GetInstr(Instr, [LeftVar, RightVar, Result]), FDocPos)
  else
  begin
    // Built-in type system can't handle this pair. Try user-defined overload.
    // Purely on failure - no overhead on the happy path.
    Result := TryBinaryOverload(OP, LeftVar, RightVar, Dest);
    if Result = NullResVar then
      ctx.RaiseExceptionFmt(eNotCompatible3,
        [OperatorToStr(OP), LeftVar.VarType.ToString(), RightVar.VarType.ToString()],
        Right.FDocPos);
  end;
end;


function XTree_BinaryOp.CompileLValue(Dest: TXprVar): TXprVar;
begin
  // not sure if this makes sense.. Maybe make Dest NullResVar and we are good
  // XXX: Leaving for now
  Result := Self.Compile(Dest, []);
end;


(*
  Performs delayed compilation for the left and right operands of the binary operation.
*)
function XTree_BinaryOp.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}

  if Self.Left <> nil then
    Self.Left.DelayedCompile(Dest, Flags);
  if Self.Right <> nil then
    Self.Right.DelayedCompile(Dest, Flags);

  Result := NullResVar;
end;


// ---------------------------------------------
// Assignment
(*
  Determines the resulting type of an assignment operation.
  Assignment typically does not produce a value, so it returns nil.
*)
function XTree_Assign.ResType(): XType;
begin
  Result := nil;
end;

(*
  Compiles an assignment operation.
  Handles simple assignments, compound assignments (where supported),
  record assignments (block moves), and managed type reference counting.
*)
function XTree_Assign.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
const
  SLOT_BASE = -1; // see TargetPart
var
  DefTarget, DefField: XTree_Node;
  LeftVar, RightVar, MethodField, TempVar: TXprVar;
  OldLeftValueVar: TXprVar;
  Instr: EIntermediate;
  StartBlockID: Int32;

  // Name is a property of a with subject (Pascal's implicit Self too)
  function WithProperty(Name: XTree_Identifier; out Prop: XTree_Node): Boolean;
  var T: XType;
  begin
    Result := False;
    if not ctx.TryResolveWith(Name.Name, FDocPos, Prop) then Exit;
    if Prop is XTree_Field then
    begin
      T := XTree_Field(Prop).Left.ResType();
      Result := ((T is XType_Class) and (XType_Class(T).FieldOffset(Name.Name) = -1)) or
                ((T is XType_Record) and (XType_Record(T).FieldOffset(Name.Name) = -1));
    end;
    if Result then
      Prop.FSettings := Name.FSettings
    else
      FreeAndNil(Prop);
  end;

  // This method hooks into all failure points
  function TryAssignOverload(const LV, RV: TXprVar): Boolean;
  var
    overload: TXprVar;
    stub0, stub1: XTree_VarStub;
  begin
    if TryConvertSet(Self, LV, RV) then Exit(True);
    Result := False;
    overload := ctx.ResolveMethod(OperatorFuncName(op_Asgn), [LV.VarType, RV.VarType], nil, nil, [], FDocPos);

    // no such overload
    if overload = NullResVar then
      Exit(False);

    // Rewrite as a plain function call using VarStubs for the already-compiled vars.
    stub0 := XTree_VarStub.Create(LV, ctx, FDocPos);
    stub1 := XTree_VarStub.Create(RV, ctx, FDocPos);
    with XTree_Invoke.Create(
      XTree_VarStub.Create(overload, ctx, FDocPos),
      [stub0, stub1], ctx, FDocPos) do
    try
      Compile(Dest, []);
      Result := True;
    finally
      Free;
    end;
  end;

  function TryAssignOverload_Initializer(LeftVar: TXprVar): Boolean;
  var
    asgnCandidates: TXprVarList;
    asgnCand:       TXprVar;
    asgnMethod:     XType_Method;
    rhsHintType:    XType;
    rhsFromList:    TXprVar;
    i:             Int32;
  begin
    Result := False;
    asgnCandidates := ctx.GetVarList(OperatorFuncName(op_Asgn));
    for i := 0 to asgnCandidates.High do
    begin
      asgnCand := asgnCandidates.Data[i];
      if not (asgnCand.VarType is XType_Method) then Continue;
      asgnMethod := XType_Method(asgnCand.VarType);
      if asgnMethod.RealParamcount <> 2 then Continue;
      if not asgnMethod.Params[0].Equals(LeftVar.VarType) then Continue;

      rhsHintType := asgnMethod.Params[1];
      Right.SetResTypeHint(rhsHintType);
      rhsFromList := ctx.GetTempVar(rhsHintType);

      // Attempt to compile the list as the overload's RHS type.
      // XTree_InitializerList.Compile will raise if the shape doesn't fit,
      // so guard with a simple structural pre-check first.
      if (rhsHintType is XType_Record) and
         (XType_Record(rhsHintType).FieldNames.Size <>
          Length(XTree_InitializerList(Right).Items)) then
        Continue;
      if (rhsHintType is XType_Array) and
         not (rhsHintType is XType_String) and
         (Length(XTree_InitializerList(Right).Items) = 0) then
        Continue;

      rhsFromList := Right.Compile(rhsFromList, Flags);
      if rhsFromList = NullResVar then Continue;

      // Dispatch through the overload (reuse TryAssignOverload logic inline).
      RightVar := rhsFromList;
      if TryAssignOverload(LeftVar, RightVar) then
        Exit(True);
    end;
  end;

  function TryNoMOV(): Boolean;
  var
    last_instr_ptr: ^TInstruction;
  begin
    Result := False;

    // fallback, a jump happend somewhere in this assign
    if ctx.BasicBlockID <> StartBlockID then
      Exit(False);

    if (not LeftVar.Reference) and (RightVar.IsTemporary) and (RightVar.VarType.Equals(LeftVar.VarType)) then
    begin
      last_instr_ptr := @ctx.Intermediate.Code.Data[ctx.Intermediate.Code.High];

      case last_instr_ptr^.Code of
        icADD..icSAR:
        begin
          if TransferableData(last_instr_ptr^.Args[2], RightVar) then
          begin
            last_instr_ptr^.Args[2].Arg := LeftVar.Addr;
            last_instr_ptr^.Args[2].Pos  := LeftVar.MemPos;
            Exit(True);
          end;
        end;

        icDREF:
        begin
          if TransferableData(last_instr_ptr^.Args[0], RightVar) then
          begin
            last_instr_ptr^.Args[0].Arg := LeftVar.Addr;
            last_instr_ptr^.Args[0].Pos  := LeftVar.MemPos;
            Exit(True);
          end;
        end;
      end;
    end;
  end;

  procedure AssignToRecord();
  var
    i: Int32;
    RecType: XType_Record;
    IdentNode: XTree_Identifier;
    FieldDest, FieldSource: XTree_Field;
    LeftStub, RightStub: XTree_VarStub;
    RightTemp, Slot: TXprVar;
  begin
    RecType := Left.ResType as XType_Record;

    // 1) Evaluate the LHS address
    LeftVar  := Left.CompileLValue(NullResVar);

    // 2) Evaluate RHS - if not addressable (e.g. function call result),
    //    spill to a temp so we can access its fields by address
    RightVar := Right.CompileLValue(NullResVar);
    if RightVar = NullResVar then
    begin
      // the result is a var already: its fields are read through it as it is
      // (a MOV into another temp copied only the first 8 bytes of a record)
      RightTemp := Right.Compile(NullResVar, Flags);
      RightVar := RightTemp;
    end;

    // Validate compatibility - fallback to operator overload
    if not LeftVar.VarType.CanAssign(RightVar.VarType) then
    begin
      Result := NullResVar;
      if not TryAssignOverload(LeftVar, RightVar) then
        ctx.RaiseExceptionFmt('Cannot assign `%s` to `%s`', [RightVar.VarType.ToString(), LeftVar.VarType.ToString()], FDocPos);
      Exit;
    end;

    // n := n.next^ reads its fields through n.next, which it overwrites on the
    // way: through a copy of that pointer then
    if RightVar.Reference and (not LeftVar.Reference) and (RightVar.MemPos = LeftVar.MemPos) and
       (RightVar.IsGlobal = LeftVar.IsGlobal) and
       (RightVar.Addr >= LeftVar.Addr) and (RightVar.Addr < LeftVar.Addr + LeftVar.VarType.Size) then
    begin
      Slot := RightVar;
      Slot.Reference := False;
      Slot.VarType   := ctx.GetType(xtPointer);
      RightTemp := ctx.GetTempVar(Slot.VarType);
      Self.Emit(GetInstr(icMOV, [RightTemp, Slot]), FDocPos);
      RightTemp.Reference := True;
      RightTemp.VarType   := RightVar.VarType;
      RightVar := RightTemp;
    end;

    // 3) Create stub AST nodes
    LeftStub  := XTree_VarStub.Create(LeftVar,  ctx, Left.FDocPos);
    RightStub := XTree_VarStub.Create(RightVar, ctx, Right.FDocPos);

    try
      for i := 0 to RecType.FieldTypes.High do
      begin
        if RecType.IsOverlaid(i) then Continue;
        IdentNode   := XTree_Identifier.Create(RecType.FieldNames.Data[i], ctx, FDocPos);
        FieldDest   := XTree_Field.Create(LeftStub,  IdentNode, ctx, FDocPos);
        // XXX: maybe special case if source is anon (0:val, 1:val.. etc)
        // This relies on field name matching rather than offset and type matching
        FieldSource := XTree_Field.Create(RightStub, IdentNode, ctx, FDocPos);

        with XTree_Assign.Create(op_Asgn, FieldDest, FieldSource, ctx, FDocPos) do
        try
          FSettings := ctx.CurrentSetting(Self.FSettings);
          Compile(NullResVar, Flags);
        finally
          Free;
        end;
      end;
    finally
      LeftStub.Free;
      RightStub.Free;
    end;
  end;

  // The value of a variable, which an assignment before its use may change, in
  // a temp of its own
  function HoldValue(Value: TXprVar): TXprVar;
  var Slot: TXprVar;
  begin
    if (Value.IsTemporary and not Value.Reference) or (Value.MemPos in [mpImm, mpConst]) then Exit(Value);
    Result := ctx.GetTempVar(Value.VarType);
    Slot := Result;
    Slot.IsTemporary := False; // it owns a reference, unlike a temp
    with XTree_Assign.Create(op_Asgn, XTree_VarStub.Create(Slot, ctx, FDocPos),
                             XTree_VarStub.Create(Value, ctx, FDocPos), ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Compile(NullResVar, [cfNoCollect]); // the temp holds nothing yet
    finally
      Free();
    end;
  end;

  procedure AssignByDestructuring(PatternNode: XTree_Destructure; RHS_Node: XTree_Node);
  var
    SourceVar: TXprVar;
    SourceType: XType;
    RecType: XType_Record;
    i, k: Int32;
    TargetNode: XTree_Node;
    SourceFieldNode: XTree_Field;
    AssignNode: XTree_Assign;
    RightHandSideValues: array of TXprVar;
    InitializerList: XTree_InitializerList;
  begin
    // special case of (a,b) := [b,a]
    if RHS_Node is XTree_InitializerList then
    begin
      InitializerList := RHS_Node as XTree_InitializerList;

      if Length(PatternNode.Targets) <> Length(InitializerList.Items) then
        ctx.RaiseExceptionFmt('The number of variables in the pattern (%d) does not match the number of values in the initializer list (%d).',
          [Length(PatternNode.Targets), Length(InitializerList.Items)], PatternNode.FDocPos);

      // Evaluate all RHS expressions into temps before any assignment fires.
      RightHandSideValues := [];
      SetLength(RightHandSideValues, Length(InitializerList.Items));
      for i := 0 to High(InitializerList.Items) do
        RightHandSideValues[i] := HoldValue(InitializerList.Items[i].Compile(NullResVar, Flags));

      // Protect any borrowed managed refs before the assignment loop.
      // Without this, ManagedAssign's Collect(old LHS) can free a value that
      // also appears on the RHS - the classic swap case:
      //   (a[j], a[jp]) := [a[jp], a[j]]
      // a[j]'s old value has rc=1; Collect during the first assignment drops
      // it to 0 and frees it, then the second assignment IncLocks freed memory.
      // IncLocking every borrowed managed temp now raises rc to >= 2 so the
      // intermediate Collect never reaches 0. Clearing IsBorrowedRef lets
      // EmitAbandonedTempCleanup emit the balancing Collect afterward.
      for i := 0 to High(RightHandSideValues) do
      begin
        if RightHandSideValues[i].IsBorrowedRef and
           RightHandSideValues[i].VarType.IsManagedType(ctx) then
        begin
          Self.Emit(GetInstr(icINCLOCK, [RightHandSideValues[i]]), FDocPos);
          RightHandSideValues[i].IsBorrowedRef := False;
          // Write the cleared flag back to the canonical Variables entry.
          for k := ctx.Variables.High downto 0 do
            if (ctx.Variables.Data[k].Addr   = RightHandSideValues[i].Addr) and
               (ctx.Variables.Data[k].MemPos = RightHandSideValues[i].MemPos) then
            begin
              ctx.Variables.Data[k].IsBorrowedRef := False;
              break;
            end;
        end;
      end;

      // Now assign each RHS temp to its LHS target.
      for i := 0 to High(PatternNode.Targets) do
      begin
        AssignNode := XTree_Assign.Create(
          op_Asgn,
          PatternNode.Targets[i],
          XTree_VarStub.Create(RightHandSideValues[i], ctx, RHS_Node.FDocPos),
          ctx,
          FDocPos
        );
        try
          AssignNode.Compile(NullResVar, Flags);
        finally
          AssignNode.Free;
        end;
      end;
      Exit;
    end;

    // Record destructuring: (a, b) := someRecord
    SourceVar := RHS_Node.Compile(NullResVar, Flags);
    SourceType := SourceVar.VarType;

    if not (SourceType is XType_Record) then
    begin
      ctx.RaiseException('The right-hand side of a destructuring assignment must be a record.', RHS_Node.FDocPos);
      Exit;
    end;

    RecType := SourceType as XType_Record;

    if RecType.FieldNames.Size <> Length(PatternNode.Targets) then
    begin
      ctx.RaiseExceptionFmt('The number of variables in the pattern (%d) does not match the number of fields in the record type `%s` (%d).',
        [Length(PatternNode.Targets), RecType.Name, RecType.FieldNames.Size], PatternNode.FDocPos);
      Exit;
    end;
    SourceVar := HoldValue(SourceVar); // (p.y, p.x) := p

    for i := 0 to High(PatternNode.Targets) do
    begin
      TargetNode := PatternNode.Targets[i];

      SourceFieldNode := XTree_Field.Create(
        XTree_VarStub.Create(SourceVar, ctx, RHS_Node.FDocPos),
        XTree_Identifier.Create(RecType.FieldNames.Data[i], ctx, RHS_Node.FDocPos),
        ctx, RHS_Node.FDocPos
      );

      with XTree_Assign.Create(op_Asgn, TargetNode, SourceFieldNode, ctx, FDocPos) do
      try
        FSettings := ctx.CurrentSetting(Self.FSettings);
        Compile(NullResVar, Flags);
      finally
        Free;
      end;
    end;
  end;

  procedure ManageMemory(LeftVar, RightVar: TXprVar; IsEqual: Boolean);
  begin
    // records with managed types should be elementwise assigned to active refcount
    if (LeftVar.VarType.BaseType in XprRefcountedTypes) and (not IsEqual) and
       (RightVar.VarType.BaseType in XprRefcountedTypes) then
    begin
      Self.Emit(GetInstr(icINCLOCK, [RightVar]), FDocPos);
      // any decrement will be handled by collect
    end;

    if (LeftVar.VarType.BaseType in XprRefcountedTypes) and (not(cfNoCollect in Flags)) then
      ctx.EmitCollect(LeftVar);
  end;

  procedure ManagedAssign();
  var
    RightForIncRef: TXprVar;
    IsShared: Boolean;

    procedure Store();
    begin
      if LeftVar.Reference then
        Self.Emit(STORE_FAST(LeftVar, RightVar, True), FDocPos)
      else
        Self.Emit(GetInstr(icMOV, [LeftVar, RightVar]), FDocPos);
    end;

  begin
    if (not LeftVar.Reference) and (LeftVar.Addr = RightVar.Addr) and
       (LeftVar.IsGlobal = RightVar.IsGlobal) then
      Exit;

    // Get the OLD value from the LHS before we overwrite it. Without a
    // collect it is never read: a temp holding it would be released by the
    // abandoned-temp cleanup instead, one decref too many.
    // (A global too, where the release can run code: see below.)
    IsShared := LeftVar.Reference or (LeftVar.IsGlobal and (LeftVar.VarType.BaseType in [xtClass, xtArray]));
    if IsShared and not (cfNoCollect in Flags) then
    begin
      // If LHS is a pointer (e.g., a[j].str), DEREF it to get the old string pointer.
      OldLeftValueVar := ctx.GetTempVar(LeftVar.VarType);
      OldLeftValueVar.IsTemporary := True; // this menas no collect, hmm.
      // Released below, so the abandoned-temp cleanup must skip it. Marked here:
      // compiling the release may add variables after it.
      OldLeftValueVar.IsBorrowedRef := True;
      ctx.Variables.Data[ctx.Variables.High].IsBorrowedRef := True;
      if LeftVar.Reference then
        Self.Emit(GetInstr(icDREF, [OldLeftValueVar, LeftVar, Immediate(LeftVar.VarType.Size)]), FDocPos)
      else
        Self.Emit(GetInstr(icMOV, [OldLeftValueVar, LeftVar]), FDocPos);
    end
    else
    begin
      // If LHS is a simple local variable, its current value is the old value.
      // We don't need to copy it, we will just use LeftVar itself before the MOV.
      OldLeftValueVar := LeftVar;
    end;

    // Retain Right! IncRef if the DESTINATION is managed, regardless of source type.
    // The source may be a raw Pointer cast to class/array/string - the destination
    // type is the authoritative signal that refcounting is required.
    if LeftVar.VarType.IsManagedType(ctx) and (not (cfNoRefcount in Flags)) and
      (not (RightVar.MemPos in [mpConst, mpImm])) then
    begin
      RightForIncRef := RightVar;
      RightForIncRef.VarType := LeftVar.VarType;  // When the source is itself unmanaged
      Self.Emit(GetInstr(icINCLOCK, [RightForIncRef]), FDocPos);
    end;

    // The new value goes in before the old one is released. The release can run
    // the Free of an object, which may look at this place, or assign to it: it
    // would release the old value again. Nothing sees a local variable then.
    if IsShared then Store();

    // Release the OLD value of Left
    if (not (cfNoCollect in Flags)) then
      ctx.EmitCollect(OldLeftValueVar);

    if not IsShared then Store();
  end;

  // Index expressions that can be evaluated twice without changing the result.
  function IsPureIndexExpr(Node: XTree_Node): Boolean;
  begin
    if (Node is XTree_Identifier) or (Node is XTree_Const) or (Node is XTree_VarStub) then
      Exit(True);
    if Node is XTree_Field then
      Exit(IsPureIndexExpr(XTree_Field(Node).Left) and (XTree_Field(Node).Right is XTree_Identifier));
    if Node is XTree_UnaryOp then
      Exit(IsPureIndexExpr(XTree_UnaryOp(Node).Left));
    if (Node is XTree_BinaryOp) and not (Node is XTree_Assign) then
      Exit(IsPureIndexExpr(XTree_BinaryOp(Node).Left) and IsPureIndexExpr(XTree_BinaryOp(Node).Right));
    if Node is XTree_Index then
      Exit(IsPureIndexExpr(XTree_Index(Node).Expr) and
           (Length(XTree_Index(Node).Indices) = 1) and IsPureIndexExpr(XTree_Index(Node).Indices[0]));
    Result := False;
  end;

  // `a[f()] += x` is parsed as Assign(a[f()], BinOp(a[f()], x)) with one
  // shared target node, so f() ran twice. What has to run once along the target
  // chain is an impure index, and a call the target is reached through:
  // f().x, f()^, f()[0]. Is the part of Node at Slot such a one?
  //   Slot >= 0: an index of a[..], SLOT_BASE: what Node is applied to
  function TargetPart(Node: XTree_Node; Slot: Int32): XTree_Node;
  begin
    if Slot >= 0 then                      Result := XTree_Index(Node).Indices[Slot]
    else if Node is XTree_Index then       Result := XTree_Index(Node).Expr
    else if Node is XTree_Field then       Result := XTree_Field(Node).Left
    else if Node is XTree_TypeCast then    Result := XTree_TypeCast(Node).Expression
    else if (Node is XTree_UnaryOp) and (XTree_UnaryOp(Node).OP = op_DEREF) then
      Result := XTree_UnaryOp(Node).Left
    else
      Result := nil;
  end;

  procedure SetTargetPart(Node: XTree_Node; Slot: Int32; Part: XTree_Node);
  begin
    if Slot >= 0 then                      XTree_Index(Node).Indices[Slot] := Part
    else if Node is XTree_Index then       XTree_Index(Node).Expr := Part
    else if Node is XTree_Field then       XTree_Field(Node).Left := Part
    else if Node is XTree_TypeCast then    XTree_TypeCast(Node).Expression := Part
    else                                   XTree_UnaryOp(Node).Left := Part;
  end;

  function RunsOnce(Node: XTree_Node; Slot: Int32): Boolean;
  var Part: XTree_Node;
  begin
    Part := TargetPart(Node, Slot);
    if Slot >= 0 then
      Result := not IsPureIndexExpr(Part)
    else
      Result := (Part is XTree_Invoke) and (Part.ResType() <> nil) and
                ((Part.ResType() is XType_Class) or (Part.ResType() is XType_Pointer));
  end;

  // Evaluates those parts, into temps, and swaps VarStubs in. The saved ones
  // are put back after the assignment.
  procedure HoistTarget(Node: XTree_Node; var Saved, Owners: array of XTree_Node; var Slots: array of Int32; var Count: Int32);
  var
    k, Last: Int32;
    Tmp: TXprVar;
    Part: XTree_Node;
  begin
    while Node <> nil do
    begin
      Last := SLOT_BASE;
      if Node is XTree_Index then Last := High(XTree_Index(Node).Indices);
      for k := SLOT_BASE to Last do
        if (Count <= High(Saved)) and RunsOnce(Node, k) then
        begin
          Part := TargetPart(Node, k);
          Tmp  := Part.Compile(NullResVar, []).IfRefDeref(ctx);
          Saved[Count]  := Part;
          Owners[Count] := Node;
          Slots[Count]  := k;
          Inc(Count);
          SetTargetPart(Node, k, XTree_VarStub.Create(Tmp, ctx, Part.FDocPos));
        end;
      Node := TargetPart(Node, SLOT_BASE);
    end;
  end;

  function CompileCompoundOnce(): TXprVar;
  var
    Saved, Owners: array[0..15] of XTree_Node;
    Slots: array[0..15] of Int32;
    Count, k: Int32;
  begin
    Count := 0;
    HoistTarget(Left, Saved, Owners, Slots, Count);
    try
      Result := Self.Compile(Dest, Flags);
    finally
      for k := Count - 1 downto 0 do
      begin
        TargetPart(Owners[k], Slots[k]).Free;
        SetTargetPart(Owners[k], Slots[k], Saved[k]);
      end;
    end;
  end;

  // The same variable, or the same field of it, written twice?
  function SameTarget(A, B: XTree_Node): Boolean;
  begin
    if A = B then Exit(True);
    if (A is XTree_Identifier) and (B is XTree_Identifier) then
      Exit(XprCase(XTree_Identifier(A).Name) = XprCase(XTree_Identifier(B).Name));
    Result := (A is XTree_Field) and (B is XTree_Field) and
              (XTree_Field(A).Right is XTree_Identifier) and
              (XTree_Field(B).Right is XTree_Identifier) and
              SameTarget(XTree_Field(A).Left, XTree_Field(B).Left) and
              SameTarget(XTree_Field(A).Right, XTree_Field(B).Right);
  end;

  // `s := s + x` and `s += x` on a string: what is added to s, or nil if this
  // is not such an assignment. `s + a + b` is parsed as (s + a) + b, the tail
  // a + b is put together first then. b has to be free of calls for that: one
  // could change s after s + a was read.
  function AppendedTail(): XTree_Node;
  var
    Node, Tail: XTree_Node;

    function IsText(N: XTree_Node): Boolean;
    begin
      Result := (N.ResType() <> nil) and
                ((N.ResType().BaseType = Left.ResType().BaseType) or
                 ((N.ResType() is XType_Char) and (N.ResType().Size = XType_String(Left.ResType()).ItemType.Size)));
    end;

  begin
    Result := nil;
    if (OP <> op_Asgn) or not (Left.ResType() is XType_String) or
       (cfNoCollect in Flags) or (cfNoRefcount in Flags) then Exit;
    if not ((Left is XTree_Identifier) or (Left is XTree_Field) or (Left is XTree_Index)) then Exit;

    Node := Right;
    Tail := nil;
    while (Node is XTree_BinaryOp) and not (Node is XTree_Assign) and (XTree_BinaryOp(Node).OP = op_ADD) do
    begin
      if not IsText(XTree_BinaryOp(Node).Right) then Exit;
      if Tail = nil then
        Tail := XTree_BinaryOp(Node).Right
      else
      begin
        if not IsPureIndexExpr(Tail) then Exit;
        Tail := XTree_BinaryOp.Create(op_ADD, XTree_BinaryOp(Node).Right, Tail, ctx, FDocPos);
        Tail.FSettings := Self.FSettings;
      end;
      Node := XTree_BinaryOp(Node).Left;
      if SameTarget(Node, Left) then Exit(Tail);
    end;
  end;

  // Appends to the string where it is. Reading s, adding and storing the sum
  // copied all of s every time. The concatenation gets s as both operand and
  // destination: it grows a string nothing else refers to, copies a shared one.
  procedure AppendInPlace(Tail: XTree_Node);
  var Value: TXprVar;
  begin
    RightVar := Tail.Compile(NullResVar, Flags).IfRefDeref(ctx);
    LeftVar  := Left.CompileLValue(NullResVar);
    if LeftVar = NullResVar then
      ctx.RaiseException('Left-hand side of assignment is not a valid destination.', Left.FDocPos);
    RightVar := ctx.EmitUpcastIfNeeded(RightVar, LeftVar.VarType, False);

    // through a reference the string is taken out, and put back: the temp is
    // not counted, the target still owns the string
    Value := LeftVar.IfRefDeref(ctx);
    Self.Emit(GetInstr(icADD, [Value, RightVar, Value]), FDocPos);
    if LeftVar.Reference then
      Self.Emit(STORE_FAST(LeftVar, Value, True), FDocPos);
  end;

  function NeedsHoist(Node: XTree_Node): Boolean;
  var k, Last: Int32;
  begin
    while Node <> nil do
    begin
      Last := SLOT_BASE;
      if Node is XTree_Index then Last := High(XTree_Index(Node).Indices);
      for k := SLOT_BASE to Last do
        if RunsOnce(Node, k) then Exit(True);
      Node := TargetPart(Node, SLOT_BASE);
    end;
    Result := False;
  end;

var
  argz: XTypeArray;
  func: TXprVar;
  IsProperty: Boolean;
  FunctionName: string;
  PropSelfExpr, PropMethodNode, TailNode: XTree_Node;
  PropSelfType: XType;
  PropIndices: XNodeArray;
  PropArgTypes: XTypeArray;
  i: Int32;
begin
  Result := NullResVar;

  StartBlockID := ctx.BasicBlockID;

  if Left = nil then
    ctx.RaiseException(eSyntaxError, 'Left hand side of assignment cannot be nil', FDocPos);
  if Right = nil then
    ctx.RaiseException(eSyntaxError, 'Right hand side of assignment cannot be nil', FDocPos);

  // x := Default(T) (Pascal): reset x in place, as default(x) does
  if (OP = op_Asgn) and (Right is XTree_Invoke) and (XTree_Invoke(Right).SelfExpr = nil) and
     (XTree_Invoke(Right).Method is XTree_Identifier) and
     (XprCase(XTree_Identifier(XTree_Invoke(Right).Method).Name) = 'default') and
     (Length(XTree_Invoke(Right).Args) = 1) and (XTree_Invoke(Right).Args[0] is XTree_Identifier) and
     (ctx.TryGetVar(XTree_Identifier(XTree_Invoke(Right).Args[0]).Name).VarType = nil) and
     (ctx.GetType(XTree_Identifier(XTree_Invoke(Right).Args[0]).Name) <> nil) then
  begin
    // a field of a with subject (Self) is reset as subject.field
    DefTarget := Left;
    if (Left is XTree_Identifier) and ctx.TryResolveWith(XTree_Identifier(Left).Name, FDocPos, DefField) then
      DefTarget := DefField;
    // the intrinsic itself: inside `with Self` the name default would find
    // the class's own Default method and reset Self
    with XTree_Default.Create(nil, [DefTarget], ctx, FDocPos) do
    try
      FSettings := Self.FSettings;
      Compile(NullResVar, Flags);
    finally
      Args := nil;
      Free();
    end;
    Exit(NullResVar);
  end;
  if Left is XTree_Const then // just fuck off
    ctx.RaiseException(eSyntaxError, eExpectedVar, Left.FDocPos);

  // Compound assignment (x op= y) shares the target node with the RHS.
  if (Right is XTree_BinaryOp) and not (Right is XTree_Assign) and
     (XTree_BinaryOp(Right).Left = Left) and NeedsHoist(Left) then
    Exit(CompileCompoundOnce());

  // Force a manual sync of the stack pos from local up to global BEFORE
  // the right-hand side evaluates any potential closure functions or global hints.
  if not ctx.IsInsideFunction() then
    ctx.SyncStackPosMax(GLOBAL_SCOPE, ctx.Scope);

  // hint at whatever to let it know we have a type for resolution
  if not(Left is XTree_Destructure) then
  begin
    KeepInt32(Right, Left.ResType());
    Right.SetResTypeHint(Left.ResType());
    FitConstObject(ctx, Right, Left.ResType());
  end;

  // try to make the constant the same type as the value we are assigning to.
  if (Right is XTree_Const) and (Left.ResType() <> nil) and not (Left.ResType() is XType_WideBool) and (Right.ResType() <> nil) and (Left.ResType() <> Right.ResType()) then
    XTree_Const(Right).SetExpectedType(Left.ResType.BaseType);

  if not (Left is XTree_Destructure) then
    WarnConstantRange(Self, Left.ResType(), Right);

  // `x := x`
  if (OP = op_Asgn) and (Left is XTree_Identifier) and (Right is XTree_Identifier) and
     (XprCase(XTree_Identifier(Left).Name) = XprCase(XTree_Identifier(Right).Name)) and
     // `return Result` is lowered to `Result := Result`
     (XprCase(XTree_Identifier(Left).Name) <> 'result') then
    Self.Hint(Format('`%s` is assigned to itself, which does nothing', [XTree_Identifier(Left).Name]));

  // --- Solve cases that can exit early ---
  // ---------------------------------------

  // Prop := x, Prop[i] := x in a method or a `with`: a property of that object
  if (Left is XTree_Identifier) and WithProperty(XTree_Identifier(Left), DefField) then
    Left := DefField;

  // -- Possible property access (Index or Field) ------------------------------
  IsProperty := False;
  FunctionName := '';
  PropSelfExpr := nil;
  PropSelfType := nil;
  PropMethodNode := nil;
  PropIndices := nil;

  if Left is XTree_Index then
  begin
    // r[i] of a record with an `__index__`: the type of it names that
    if (XTree_Index(Left).Expr is XTree_Identifier) or (SafeResType(XTree_Index(Left).Expr) is XType_Record) then
      SafeResType(Left);
    if XTree_Index(Left).Expr is XTree_Identifier then
    begin
      FunctionName := XTree_Identifier(XTree_Index(Left).Expr).Name;
      PropSelfExpr := nil;
      PropSelfType := nil;
      PropMethodNode := XTree_Index(Left).Expr;
      PropIndices := XTree_Index(Left).Indices;
      IsProperty := True;
    end
    else if (XTree_Index(Left).Expr is XTree_Field) and
            (XTree_Field(XTree_Index(Left).Expr).Right is XTree_Identifier) then
    begin
      FunctionName := XTree_Identifier(XTree_Field(XTree_Index(Left).Expr).Right).Name;
      PropSelfExpr := XTree_Field(XTree_Index(Left).Expr).Left;
      PropSelfType := PropSelfExpr.ResType();
      PropMethodNode := XTree_Field(XTree_Index(Left).Expr).Right;
      PropIndices := XTree_Index(Left).Indices;
      IsProperty := True;
    end;
  end
  else if Left is XTree_Field then
  begin
    if XTree_Field(Left).Right is XTree_Identifier then
    begin
      FunctionName := XTree_Identifier(XTree_Field(Left).Right).Name;
      PropSelfExpr := XTree_Field(Left).Left;
      PropSelfType := PropSelfExpr.ResType();
      PropMethodNode := XTree_Field(Left).Right;
      PropIndices := nil; // Simple properties have no indices
      IsProperty := True;
    end;
  end;

  if IsProperty and not ((PropIndices <> nil) and NamesValue(ctx, FunctionName, PropSelfType)) then
  begin
    // Pack the resolved arguments (Indices + RHS Assignment value)
    SetLength(PropArgTypes, Length(PropIndices) + 1);
    for i := 0 to High(PropIndices) do
      PropArgTypes[i] := PropIndices[i].ResType();
    if (Self.Right is XTree_InitializerList) and (Length(XTree_InitializerList(Self.Right).Items) = 0) then
    begin
      // `x.Prop := []` has no type of its own: take the target's type
      try
        PropArgTypes[High(PropArgTypes)] := Left.ResType();
      except
        PropArgTypes[High(PropArgTypes)] := nil;
      end;
      if PropArgTypes[High(PropArgTypes)] = nil then
        PropArgTypes[High(PropArgTypes)] := Self.Right.ResType();
    end else
      PropArgTypes[High(PropArgTypes)] := Self.Right.ResType();

    // does it resolve to a method? then it is a method!
    ctx.WritesProperty := PropIndices <> nil;
    try
      func := ctx.ResolveMethod(
        FunctionName,
        PropArgTypes,
        PropSelfType,
        nil, [],
        FDocPos, nil, False, (PropIndices = nil) and HasField(PropSelfType, FunctionName)
      );
    finally
      ctx.WritesProperty := False;
    end;

    // `x.Prop[i] := [1, 2]`: when no write takes what the list is by itself,
    // the list is what reading the property gives
    if (func = NullResVar) and (Self.Right is XTree_InitializerList) and (PropSelfType <> nil) then
    begin
      try
        PropArgTypes[High(PropArgTypes)] := Left.ResType();
      except
        PropArgTypes[High(PropArgTypes)] := nil;
      end;
      if PropArgTypes[High(PropArgTypes)] <> nil then
        func := ctx.ResolveMethod(FunctionName, PropArgTypes, PropSelfType, nil, [], FDocPos, nil, False,
                                  (PropIndices = nil) and HasField(PropSelfType, FunctionName));
    end;

    // write properties will be resolved here!
    if (func <> NullResVar) and (func.VarType is XType_Method) and
       (XType_Method(func.VarType).AccessStyle = mtWrite) then
    begin
      with XTree_Invoke.Create(PropMethodNode, [], FContext, FDocPos) do
      try
        PropertyAccess := True;
        PropertyWrite  := PropIndices <> nil;
        Args     := PropIndices + Self.Right;
        SelfExpr := PropSelfExpr;
        Result   := Compile(Dest, Flags);
      finally
        Free();
      end;
      Exit;
    end;
  end;

  if (OP = op_Asgn) and ((Right is XTree_Int) or (Right is XTree_UnaryOp)) then
    FitVariantLiteral(Right, Left.ResType());

  // Pascal: p := 'text' of a PChar
  if (OP = op_Asgn) and Self.FSettings.PascalInts and ((Right is XTree_String) or (Right is XTree_Char)) and
     (Left.ResType() is XType_Pointer) and (XType_Pointer(Left.ResType()).ItemType <> nil) and
     (XType_Pointer(Left.ResType()).ItemType.BaseType = xtAnsiChar) then
  begin
    Right := XTree_TypeCast.Create(Left.ResType(), Right, ctx, Right.FDocPos);
    Right.FSettings := Self.FSettings;
  end;

  // Pascal: @x fits every pointer
  if (OP = op_Asgn) and IsPlainAddress(Right) and (Left.ResType() is XType_Pointer) and
     not (Left.ResType() is XType_Array) and not Left.ResType().Equals(Right.ResType()) then
  begin
    Right := XTree_TypeCast.Create(Left.ResType(), Right, ctx, Right.FDocPos);
    Right.FSettings := Self.FSettings;
  end;

  // a Variant's operators know Bool and String
  if (OP = op_Asgn) and not (Left is XTree_Destructure) and (Left.ResType() <> nil) and (Left.ResType().ClassType = XType_Record) then Right := AsValue(Right);
  if (OP = op_Asgn) and not (Left is XTree_Destructure) and (Left.ResType() is XType_WideBool) and (Right.ResType() <> nil) and
     (Right.ResType().ClassType = XType_Record) then
  begin
    Right := XTree_TypeCast.Create(ctx.GetType(xtBool), Right, ctx, Right.FDocPos);
    Right.FSettings := Self.FSettings;
  end;

  if (OP = op_Asgn) and not (Left is XTree_Destructure) and (Left.ResType() is XType_ShortString) and (Right.ResType() <> nil) and
     not Left.ResType().Equals(Right.ResType()) then
  begin
    if IsCharArray(Right) then
      Right := CharArrayAsText(Right)
    else if IsPCharNode(Right) or (Right.ResType().ClassType = XType_Record) or
            (Right.ResType().BaseType in [xtAnsiChar, xtUnicodeChar, xtUnicodeString]) then
    begin
      Right := XTree_TypeCast.Create(ctx.GetType(xtAnsiString), Right, ctx, Right.FDocPos);
      Right.FSettings := Self.FSettings;
    end;
    if Right.ResType().BaseType <> xtAnsiString then
      ctx.RaiseExceptionFmt('Cannot assign `%s` to `%s`', [Right.ResType().ToString(), Left.ResType().ToString()], FDocPos);
    ShortStringCall('__shortset', Left, [Right]).Compile(NullResVar, Flags);
    Exit(NullResVar);
  end;

  if (OP = op_Asgn) and IsCharArray(Right) then
    if Left.ResType() is XType_String then Right := CharArrayAsText(Right)
    else if (Left.ResType() is XType_Pointer) and not (Left.ResType() is XType_Array) then Right := CharArrayAsPChar(Right);

  if (OP = op_Asgn) and OneCharText(Right) and (Left.ResType() <> nil) and (Left.ResType().BaseType in XprCharTypes) then
    Right := XTree_Char.Create(XTree_String(Right).StrValue, ctx, Right.FDocPos);

  // Pascal: a text for an array of characters, zeroes after it
  if (OP = op_Asgn) and Self.FSettings.PascalInts and ((Right is XTree_String) or (Right is XTree_Char)) and
     (Left.ResType() is XType_StaticArray) and
     (XType_StaticArray(Left.ResType()).ItemType.BaseType = xtAnsiChar) then
    Right := TextAsChars(Right, XType_StaticArray(Left.ResType()).Count);

  // -- Destructure List Assignment --------------------------------------------
  if Left is XTree_Destructure then
  begin
    AssignByDestructuring(Left as XTree_Destructure, Right);
    Exit(NullResVar);
  end;

  // -- Initializer List Assignment --------------------------------------------
  if (Right is XTree_InitializerList) or (Right is XTree_RangeList) then
  begin
    LeftVar := Left.CompileLValue(NullResVar);
    if LeftVar = NullResVar then
      ctx.RaiseException('Left hand side of assignment did not compile to a valid LValue', Left.FDocPos);

    if (Right is XTree_InitializerList) and TryAssignOverload_Initializer(LeftVar) then
      Exit(NullResVar);

    RightVar := ctx.GetTempVar(LeftVar.VarType);
    if LeftVar.VarType.IsManagedType(ctx) then
      Self.Emit(GetInstr(icFILL, [RightVar, Immediate(LeftVar.VarType.Size()), Immediate(0)]), FDocPos);

    RightVar := Right.Compile(RightVar, Flags);

    with XTree_Assign.Create(op_Asgn,
           XTree_VarStub.Create(LeftVar, ctx, Left.FDocPos),
           XTree_VarStub.Create(RightVar, ctx, Right.FDocPos),
           ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Compile(NullResVar, Flags);
    finally
      Free;
    end;
    Exit(NullResVar);
  end;

  // -- dynamic := static: a new array with a copy of the items ----------------
  if (Left.ResType() is XType_Array) and not (Left.ResType() is XType_String) and
     (Right.ResType() is XType_StaticArray) and
     XType_Array(Left.ResType()).ItemType.Equals(XType_StaticArray(Right.ResType()).ItemType) then
  begin
    with XTree_Assign.Create(op_Asgn, Left,
           XTree_TypeCast.Create(Left.ResType(), Right, ctx, Right.FDocPos), ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Result := Compile(Dest, Flags);
    finally
      Free;
    end;
    Exit;
  end;

  // -- static array := static array: a copy of the items ----------------------
  if Left.ResType() is XType_StaticArray then
  begin
    // array[4] of Int64 := array[4] of Int32: item by item
    if (Right.ResType() is XType_StaticArray) and
       (XType_StaticArray(Right.ResType()).Count = XType_StaticArray(Left.ResType()).Count) and
       not Left.ResType().CanAssign(Right.ResType()) and
       XType_StaticArray(Left.ResType()).ItemType.CanAssign(XType_StaticArray(Right.ResType()).ItemType) and
       (XType_StaticArray(Left.ResType()).Count <= 1024) then
    begin
      RightVar := StaticValue(Right, Flags);
      LeftVar  := Left.CompileLValue(NullResVar);
      for i := 0 to XType_StaticArray(Left.ResType()).Count - 1 do
        with XTree_Assign.Create(op_Asgn,
          XTree_Index.Create(XTree_VarStub.Create(LeftVar, ctx, FDocPos),
            XTree_Int.Create(IntToStr(XType_StaticArray(Left.ResType()).Lo + i), ctx, FDocPos), ctx, FDocPos),
          XTree_Index.Create(XTree_VarStub.Create(RightVar, ctx, FDocPos),
            XTree_Int.Create(IntToStr(XType_StaticArray(Right.ResType()).Lo + i), ctx, FDocPos), ctx, FDocPos),
          ctx, FDocPos) do
        try
          FSettings := ctx.CurrentSetting(Self.FSettings);
          Compile(NullResVar, Flags);
        finally
          Free;
        end;
      Exit(NullResVar);
    end;

    if (Right.ResType() = nil) or not Left.ResType().CanAssign(Right.ResType()) then
    begin
      if Right.ResType() <> nil then
        ctx.RaiseExceptionFmt('Cannot assign `%s` to `%s`', [Right.ResType().ToString(), Left.ResType().ToString()], FDocPos)
      else
        ctx.RaiseExceptionFmt('Cannot assign to `%s`', [Left.ResType().ToString()], FDocPos);
    end;
    RightVar := StaticValue(Right, Flags);
    LeftVar  := Left.CompileLValue(NullResVar);
    if LeftVar = NullResVar then
      ctx.RaiseException('Left-hand side of assignment is not a valid destination.', Left.FDocPos);
    EmitStaticAssign(Self, LeftVar, RightVar, Flags);
    Exit(NullResVar);
  end;

  // -- lambda := func, lambda := nil -------------------------------------------
  // a closure without hidden arguments, built in a temp and assigned as a
  // record: what the old closure held is given up
  if (Left.ResType() is XType_Lambda) and not (Right.ResType() is XType_Lambda) and
     ((Right.ResType() is XType_Method) or
      ((Right.ResType() is XType_Pointer) and (XType_Pointer(Right.ResType()).ItemType = nil))) then
  begin
    RightVar := Right.Compile(NullResVar, Flags).IfRefDeref(ctx);
    LeftVar  := Left.CompileLValue(NullResVar);

    TempVar := ctx.GetTempVar(LeftVar.VarType);
    Self.Emit(GetInstr(icFILL, [TempVar,
      Immediate(TempVar.VarType.Size()), Immediate(0)]), FDocPos);
    if Right.ResType() is XType_Method then
    begin
      RightVar.MemPos := mpGlobal;
      Self.Emit(GetInstr(icCOPY_GLOBAL, [TempVar, RightVar]), FDocPos);
    end else
    begin
      MethodField := TempVar; // the first field
      MethodField.VarType := ctx.GetType(xtPointer);
      Self.Emit(GetInstr(icMOV, [MethodField, RightVar]), FDocPos);
    end;

    with XTree_Assign.Create(op_Asgn,
           XTree_VarStub.Create(LeftVar, ctx, Left.FDocPos),
           XTree_VarStub.Create(TempVar, ctx, Right.FDocPos),
           ctx, FDocPos) do
    try
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Compile(NullResVar, Flags);
    finally
      Free;
    end;
    Exit(NullResVar);
  end;

  // -- record := record, element wise assign ----------------------------------
  if (Left.ResType() is XType_Record) and (Right.ResType() is XType_Record) then
  begin
    AssignToRecord();
    Exit(NullResVar);
  end;


  // -- s := s + x, s += x on a string: append to it ----------------------------
  TailNode := AppendedTail();
  if TailNode <> nil then
  begin
    AppendInPlace(TailNode);
    Exit(NullResVar);
  end;

  // --- Paths that generalize -------------------------------------------------
  // ---------------------------------------------------------------------------
  RightVar := Right.Compile(NullResVar, Flags).IfRefDeref(ctx);
  if RightVar = NullResVar then
    ctx.RaiseException('Right-hand side of assignment failed to compile.', Right.FDocPos);

  LeftVar := Left.CompileLValue(NullResVar);
  if LeftVar = NullResVar then
    ctx.RaiseException('Left-hand side of assignment is not a valid destination.', Left.FDocPos);

  // reject incompatible types before any store
  if not LeftVar.VarType.CanAssign(RightVar.VarType) then
  begin
    Result := NullResVar;
    if not TryAssignOverload(LeftVar, RightVar) then
      ctx.RaiseExceptionFmt('Cannot assign `%s` to `%s`', [RightVar.VarType.ToString(), LeftVar.VarType.ToString()], FDocPos);
    Exit;
  end;

  // a function with a calling convention becomes a native pointer
  RightVar := ctx.EmitNativePointer(RightVar, LeftVar.VarType, Right.FDocPos);

  // Char to string is allowed by CanAssign but needs a real conversion;
  // a plain MOV would store the character as if it were a string pointer.
  if (LeftVar.VarType is XType_String) and (RightVar.VarType is XType_Char) then
    RightVar := ctx.EmitUpcastIfNeeded(RightVar, LeftVar.VarType, True);

  // Check if we need to perform reference counting
  if LeftVar.IsManaged(ctx) then
  begin
    ManagedAssign();
    Exit(NullResVar);
  end;

  // optimize by rewriting the bytecode a tad
  if TryNoMOV() then
    Exit;

  // --- Must be simple assign path --------------------------------------------
  // ---------------------------------------------------------------------------
  if LeftVar.Reference then
    Self.Emit(STORE_FAST(LeftVar, RightVar, True), FDocPos)
  else
    Self.Emit(GetInstr(icMOV, [LeftVar, RightVar]), FDocPos);
end;

(*
  Performs delayed compilation for the left and right operands of the assignment.
*)
function XTree_Assign.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}

  if Self.Left <> nil then
    Self.Left.DelayedCompile(Dest, Flags);
  if Self.Right <> nil then
    Self.Right.DelayedCompile(Dest, Flags);

  Result := NullResVar;
end;

// ============================================================================
// print keyword... meh
//
(*
  Creates a print statement node.
  ArgList: List of expressions to be printed.
*)
constructor XTree_Print.Create(ArgList: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);

  Self.Args := ArgList;
end;

(*
  Returns a string representation of the print statement for debugging or logging.
*)
function XTree_Print.ToString(Offset:string=''): string;
var i:Int32;
begin
  Result := Offset + _AQUA_+'Print'+_WHITE_+'(';
  if Self.Args <> nil then
  begin
    for i:=0 to High(Self.Args) do
    begin
      if Self.Args[i] <> nil then
        Result += Self.Args[i].ToString('')
      else
        Result += '<nil>';
      if i <> High(Self.Args) then Result += ', ';
    end;
  end;
  Result += ')';
end;

(*
  Compiles the print statement, generating intermediate code to print the first argument.
  Note: This implementation only prints the first argument.
*)
function XTree_Print.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i: Int32;
  argType: XType;
  argNode, toStrNode, combined: XTree_Node;
  argVar: TXprVar;
  combinedVar: TXprVar;
  asText: string;
begin
  combined := nil;
  for i := 0 to High(Self.Args) do
  begin
    argNode := Self.Args[i];
    argType := argNode.ResType();

    if (argType <> nil) and (argType.BaseType = xtAnsiString) then
    begin
      // String - no ToStr needed. Evaluate it now unless it is a literal or a
      // plain variable: the concatenation below compiles later, so a call
      // here (print GetStr(), GetInt()) would otherwise run after the others.
      if (argNode is XTree_Const) or (argNode is XTree_Identifier) or (argNode is XTree_VarStub) then
        toStrNode := argNode
      else
      begin
        argVar := argNode.Compile(NullResVar, Flags).IfRefDeref(ctx);
        toStrNode := XTree_VarStub.Create(argVar, ctx, FDocPos);
      end;
    end
    else
    begin
      // Compile to a stable var first so SelfExpr has an addressable target
      argVar := argNode.Compile(NullResVar, Flags);
      argVar := argVar.IfRefDeref(ctx);

      asText := 'ToStr';
      if argVar.VarType.BaseType = xtUnicodeString then asText := 'ToUTF8';
      toStrNode := XTree_Invoke.Create(
        XTree_Identifier.Create(asText, ctx, FDocPos),
        [], ctx, FDocPos
      );
      XTree_Invoke(toStrNode).SelfExpr := XTree_VarStub.Create(argVar, ctx, FDocPos);
    end;

    if combined = nil then
      combined := toStrNode
    else
      combined := XTree_BinaryOp.Create(
        op_Add,
        XTree_BinaryOp.Create(op_Add, combined,
          XTree_String.Create(' ', ctx, FDocPos), ctx, FDocPos),
        toStrNode,
        ctx, FDocPos
      );
  end;

  if combined <> nil then
  begin
    combinedVar := combined.Compile(NullResVar, Flags);
    if combinedVar.Reference then
      combinedVar := combinedVar.DerefToTemp(ctx);


    Self.Emit(GetInstr(icPRINT, [combinedVar, Immediate(combinedVar.VarType.Size)]), FDocPos);
  end else
    Self.Emit(GetInstr(icPRINT, [NullResVar, Immediate(0)]), FDocPos);

  Result := NullVar;
end;

(*
  Performs delayed compilation for all arguments of the print statement.
*)
function XTree_Print.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i: Int32;
begin
  {$IFDEF DEBUGGING_TREE}WriteLn('Delayed @ ', Self.ClassName);{$ENDIF}

  if Self.Args <> nil then
  begin
    for i:=0 to High(Self.Args) do
      if Self.Args[i] <> nil then
        Self.Args[i].DelayedCompile(Dest, Flags);
  end;

  Result := NullResVar;
end;





constructor XTree_ListComp.Create(AItemVar, ACollection, AStart, AEnd, AFilter, AYield: XTree_Node;
                                   AIsRange, ADeclareVar: Boolean; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.ItemVar    := AItemVar;
  Self.Collection := ACollection;
  Self.StartExpr  := AStart;
  Self.EndExpr    := AEnd;
  Self.FilterExpr := AFilter;
  Self.YieldExpr  := AYield;
  Self.IsRange    := AIsRange;
  Self.DeclareVar := ADeclareVar;
end;

function XTree_ListComp.ResType(): XType;
var
  itemType, loopVarType: XType;
  arrayType:     XType_Array;
  tempVar:       TXprVar;
  tmpIdx:        Int32;
  savedStackPos: Int64;
begin
  if FResType = nil then
  begin
    if (FResTypeHint <> nil) and (FResTypeHint is XType_Array) then
    begin
      ctx.ResolveToFinalType(FResTypeHint);  // resolve inner placeholders in the hint
      FResType := FResTypeHint;
      Exit(inherited);
    end;

    // Determine loop variable type so YieldExpr can resolve it
    if IsRange then
      loopVarType := StartExpr.ResType()
    else
    begin
      if not (Collection.ResType() is XType_Array) then
        ctx.RaiseExceptionFmt('Cannot iterate over non-array type `%s`',
          [Collection.ResType().ToString], Collection.FDocPos);
      loopVarType := (Collection.ResType() as XType_Array).ItemType;
    end;

    // Register the loop variable temporarily inside a local name scope so
    // YieldExpr.ResType() can see it without leaking name, stack, or cleanup.
    ctx.PushNameScope();
    savedStackPos := ctx.StackPosArr[ctx.Scope];
    try
      if DeclareVar and (ItemVar is XTree_Identifier) then
      begin
        tempVar := TXprVar.Create(loopVarType);
        tmpIdx  := ctx.RegVar(XTree_Identifier(ItemVar).Name, tempVar, FDocPos);
        ctx.Variables.Data[tmpIdx].IsTemporary   := True;
        ctx.Variables.Data[tmpIdx].IsBorrowedRef := True;
        ctx.Variables.Data[tmpIdx].Boxed := HasName(ctx.LambdaNames, XprCase(XTree_Identifier(ItemVar).Name));
      end;

      itemType := Self.YieldExpr.ResType();
    finally
      ctx.StackPosArr[ctx.Scope] := savedStackPos;
      ctx.PopNameScope();
    end;

    arrayType := XType_Array.Create(itemType);
    ctx.AddManagedType(arrayType);
    FResType  := arrayType;
  end;
  Result := inherited;
end;

function XTree_ListComp.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  resultVar:     TXprVar;
  resultStub:    XTree_VarStub;
  resultVarDecl: XTree_VarDecl;
  loopBody:      XTree_ExprList;
  ifGuard:       XTree_If;
  forNode:       XTree_Node;
  yieldBody:     XTree_ExprList;
  colVarName, startVarName, endVarName, varName, uniqueSuffix, resultName, idxName, highVarName, indexVarName, leftVarName: string;
  colVarDecl, startVarDecl, highVarDecl, indexVarDecl, idxVarDecl, endVarDecl, leftVarDecl: XTree_VarDecl;
  loopCond, loopInc, loopInit, itemAssign, yieldAssign: XTree_Node;
  idxInc, capacityExpr: XTree_Node;
  itemType: XType;
begin
  uniqueSuffix := '_lc' + IntToStr(ctx.CodeTotal());
  resultName   := '!result' + uniqueSuffix;
  idxName      := '!idx'    + uniqueSuffix;

  ctx.PushNameScope();
  try
    // -- 1. Hoist inputs and compute capacity before result declaration -----
    if IsRange then
    begin
      // var !start := StartExpr  (hoisted once)
      startVarName := '!start' + uniqueSuffix;
      startVarDecl := XTree_VarDecl.Create(
        startVarName, Self.StartExpr, nil, False, ctx, FDocPos);
      startVarDecl.FSettings := ctx.CurrentSetting(Self.FSettings);
      startVarDecl.Compile(NullResVar, Flags);
      startVarDecl.Free;

      // var !end := EndExpr  (hoisted once)
      endVarName := '!end' + uniqueSuffix;
      endVarDecl := XTree_VarDecl.Create(
        endVarName, Self.EndExpr, nil, False, ctx, FDocPos);
      endVarDecl.FSettings := ctx.CurrentSetting(Self.FSettings);
      endVarDecl.Compile(NullResVar, Flags);
      endVarDecl.Free;

      // capacity = if (!end >= !start) (Int(!end) - Int(!start) + 1) else 0
      capacityExpr := XTree_IfExpr.Create(
        XTree_BinaryOp.Create(
          op_GTE,
          XTree_Identifier.Create(endVarName, ctx, FDocPos),
          XTree_Identifier.Create(startVarName, ctx, FDocPos),
          ctx, FDocPos),
        XTree_BinaryOp.Create(
          op_ADD,
          XTree_BinaryOp.Create(
            op_SUB,
            XTree_TypeCast.Create(ctx.GetType(xtInt), XTree_Identifier.Create(endVarName, ctx, FDocPos), ctx, FDocPos),
            XTree_TypeCast.Create(ctx.GetType(xtInt), XTree_Identifier.Create(startVarName, ctx, FDocPos), ctx, FDocPos),
            ctx, FDocPos),
          XTree_Int.Create('1', ctx, FDocPos),
          ctx, FDocPos),
        XTree_Int.Create('0', ctx, FDocPos),
        ctx, FDocPos);

      // var !left := capacity: the loop counts it down. The loop variable can
      // not tell the end, where that is the highest value of its type.
      leftVarName := '!left' + uniqueSuffix;
      leftVarDecl := XTree_VarDecl.Create(
        leftVarName, capacityExpr, ctx.GetType(xtInt), False, ctx, FDocPos);
      leftVarDecl.FSettings := ctx.CurrentSetting(Self.FSettings);
      leftVarDecl.Compile(NullResVar, Flags);
      leftVarDecl.Free;
      capacityExpr := XTree_Identifier.Create(leftVarName, ctx, FDocPos);
    end
    else
    begin
      // var !col := Collection  (hoisted once)
      colVarName := '!col' + uniqueSuffix;
      colVarDecl := XTree_VarDecl.Create(
        colVarName, Self.Collection, nil, False, ctx, FDocPos);
      colVarDecl.FSettings := ctx.CurrentSetting(Self.FSettings);
      colVarDecl.Compile(NullResVar, Flags);
      colVarDecl.Free;

      // var !h := !col.High()  (hoisted once)
      highVarName := '!h' + uniqueSuffix;
      highVarDecl := XTree_VarDecl.Create(
        highVarName,
        XTree_Invoke.Create(
          XTree_Identifier.Create(HighOf(Self.Collection.ResType()), ctx, FDocPos),
          [], ctx, FDocPos),
        nil, False, ctx, FDocPos);
      XTree_Invoke(highVarDecl.Expr).SelfExpr := XTree_Identifier.Create(colVarName, ctx, Self.Collection.FDocPos);
      highVarDecl.Expr.FSettings.OneBasedStrings := False;
      highVarDecl.FSettings := ctx.CurrentSetting(Self.FSettings);
      highVarDecl.Compile(NullResVar, Flags);
      highVarDecl.Free;

      // capacity = !h + 1  (== collection.Len())
      capacityExpr := XTree_BinaryOp.Create(
        op_ADD,
        XTree_Identifier.Create(highVarName, ctx, FDocPos),
        XTree_Int.Create('1', ctx, FDocPos),
        ctx, FDocPos);
    end;

    // -- 2. Declare result array and pre-allocate to capacity ----------------
    resultVarDecl := XTree_VarDecl.Create(
      resultName, nil, Self.ResType(), False, ctx, FDocPos);
    resultVarDecl.FSettings := ctx.CurrentSetting(Self.FSettings);
    resultVarDecl.Compile(NullResVar, Flags);
    resultVarDecl.Free;

    resultVar  := ctx.GetVar(resultName, FDocPos);
    resultStub := XTree_VarStub.Create(resultVar, ctx, FDocPos);

    // result.SetLen(capacity)
    with XTree_Invoke.Create(
        XTree_Identifier.Create(SYSTEM_NS + 'SetLen', ctx, FDocPos),
        [capacityExpr],
        ctx, FDocPos) do
    try
      SelfExpr  := resultStub;
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Compile(NullResVar, Flags);
    finally
      Free;
    end;

    // -- 3. Declare write index: var !idx := 0 -------------------------------
    idxVarDecl := XTree_VarDecl.Create(
      idxName,
      XTree_Int.Create('0', ctx, FDocPos),
      nil, False, ctx, FDocPos);
    idxVarDecl.FSettings := ctx.CurrentSetting(Self.FSettings);
    idxVarDecl.Compile(NullResVar, Flags);
    idxVarDecl.Free;

    // -- 4. Build yield body: result[!idx] := YieldExpr; !idx += 1 -----------
    yieldAssign := XTree_Assign.Create(op_Asgn,
      XTree_Index.Create(
        XTree_VarStub.Create(resultVar, ctx, FDocPos),
        XTree_Identifier.Create(idxName, ctx, FDocPos),
        ctx, FDocPos),
      Self.YieldExpr,
      ctx, FDocPos);

    idxInc := XTree_Assign.Create(op_Asgn,
      XTree_Identifier.Create(idxName, ctx, FDocPos),
      XTree_BinaryOp.Create(
        op_ADD,
        XTree_Identifier.Create(idxName, ctx, FDocPos),
        XTree_Int.Create('1', ctx, FDocPos),
        ctx, FDocPos),
      ctx, FDocPos);

    // yieldAssign + idxInc as a two-statement body
    yieldBody := XTree_ExprList.Create(
      [yieldAssign, idxInc], ctx, FDocPos);

    // -- 5. Optionally wrap in where(...) guard ------------------------------
    if FilterExpr <> nil then
    begin
      ifGuard  := XTree_If.Create(
        [FilterExpr],
        [yieldBody],
        nil, ctx, FDocPos);
      loopBody := XTree_ExprList.Create(ifGuard, ctx, FDocPos);
    end else
      loopBody := yieldBody;

    loopBody.FSettings := ctx.CurrentSetting(Self.FSettings);

    // -- 6. Build loop -------------------------------------------------------
    if IsRange then
    begin
      varName := XTree_Identifier(Self.ItemVar).Name;

      if DeclareVar then
        loopInit := XTree_VarDecl.Create(
          varName, XTree_Identifier.Create(startVarName, ctx, FDocPos), nil, False, ctx, FDocPos)
      else
        loopInit := XTree_Assign.Create(op_Asgn,
          XTree_Identifier.Create(varName, ctx, FDocPos),
          XTree_Identifier.Create(startVarName, ctx, FDocPos),
          ctx, FDocPos);

      loopCond := XTree_BinaryOp.Create(
        op_GT,
        XTree_Identifier.Create(leftVarName, ctx, FDocPos),
        XTree_Int.Create('0', ctx, FDocPos),
        ctx, FDocPos);

      loopInc := XTree_Assign.Create(op_Asgn,
        XTree_Identifier.Create(varName, ctx, FDocPos),
        XTree_BinaryOp.Create(
          op_ADD,
          XTree_Identifier.Create(varName, ctx, FDocPos),
          XTree_Int.Create('1', ctx, FDocPos),
          ctx, FDocPos),
        ctx, FDocPos);
      loopInc := XTree_ExprList.Create([loopInc,
        XTree_Assign.Create(op_Asgn,
          XTree_Identifier.Create(leftVarName, ctx, FDocPos),
          XTree_BinaryOp.Create(
            op_SUB,
            XTree_Identifier.Create(leftVarName, ctx, FDocPos),
            XTree_Int.Create('1', ctx, FDocPos),
            ctx, FDocPos),
          ctx, FDocPos)], ctx, FDocPos);

      forNode := XTree_For.Create(loopInit, loopCond, loopInc, loopBody, ctx, FDocPos);
      forNode.FSettings := ctx.CurrentSetting(Self.FSettings);
      forNode.Compile(NullResVar, Flags);
      forNode.Free;
    end
    else
    begin
      itemType     := (Self.Collection.ResType() as XType_Array).ItemType;
      indexVarName := '!i' + uniqueSuffix;

      // var !i := 0
      indexVarDecl := XTree_VarDecl.Create(
        indexVarName,
        XTree_Int.Create('0', ctx, FDocPos),
        nil, False, ctx, FDocPos);

      loopCond := XTree_BinaryOp.Create(
        op_LTE,
        XTree_Identifier.Create(indexVarName, ctx, FDocPos),
        XTree_Identifier.Create(highVarName,  ctx, FDocPos),
        ctx, FDocPos);

      loopInc := XTree_Assign.Create(op_Asgn,
        XTree_Identifier.Create(indexVarName, ctx, FDocPos),
        XTree_BinaryOp.Create(
          op_ADD,
          XTree_Identifier.Create(indexVarName, ctx, FDocPos),
          XTree_Int.Create('1', ctx, FDocPos),
          ctx, FDocPos),
        ctx, FDocPos);

      // item assignment
      if Self.ItemVar is XTree_Identifier then
      begin
        varName := XTree_Identifier(Self.ItemVar).Name;
        if DeclareVar then
          itemAssign := XTree_VarDecl.Create(
            varName,
            XTree_Index.Create(
              XTree_Identifier.Create(colVarName, ctx, Self.Collection.FDocPos),
              XTree_Identifier.Create(indexVarName, ctx, FDocPos),
              ctx, FDocPos),
            itemType, False, ctx, FDocPos)
        else
          itemAssign := XTree_Assign.Create(op_Asgn,
            XTree_Identifier.Create(varName, ctx, FDocPos),
            XTree_Index.Create(
              XTree_Identifier.Create(colVarName, ctx, Self.Collection.FDocPos),
              XTree_Identifier.Create(indexVarName, ctx, FDocPos),
              ctx, FDocPos),
            ctx, FDocPos);
      end
      else
        itemAssign := XTree_DestructureDecl.Create(
          XTree_Destructure(Self.ItemVar),
          XTree_Index.Create(
            XTree_Identifier.Create(colVarName, ctx, Self.Collection.FDocPos),
            XTree_Identifier.Create(indexVarName, ctx, FDocPos),
            ctx, FDocPos),
          ctx, FDocPos);

      // Prepend item assignment to loop body
      OpenNodes(loopBody.List, 0, 1);
      loopBody.List[0] := itemAssign;

      forNode := XTree_For.Create(
        indexVarDecl, loopCond, loopInc, loopBody, ctx, FDocPos);
      forNode.FSettings := ctx.CurrentSetting(Self.FSettings);
      forNode.Compile(NullResVar, Flags);
      forNode.Free;
    end;

    // -- 7. Trim result to actual written count -------------------------------
    // result.SetLen(!idx)
    resultStub := XTree_VarStub.Create(resultVar, ctx, FDocPos);
    with XTree_Invoke.Create(
        XTree_Identifier.Create(SYSTEM_NS + 'SetLen', ctx, FDocPos),
        [XTree_Identifier.Create(idxName, ctx, FDocPos)],
        ctx, FDocPos) do
    try
      SelfExpr  := resultStub;
      FSettings := ctx.CurrentSetting(Self.FSettings);
      Compile(NullResVar, Flags);
    finally
      Free;
    end;

    // -- 8. Return result array -----------------------------------------------
    Result := resultVar;
  finally
    ctx.PopNameScope();
  end;
end;


function XTree_ListComp.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  if ItemVar    <> nil then ItemVar.DelayedCompile(Dest, Flags);
  if Collection <> nil then Collection.DelayedCompile(Dest, Flags);
  if StartExpr  <> nil then StartExpr.DelayedCompile(Dest, Flags);
  if EndExpr    <> nil then EndExpr.DelayedCompile(Dest, Flags);
  if FilterExpr <> nil then FilterExpr.DelayedCompile(Dest, Flags);
  if YieldExpr  <> nil then YieldExpr.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_ListComp.Copy(): XTree_Node;
var
  clone: XTree_ListComp;
  cItemVar, cCollection, cStart, cEnd, cFilter, cYield: XTree_Node;
begin
  cItemVar    := nil; if ItemVar    <> nil then cItemVar    := ItemVar.Copy();
  cCollection := nil; if Collection <> nil then cCollection := Collection.Copy();
  cStart      := nil; if StartExpr  <> nil then cStart      := StartExpr.Copy();
  cEnd        := nil; if EndExpr    <> nil then cEnd        := EndExpr.Copy();
  cFilter     := nil; if FilterExpr <> nil then cFilter     := FilterExpr.Copy();
  cYield      := nil; if YieldExpr  <> nil then cYield      := YieldExpr.Copy();
  clone := XTree_ListComp.Create(
    cItemVar, cCollection, cStart, cEnd, cFilter, cYield,
    IsRange, DeclareVar, FContext, FDocPos);
  clone.FSettings := Self.FSettings;
  Result := clone;
end;






// -----------------------------------------------------------------------------
// --- Copy methods ------------------------------------------------------------

{ XTree_ExprList }
function XTree_ExprList.Copy(): XTree_Node;
begin
  Result := XTree_ExprList.Create(CopyNodeArray(Self.List), FContext, FDocPos);
  (Result as XTree_ExprList).DelayedList := CopyNodeArray(Self.DelayedList);
  (Result as XTree_ExprList).NoScope     := Self.NoScope;
  Result.FSettings   := Self.FSettings;
end;

{ XTree_Annotation }
function XTree_Annotation.Copy(): XTree_Node;
begin
  Result := XTree_Annotation.Create(FContext, FDocPos);
  XTree_Annotation(Result).Value      := Value.Copy();
  XTree_Annotation(Result).Identifier := Identifier.Copy();
  Result.FSettings   := Self.FSettings;
end;

{ XTree_VarStub }
function XTree_VarStub.Copy(): XTree_Node;
begin
  Result := XTree_VarStub.Create(Self.VarDecl, FContext, FDocPos);
  Result.FSettings   := Self.FSettings;
end;

function XTree_TextStub.Copy(): XTree_Node;
begin
  Result := XTree_TextStub.Create(Self.VarDecl, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Const }
function XTree_Const.Copy(): XTree_Node;
begin
  // This base method should not be called directly.
  // Descendants will implement the specific Create call.
  Result := inherited Copy();
end;

{ XTree_Bool }
function XTree_Bool.Copy(): XTree_Node;
begin
  Result := XTree_Bool.Create(Self.StrValue, FContext, FDocPos);
  Result.FSettings   := Self.FSettings;
end;

{ XTree_Pointer }
function XTree_Pointer.Copy(): XTree_Node;
begin
  Result := XTree_Pointer.Create(Self.StrValue, FContext, FDocPos);
  Result.FSettings   := Self.FSettings;
end;

{ XTree_Char }
function XTree_Char.Copy(): XTree_Node;
begin
  Result := XTree_Char.Create(Self.StrValue, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Int }
function XTree_Int.Copy(): XTree_Node;
begin
  Result := XTree_Int.Create(Self.StrValue, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Float }
function XTree_Float.Copy(): XTree_Node;
begin
  Result := XTree_Float.Create(Self.StrValue, FContext, FDocPos);
  Result.FSettings   := Self.FSettings;
end;

{ XTree_String }
function XTree_String.Copy(): XTree_Node;
begin
  Result := XTree_String.Create(Self.StrValue, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_ImportUnit }
function XTree_ImportUnit.Copy(): XTree_Node;
begin
  Result := XTree_ImportUnit.Create(Self.UnitPath, Self.UnitAlias, FContext, FDocPos);
  XTree_ImportUnit(Result).UsesUnit := Self.UsesUnit;
  XTree_ImportUnit(Result).ForItself := Self.ForItself;
  XTree_ImportUnit(Result).ResolvedPath := Self.ResolvedPath;
  Result.FSettings   := Self.FSettings;
end;

{ XTree_Identifier }
function XTree_Identifier.Copy(): XTree_Node;
begin
  Result := XTree_Identifier.Create(Self.Name, FContext, FDocPos);
  Result.FSettings   := Self.FSettings;
end;

{ XTree_AutoCallIdent }
function XTree_AutoCallIdent.CallsFunction(): Boolean;
var
  List: TXprVarList;
  M: XType_Method;
  FieldNode: XTree_Node;
  i, k: Int32;
  NoArgs: Boolean;
  T: XType;
begin
  Result := False;
  if ctx.TryResolveWith(Self.Name, FDocPos, FieldNode) then
  begin
    // a method of Self (or of a with subject) that takes no arguments is called
    T := nil;
    T := TryResType(FieldNode);
    FieldNode.Free;
    if (T is XType_Method) and (XType_Method(T).ReturnType <> nil) then
    begin
      M := XType_Method(T);
      for k := Ord(M.TypeMethod) to High(M.Params) do
        if (k > High(M.ParamDefaults)) or (M.ParamDefaults[k] = NullVar) then
          Exit(False);
      Exit(True);
    end;
    Exit;
  end;
  // a variable of the name hides the routines
  List := ctx.GetVarList(Self.Name);
  for i := 0 to List.High do
  begin
    if not (List.Data[i].VarType is XType_Method) then Exit(False);
    M := XType_Method(List.Data[i].VarType);
    if M.TypeMethod or M.ClassMethod or (M.ReturnType = nil) then Continue;
    NoArgs := True;
    for k := 0 to High(M.Params) do
      if (k > High(M.ParamDefaults)) or (M.ParamDefaults[k] = NullVar) then
        NoArgs := False;
    if NoArgs then Exit(True);
  end;
end;

function XTree_AutoCallIdent.AsCall(): XTree_Node;
begin
  Result := XTree_Invoke.Create(XTree_Identifier.Create(Self.Name, FContext, FDocPos), [], FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

function XTree_AutoCallIdent.ResType(): XType;
var Call: XTree_Node;
begin
  if (Self.FResType = nil) and CallsFunction() then
  begin
    Call := AsCall();
    Self.FResType := Call.ResType();
  end;
  Result := inherited;
end;

function XTree_AutoCallIdent.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  if CallsFunction() then
    Result := AsCall().Compile(Dest, Flags)
  else
    Result := inherited;
end;

function XTree_AutoCallIdent.Copy(): XTree_Node;
begin
  Result := XTree_AutoCallIdent.Create(Self.Name, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Destructure }
function XTree_Destructure.Copy(): XTree_Node;
begin
  Result := XTree_Destructure.Create(CopyNodeArray(Self.Targets), FContext, FDocPos);
  Result.FSettings   := Self.FSettings;
end;

{ XTree_NonLocalDecl }
function XTree_NonLocalDecl.Copy(): XTree_Node;
begin
  Result := XTree_NonLocalDecl.Create(CopyIdentNodeList(Self.Variables), FContext, FDocPos);
  Result.FSettings   := Self.FSettings;
end;

{ XTree_VarDecl }
function XTree_VarDecl.Copy(): XTree_Node;
var
  NewExpr, ComputeType: XTree_Node;
begin
  if Self.Expr <> nil then NewExpr := Self.Expr.Copy else NewExpr := nil;
  Result := XTree_VarDecl.Create(CopyIdentNodeList(Self.Variables), NewExpr, Self.VarType, Self.IsConst, FContext, FDocPos);
  (Result as XTree_VarDecl).IsTypeOf := Self.IsTypeOf;
  (Result as XTree_VarDecl).Visibility := Self.Visibility;
  (Result as XTree_VarDecl).UnitWide := Self.UnitWide;
  (Result as XTree_VarDecl).HostName := Self.HostName;

  if (Self.VarType <> nil) and (Self.VarType.TypeOfExpr <> nil) then
  begin
    ComputeType := XTree_Node(Self.VarType.TypeOfExpr).Copy();
    (Result as XTree_VarDecl).VarType := XType.Create(xtUnknown);
    (Result as XTree_VarDecl).VarType.TypeOfExpr := ComputeType;
  end;

  Result.FSettings := Self.FSettings;
end;

{ XTree_DestructureDecl }
function XTree_DestructureDecl.Copy(): XTree_Node;
begin
  Result := XTree_DestructureDecl.Create(Self.Pattern.Copy as XTree_Destructure, Self.Expression.Copy, FContext, FDocPos);
  Result.FSettings   := Self.FSettings;
end;

{ XTree_InitializerList }
function XTree_InitializerList.Copy(): XTree_Node;
begin
  Result := XTree_InitializerList.Create(CopyNodeArray(Self.Items), FContext, FDocPos);
  XTree_InitializerList(Result).MayBeShort := MayBeShort;
  XTree_InitializerList(Result).Names := System.Copy(Names);
  Result.FSettings   := Self.FSettings;
end;

{ XTree_TypeCast }
function XTree_TypeCast.Copy(): XTree_Node;
begin
  Result := XTree_TypeCast.Create(Self.TargetType, Self.Expression.Copy, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_ClassDecl }
function XTree_ClassDecl.Copy(): XTree_Node;
var clone: XTree_ClassDecl;
begin
  clone := XTree_ClassDecl.Create(Self.ClassDeclName, Self.ParentName,
             CopyNodeArray(Self.TypeDecls), CopyNodeArray(Self.Fields), CopyNodeArray(Self.Methods), FContext, FDocPos);
  clone.TypeParams          := Self.TypeParams;
  clone.TypeConstraints     := Self.TypeConstraints;
  clone.ParentExplicitTypes := System.Copy(Self.ParentExplicitTypes);
  clone.IsForwardDecl       := Self.IsForwardDecl;
  clone.IsInterface         := Self.IsInterface;
  clone.GUID                := Self.GUID;
  clone.Interfaces          := Self.Interfaces;
  clone.FSettings           := Self.FSettings;
  Result := clone;
end;

{ XTree_ClassCreate }
function XTree_ClassCreate.Copy(): XTree_Node;
var NewNode: XTree_ClassCreate;
begin
  NewNode := XTree_ClassCreate.Create(Self.ClassIdent, CopyNodeArray(Self.Args), FContext, FDocPos);
  NewNode.ClassTyp           := Self.ClassTyp;
  NewNode.ExplicitTypeParams := Self.ExplicitTypeParams;
  NewNode.CtorName           := Self.CtorName;
  if Self.ClassExpr <> nil then NewNode.ClassExpr := Self.ClassExpr.Copy();
  Result := NewNode;
  Result.FSettings := Self.FSettings;
end;

{ XTree_DynCast }
function XTree_DynCast.Copy(): XTree_Node;
begin
  Result := XTree_DynCast.Create(Self.Expression.Copy, Self.TargetTypeNode.Copy, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_TypeIs }
function XTree_TypeIs.Copy(): XTree_Node;
begin
  Result := XTree_TypeIs.Create(Self.Expression.Copy, Self.TargetTypeNode.Copy, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_IfExpr }
function XTree_IfExpr.Copy(): XTree_Node;
begin
  Result := XTree_IfExpr.Create(Self.Condition.Copy, Self.ThenExpr.Copy, Self.ElseExpr.Copy, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_NamedArg }
function XTree_NamedArg.Copy(): XTree_Node;
var v: XTree_Node;
begin
  v := nil;
  if Value <> nil then v := Value.Copy();
  Result := XTree_NamedArg.Create(ArgName, v, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Return }
function XTree_Return.Copy(): XTree_Node;
var
  NewExpr: XTree_Node;
begin
  if Self.Expr <> nil then NewExpr := Self.Expr.Copy else NewExpr := nil;
  Result := XTree_Return.Create(NewExpr, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Break }
function XTree_Break.Copy(): XTree_Node;
var N: XTree_Break;
begin
  N := XTree_Break.Create(FContext, FDocPos);
  N.FSettings := Self.FSettings;
  N.LabelName := Self.LabelName;
  Result := N;
end;

{ XTree_Continue }
function XTree_Continue.Copy(): XTree_Node;
var N: XTree_Continue;
begin
  N := XTree_Continue.Create(FContext, FDocPos);
  N.FSettings := Self.FSettings;
  N.LabelName := Self.LabelName;
  Result := N;
end;

{ XTree_Function }
function XTree_Function.Copy(): XTree_Node;
var
  NewNode:     XTree_Function;
  copiedArgs:  XTypeArray;
  Body:        XTree_ExprList;
  i:           Int32;
begin
  // Deep-copy ArgTypes so specialization can overwrite them
  // without mutating the template's shared array.
  SetLength(copiedArgs, Length(Self.ArgTypes));
  for i := 0 to High(Self.ArgTypes) do
    copiedArgs[i] := Self.ArgTypes[i];

  // a forward declaration (a header in a generic class) has no body
  if Self.ProgramBlock <> nil then
    Body := Self.ProgramBlock.Copy as XTree_ExprList
  else
    Body := nil;
  NewNode := XTree_Function.Create(Self.Name, Self.ArgNames, Self.ArgPass, copiedArgs, Self.RetType, Body, FContext, FDocPos);
  NewNode.IsNested       := Self.IsNested;
  NewNode.SingleExpression := Self.SingleExpression;
  NewNode.Extra          := Self.Extra;
  NewNode.SelfType       := Self.SelfType;
  NewNode.TypeName       := Self.TypeName;
  NewNode.InternalFlags  := Self.InternalFlags;
  NewNode.Annotations    := Self.Annotations;
  NewNode.TypeParams     := Self.TypeParams;
  NewNode.TypeConstraints:= Self.TypeConstraints;
  NewNode.ArgDefaults    := CopyNodeArray(Self.ArgDefaults);
  NewNode.isProperty     := Self.isProperty;
  NewNode.ReadsField     := Self.ReadsField;
  NewNode.isConstructor  := Self.isConstructor;
  NewNode.Visibility     := Self.Visibility;
  NewNode.isStatic       := Self.isStatic;
  NewNode.CallingConvention := Self.CallingConvention;
  NewNode.IsForwardDecl  := Self.IsForwardDecl;
  NewNode.IsImplementation := Self.IsImplementation;

  Result := NewNode;
end;

{ XTree_GenericFunction }
function XTree_GenericFunction.Copy(): XTree_Node;
begin
  Result := XTree_GenericFunction.Create(Self.GenericFunction.Copy, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Field }
function XTree_Field.Copy(): XTree_Node;
begin
  Result := XTree_Field.Create(Self.Left.Copy, Self.Right.Copy, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Invoke }
function XTree_Invoke.Copy(): XTree_Node;
var
  NewSelf: XTree_Node;
  NewNode: XTree_Invoke;
begin
  if Self.SelfExpr <> nil then NewSelf := Self.SelfExpr.Copy else NewSelf := nil;
  NewNode := XTree_Invoke.Create(Self.Method.Copy, CopyNodeArray(Self.Args), FContext, FDocPos);
  NewNode.SelfExpr := NewSelf;
  NewNode.SpecializeResType  := Self.SpecializeResType;
  NewNode.ExplicitTypeParams := System.Copy(Self.ExplicitTypeParams);
  NewNode.PropertyAccess     := Self.PropertyAccess;
  Result := NewNode;
  Result.FSettings := Self.FSettings;
end;

{ XTree_InheritedCall }
function XTree_InheritedCall.Copy(): XTree_Node;
var
  NewSelf: XTree_Node;
  NewNode: XTree_InheritedCall;
begin
  if Self.SelfExpr <> nil then NewSelf := Self.SelfExpr.Copy else NewSelf := nil;
  NewNode := XTree_InheritedCall.Create(CopyNodeArray(Self.Args), FContext, FDocPos);
  NewNode.SelfExpr := NewSelf;
  NewNode.InhMethod := Self.InhMethod;
  Result := NewNode;
  Result.FSettings := Self.FSettings;
end;

{ XTree_Index }
function XTree_Index.Copy(): XTree_Node;
var
  i: Int32;
  NewNode: XTree_Index;
  newIndices: XNodeArray;
begin
  SetLength(newIndices, length(self.Indices));
  for i:=0 to High(self.Indices) do
    newIndices[i] := self.Indices[i].Copy();

  NewNode := XTree_Index.Create(Self.Expr.Copy, newIndices, FContext, FDocPos);
  NewNode.ForceTypeSize := Self.ForceTypeSize;
  NewNode.FOneBasedDone := Self.FOneBasedDone;
  NewNode.SourceIndex   := Self.SourceIndex;
  NewNode.FSettings := Self.FSettings;
  Result := NewNode;
  Result.FSettings := Self.FSettings;
end;

{ XTree_If }
function XTree_If.Copy(): XTree_Node;
var
  NewElse: XTree_ExprList;
begin
  if Self.ElseBody <> nil then NewElse := Self.ElseBody.Copy as XTree_ExprList else NewElse := nil;
  Result := XTree_If.Create(CopyNodeArray(Self.Conditions), CopyNodeArray(Self.Bodys), NewElse, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Case }
function XTree_Case.Copy(): XTree_Node;
var
  NewBranches: TCaseBranchArray;
  NewElse: XTree_Node;
  i: Int32;
begin
  SetLength(NewBranches, Length(Self.Branches));
  for i := 0 to High(Self.Branches) do
  begin
    NewBranches[i].Labels.Init(Branches[i].Labels.RawOfManaged());
    NewBranches[i].Body := Branches[i].Body.Copy;
  end;
  if Self.ElseBody <> nil then NewElse := Self.ElseBody.Copy else NewElse := nil;
  Result := XTree_Case.Create(Self.Expression.Copy, NewBranches, NewElse, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_While }
function XTree_While.Copy(): XTree_Node;
begin
  Result := XTree_While.Create(Self.Condition.Copy, Self.Body.Copy as XTree_ExprList, FContext, FDocPos);
end;

{ XTree_Raise }
function XTree_Raise.Copy(): XTree_Node;
begin
  if Self.ExceptionObject <> nil then
    Result := XTree_Raise.Create(Self.ExceptionObject.Copy, FContext, FDocPos)
  else
    Result := XTree_Raise.Create(nil, FContext, FDocPos);
  XTree_Raise(Result).AllowText := Self.AllowText;
  Result.FSettings := Self.FSettings;
end;

{ XTree_Try }
function XTree_Try.Copy(): XTree_Node;
var
  NewHandlers: TExceptionHandlerArray;
  NewElse: XTree_Node;
  i: Int32;
begin
  SetLength(NewHandlers, Length(Self.Handlers));
  for i := 0 to High(Self.Handlers) do
  begin
    NewHandlers[i].VarName := Self.Handlers[i].VarName;
    NewHandlers[i].ExceptionType := Self.Handlers[i].ExceptionType;
    NewHandlers[i].Body := Self.Handlers[i].Body.Copy;
  end;
  if Self.ElseBody <> nil then NewElse := Self.ElseBody.Copy else NewElse := nil;
  Result := XTree_Try.Create(Self.TryBody.Copy as XTree_ExprList, NewHandlers, NewElse, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_For }
function XTree_For.Copy(): XTree_Node;
var
  NewEntry, NewCond, NewLoop: XTree_Node;
begin
  if Self.EntryStmt <> nil then NewEntry := Self.EntryStmt.Copy else NewEntry := nil;
  if Self.Condition <> nil then NewCond := Self.Condition.Copy else NewCond := nil;
  if Self.LoopStmt <> nil then NewLoop := Self.LoopStmt.Copy else NewLoop := nil;
  Result := XTree_For.Create(NewEntry, NewCond, NewLoop, Self.Body.Copy as XTree_ExprList, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_ForIn }
function XTree_ForIn.Copy(): XTree_Node;
begin
  Result := XTree_ForIn.Create(
    Self.ItemVar.Copy(),
    Self.Collection.Copy(),
    Self.DeclareIdent,
    Self.Body.Copy as XTree_ExprList,
    FContext,
    FDocPos
  );
  Result.FSettings   := Self.FSettings;
end;

{ XTree_Repeat }
function XTree_Repeat.Copy(): XTree_Node;
begin
  Result := XTree_Repeat.Create(Self.Condition.Copy, Self.Body.Copy as XTree_ExprList, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_UnaryOp }
function XTree_UnaryOp.Copy(): XTree_Node;
begin
  Result := XTree_UnaryOp.Create(Self.OP, Self.Left.Copy, FContext, FDocPos);
  XTree_UnaryOp(Result).RoutineIsAddr := Self.RoutineIsAddr;
  XTree_UnaryOp(Result).ProcVarIsAddr := Self.ProcVarIsAddr;
  Result.FSettings := Self.FSettings;
end;

{ XTree_DualNot }
constructor XTree_DualNot.Create(ALeft: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(op_NOT, ALeft, ACTX, DocPos);
end;

function XTree_DualNot.ResType(): XType;
var leftType: XType;
begin
  // Settle the operator once the operand type is known, then let the
  // plain unary node do the rest.
  if (FResType = nil) and (Self.OP = op_NOT) and (Self.Left <> nil) then
  begin
    Self.Left := AsValue(Self.Left);
    leftType := Self.Left.ResType();
    if (leftType <> nil) and (leftType.BaseType in XprIntTypes) then
      Self.OP := op_INV;
  end;
  Result := inherited ResType();
end;

function XTree_DualNot.Copy(): XTree_Node;
begin
  Result := XTree_DualNot.Create(Self.Left.Copy, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Truthy }
constructor XTree_Truthy.Create(AExpr: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Expr := AExpr;
end;

function XTree_Truthy.ResType(): XType;
begin
  Result := ctx.GetType(xtBool);
end;

function XTree_Truthy.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var T: XType; Test: XTree_Node;
begin
  Expr := AsValue(Expr);
  T := Expr.ResType();
  if (T = nil) or (T.BaseType in XprBoolTypes) or not ((T.BaseType in XprIntTypes) or (T.BaseType = xtPointer)) then
    Exit(Expr.Compile(Dest, Flags)); // Bool, or let the consumer report the type

  if T.BaseType = xtPointer then
    Test := XTree_BinaryOp.Create(op_NEQ, Expr, XTree_Pointer.Create('nil', ctx, FDocPos), ctx, FDocPos)
  else
    Test := XTree_BinaryOp.Create(op_NEQ, Expr, XTree_Int.Create('0', ctx, FDocPos), ctx, FDocPos);
  Test.FSettings := Self.FSettings;
  Result := Test.Compile(Dest, Flags);
end;

function XTree_Truthy.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := Expr.DelayedCompile(Dest, Flags);
end;

function XTree_Truthy.Copy(): XTree_Node;
begin
  Result := XTree_Truthy.Create(Self.Expr.Copy, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_ShadowedCall }
constructor XTree_ShadowedCall.Create(const AName: string; AArgs: XNodeArray; ASelf: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Name := AName;
  Self.Args := AArgs;
  Self.SelfExpr := ASelf;
end;

function XTree_ShadowedCall.Shadowed(): TXprVar;
var
  Current: XType;
  List: TXprVarList;
  i: Int32;
  SeenCurrent: Boolean;
begin
  Result := NullResVar;
  Current := ctx.GetCurrentMethod();
  if not (Current is XType_Method) then
    ctx.RaiseException('`inherited` outside a routine', FDocPos);

  // newest first: skip down to the routine being compiled, then take the
  // next one with the same signature
  List := ctx.GetVarList(Name);
  SeenCurrent := False;
  for i := 0 to List.High do
  begin
    if List.Data[i].VarType = Current then
    begin
      SeenCurrent := True;
      Continue;
    end;
    if SeenCurrent and (List.Data[i].VarType is XType_Method) and
       XType_Method(List.Data[i].VarType).Equals(Current) then
      Exit(List.Data[i]);
  end;
  ctx.RaiseExceptionFmt('No earlier `%s` with this signature for `inherited` to call', [Name], FDocPos);
end;

function XTree_ShadowedCall.ResType(): XType;
var V: TXprVar;
begin
  if FResType <> nil then Exit(FResType);
  V := Shadowed();
  FResType := XType_Method(V.VarType).ReturnType;
  Result := FResType;
end;

function XTree_ShadowedCall.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  Call: XTree_Invoke;
begin
  Call := XTree_Invoke.Create(XTree_VarStub.Create(Shadowed(), ctx, FDocPos), Args, ctx, FDocPos);
  Call.SelfExpr := SelfExpr;
  Call.FSettings := Self.FSettings;
  try
    Result := Call.Compile(Dest, Flags);
  finally
    Call.Free;
  end;
end;

function XTree_ShadowedCall.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i: Int32;
begin
  for i := 0 to High(Args) do
    Args[i].DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_ShadowedCall.Copy(): XTree_Node;
var S: XTree_Node;
begin
  S := nil;
  if SelfExpr <> nil then S := SelfExpr.Copy();
  Result := XTree_ShadowedCall.Create(Name, CopyNodeArray(Args), S, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_AddAssign }
constructor XTree_AddAssign.Create(ALeft, ARight: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Left  := ALeft;
  Right := ARight;
end;

function XTree_AddAssign.IsAppend(): Boolean;
var LT, RT: XType;
begin
  Result := False;
  LT := Left.ResType();
  if not (LT is XType_Array) or (LT is XType_String) or (LT.BaseType <> xtArray) then Exit;
  RT := Right.ResType();
  if RT = nil then Exit;
  // arr += otherArr stays a concatenation
  if (RT is XType_Array) and not (XType_Array(LT).ItemType is XType_Array) then Exit;
  Result := XType_Array(LT).ItemType.CanAssign(RT);
end;

function XTree_AddAssign.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var Call: XTree_Invoke; LT: XType; Items: XTree_Node; Tmp: TXprVar;

  // map.Value['a'] += x, for a property that gives an array: x goes to what was
  // read, which is then written. nil when Left is something else.
  function PropertyTarget(): XTree_Node;
  var
    Prop: XTree_Node;
    Indices: XNodeArray;
    Types: XTypeArray;
    Read: TXprVar;
    i: Int32;
  begin
    Result  := nil;
    Prop    := Left;
    Indices := nil;
    if Left is XTree_Index then
    begin
      Prop    := XTree_Index(Left).Expr;
      Indices := XTree_Index(Left).Indices;
    end;
    if not ((Prop is XTree_Field) and (XTree_Field(Prop).Right is XTree_Identifier)) then Exit;
    SetLength(Types, Length(Indices));
    for i := 0 to High(Indices) do
      Types[i] := Indices[i].ResType();
    Read := ctx.ResolveMethod(XTree_Identifier(XTree_Field(Prop).Right).Name, Types,
                              XTree_Field(Prop).Left.ResType(), nil, [], FDocPos);
    if not (Read.VarType is XType_Method) or (XType_Method(Read.VarType).AccessStyle <> mtRead) then Exit;
    if Indices = nil then Exit(Left);

    // an index is worked out once
    Indices := System.Copy(Indices);
    for i := 0 to High(Indices) do
      if not (Indices[i] is XTree_Const) then
        Indices[i] := XTree_VarStub.Create(Indices[i].Compile(NullResVar, Flags).IfRefDeref(ctx), ctx, FDocPos);
    Result := XTree_Index.Create(Prop, Indices, ctx, FDocPos);
    Result.FSettings := Left.FSettings;
  end;

  procedure AppendToProperty(Target: XTree_Node);
  var
    Value: XTree_VarStub;
    Kept: TXprVar;
  begin
    // a variable, not a temp: it counts as an owner of the array it holds
    Kept  := ctx.RegVar('%append' + IntToStr(ctx.Variables.Size), LT, FDocPos);
    Value := XTree_VarStub.Create(Kept, ctx, FDocPos);
    with XTree_Assign.Create(op_Asgn, Value, Target, ctx, FDocPos) do
    begin
      FSettings := Self.FSettings;
      Compile(NullResVar, Flags);
    end;
    Call := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Append', ctx, FDocPos), [Right], ctx, FDocPos);
    Call.SelfExpr  := Value;
    Call.FSettings := Self.FSettings;
    Call.Compile(NullResVar, Flags);
    with XTree_Assign.Create(op_Asgn, Target, Value, ctx, FDocPos) do
    begin
      FSettings := Self.FSettings;
      Compile(NullResVar, Flags);
    end;
  end;

  function ListOfLists(L: XTree_InitializerList): Boolean;
  var i: Int32;
  begin
    Result := Length(L.Items) > 0;
    for i := 0 to High(L.Items) do
      if not (L.Items[i] is XTree_InitializerList) then Exit(False);
  end;

begin
  LT := Left.ResType();
  // arr += [x, y]: the list is an array of arr's own type, and the two concatenate
  Items := Right;
  // points += [x, y]: a list of plain values next to an array of records is one record
  if (LT is XType_Array) and not (LT is XType_String) and (LT.BaseType = xtArray) and
     (Right is XTree_InitializerList) and (XType_Array(LT).ItemType is XType_Record) and
     not ListOfLists(XTree_InitializerList(Right)) then
  begin
    Right.SetResTypeHint(XType_Array(LT).ItemType);
    Tmp := Right.Compile(ctx.GetTempVar(XType_Array(LT).ItemType), Flags);
    Call := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Append', ctx, FDocPos),
                                [XTree_VarStub.Create(Tmp, ctx, FDocPos)], ctx, FDocPos);
    Call.SelfExpr := Left;
    Call.FSettings := Self.FSettings;
    Call.Compile(NullResVar, Flags);
    Exit(NullResVar);
  end;
  if (LT is XType_Array) and not (LT is XType_String) and (LT.BaseType = xtArray) and
     ((Right is XTree_InitializerList) or (Right is XTree_RangeList)) then
  begin
    // built straight into an array of arr's type, as `arr := [..]` would be
    Right.SetResTypeHint(LT);
    Tmp := Right.Compile(ctx.GetTempVar(LT), Flags);
    Items := XTree_VarStub.Create(Tmp, ctx, FDocPos);
  end;
  if (LT is XType_Array) and not (LT is XType_String) and (LT.BaseType = xtArray) and
     (Items.ResType() <> nil) and LT.Equals(Items.ResType()) and
     (not (XType_Array(LT).ItemType is XType_Array) or (XType_Array(LT).ItemType is XType_String) or
      not (Right is XTree_InitializerList)) then
  begin
    Call := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Concat', ctx, FDocPos), [Items], ctx, FDocPos);
    Call.SelfExpr := Left;
    Call.FSettings := Self.FSettings;
    with XTree_Assign.Create(op_Asgn, Left, Call, ctx, FDocPos) do
    begin
      FSettings := Self.FSettings;
      Compile(NullResVar, Flags);
    end;
    Exit(NullResVar);
  end;
  if IsAppend() then
  begin
    Items := PropertyTarget();
    if Items <> nil then
    begin
      AppendToProperty(Items);
      Exit(NullResVar);
    end;
    Call := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Append', ctx, FDocPos), [Right], ctx, FDocPos);
    Call.SelfExpr := Left;
    Call.FSettings := Self.FSettings;
    Call.Compile(NullResVar, Flags);
    Exit(NullResVar);
  end;
  if FAsPlusAssign = nil then
  begin
    FAsPlusAssign := XTree_Assign.Create(op_Asgn, Left,
                       XTree_BinaryOp.Create(op_ADD, Left, Right, ctx, FDocPos), ctx, FDocPos);
    FAsPlusAssign.FSettings := Self.FSettings;
  end;
  Result := FAsPlusAssign.Compile(Dest, Flags);
end;

function XTree_AddAssign.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Left.DelayedCompile(Dest, Flags);
  Right.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_AddAssign.Copy(): XTree_Node;
begin
  Result := XTree_AddAssign.Create(Left.Copy(), Right.Copy(), FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_OpAssign }
constructor XTree_OpAssign.Create(AOP: EOperator; ALeft, ARight: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  OP    := AOP;
  Left  := ALeft;
  Right := ARight;
end;

function XTree_OpAssign.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  Name: string;
  Method: TXprVar;
  LT: XType;
begin
  Name := AssignOperatorFuncName(OP);
  LT := Left.ResType();
  // recs += [x, y], for an array of records: the list is one of its records or
  // several, which XTree_AddAssign tells apart. Alone it has no type to look up.
  if (ctx.GetVarList(Name).Size > 0) and
     not ((OP = op_ADD) and (Right is XTree_InitializerList) and (LT is XType_Array) and
          (XType_Array(LT).ItemType is XType_Record)) then
  begin
    // p += [1, 2], for p a record
    if (Right is XTree_InitializerList) and (LT is XType_Record) then
      Right.SetResTypeHint(LT);
    Method := ctx.ResolveMethod(Name, [LT, Right.ResType()], nil, nil, [], FDocPos);
    if Method <> NullResVar then
    begin
      with XTree_Invoke.Create(XTree_VarStub.Create(Method, ctx, FDocPos), [Left, Right], ctx, FDocPos) do
      begin
        FSettings := Self.FSettings;
        Compile(NullResVar, Flags);
      end;
      Exit(NullResVar);
    end;
  end;

  if FPlain = nil then
  begin
    if OP = op_ADD then
      FPlain := XTree_AddAssign.Create(Left, Right, ctx, FDocPos)
    else
      FPlain := XTree_Assign.Create(op_Asgn, Left, XTree_BinaryOp.Create(OP, Left, Right, ctx, FDocPos), ctx, FDocPos);
    FPlain.FSettings := Self.FSettings;
  end;
  Result := FPlain.Compile(Dest, Flags);
end;

function XTree_OpAssign.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Left.DelayedCompile(Dest, Flags);
  Right.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_OpAssign.Copy(): XTree_Node;
begin
  Result := XTree_OpAssign.Create(OP, Left.Copy(), Right.Copy(), FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_InRanges }
constructor XTree_InRanges.Create(ALeft: XTree_Node; ALo, AHi: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Left := ALeft;
  Self.Lo := ALo;
  Self.Hi := AHi;
end;

function XTree_InRanges.ResType(): XType;
begin
  Result := ctx.GetType(xtBool);
end;

function XTree_InRanges.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i: Int32;
  Subject: TXprVar;
  Cond, Sub: XTree_Node;

  function Stub(): XTree_Node;
  begin
    Result := XTree_VarStub.Create(Subject, ctx, FDocPos);
    Result.FSettings := Self.FSettings;
  end;

  function Bin(Op: EOperator; L, R: XTree_Node): XTree_Node;
  begin
    Result := XTree_BinaryOp.Create(Op, L, R, ctx, FDocPos);
    Result.FSettings := Self.FSettings;
  end;

  function AsChar(Node: XTree_Node): XTree_Node;
  begin
    Result := Node;
    if (Node is XTree_String) and (Length(XTree_String(Node).StrValue) = 1) then
      Result := XTree_Char.Create(XTree_String(Node).StrValue, ctx, Node.FDocPos);
  end;

begin
  if Left = nil then
    ctx.RaiseException('A set with ranges is only supported on the right of `in`', FDocPos);
  if Length(Lo) = 0 then
    Exit(XTree_Bool.Create('False', ctx, FDocPos).Compile(Dest, Flags));

  Subject := Left.Compile(NullResVar, Flags);
  if Subject = NullResVar then
    ctx.RaiseException('Left operand of `in` failed to compile', Left.FDocPos);

  // Express: 'a' is a text, unless a character is expected
  if Subject.VarType.BaseType in XprCharTypes then
    for i := 0 to High(Lo) do
    begin
      Lo[i] := AsChar(Lo[i]);
      Hi[i] := AsChar(Hi[i]);
    end;

  Cond := nil;
  for i := 0 to High(Lo) do
  begin
    if Hi[i] = nil then
      Sub := Bin(op_EQ, Stub(), Lo[i])
    else
      Sub := Bin(op_AND, Bin(op_GTE, Stub(), Lo[i]), Bin(op_LTE, Stub(), Hi[i]));
    if Cond = nil then Cond := Sub
    else Cond := Bin(op_OR, Cond, Sub);
  end;
  Result := Cond.Compile(Dest, Flags);
end;

function XTree_InRanges.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i: Int32;
begin
  if Left <> nil then Left.DelayedCompile(Dest, Flags);
  for i := 0 to High(Lo) do
  begin
    Lo[i].DelayedCompile(Dest, Flags);
    if Hi[i] <> nil then Hi[i].DelayedCompile(Dest, Flags);
  end;
  Result := NullResVar;
end;

function XTree_InRanges.Copy(): XTree_Node;
var i: Int32; L, H: XNodeArray;
begin
  SetLength(L, Length(Lo)); SetLength(H, Length(Hi));
  for i := 0 to High(Lo) do
  begin
    L[i] := Lo[i].Copy;
    if Hi[i] <> nil then H[i] := Hi[i].Copy else H[i] := nil;
  end;
  if Left <> nil then Result := XTree_InRanges.Create(Left.Copy, L, H, FContext, FDocPos)
  else Result := XTree_InRanges.Create(nil, L, H, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_FieldOrCall }
// x.M with no field M on x's type: a call of x's parameterless method M
function XTree_FieldOrCall.AsCall(): XTree_Invoke;
var T, FT: XType; N: string; F: TXprVar;
begin
  Result := nil;
  if FDecided then Exit(FCall);
  FDecided := True;
  if not (Right is XTree_Identifier) then Exit;
  N := XTree_Identifier(Right).Name;
  T := Left.ResType();
  if T = nil then Exit;
  if (T is XType_Record) and (XType_Record(T).FieldType(N) <> nil) then Exit;
  if (T is XType_Class) and (XType_Class(T).FieldType(N) <> nil) then Exit;
  FCall := XTree_Invoke.Create(XTree_Identifier.Create(N, ctx, FDocPos), [], ctx, FDocPos);
  FCall.SelfExpr := Left;
  FCall.FSettings := Self.FSettings;
  // only when such a method exists, and is not a property (XTree_Field reads those)
  try
    if not FCall.ResolveMethod(F, FT) then FCall := nil
    else if (FT is XType_Method) and (XType_Method(FT).AccessStyle <> mtMethod) then FCall := nil
    else if FCall.ResType() = nil then FCall := nil;
  except
    FCall := nil;
  end;
  Result := FCall;
end;

function XTree_FieldOrCall.ResType(): XType;
begin
  if AsCall() <> nil then Exit(FCall.ResType());
  Result := inherited ResType();
end;

function XTree_FieldOrCall.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  if AsCall() <> nil then Exit(FCall.Compile(Dest, Flags));
  Result := inherited Compile(Dest, Flags);
end;

function XTree_FieldOrCall.CompileLValue(Dest: TXprVar): TXprVar;
begin
  if AsCall() <> nil then Exit(FCall.Compile(Dest, []));
  Result := inherited CompileLValue(Dest);
end;

function XTree_FieldOrCall.Copy(): XTree_Node;
begin
  Result := XTree_FieldOrCall.Create(Left.Copy(), Right.Copy(), FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_RangeList }
constructor XTree_RangeList.Create(ALo, AHi: XNodeArray; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Lo := ALo;
  Self.Hi := AHi;
end;

// The set type of the literal: the one its context asks for, else a set of its
// first element's type.
function XTree_RangeList.ResType(): XType;
var
  Elem: XType;
begin
  if FResTypeHint is XType_Set then Exit(FResTypeHint);
  if (FResTypeHint is XType_Array) and not (FResTypeHint is XType_String) then Exit(FResTypeHint);
  if FResType <> nil then Exit(FResType);
  if Length(Lo) = 0 then
    ctx.RaiseException('Cannot infer the type of an empty set `[]`', FDocPos);

  Elem := Lo[0].ResType();
  if (Elem = nil) or not ((Elem.BaseType in XprOrdinalTypes) or (Elem.BaseType = xtBool)) then
    ctx.RaiseExceptionFmt('A set holds ordinals, not `%s`', [Elem.ToString()], FDocPos);

  FResType := ctx.NewSetType(Elem, 0, 255, FDocPos);
  Result := FResType;
end;

function XTree_RangeList.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i: Int32;
  T: XType;
  Call: XTree_Invoke;
begin
  T := Self.ResType();
  if (Dest <> NullResVar) and ((Dest.VarType is XType_Set) or
     ((Dest.VarType is XType_Array) and not (Dest.VarType is XType_String))) then
  begin
    Result := Dest;
    T := Dest.VarType;
  end else
  begin
    Result := ctx.GetTempVar(T);
    Self.Emit(GetInstr(icFILL, [Result, Immediate(T.Size()), Immediate(0)]), FDocPos);
  end;

  // as an array: append each element and range in turn
  if T is XType_Array then
  begin
    if Dest = Result then
      with XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'SetLen', ctx, FDocPos), [XTree_Int.Create('0', ctx, FDocPos)], ctx, FDocPos) do
      try
        SelfExpr := XTree_VarStub.Create(Result, ctx, FDocPos);
        Compile(NullResVar, Flags);
      finally
        Free;
      end;
    for i := 0 to High(Lo) do
    begin
      if (i <= High(Hi)) and (Hi[i] <> nil) then
        Call := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + '__appendrange__', ctx, FDocPos), [Lo[i], Hi[i]], ctx, FDocPos)
      else
        Call := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Append', ctx, FDocPos), [Lo[i]], ctx, FDocPos);
      Call.FSettings := Self.FSettings;
      Call.SelfExpr := XTree_VarStub.Create(Result, ctx, FDocPos);
      try
        Call.Compile(NullResVar, Flags);
      finally
        Call.Args := nil;
        Call.Free;
      end;
    end;
    Exit;
  end;

  if Dest = Result then
    Self.Emit(GetInstr(icFILL, [Result, Immediate(T.Size()), Immediate(0)]), FDocPos);

  for i := 0 to High(Lo) do
  begin
    Lo[i] := AsSetElem(Lo[i], T);
    if (i <= High(Hi)) and (Hi[i] <> nil) then Hi[i] := AsSetElem(Hi[i], T);
    if (i <= High(Hi)) and (Hi[i] <> nil) then
      Call := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'IncludeRange', ctx, FDocPos), [Lo[i], Hi[i]], ctx, FDocPos)
    else
      Call := XTree_Invoke.Create(XTree_Identifier.Create(SYSTEM_NS + 'Include', ctx, FDocPos), [Lo[i]], ctx, FDocPos);
    Call.FSettings := Self.FSettings;
    Call.SelfExpr := XTree_VarStub.Create(Result, ctx, FDocPos);
    try
      Call.Compile(NullResVar, Flags);
    finally
      Call.Args := nil;
      Call.Free;
    end;
  end;
end;

function XTree_RangeList.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var i: Int32;
begin
  for i := 0 to High(Lo) do
  begin
    Lo[i].DelayedCompile(Dest, Flags);
    if (i <= High(Hi)) and (Hi[i] <> nil) then Hi[i].DelayedCompile(Dest, Flags);
  end;
  Result := NullResVar;
end;

function XTree_RangeList.CompileLValue(Dest: TXprVar): TXprVar;
begin
  Result := Self.Compile(Dest, []);
end;

function XTree_RangeList.Copy(): XTree_Node;
var i: Int32; L, H: XNodeArray;
begin
  SetLength(L, Length(Lo)); SetLength(H, Length(Lo));
  for i := 0 to High(Lo) do
  begin
    L[i] := Lo[i].Copy;
    if (i <= High(Hi)) and (Hi[i] <> nil) then H[i] := Hi[i].Copy else H[i] := nil;
  end;
  Result := XTree_RangeList.Create(L, H, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_BinaryOp }
function XTree_BinaryOp.Copy(): XTree_Node;
begin
  Result := XTree_BinaryOp.Create(Self.OP, Self.Left.Copy, Self.Right.Copy, FContext, FDocPos);
  XTree_BinaryOp(Result).RealDiv := Self.RealDiv;
  XTree_BinaryOp(Result).WordDiv := Self.WordDiv;
  XTree_BinaryOp(Result).ToInt32 := Self.ToInt32;
  Result.FSettings := Self.FSettings;
end;

{ XTree_Assign }
function XTree_Assign.Copy(): XTree_Node;
begin
  Result := XTree_Assign.Create(Self.OP, Self.Left.Copy, Self.Right.Copy, FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Print }
function XTree_Print.Copy(): XTree_Node;
begin
  Result := XTree_Print.Create(CopyNodeArray(Self.Args), FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_LapeStr }
constructor XTree_LapeStr.Create(AValue: XTree_Node; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ACTX, DocPos);
  Self.Value := AValue;
end;

function XTree_LapeStr.ResType(): XType;
begin
  Self.FResType := ctx.GetType(xtAnsiString);
  Result := inherited;
end;

function XTree_LapeStr.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var Call: XTree_Invoke;
begin
  // into a var first, so the method has something to be called on
  Call := XTree_Invoke.Create(XTree_Identifier.Create('__lapestr__', ctx, FDocPos), [], ctx, FDocPos);
  Call.SelfExpr  := XTree_VarStub.Create(Value.Compile(NullResVar, Flags).IfRefDeref(ctx), ctx, FDocPos);
  Call.FSettings := Self.FSettings;
  Result := Call.Compile(Dest, Flags);
end;

function XTree_LapeStr.DelayedCompile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Value.DelayedCompile(Dest, Flags);
  Result := NullResVar;
end;

function XTree_LapeStr.Copy(): XTree_Node;
begin
  Result := XTree_LapeStr.Create(Self.Value.Copy(), FContext, FDocPos);
  Result.FSettings := Self.FSettings;
end;

{ XTree_Write }
constructor XTree_Write.Create(ArgList: XNodeArray; ANewLine: Boolean; ACTX: TCompilerContext; DocPos: TDocPos);
begin
  inherited Create(ArgList, ACTX, DocPos);
  Self.NewLine := ANewLine;
  Self.ToText  := 'ToStr';
  SetLength(Self.Widths,   Length(ArgList));
  SetLength(Self.Decimals, Length(ArgList));
end;

function XTree_Write.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  i: Int32;
  argType: XType;
  argNode, piece, combined: XTree_Node;
  argVar, combinedVar: TXprVar;

  function Call(const Name: string; const A: XNodeArray): XTree_Node;
  begin
    Result := XTree_Invoke.Create(XTree_Identifier.Create(Name, ctx, FDocPos), A, ctx, FDocPos);
  end;

  // Write(f, a, b): f is a Text, or a file of what the others are
  function IntoFile(): Boolean;
  var
    T: XType;
    k: Int32;
    Rest: XTree_Write;
  begin
    Result := False;
    if (Self.Target <> nil) or (Self.FileNode <> nil) or (Length(Self.Args) = 0) or not (Self.Args[0] is XTree_Node) then Exit;
    if not ((Self.Args[0] is XTree_Identifier) or (Self.Args[0] is XTree_Field) or
            (Self.Args[0] is XTree_Index) or (Self.Args[0] is XTree_UnaryOp)) then Exit;
    T := SafeResType(Self.Args[0]);
    if not (T is XType_Record) then Exit;
    if (XprCase(T.Name) = '__file') or (Pos('file of ', T.Name) = 1) then
    begin
      for k := 1 to High(Self.Args) do
        Call('__filewrite', [Self.Args[0], Self.Args[k]]).Compile(NullResVar, Flags);
      Result := True;
    end
    else if XprCase(T.Name) = 'text' then
    begin
      Rest := XTree_Write.Create(System.Copy(Self.Args, 1, Length(Self.Args)), Self.NewLine, ctx, FDocPos);
      Rest.Widths    := System.Copy(Self.Widths, 1, Length(Self.Widths));
      Rest.Decimals  := System.Copy(Self.Decimals, 1, Length(Self.Decimals));
      Rest.ToText    := Self.ToText;
      Rest.FileNode  := Self.Args[0];
      Rest.FSettings := Self.FSettings;
      Rest.Compile(NullResVar, Flags);
      Result := True;
    end;
    if Result and not Self.NoCheck then
      Call('__iocheck', nil).Compile(NullResVar, Flags);
  end;

begin
  if IntoFile() then Exit(NullVar);

  combined := nil;
  for i := 0 to High(Self.Args) do
  begin
    argNode := Self.Args[i];
    if Self.ToText <> '__lapestr__' then
    begin
      if IsCharArray(argNode) then argNode := CharArrayAsText(argNode)
      else if IsPCharNode(argNode) then
        argNode := XTree_TypeCast.Create(ctx.GetType(xtAnsiString), argNode, ctx, FDocPos);
      argNode := AsValue(argNode);
      argNode.FSettings := Self.Args[i].FSettings;
    end;
    argType := argNode.ResType();

    // Evaluate every argument in order, once, into a stable var
    argVar := argNode.Compile(NullResVar, Flags).IfRefDeref(ctx);
    piece  := XTree_VarStub.Create(argVar, ctx, FDocPos);

    if (Length(Self.Decimals) > i) and (Self.Decimals[i] <> nil) and
       (argType <> nil) and (argType.BaseType in XprFloatTypes) then
      piece := Call(SYSTEM_NS + '__FormatFixed', [piece, Self.Widths[i], Self.Decimals[i]])
    else
    begin
      if (argType <> nil) and (argType is XType_Char) and (argType.BaseType <> xtUnicodeChar) then
        piece := XTree_BinaryOp.Create(op_Add, XTree_String.Create('', ctx, FDocPos), piece, ctx, FDocPos)
      else if not ((argType <> nil) and (argType.BaseType = xtAnsiString)) then
      begin
        piece := XTree_Invoke.Create(XTree_Identifier.Create(Self.ToText, ctx, FDocPos), [], ctx, FDocPos);
        XTree_Invoke(piece).SelfExpr := XTree_VarStub.Create(argVar, ctx, FDocPos);
      end;
      if (Length(Self.Widths) > i) and (Self.Widths[i] <> nil) then
        piece := Call(SYSTEM_NS + '__PadLeft', [piece, Self.Widths[i]]);
    end;

    if combined = nil then combined := piece
    else combined := XTree_BinaryOp.Create(op_Add, combined, piece, ctx, FDocPos);
  end;

  if ((Self.Target <> nil) or (Self.FileNode <> nil)) and (combined = nil) then
    combined := XTree_String.Create('', ctx, FDocPos);

  if combined = nil then
  begin
    if Self.NewLine then
      Self.Emit(GetInstr(icPRINT, [NullResVar, Immediate(0)]), FDocPos);
    Exit(NullVar);
  end;

  // a lone char or non-string still needs to become a string
  if combined.ResType().BaseType <> xtAnsiString then
    combined := XTree_BinaryOp.Create(op_Add, XTree_String.Create('', ctx, FDocPos), combined, ctx, FDocPos);

  if Self.FileNode <> nil then
  begin
    if Self.NewLine then Call('__textwriteln', [Self.FileNode, combined]).Compile(NullResVar, Flags)
    else Call('__textwrite', [Self.FileNode, combined]).Compile(NullResVar, Flags);
  end
  else if Self.Target <> nil then
    XTree_Assign.Create(op_Asgn, Self.Target, combined, ctx, FDocPos).Compile(NullResVar, Flags)
  else if Self.NewLine then
  begin
    combinedVar := combined.Compile(NullResVar, Flags);
    if combinedVar.Reference then
      combinedVar := combinedVar.DerefToTemp(ctx);
    Self.Emit(GetInstr(icPRINT, [combinedVar, Immediate(combinedVar.VarType.Size)]), FDocPos);
  end else
    Call(SYSTEM_NS + '__WriteNoLn', [combined]).Compile(NullResVar, Flags);

  Result := NullVar;
end;

function XTree_Write.Copy(): XTree_Node;
begin
  Result := XTree_Write.Create(CopyNodeArray(Self.Args), Self.NewLine, FContext, FDocPos);
  XTree_Write(Result).ToText   := Self.ToText;
  XTree_Write(Result).NoCheck  := Self.NoCheck;
  XTree_Write(Result).Widths   := CopyNodeArray(Self.Widths);
  XTree_Write(Result).Decimals := CopyNodeArray(Self.Decimals);
  if Self.Target <> nil then XTree_Write(Result).Target := Self.Target.Copy();
  Result.FSettings := Self.FSettings;
end;







// ============================================================================
// Capture Analysis
// Pre-compile AST scan to find exactly which enclosing-scope locals a nested
// function or lambda actually references, rather than capturing everything.
// Called before DelayedCompile so the enclosing scope is fully populated.
//
// This is used for lambda's and local functions.
// ============================================================================
type
  TCaptureNameSet = record
    Items: TStringArray;
    procedure Include(const Name: string);
    function Contains(const Name: string): Boolean;
  end;

procedure IncludeName(var Items: TStringArray; const Name: string);
var i: Int32;
begin
  for i := 0 to High(Items) do
    if Items[i] = Name then Exit;
  SetLength(Items, Length(Items)+1);
  Items[High(Items)] := Name;
end;

function HasName(const Items: TStringArray; const Name: string): Boolean;
var i: Int32;
begin
  for i := 0 to High(Items) do
    if Items[i] = Name then Exit(True);
  Result := False;
end;

procedure TCaptureNameSet.Include(const Name: string);
begin
  IncludeName(Items, Name);
end;

function TCaptureNameSet.Contains(const Name: string): Boolean;
var i: Int32;
begin
  for i := 0 to High(Items) do
    if Items[i] = Name then Exit(True);
  Result := False;
end;

// Func = nil scans only for the lambdas in Body, see LambdaCaptures. With
// Lambdas given names are not looked up: the scan runs before the variables
// are declared, and takes every name that is not declared inside as captured.
function ScanFunctionCaptures(Func: XTree_Function; ctx: TCompilerContext; Lambdas: PLambdaScan = nil; Body: XTree_ExprList = nil): TStringArray;
var
  Declared: TCaptureNameSet;
  Captured: TCaptureNameSet;
  OwnName: string;

  // The hidden parameters of the nested routines of a name: which overload a
  // call takes is not known here. (Nested routines are registered globally, so
  // one of another routine can be among them: not all it takes is in sight.)
  procedure IncludeOverloads(const Name: string);
  var
    List: TXprVarList;
    M: XType_Method;
    k, j: Int32;
  begin
    List := ctx.GetVarList(Name);
    for k := 0 to List.High do
    begin
      if not (List.Data[k].VarType is XType_Method) then Continue;
      M := XType_Method(List.Data[k].VarType);
      if not M.IsNested then Continue;
      for j := M.RealParamcount to High(M.Params) do
        if not Declared.Contains(XprCase(M.ParamNames[j])) and
           (ctx.TryGetVar(XprCase(M.ParamNames[j])) <> NullResVar) then
          Captured.Include(XprCase(M.ParamNames[j]));
    end;
  end;

  procedure Scan(Node: XTree_Node);
  var
    i, j, l: Int32;
    cased: string;
    found: TXprVar;
    DeepList: TStringArray;
    TM: XType_Method;
  begin
    if Node = nil then Exit;

    // -- Terminal: variable reference -----------------------------------------
    if Node is XTree_Identifier then
    begin
      if Func = nil then Exit;
      cased := XprCase(XTree_Identifier(Node).Name);
      if cased = OwnName then IncludeOverloads(cased);

      if Lambdas <> nil then
      begin
        if not Declared.Contains(cased) then Captured.Include(cased);
        Exit;
      end;

      if not Declared.Contains(cased) then
      begin
        found := ctx.TryGetVar(cased);
        if found <> NullResVar then
        begin
          // Transitive Capture (closure params within nested functions)
          // Express registers nested methods globally to handle mutual recursion,
          // meaning methods are marked `IsGlobal := True`.
          // Intercept them and extract their hidden closure parameters so callers
          // correctly inherits and passes them!
          // A local variable that holds one (`var f := nested_fn`) is also a
          // plain local of the enclosing frame: capture the variable itself
          // as well, or the callee reads it from the wrong frame.
          if (found.VarType is XType_Method) and XType_Method(found.VarType).IsNested then
          begin
            TM := XType_Method(found.VarType);
            if TM.RealParamcount < Length(TM.Params) then
              for j := TM.RealParamcount to High(TM.Params) do
                if not Declared.Contains(XprCase(TM.ParamNames[j])) then
                  Captured.Include(XprCase(TM.ParamNames[j]));
            IncludeOverloads(cased);
            if (not found.IsGlobal) and
               (not (found.MemPos in [mpUnknown, mpHeap, mpConst, mpGlobal])) then
              Captured.Include(cased);
          end
          else if (not found.IsGlobal) and
                  (not (found.MemPos in [mpUnknown, mpHeap, mpConst, mpGlobal])) and
                  (found.VarType <> nil) then
          begin
            Captured.Include(cased);
          end
          // top-level block variable: invisible once its block has ended,
          // but the function body is compiled after that
          else if found.IsGlobal and (found.VarType <> nil) and
                  not (found.VarType is XType_Method) and
                  ctx.IsBlockScopedGlobal(cased) then
          begin
            Captured.Include(cased);
          end;
        end;
      end;
      Exit;
    end;

    // -- Indirect container nodes ---------------------------------------------
    // -- Dont stop: While nested function body is its own capture unit
    // -- It will only capture from it's parent, so parent has to capture for
    // -- every single nested child
    if (Node is XTree_Function) or (Node is XTree_ClosureFunction) then
    begin
      if node is XTree_ClosureFunction then
        DeepList := ScanFunctionCaptures(XTree_ClosureFunction(Node).ClosureFunction, ctx, Lambdas)
      else
        DeepList := ScanFunctionCaptures(XTree_Function(Node), ctx, Lambdas);

      if Lambdas <> nil then
      begin
        if Node is XTree_ClosureFunction then
        begin
          for i := 0 to High(DeepList) do IncludeName(Lambdas^.Used, DeepList[i]);
        end else
        begin
          l := Length(Lambdas^.FuncNames);
          SetLength(Lambdas^.FuncNames, l + 1);
          SetLength(Lambdas^.FuncUses,  l + 1);
          Lambdas^.FuncNames[l] := XprCase(XTree_Function(Node).Name);
          Lambdas^.FuncUses[l]  := DeepList;
        end;
        // (what is declared here is not free in the routine around it)
        for i := 0 to High(DeepList) do
          if not Declared.Contains(DeepList[i]) then Captured.Include(DeepList[i]);
        Exit;
      end;

      l := Length(Captured.Items);
      SetLength(Captured.Items, Length(Captured.Items)+Length(DeepList));
      for i:=0 to High(DeepList) do
        Captured.Items[i+l] := DeepList[i];
    end;


    // -- Declaration: initializer scanned before name enters scope ------------
    if Node is XTree_VarDecl then
    begin
      Scan(XTree_VarDecl(Node).Expr);
      for i := 0 to XTree_VarDecl(Node).Variables.High do
        Declared.Include(XprCase(XTree_VarDecl(Node).Variables.Data[i].Name));
      Exit;
    end;

    if Node is XTree_DestructureDecl then
    begin
      Scan(XTree_DestructureDecl(Node).Expression);
      for i := 0 to High(XTree_Destructure(XTree_DestructureDecl(Node).Pattern).Targets) do
        if XTree_Destructure(XTree_DestructureDecl(Node).Pattern).Targets[i] is XTree_Identifier then
          Declared.Include(XprCase(XTree_Identifier(
            XTree_Destructure(XTree_DestructureDecl(Node).Pattern).Targets[i]).Name));
      Exit;
    end;

    // We may also need to hoist for local class declarations with methods!
    if Node is XTree_ClassDecl then
    begin
      for i:=0 to High(XTree_ClassDecl(Node).Methods) do
      begin
        DeepList := ScanFunctionCaptures(XTree_Function(XTree_ClassDecl(Node).Methods[i]), ctx, Lambdas);

        l := Length(Captured.Items);
        SetLength(Captured.Items, Length(Captured.Items)+Length(DeepList));
        for j:=0 to High(DeepList) do
          Captured.Items[j+l] := DeepList[j];
      end;
    end;

    // -- Container nodes ------------------------------------------------------

    // (what a block declares is gone at its end: a later use of the name is
    // the outer variable's)
    if Node is XTree_ExprList then
    begin
      l := Length(Declared.Items);
      for i := 0 to High(XTree_ExprList(Node).List) do
        Scan(XTree_ExprList(Node).List[i]);
      SetLength(Declared.Items, l);
      Exit;
    end;

    // BinaryOp covers XTree_Assign too (it's a descendant)
    if Node is XTree_BinaryOp then
    begin
      Scan(XTree_BinaryOp(Node).Left);
      Scan(XTree_BinaryOp(Node).Right);
      Exit;
    end;

    if Node is XTree_UnaryOp then
    begin
      Scan(XTree_UnaryOp(Node).Left);
      Exit;
    end;

    if Node is XTree_Field then
    begin
      Scan(XTree_Field(Node).Left);
      // Right is a bare field name identifier -> do NOT scan (not a var ref).
      // But if it is an Invoke (method call), scan its args.
      if XTree_Field(Node).Right is XTree_Invoke then
      begin
        for i := 0 to High(XTree_Invoke(XTree_Field(Node).Right).Args) do
          Scan(XTree_Invoke(XTree_Field(Node).Right).Args[i]);
      end;
      Exit;
    end;

    if Node is XTree_Invoke then
    begin
      // Method name: scan it so stored function-pointer variables are caught,
      // but the Identifier check already filters global methods by VarType.
      if not (XTree_Invoke(Node).Method is XTree_Identifier) then
        Scan(XTree_Invoke(Node).Method)  // e.g. field/index returning a callable
      else
        Scan(XTree_Invoke(Node).Method); // identifier - let the ref check decide
      if XTree_Invoke(Node).SelfExpr <> nil then
        Scan(XTree_Invoke(Node).SelfExpr);
      for i := 0 to High(XTree_Invoke(Node).Args) do
        Scan(XTree_Invoke(Node).Args[i]);
      Exit;
    end;

    if Node is XTree_Index then
    begin
      Scan(XTree_Index(Node).Expr);
      for i:=0 to High(XTree_Index(Node).Indices) do
        Scan(XTree_Index(Node).Indices[i]);
      Exit;
    end;

    if Node is XTree_If then
    begin
      for i := 0 to High(XTree_If(Node).Conditions) do Scan(XTree_If(Node).Conditions[i]);
      for i := 0 to High(XTree_If(Node).Bodys)      do Scan(XTree_If(Node).Bodys[i]);
      Scan(XTree_If(Node).ElseBody);
      Exit;
    end;

    if Node is XTree_IfExpr then
    begin
      Scan(XTree_IfExpr(Node).Condition);
      Scan(XTree_IfExpr(Node).ThenExpr);
      Scan(XTree_IfExpr(Node).ElseExpr);
      Exit;
    end;

    if Node is XTree_While then
    begin
      Scan(XTree_While(Node).Condition);
      Scan(XTree_While(Node).Body);
      Exit;
    end;

    if Node is XTree_For then
    begin
      // EntryStmt may be a VarDecl - Scan handles declaration ordering
      Scan(XTree_For(Node).EntryStmt);
      Scan(XTree_For(Node).Condition);
      Scan(XTree_For(Node).Body);
      Scan(XTree_For(Node).LoopStmt);
      Exit;
    end;

    if Node is XTree_ForIn then
    begin
      Scan(XTree_ForIn(Node).Collection);
      l := Length(Declared.Items);
      if XTree_ForIn(Node).DeclareIdent > 0 then
      begin
        // The item var is declared - add to scope before scanning body
        if XTree_ForIn(Node).ItemVar is XTree_Identifier then
          Declared.Include(XprCase(XTree_Identifier(XTree_ForIn(Node).ItemVar).Name));
        // Destructure case: targets become declared
        if XTree_ForIn(Node).ItemVar is XTree_Destructure then
          for i := 0 to High(XTree_Destructure(XTree_ForIn(Node).ItemVar).Targets) do
            if XTree_Destructure(XTree_ForIn(Node).ItemVar).Targets[i] is XTree_Identifier then
              Declared.Include(XprCase(XTree_Identifier(
                XTree_Destructure(XTree_ForIn(Node).ItemVar).Targets[i]).Name));
      end else
        Scan(XTree_ForIn(Node).ItemVar); // pre-existing variable being assigned into
      Scan(XTree_ForIn(Node).Body);
      SetLength(Declared.Items, l);
      Exit;
    end;

    if Node is XTree_Repeat then
    begin
      Scan(XTree_Repeat(Node).Body);
      Scan(XTree_Repeat(Node).Condition);
      Exit;
    end;

    if Node is XTree_Try then
    begin
      Scan(XTree_Try(Node).TryBody);
      for i := 0 to High(XTree_Try(Node).Handlers) do
      begin
        l := Length(Declared.Items);
        Declared.Include(XprCase(XTree_Try(Node).Handlers[i].VarName));
        Scan(XTree_Try(Node).Handlers[i].Body);
        SetLength(Declared.Items, l);
      end;
      Scan(XTree_Try(Node).ElseBody);
      Exit;
    end;

    if Node is XTree_Case then
    begin
      Scan(XTree_Case(Node).Expression);
      for i := 0 to High(XTree_Case(Node).Branches) do
        Scan(XTree_Case(Node).Branches[i].Body);
      Scan(XTree_Case(Node).ElseBody);
      Exit;
    end;

    if Node is XTree_Return    then begin Scan(XTree_Return(Node).Expr);             Exit; end;
    if Node is XTree_Raise     then begin Scan(XTree_Raise(Node).ExceptionObject);   Exit; end;
    if Node is XTree_TypeCast  then begin Scan(XTree_TypeCast(Node).Expression);     Exit; end;
    if Node is XTree_DynCast   then begin Scan(XTree_DynCast(Node).Expression);      Exit; end;
    if Node is XTree_TypeIs    then begin Scan(XTree_TypeIs(Node).Expression);       Exit; end;

    if Node is XTree_ClassCreate then
    begin
      for i := 0 to High(XTree_ClassCreate(Node).Args) do
        Scan(XTree_ClassCreate(Node).Args[i]);
      Exit;
    end;

    if Node is XTree_InheritedCall then
    begin
      if XTree_InheritedCall(Node).SelfExpr <> nil then
        Scan(XTree_InheritedCall(Node).SelfExpr);
      for i := 0 to High(XTree_InheritedCall(Node).Args) do
        Scan(XTree_InheritedCall(Node).Args[i]);
      Exit;
    end;

    // -- Nodes of the Pascal frontend ------------------------------------------
    if Node is XTree_Write then
    begin
      for i := 0 to High(XTree_Write(Node).Widths) do Scan(XTree_Write(Node).Widths[i]);
      for i := 0 to High(XTree_Write(Node).Decimals) do Scan(XTree_Write(Node).Decimals[i]);
      Scan(XTree_Write(Node).Target);
      // and its Args, below
    end;
    if Node is XTree_Truthy then begin Scan(XTree_Truthy(Node).Expr); Exit; end;
    if Node is XTree_StaticView then begin Scan(XTree_StaticView(Node).Expr); Exit; end;
    if Node is XTree_PtrStep then begin Scan(XTree_PtrStep(Node).Expr); Exit; end;
    if Node is XTree_BoundMethod then begin Scan(XTree_BoundMethod(Node).Obj); Exit; end;
    if Node is XTree_ShadowedCall then
    begin
      for i := 0 to High(XTree_ShadowedCall(Node).Args) do Scan(XTree_ShadowedCall(Node).Args[i]);
      Scan(XTree_ShadowedCall(Node).SelfExpr);
      Exit;
    end;
    if Node is XTree_AddAssign then
    begin
      Scan(XTree_AddAssign(Node).Left);
      Scan(XTree_AddAssign(Node).Right);
      Exit;
    end;
    if Node is XTree_OpAssign then
    begin
      Scan(XTree_OpAssign(Node).Left);
      Scan(XTree_OpAssign(Node).Right);
      Exit;
    end;
    if Node is XTree_InRanges then
    begin
      Scan(XTree_InRanges(Node).Left);
      for i := 0 to High(XTree_InRanges(Node).Lo) do Scan(XTree_InRanges(Node).Lo[i]);
      for i := 0 to High(XTree_InRanges(Node).Hi) do Scan(XTree_InRanges(Node).Hi[i]);
      Exit;
    end;
    if Node is XTree_RangeList then
    begin
      for i := 0 to High(XTree_RangeList(Node).Lo) do Scan(XTree_RangeList(Node).Lo[i]);
      for i := 0 to High(XTree_RangeList(Node).Hi) do Scan(XTree_RangeList(Node).Hi[i]);
      Exit;
    end;

    if Node is XTree_Print then
    begin
      for i := 0 to High(XTree_Print(Node).Args) do
        Scan(XTree_Print(Node).Args[i]);
      Exit;
    end;

    // -- Nodes the scan used to skip, so captures inside them were missed ----
    if Node is XTree_InitializerList then
    begin
      for i := 0 to High(XTree_InitializerList(Node).Items) do
        Scan(XTree_InitializerList(Node).Items[i]);
      Exit;
    end;

    if Node is XTree_NamedArg then
    begin
      Scan(XTree_NamedArg(Node).Value);
      Exit;
    end;

    if Node is XTree_Destructure then
    begin
      // as an assignment target: (a, b) := ...
      for i := 0 to High(XTree_Destructure(Node).Targets) do
        Scan(XTree_Destructure(Node).Targets[i]);
      Exit;
    end;

    if Node is XTree_TryFinally then
    begin
      Scan(XTree_TryFinally(Node).TryBody);
      Scan(XTree_TryFinally(Node).FinallyBody);
      Exit;
    end;

    if Node is XTree_ForTo then
    begin
      Scan(XTree_ForTo(Node).StartExpr);
      Scan(XTree_ForTo(Node).EndExpr);
      Scan(XTree_ForTo(Node).StepExpr);
      l := Length(Declared.Items);
      if XTree_ForTo(Node).DeclareIdent and (XTree_ForTo(Node).LoopVar is XTree_Identifier) then
        Declared.Include(XprCase(XTree_Identifier(XTree_ForTo(Node).LoopVar).Name))
      else
        Scan(XTree_ForTo(Node).LoopVar);
      Scan(XTree_ForTo(Node).Body);
      SetLength(Declared.Items, l);
      Exit;
    end;

    if Node is XTree_With then
    begin
      for i := 0 to High(XTree_With(Node).Subjects) do
        Scan(XTree_With(Node).Subjects[i]);
      Scan(XTree_With(Node).Body);
      Exit;
    end;

    if Node is XTree_ListComp then
    begin
      Scan(XTree_ListComp(Node).Collection);
      Scan(XTree_ListComp(Node).StartExpr);
      Scan(XTree_ListComp(Node).EndExpr);
      l := Length(Declared.Items);
      if XTree_ListComp(Node).DeclareVar then
      begin
        if XTree_ListComp(Node).ItemVar is XTree_Identifier then
          Declared.Include(XprCase(XTree_Identifier(XTree_ListComp(Node).ItemVar).Name))
        else if XTree_ListComp(Node).ItemVar is XTree_Destructure then
          for i := 0 to High(XTree_Destructure(XTree_ListComp(Node).ItemVar).Targets) do
            if XTree_Destructure(XTree_ListComp(Node).ItemVar).Targets[i] is XTree_Identifier then
              Declared.Include(XprCase(XTree_Identifier(
                XTree_Destructure(XTree_ListComp(Node).ItemVar).Targets[i]).Name));
      end else
        Scan(XTree_ListComp(Node).ItemVar);
      Scan(XTree_ListComp(Node).FilterExpr);
      Scan(XTree_ListComp(Node).YieldExpr);
      SetLength(Declared.Items, l);
      Exit;
    end;

    // XTree_Const subtypes, XTree_VarStub, XTree_Pass, XTree_Break,
    // XTree_Continue, XTree_TypeDecl, XTree_ImportUnit - no children, fall through.
  end;

var
  i,l: Int32;
begin
  Declared.Items := [];
  Captured.Items := [];

  if Func = nil then
  begin
    Scan(Body);
    Exit(nil);
  end;

  // Params are declared within the function - never captures
  for i := 0 to High(Func.ArgNames) do
    Declared.Include(XprCase(Func.ArgNames[i]));
  // a recursive call is to itself, or to an overload that comes before it
  OwnName := XprCase(Func.Name);
  if Func.Name <> '' then
    Declared.Include(XprCase(Func.Name));

  // Built-ins always in scope inside a function body. A function nested in
  // a method has no self of its own: it captures the method's.
  if (Func.SelfType <> nil) or (Func.TypeName <> '') then
    Declared.Include('self');
  // a nested procedure can use the enclosing function's Result
  if Func.RetType <> nil then
    Declared.Include('result');

  Scan(Func.ProgramBlock);
  Result := Captured.Items;
end;

// The names a lambda somewhere in Body uses and does not declare itself, also
// through a nested routine that it calls. Variables of these names are boxed.
// A name too many costs only speed.
function LambdaCaptures(Body: XTree_ExprList; ctx: TCompilerContext; IsRoot: Boolean): TStringArray;
var
  L: TLambdaScan;
  i, j, n: Int32;
  Rest: XTree_ExprList;
  Seen: TCaptureNameSet;
begin
  Result := nil;
  if (not ctx.HasLambdas) or (Body = nil) then Exit;
  L := Default(TLambdaScan);

  // routines at the top level use no variables of a block
  if IsRoot then
  begin
    Rest := XTree_ExprList.Create(ctx, Body.FDocPos);
    try
      n := 0;
      SetLength(Rest.List, Length(Body.List));
      for i := 0 to High(Body.List) do
        if not ((Body.List[i] is XTree_Function) or (Body.List[i] is XTree_ClassDecl)) then
        begin
          Rest.List[n] := Body.List[i];
          Inc(n);
        end;
      SetLength(Rest.List, n);
      ScanFunctionCaptures(nil, ctx, @L, Rest);
    finally
      Rest.List := nil;
      Rest.Free();
    end;
  end else
    ScanFunctionCaptures(nil, ctx, @L, Body);

  Seen := Default(TCaptureNameSet);
  repeat
    n := Length(Seen.Items);
    for i := 0 to High(L.FuncNames) do
      if HasName(L.Used, L.FuncNames[i]) and not Seen.Contains(IntToStr(i)) then
      begin
        Seen.Include(IntToStr(i));
        for j := 0 to High(L.FuncUses[i]) do IncludeName(L.Used, L.FuncUses[i][j]);
      end;
  until n = Length(Seen.Items);
  Result := L.Used;
end;



initialization
  InitCriticalSection(StaticHeaderLock);

finalization
  FreeStaticHeaders();
  DoneCriticalSection(StaticHeaderLock);

end.
