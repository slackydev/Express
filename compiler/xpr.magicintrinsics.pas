unit xpr.MagicIntrinsics;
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
  This unit provides functions to generate Abstract Syntax Tree (AST) branches
  for intrinsic magic "functions", these methods are not true functions, but
  emits branch rewrites from XTree_Invoke, so they act as if its a call.

  Warning! These nodes are all supposed to be reuse nodes!
  Todo: We can create some sort of cached copy if it's seen before
}
{$I header.inc}
{$hints off}

interface

uses
  SysUtils,
  xpr.Types,
  xpr.Tokenizer,
  xpr.Tree,
  xpr.Vartypes,
  xpr.Errors,
  xpr.CompilerContext,
  xpr.Dictionary;

var
  MagicMethods: TGenericMethods;


type
  (* Represents the default(x) intrinsic *)
  XTree_Default = class(XTree_Invoke)
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags=[]): TXprVar; override;
  end;

  (* Represents the addr(x) intrinsic *)
  XTree_Addr = class(XTree_Invoke)
    FBound: XTree_Node; // addr(obj.Method): the XTree_BoundMethod it stands for
    FNative: XType;     // addr(Cmp) of a routine with a calling convention: its native type
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags=[]): TXprVar; override;
  end;

  (* Represents the SizeOf(var/type) intrinsic *)
  XTree_SizeOf = class(XTree_Invoke)
    function ResType(): XType; override;   
    function Compile(Dest: TXprVar; Flags: TCompilerFlags=[]): TXprVar; override;
  end;

  (* TypeInfo(T): what there is to know of a type at runtime (a PTypeInfo) *)
  XTree_TypeInfo = class(XTree_Invoke)
    function TheCall(): XTree_Invoke;
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
  end;

  XTree_ThreadSpawn = class(XTree_Invoke)
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
  end;

  XTree_CreateCallback = class(XTree_Invoke)
    function ResType(): XType; override;
    function Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar; override;
  end;

  XTree_Assert = class(XTree_Invoke)
    function Compile(Dest: TXprVar; Flags: TCompilerFlags=[]): TXprVar; override;
  end;

implementation

uses
  xpr.typeintrinsics,
  xpr.Intermediate,
  xpr.ffi,
  xpr.libffi;

var
  // the classes default() is expanding the fields of, innermost last
  GDefaultClasses: array of XType_Class;



function XTree_Default.ResType(): XType;
begin
  Result := nil;
end;

function XTree_Default.Compile(Dest: TXprVar; Flags: TCompilerFlags=[]): TXprVar;
var
  TargetArgNode: XTree_Node;
  TargetVar, ClassPtrVar, BoolTemp: TXprVar;
  TargetType: XType;
  DefaultValueNode: XTree_Node;
  i: Integer;
  RecType: XType_Record;
  ThisClass, FieldClass: XType_Class;
  HasFields: Boolean;
  FieldNode: XTree_Field;
  RecursiveDefaultCall: XTree_Invoke;
  FieldIdent: XTree_Identifier;
  skipFields: PtrInt;
  savedCtx: TCompilerContext;
  savedDocPos: TDocPos;
begin
  if Length(Args) <> 1 then
    ctx.RaiseException('The "default" intrinsic expects exactly one argument (a variable)', FDocPos);

  TargetArgNode := Args[0];
  TargetType := TargetArgNode.ResType();

  DefaultValueNode := nil;
  savedCtx    := ctx;
  savedDocPos := FDocPos;

  // a static array: every item zero, through `x := []`
  if TargetType is XType_StaticArray then
  begin
    with XTree_Assign.Create(op_Asgn, TargetArgNode,
           XTree_InitializerList.Create([], ctx, FDocPos), ctx, FDocPos) do
    try
      Compile(NullResVar, Flags);
    finally
      Free;
    end;
    Exit(NullResVar);
  end;

  case TargetType.BaseType of
    xtInt8..xtUInt64, xtBool, xtAnsiChar, xtUnicodeChar:
    begin
      DefaultValueNode := XTree_Int.Create('0', ctx, FDocPos);
      if TargetType is XType_Enum then
        DefaultValueNode := XTree_TypeCast.Create(TargetType, DefaultValueNode, ctx, FDocPos);
    end;

    xtSingle, xtDouble:
      DefaultValueNode := XTree_Float.Create('0.0', ctx, FDocPos);

    xtPointer, xtArray, xtAnsiString, xtUnicodeString, xtMethod, xtExternalMethod:
      DefaultValueNode := XTree_Pointer.Create('nil', ctx, FDocPos);

    xtRecord:
      begin
        // For records, generate a sequence of recursive calls
        RecType := TargetType as XType_Record;
        for i := 0 to RecType.FieldNames.High do
        begin
          // 1. Create a node representing the field we need to initialize.
          FieldIdent := XTree_Identifier.Create(RecType.FieldNames.Data[i], ctx, FDocPos);
          FieldNode := XTree_Field.Create(TargetArgNode, FieldIdent, ctx, FDocPos);

          // 2. Create the recursive 'default' call with the field as its argument.
          RecursiveDefaultCall := XTree_Default.Create(
            nil, [FieldNode], ctx, FDocPos
          );

          // 3. Compile the recursive call immediately.
          try
            Inc(GInternalFieldAccess); // default() resets private fields too
            try
              Inc(GInternalFieldAccess); // default() resets private fields too
              try
                RecursiveDefaultCall.Compile(NullResVar, Flags);
              finally
                Dec(GInternalFieldAccess);
              end;
            finally
              Dec(GInternalFieldAccess);
            end;
          finally
            // The invoke node owns its children, so freeing it cleans up everything.
            RecursiveDefaultCall.Free;
          end;
        end;

        Exit(NullResVar);
      end;

    xtClass:
    begin
      ThisClass := TargetType as XType_Class;

      // default(obj) releases this one reference: Collect drops the count and
      // frees the object (finalizing its fields) only when it was the last
      // one. Resetting the fields here instead wiped objects that are still
      // shared, e.g. one taken out of an array that was disposed.
      begin
        RecursiveDefaultCall := XTree_Invoke.Create(
          XTree_Identifier.Create('Collect', savedCtx, savedDocPos), [], savedCtx, savedDocPos);
        RecursiveDefaultCall.SelfExpr := TargetArgNode;
        try
          RecursiveDefaultCall.Compile(NullResVar, Flags);
        finally
          RecursiveDefaultCall.SelfExpr := nil;
          RecursiveDefaultCall.Free;
        end;
      end;

      // Write nil to Self WITHOUT calling Collect
      DefaultValueNode := XTree_Pointer.Create('nil', ctx, FDocPos);
      with XTree_Assign.Create(op_Asgn, TargetArgNode, DefaultValueNode, ctx, FDocPos) do
      try
        Compile(NullResVar, Flags + [cfNoCollect]);
      finally
        Free;
      end;

      Exit(NullResVar);
    end;
  else
    ctx.RaiseExceptionFmt('Cannot determine a default value for type `%s`.', [TargetType.ToString()], FDocPos);
  end;

  // (LongBool: the number 0 in its place)
  if TargetType is XType_WideBool then
    TargetArgNode := XTree_TypeCast.Create(ctx.GetType(TargetType.BaseType), TargetArgNode, ctx, FDocPos);

  // For all simple (non-record) types, we now have a DefaultValueNode.
  // We emit a direct assignment to the target variable.
  with XTree_Assign.Create(op_Asgn, TargetArgNode, DefaultValueNode, ctx, FDocPos) do
  try
    Compile(NullResVar, Flags);
  finally
    Free;
  end;

  // The intrinsic itself returns no value.
  Result := NullResVar;
end;




function XTree_Addr.ResType(): XType;

  // Cmp, Unit::Cmp or TRec.Cmp itself, not a variable that holds the routine
  function IsRoutineName(Node: XTree_Node; T: XType): Boolean;
  var
    Parts: TStringArray;
  begin
    if Node is XTree_Field then Node := XTree_Field(Node).Right;
    if not (Node is XTree_Identifier) or not (T is XType_Method) or (XType_Method(T).Name = '') then
      Exit(False);
    Parts  := XprCase(XTree_Identifier(Node).Name).Split(['::']);
    Result := XprCase(XType_Method(T).Name) = Parts[High(Parts)];
  end;

begin
  if FResType = nil then
  begin
    if Length(Args) <> 1 then ctx.RaiseException('The "address-of" intrinsic expects exactly one argument.', FDocPos);
    // addr(obj.Method): a closure bound to obj
    // (this node is shared by every addr() call: decide afresh each time)
    FBound := XTree_BoundMethod.TryFrom(Args[0], ctx);
    if FBound <> nil then
    begin
      FResType := FBound.ResType();
      Exit(FResType);
    end;
    FNative := nil;
    if IsRoutineName(Args[0], Args[0].ResType()) then
      FNative := ctx.NativePointerType(Args[0].ResType());
    if FNative <> nil then
    begin
      FResType := FNative;
      Exit(FResType);
    end;
    FResType := XType_Pointer.Create(Args[0].ResType());
    ctx.AddManagedType(FResType);
  end;
  Result := FResType;
end;

function XTree_Addr.Compile(Dest: TXprVar; Flags: TCompilerFlags=[]): TXprVar;
var
  LeftVar: TXprVar;
begin
  if Length(Args) <> 1 then
    ctx.RaiseException('The "address-of" intrinsic expects exactly one argument.', FDocPos);

  ResType();
  if FBound <> nil then
    Exit(FBound.Compile(Dest, Flags));
  if FNative <> nil then
    Exit(ctx.EmitNativePointer(Args[0].Compile(NullResVar, Flags), FNative, FDocPos));

  LeftVar := Args[0].CompileLValue(NullResVar);

  if LeftVar = NullResVar then
    ctx.RaiseException('Left operand for address-of intrinsic compiled to NullResVar', Args[0].FDocPos);

  if not LeftVar.Reference then
  begin
    Result := Dest;
    if Result = NullResVar then Result := ctx.GetTempVar(ResType());
    Self.Emit(icADDR, [Result, LeftVar, Immediate(LeftVar.VarType.Size())], FDocPos);
  end
  else
  begin
    Result := LeftVar;
    Result.VarType := Self.ResType();
  end;

  Result.Reference := False;
end;



//
function XTree_SizeOf.ResType(): XType;
begin
  if FResType = nil then
    FResType := ctx.GetType(xtInt);
  Result := inherited;
end; 
  
function XTree_SizeOf.Compile(Dest: TXprVar; Flags: TCompilerFlags=[]): TXprVar; 
begin
  if (Length(Args) <> 1) then
    ctx.RaiseException('The "sizeof" intrinsic expects exactly one argument.', FDocPos);

  Result := NullResVar;

  if (Args[0].ResType() <> nil) then
  begin
    if Dest = NullResVar then
      Dest := ctx.GetTempVar(ctx.GetType(xtInt));

    with XTree_Assign.Create(op_asgn, nil, nil, FContext, FDocPos) do
    try
      Left  := XTree_VarStub.Create(dest, FContext, FDocPos);
      Right := XTree_Int.Create(IntToStr(Args[0].ResType().Size()), FContext, FDocPos);
      Result := Compile(Dest, flags);
    finally
      Free();
    end;
    Result := Dest;
  end else
    ctx.RaiseException(eUnexpected, FDocPos);
end;


// TypeInfo(T) is a call of __typeinfo (system/pascal.xpr), which makes the
// record of a type once and finds it again after that
function XTree_TypeInfo.TheCall(): XTree_Invoke;
var
  T: XType;
  Kind, Names, Name: string;
  Lo, Hi: Int64;
  i: Int32;
  Item: XTree_Node;

  function Num(Value: Int64): XTree_Node;
  begin
    Result := XTree_Int.Create(IntToStr(Value), FContext, FDocPos);
  end;

begin
  if Length(Args) <> 1 then
    ctx.RaiseException('TypeInfo expects exactly one type', FDocPos);
  T := Args[0].ResType();
  Name := '';
  if (Args[0] is XTree_Identifier) and (ctx.GetType(XTree_Identifier(Args[0]).Name) <> nil) then
  begin
    Name := XTree_Identifier(Args[0]).Name;
    T := ctx.GetType(Name);
  end;
  if T = nil then ctx.RaiseException('TypeInfo expects a type', FDocPos);

  Lo := 0; Hi := 0; Names := '';
  Item := XTree_Pointer.Create('nil', FContext, FDocPos);
  if T is XType_Enum then
  begin
    Kind := 'tkEnumeration';
    for i := 0 to High(XType_Enum(T).MemberNames) do
    begin
      if i > 0 then Names += ',';
      Names += XType_Enum(T).MemberNames[i] + '=' + IntToStr(XType_Enum(T).MemberValues[i]);
      if (i = 0) or (XType_Enum(T).MemberValues[i] < Lo) then Lo := XType_Enum(T).MemberValues[i];
      if (i = 0) or (XType_Enum(T).MemberValues[i] > Hi) then Hi := XType_Enum(T).MemberValues[i];
    end;
  end
  else if T is XType_Set then
  begin
    Kind := 'tkSet';
    Lo := XType_Set(T).Lo;
    Hi := XType_Set(T).Hi;
    if XType_Set(T).ElemType <> nil then
    begin
      Item.Free;
      Item := XTree_TypeInfo.Create(nil, [XTree_VarStub.Create(TXprVar.Create(XType_Set(T).ElemType), FContext, FDocPos)], FContext, FDocPos);
    end;
  end
  else if T is XType_ClassRef then Kind := 'tkClassRef'
  else if T is XType_Class then
  begin
    Kind := 'tkClass';
    if XType_Class(T).IsInterface then Kind := 'tkInterface';
  end
  else if T is XType_Lambda then Kind := 'tkMethod'
  else if T is XType_StaticArray then
  begin
    Kind := 'tkArray';
    Lo := XType_StaticArray(T).Lo;
    Hi := XType_StaticArray(T).Hi;
  end
  else
    case T.BaseType of
      xtBool:                     begin Kind := 'tkBool'; Hi := 1; end;
      xtAnsiChar:                 begin Kind := 'tkChar'; Hi := 255; end;
      xtUnicodeChar:              begin Kind := 'tkWChar'; Hi := 65535; end;
      xtInt8..xtInt32:            begin Kind := 'tkInteger'; Hi := (Int64(1) shl (T.Size() * 8 - 1)) - 1; Lo := -Hi - 1; end;
      xtUInt8..xtUInt32:          begin Kind := 'tkInteger'; Hi := (Int64(1) shl (T.Size() * 8)) - 1; end;
      xtInt64:                    begin Kind := 'tkInt64'; Lo := Low(Int64); Hi := High(Int64); end;
      xtUInt64:                   begin Kind := 'tkQWord'; Hi := High(Int64); end;
      xtSingle, xtDouble:         Kind := 'tkFloat';
      xtAnsiString:               Kind := 'tkAString';
      xtUnicodeString:            Kind := 'tkUString';
      xtPointer:                  Kind := 'tkPointer';
      xtRecord:                   if XprCase(T.Name) = 'variant' then Kind := 'tkVariant' else Kind := 'tkRecord';
      xtArray:                    Kind := 'tkDynArray';
      xtMethod, xtExternalMethod: Kind := 'tkProcVar';
    else
      Kind := 'tkUnknown';
    end;

  if Name = '' then Name := T.DeclAs;
  if Name = '' then Name := T.Name;
  if Name = '' then Name := T.ToString();
  Result := XTree_Invoke.Create(XTree_Identifier.Create('__typeinfo', FContext, FDocPos),
    [XTree_String.Create(Kind, FContext, FDocPos), XTree_String.Create(Name, FContext, FDocPos), Num(T.Size()),
     Num(Lo), Num(Hi), XTree_String.Create(Names, FContext, FDocPos), Item], FContext, FDocPos);
end;

function XTree_TypeInfo.ResType(): XType;
begin
  if FResType = nil then
  begin
    FResType := ctx.GetType('PTypeInfo');
    if FResType = nil then ctx.RaiseException('TypeInfo is not available here: it is in system/pascal.xpr', FDocPos);
  end;
  Result := inherited;
end;

function XTree_TypeInfo.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
begin
  Result := TheCall().Compile(Dest, Flags);
end;

function XTree_ThreadSpawn.ResType(): XType;
begin
  Result := ctx.GetType(xtInt64); // returns thread handle
end;

function XTree_ThreadSpawn.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  MethodVar, HandleVar, ArgVar: TXprVar;
  i, ArgCount: Int32;
  Lambdas: Int64; // a bit for each argument that is one: the thread holds what they use
begin
  if (Length(Args) < 1) then
    ctx.RaiseException('ThreadSpawn expects at least one lambda argument', FDocPos);

  ArgCount := Length(Args) - 1;
  Lambdas  := 0;

  // Push extra arguments onto ArgStack, transferred to thread stack at spawn
  for i := 1 to High(Args) do
  begin
    ArgVar := Args[i].Compile(NullResVar, Flags).IfRefDeref(ctx);
    Self.Emit(GetInstr(icPUSH, [ArgVar]), FDocPos);
    if (ArgVar.VarType is XType_Lambda) and (i <= 32) then Lambdas := Lambdas or (Int64(1) shl (i - 1));
  end;

  MethodVar := Args[0].Compile(NullResVar, Flags).IfRefDeref(ctx);

  if(not(MethodVar.VarType is XType_Lambda)) and (not(MethodVar.VarType is XType_Method)) then
    ctx.RaiseException('ThreadSpawn expect a lambda or a function argument', FDocPos);
  if MethodVar.VarType.BaseType = xtExternalMethod then
    ctx.RaiseException('ThreadSpawn expects an Express function, and this is a native pointer', FDocPos);

  HandleVar := Dest;
  if HandleVar = NullResVar then
    HandleVar := ctx.GetTempVar(ctx.GetType(xtInt64));

  Self.Emit(GetInstr(icSPAWN, [MethodVar, HandleVar, Immediate(ArgCount), Immediate(Lambdas)]), FDocPos);
  Result := HandleVar;
end;


function XTree_CreateCallback.ResType(): XType;
begin
  Result := ctx.GetType(xtPointer); // returns FFIFuncPtr - xtPointer would be more correct
end;

function XTree_CreateCallback.Compile(Dest: TXprVar; Flags: TCompilerFlags): TXprVar;
var
  Source:        XTree_Node;
  LambdaVar:     TXprVar;
  CandidateType: XType;
  LambdaType:    XType_Method;
  TypeInfo:      PXprCallbackTypeInfo;
  ResultVar, wrapper, codeIdx, funcArg, methodField: TXprVar;
  CC: TFFIABI;
  TSA: TStringArray;
begin
  if Length(Args) < 1 then
    ctx.RaiseException('create_callback expects a lambda argument', FDocPos);

  // Arg2 is a calling convetion - by ident name, not value
  CC := FFI_DEFAULT_ABI;
  if (Length(Args) = 2) then
  begin
    if not(Args[1] is XTree_Identifier) then
      ctx.RaiseException('create_callback expects second argument to be a calling convention', FDocPos);

    // split `::` use last ident.
    TSA := (Args[1] as XTree_Identifier).Name.Split(['::']);
    CC := StrToABI(TSA[High(TSA)]);
  end;

  // Resolve the method type at compile time from the expression's static type
  // (of addr(Cmp), which is a native pointer already: of Cmp itself)
  Source := Args[0];
  CandidateType := Source.ResType();
  if (Source is XTree_Invoke) and (XTree_Invoke(Source).Method is XTree_Identifier) and
     (XprCase(XTree_Identifier(XTree_Invoke(Source).Method).Name) = 'addr') and
     (Length(XTree_Invoke(Source).Args) = 1) and (CandidateType <> nil) and
     (CandidateType.BaseType = xtExternalMethod) then
    Source := XTree_Invoke(Source).Args[0];
  CandidateType := Source.ResType();
  if CandidateType = nil then
    ctx.RaiseException('create_callback: cannot determine lambda type', FDocPos);

  // Unwrap XType_Lambda to get the underlying XType_Method
  if CandidateType is XType_Lambda then
    LambdaType := XType_Lambda(CandidateType).FieldTypes.Data[0] as XType_Method
  else if CandidateType is XType_Method then
    LambdaType := XType_Method(CandidateType)
  else
    ctx.RaiseExceptionFmt(
      'CreateCallback expects a lambda or method, got `%s`',
      [CandidateType.ToString()], FDocPos);

  if LambdaType.BaseType = xtExternalMethod then
    ctx.RaiseException('create_callback expects an Express function, and this is a native pointer already', FDocPos);

  // none given: the one the function was declared with
  if (Length(Args) = 1) and (ConventionName(LambdaType.CallingConvention) <> '') then
    CC := StrToABI(LambdaType.CallingConvention);

  // Compile the lambda expression to get the runtime variable
  LambdaVar := Source.Compile(NullResVar, Flags).IfRefDeref(ctx);

  if CandidateType is XType_Method then
  begin
    wrapper := ctx.GetTempVar(ctx.GetType('!closurerec'));
    Self.Emit(GetInstr(icFILL, [wrapper,
      Immediate(wrapper.VarType.Size()), Immediate(0)]), FDocPos);
    funcArg := LambdaVar.IfRefDeref(ctx);
    methodField := wrapper;
    methodField.VarType := ctx.GetType(xtPointer);
    codeIdx := funcArg;
    codeIdx.VarType := ctx.GetType(xtPointer);
    Self.Emit(GetInstr(icMOV, [methodField, codeIdx, Immediate(SizeOf(Pointer))]), FDocPos);
    LambdaVar := wrapper;
  end;


  // Build the type descriptor at compile time
  TypeInfo := ctx.NewCallbackInfo(LambdaType, Ord(CC));

  ResultVar := ctx.GetTempVar(ctx.GetType(xtPointer));

  // icCREATE_CALLBACK  lambdaVar, imm(typeInfoPtr), resultVar
  Self.Emit(GetInstr(icCREATE_CALLBACK,
    [LambdaVar,
     Immediate(PtrInt(TypeInfo)),
     ResultVar]),
    FDocPos);

  Result := ResultVar;
end;

//
function XTree_Assert.Compile(Dest: TXprVar; Flags: TCompilerFlags=[]): TXprVar;
var
  ArgToStr: XTree_Invoke;
  AssertFailStr: XTree_String;
  AssertError: XTree_node;
begin
  if (Length(Args) <> 1) and (Length(Args) <> 2) then
    ctx.RaiseException('The `Assert` intrinsic expects one or two argument.', FDocPos);

  if (Args[0].ResType() = nil) then
    ctx.RaiseException('Assert '+eUnexpected+' 4257177', FDocPos);

  if Args[0].ResType().BaseType <> xtBool then
    ctx.RaiseException('Assert expects first argument to be of type Bool', FDocPos);

  // we dont care what the second type is, it's just a printable.
  Result := NullResVar;

  if FContext.FSettings.Assertions then
  begin
    with XTree_If.Create([Args[0]], nil, nil, FContext, FDocPos) do
    try

      if Length(Args) = 1 then
      begin
        AssertFailStr := XTree_String.Create('Assertion failure', FContext, FDocPos);
        ElseBody := XTree_Raise.Create(XTree_ClassCreate.Create('EAssertion', [AssertFailStr], FContext, FDocPos), FContext, FDocPos)
      end
      else
      begin
        AssertFailStr := XTree_String.Create('Assertion failure: ', FContext, FDocPos);
        ArgToStr := XTree_Invoke.Create(
          XTree_Identifier.Create('tostr', FContext,FDocPos),
          nil,
          FContext,
          FDocPos
        );
        ArgToStr.SelfExpr := Args[1];
        AssertError := XTree_BinaryOp.Create(op_Add, AssertFailStr, ArgToStr, FContext, FDocPos);
        ElseBody := XTree_Raise.Create(XTree_ClassCreate.Create('EAssertion', [AssertError], FContext, FDocPos), FContext, FDocPos);
      end;

      Result := Compile(Dest, flags);
    finally
      Free();
    end;
  end;
end;



initialization
  MagicMethods := TGenericMethods.Create(@HashStr);
  MagicMethods['sizeof']   := XTree_Node(XTree_SizeOf.Create(nil,[],nil,NoDocPos));
  MagicMethods['typeinfo'] := XTree_Node(XTree_TypeInfo.Create(nil,[],nil,NoDocPos));
  MagicMethods['addr']     := XTree_Node(XTree_Addr.Create(nil,[],nil,NoDocPos));
  MagicMethods['default']  := XTree_Node(XTree_Default.Create(nil,[],nil,NoDocPos));
  MagicMethods['threadspawn'] := XTree_Node(XTree_ThreadSpawn.Create(nil, [], nil, NoDocPos));
  MagicMethods['create_callback'] := XTree_Node(XTree_CreateCallback.Create(nil, [], nil, NoDocPos));
  MagicMethods['assert'] := XTree_Node(XTree_Assert.Create(nil, [], nil, NoDocPos));


finalization
  MagicMethods['sizeof'].FContext := nil;
  MagicMethods['typeinfo'].FContext := nil;
  MagicMethods['addr'].FContext := nil;
  MagicMethods['default'].FContext := nil;
  MagicMethods['threadspawn'].FContext := nil;
  MagicMethods['create_callback'].FContext := nil;
  MagicMethods['assert'].FContext := nil;

  MagicMethods['sizeof'].Free();
  MagicMethods['typeinfo'].Free();
  MagicMethods['addr'].Free();
  MagicMethods['default'].Free();
  MagicMethods['threadspawn'].Free();
  MagicMethods['create_callback'].Free();
  MagicMethods['assert'].Free();

  MagicMethods.Free();


end.
