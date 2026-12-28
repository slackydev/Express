unit xpr.Parser;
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
  Parser

  Design rules:
    - Blocks delimited by indentation, not 'end' keywords
    - Body must be strictly indented past the opening keyword's column
    - Continuation keywords (elif, else, except, until, case) sit at the
      SAME column as their opener - ParseBlock stops there and the opener
      handles them
    - 'type' alone on a line opens an indented group of type declarations;
      'type TAlias = ...' on one line is the old single-declaration form
    - record/class: inline fields if tokens follow on same line, block otherwise
    - Single-line body: content on same line as block-opener (then/do) → single stmt
    - func shorthand: 'func name(): T => expr' stays on one line, no block
}
{$I header.inc}
{.$hints off}

interface

uses
  SysUtils,
  xpr.Types,
  xpr.Tokenizer,
  xpr.Tree,
  xpr.CompilerContext;

const
  ATOM       = [tkINTEGER, tkFLOAT, tkCHAR, tkSTRING, tkBOOL, tkKW_NIL];
  SEPARATORS = [tkNEWLINE, tkSEMI];

type
  EIncOrder = (PostInc=0, PreInc=1);

  TParser = class(TObject)
  private
    FPos:       Int32;
    FTokenizer: TTokenizer;
    FContext:   TCompilerContext;
    FLooping:   Int32;
    FInFunction:Int32;
    FStopAtIn: Boolean;
    FInLambda:  Int32; // lambdas around this place whose block a `)` may end
    FStatement: Int32; // the indent of the statement that is read now, or -1
    FLambdaEnd: Int32; // the token after the block of the last lambda
    // In a unit: the column its section words (interface, ...) start at, so
    // a block ends at the next section; -1 elsewhere.
    FSectionIndent: Int32;
    
    FLineInsenstive: specialize TArrayList<Boolean>;

    
    // -- Indentation helpers --------------------------------------------------
    // Column of the first non-newline token at or after Pos.
    function TokenIndentAt(Pos: Int32): Int32;
    // Column of the first non-newline token from current position.
    function CurrentIndent(): Int32;
    // True when the current token is on the same source line as RefLine.
    function OnSameLine(RefLine: Int32): Boolean;
    // True when we are sitting on a newline or EOF (end-of-line).
    function AtEndOfLine(): Boolean;

    function LineStartIndent(Line: Int32): Int32;

    // -- Units ----------------------------------------------------------------
    function SectionIndex(): Int32;
    // `public`, `protected` or `private` before a declaration
    function ParseVisibility(out Vis: EFieldVisibility; const Before: TTokenKindSet): Boolean;
    function IsUnitHeader(): Boolean;
    function ParseUnit(): XTree_Node;
  public
    constructor Create(T: TTokenizer; ctx: TCompilerContext);
    function Parse(): XTree_Node;

    procedure RaiseException(msg: string);
    procedure RaiseExceptionFmt(msg: string; fmt: array of const);
    // `Expected <What> but found <token at FoundIdx>`. When that token starts
    // a later line, what was missing belonged at the end of the line before:
    // the error points there, just after the last token.
    procedure RaiseExpected(const What: string; FoundIdx: Int32);

    function DocPos: TDocPos;     {$ifdef xinline}inline;{$endif}
    function Current: TToken;     {$ifdef xinline}inline;{$endif}
    function Peek(n: Int32=1): TToken; {$ifdef xinline}inline;{$endif}
    procedure SkipTokens(tokens: TTokenKindSet); {$ifdef xinline}inline;{$endif}
    procedure SkipNewline;        {$ifdef xinline}inline;{$endif}

    procedure SetInsesitive(Value: Boolean = True);
    procedure ResetInsesitive();
    function  IsInsesitive(): Boolean;

    function  Next(IncOrder: EIncOrder=PostInc; Increment: Int32=1): TToken; {$ifdef xinline}inline;{$endif}
    function  NextIf(Token: ETokenKind; IncOrder: EIncOrder=PostInc; Increment: Int32=1): Boolean; {$ifdef xinline}inline;{$endif}
    function  NextIf(Tokens: array of ETokenKind; IncOrder: EIncOrder=PostInc; Increment: Int32=1): Boolean; {$ifdef xinline}inline;{$endif}
    procedure Expect(Token: ETokenKind);    {$ifdef xinline}inline;{$endif}
    procedure ExpectAny(Tokens: array of ETokenKind); {$ifdef xinline}inline;{$endif}
    function  Consume(Token: ETokenKind; IncOrder: EIncOrder=PostInc; Increment: Int32=1): TToken;
    procedure ConsumeSeparator();

    function OperatorPrecedence(): Int8; {$ifdef xinline}inline;{$endif}
    function OperatorAssoc(): Int8;      {$ifdef xinline}inline;{$endif}
    function IS_UNARY(): Boolean;        {$ifdef xinline}inline;{$endif}

    // -- Core indentation-based block parser ----------------------------------
    // Parses statements while indent > ParentIndent.
    // Does NOT consume the token that caused the stop.
    function ParseBlock(ParentIndent: Int32; EndSym:TTokenKindSet=[]): XNodeArray;
    function ParseBlockAsExprList(ParentIndent: Int32; EndSym:TTokenKindSet=[]): XTree_ExprList;

    // -- Statement parsers ----------------------------------------------------
    function ParseNSIdent(DoInc: Boolean = False): TToken;

    // Parse explicit type parameters: <T> or <T, U, V>
    // Returns the names as a string array. Leaves current token after '>'.
    function ParseTypeParams(): TStringArray;
    procedure ParseTypeParamsFull(out Params: TStringArray; out Constraints: TStringArray);

    // Parse explicit CONCRETE type params at a callsite: <Int, Double>
    // Resolves each name to an XType immediately.
    function ParseTypeParams_Concrete(): XTypeArray;

    // Returns True if we are looking at `< IDENT [, IDENT]* > (`
    // which means a generic instantiation rather than a comparison.
    function IsGenericCallAhead(): Boolean;
    function ParseImport(): XTree_ImportUnit;
    function ParseUses(): XTree_Node;
    function ParseStaticArrayType(AllowUntyped: Boolean): XType;
    function ParseAddType(Name: string=''; SkipFinalSeparators: Boolean=True;
                          AllowUntyped: Boolean=False;
                          BlockParentIndent: Int32=-1): XType;
    function ParsePrint(): XTree_Print;
    function ParseIf(): XTree_If;
    function ParseSwitch(): XTree_Case;
    function ParseWhile(): XTree_While;
    function ParsePass(): XTree_Pass;
    function ParseRepeat(): XTree_Repeat;
    function ParseFor(): XTree_For;
    function ParseForIn(): XTree_Node;
    function ParseTry(): XTree_Node;
    function ParseWith(): XTree_Node;
    function ParseContinue(): XTree_Continue;
    function ParseBreak(): XTree_Break;
    function ParseFunction(IsExpression: Boolean = False): XTree_Node;
    function ParseRefdecl(): XTree_Node;
    function ParseVardecl(): XTree_Node;
    function ParseClassDecl(ClassDeclName: string; ParentIndent: Int32;
                             ATypeParams: TStringArray = nil;
                             ATypeConstraints: TStringArray = nil): XTree_ClassDecl;
    function AtDistinct(): Boolean;
    procedure NameType(Typ: XType; const Name: string);
    function EnumConstants(const Name: string; Typ: XType): XNodeArray;
    function ParseTypeDecl(): XTree_Node;
    function ParseRaise(): XTree_Raise;
    function ParseIfExpr(): XTree_IfExpr;
    function ParseInitializerList(): XTree_Node;
    function ParseDestructureList(): XTree_Destructure;
    function ParseListComp(): XTree_Node;
    function ParseSlice(Left: XTree_Node; LowExpr: XTree_Node): XTree_Node;
    function ParseReturn(): XTree_Return;
    function ParseIdentRaw(): string;
    function ParseIdentListRaw(Insensitive: Boolean): TStringArray;
    function ParseIdent(): XTree_Identifier;
    function ParseIdentList(Insensitive: Boolean): XIdentNodeList;
    function ParseAtom(): XTree_Node;
    function ParseInterpolatedString(const S: string): XTree_Node;
    function IsDestructureAhead(): Boolean;
    function ParsePrimary(): XTree_Node;
    function RHSExpr(Left: XTree_Node; leftPrecedence: Int8=0): XTree_Node;
    function ParseExpression(ExpectSeparator: Boolean=True; PostParse: Boolean=True): XTree_Node;
    function ParseExpressionList(Insensitive: Boolean; AllowEmpty: Boolean=False): XNodeArray;
    function ParseAnnotation(): XTree_ExprList;
    procedure MakeStatic(Func: XTree_Function; Annotation: XTree_ExprList);
    function ParseStatement(): XTree_Node;
    procedure KeepTemplates(Node: XTree_Node; First: Int32);
  end;

  function Parse(Tokenizer: TTokenizer; ctx: TCompilerContext = nil): XTree_Node;
  function Parse(AName: string; ctx: TCompilerContext; AScript: string): XTree_Node;

implementation

uses
  xpr.Utils, xpr.Errors, xpr.Langdef, xpr.Vartypes, xpr.libffi, xpr.ffi;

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

function Parse(Tokenizer: TTokenizer; ctx: TCompilerContext = nil): XTree_Node;
var
  Parser: TParser;
  OldPascalInts, OldOneBased, OldLapeMode: Boolean;
begin
  if ctx = nil then
    ctx := TCompilerContext.Create(Tokenizer.Data)
  else if ctx.MainFileContents = '' then
    ctx.MainFileContents := Tokenizer.Data;

  // an Express unit imported from Pascal source keeps Express's own rules
  OldPascalInts := ctx.FSettings.PascalInts;
  ctx.FSettings.PascalInts := False;
  OldOneBased := ctx.FSettings.OneBasedStrings;
  if OldPascalInts then ctx.FSettings.OneBasedStrings := False;
  OldLapeMode := ctx.FSettings.LapeMode;
  ctx.FSettings.LapeMode := False;
  Parser := TParser.Create(Tokenizer, ctx);
  try
    Result := Parser.Parse();
  finally
    ctx.FSettings.PascalInts := OldPascalInts;
    if OldPascalInts then ctx.FSettings.OneBasedStrings := OldOneBased;
    ctx.FSettings.LapeMode := OldLapeMode;
    Parser.Free();
  end;
end;

function Parse(AName: string; ctx: TCompilerContext; AScript: string): XTree_Node;
var
  Parser:    TParser;
  Tokenizer: TTokenizer;
begin
  Tokenizer := Tokenize(AName, AScript);

  if ctx = nil then
    ctx := TCompilerContext.Create(Tokenizer.Data)
  else if ctx.MainFileContents = '' then
    ctx.MainFileContents := Tokenizer.Data;

  Parser := TParser.Create(Tokenizer, ctx);
  Result := Parser.Parse();
  Parser.Free();
end;

constructor TParser.Create(T: TTokenizer; ctx: TCompilerContext);
begin
  FTokenizer   := T;
  FContext     := ctx;
  FPos         := 0;
  FLooping     := 0;
  FInFunction  := 0;
  FStopAtIn    := False;
  FLambdaEnd   := -1;
  FInLambda    := 0;
  FStatement   := -1;
  FSectionIndent := -1;
  FLineInsenstive.Init([False]);
end;

function TParser.Parse(): XTree_Node;
begin
  SkipTokens(SEPARATORS);
  // the root is always a statement list (CompileAST relies on it)
  if IsUnitHeader() then
    Exit(XTree_ExprList.Create([ParseUnit()], FContext, DocPos));
  Result := XTree_ExprList.Create(ParseBlock(-1), FContext, DocPos);
end;

// -- Units ----------------------------------------------------------------------
//
//  unit Shapes
//
//  interface
//  func Area(r: Double): Double
//
//  implementation
//  func Area(r: Double): Double
//    Result := PI * Sqr(r)
//
//  initialization
//  print 'Shapes loaded'
//
//  finalization
//  print 'Shapes done'
//
//  A section word stands alone on its line, at the column of `unit`. Its
//  declarations start at that same column, as in Pascal (the usual style),
//  or may be indented under it. Every section is optional; they come in this order.
//
const
  UNIT_SECTIONS: array[0..3] of string = ('interface', 'implementation', 'initialization', 'finalization');

function TParser.ParseVisibility(out Vis: EFieldVisibility; const Before: TTokenKindSet): Boolean;
var S: string;
begin
  Result := False;
  Vis := fvPublic;
  if (Current.Token <> tkIDENT) or not (Peek(1).Token in Before) then Exit;
  S := XprCase(Current.Value);
  if S = 'public' then Vis := fvPublic
  else if S = 'protected' then Vis := fvProtected
  else if S = 'private' then Vis := fvPrivate
  else Exit;
  Next();
  Result := True;
end;

// The section the current token opens, or -1.
function TParser.SectionIndex(): Int32;
var
  i: Int32;
  S: string;
begin
  Result := -1;
  if Current.Token <> tkIDENT then Exit;
  if not (Peek(1).Token in SEPARATORS + [tkUNKNOWN]) then Exit;
  S := XprCase(Current.Value);
  for i := 0 to High(UNIT_SECTIONS) do
    if S = UNIT_SECTIONS[i] then Exit(i);
end;

// `unit Name` alone on the first line of a file
function TParser.IsUnitHeader(): Boolean;
begin
  Result := (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'unit') and
            (Peek(1).Token = tkIDENT) and (Peek(2).Token in SEPARATORS + [tkUNKNOWN]);
end;

function TParser.ParseUnit(): XTree_Node;
var
  Doc: TDocPos;
  Name: string;
  Section, k, LastSection, SavedSectionIndent: Int32;
  Bodies: array[0..3] of XNodeArray;
  Lists: array[0..3] of XTree_ExprList;
  Nodes: XNodeArray;
begin
  Doc := DocPos;
  SavedSectionIndent := FSectionIndent;
  FSectionIndent := CurrentIndent();
  Next(); // consume `unit`
  Name := Consume(tkIDENT).Value;

  for k := 0 to 3 do Bodies[k] := nil;
  LastSection := -1;
  try
    while True do
    begin
      SkipTokens(SEPARATORS);
      if Current.Token = tkUNKNOWN then Break;

      Section := SectionIndex();
      if (Section < 0) or (CurrentIndent() <> FSectionIndent) then
        RaiseExpected('`interface`, `implementation`, `initialization` or `finalization`', FPos);
      if Section <= LastSection then
        RaiseExceptionFmt('`%s` cannot come here: the sections of a unit are interface, implementation, initialization and finalization, each at most once and in that order',
          [UNIT_SECTIONS[Section]]);
      LastSection := Section;
      Next(); // consume the section word

      // statements at the column of `unit` or deeper, up to the next section
      Nodes := ParseBlock(FSectionIndent - 1);
      for k := 0 to High(Nodes) do
        Bodies[Section] += Nodes[k];
    end;
  finally
    FSectionIndent := SavedSectionIndent;
  end;

  for k := 0 to 3 do
    if Bodies[k] <> nil then
      Lists[k] := XTree_ExprList.Create(Bodies[k], FContext, Doc)
    else
      Lists[k] := nil;

  Result := XTree_Unit.Create(Name, Lists[0], Lists[1], Lists[2], Lists[3], FContext, Doc);
end;

// -- Basics -------------------------------------------------------------------

procedure TParser.RaiseException(msg: string);
begin
  FContext.RaiseException(eSyntaxError, msg, DocPos);
end;

procedure TParser.RaiseExceptionFmt(msg: string; fmt: array of const);
begin
  FContext.RaiseExceptionFmt(eSyntaxError, msg, fmt, DocPos);
end;

function TParser.DocPos: TDocPos;
begin
  if FPos = 0 then Result := FTokenizer.Tokens[0].DocPos
  else             Result := FTokenizer.Tokens[FPos].DocPos;
end;

function TParser.Current: TToken;
begin
  Result := FTokenizer.Tokens[FPos];
end;

function TParser.Peek(n: Int32=1): TToken;
begin
  Result := FTokenizer.Tokens[FPos + n];
end;

procedure TParser.SkipTokens(tokens: TTokenKindSet);
begin
  while (Current.Token in Tokens) do Inc(FPos);
end;

procedure TParser.SkipNewline;
begin
  while (Current.Token = tkNEWLINE) do Inc(FPos);
end;

procedure TParser.SetInsesitive(Value: Boolean = True);
begin
  FLineInsenstive.Add(Value);
end;

procedure TParser.ResetInsesitive();
begin
  FLineInsenstive.Pop();
end;

function TParser.IsInsesitive(): Boolean;
begin
  Result := FLineInsenstive.Data[FLineInsenstive.High];
end;

function TParser.Next(IncOrder: EIncOrder=PostInc; Increment: Int32=1): TToken;
begin
  if IsInsesitive then SkipNewline;
  if IncOrder = PostInc then
  begin
    Result := FTokenizer.Tokens[FPos];
    Inc(FPos, Increment);
  end else
  begin
    Inc(FPos, Increment);
    Result := FTokenizer.Tokens[FPos];
  end;
end;

function TParser.NextIf(Token: ETokenKind; IncOrder: EIncOrder=PostInc; Increment: Int32=1): Boolean;
begin
  if IsInsesitive then SkipNewline;
  Result := Peek(Ord(IncOrder)).Token = Token;
  if Result then Inc(FPos, Increment);
end;

function TParser.NextIf(Tokens: array of ETokenKind; IncOrder: EIncOrder=PostInc; Increment: Int32=1): Boolean;
var i: Int32;
begin
  if IsInsesitive then SkipNewline;
  Result := False;
  for i := 0 to High(Tokens) do
  begin
    Result := Peek(Ord(IncOrder)).Token = Tokens[i];
    if Result then break;
  end;
  if Result then Inc(FPos, Increment);
end;

procedure TParser.RaiseExpected(const What: string; FoundIdx: Int32);
var
  P: TDocPos;
  Found: TToken;
  j: Int32;
begin
  if FoundIdx > High(FTokenizer.Tokens) then FoundIdx := High(FTokenizer.Tokens);
  Found := FTokenizer.Tokens[FoundIdx];
  P := Found.DocPos;
  j := FoundIdx - 1;
  while (j >= 0) and (FTokenizer.Tokens[j].Token = tkNEWLINE) do Dec(j);
  if (j >= 0) and ((Found.Token = tkUNKNOWN) or (Found.DocPos.Line > FTokenizer.Tokens[j].DocPos.Line)) then
  begin
    P := FTokenizer.Tokens[j].DocPos;
    Inc(P.Column, FTokenizer.Tokens[j].TextLength);
  end;
  FContext.RaiseExceptionFmt(eSyntaxError, eExpectedButFound, [What, Found.Describe], P);
end;

procedure TParser.Expect(Token: ETokenKind);
begin
  if Token <> Current.Token then
    RaiseExpected(TokenDescr(Token), FPos);
end;

procedure TParser.ExpectAny(Tokens: array of ETokenKind);
begin
  if not (Current.Token in Tokens) then
    RaiseException(eUnexpected);
end;

function TParser.Consume(Token: ETokenKind; IncOrder: EIncOrder=PostInc; Increment: Int32=1): TToken;
begin
  if IsInsesitive then SkipNewline();
  Result := Next(IncOrder, Increment);
  if Token <> Result.Token then
  begin
    if IncOrder = PostInc then RaiseExpected(TokenDescr(Token), FPos - Increment)
    else RaiseExpected(TokenDescr(Token), FPos);
  end;
end;

procedure TParser.ConsumeSeparator();
begin
  if FTokenizer.Tokens[FPos].Token = tkUNKNOWN then Exit;
  if not (FTokenizer.Tokens[FPos].Token in SEPARATORS) then
    RaiseExpected('`;` or a new line', FPos)
  else
    Next();
end;

// -- Operator helpers ---------------------------------------------------------

function TParser.OperatorPrecedence(): Int8;
var def: TOperatorPrecedence = (prec: -1; assoc: 0);
begin
  if FStopAtIn and (Current.Token = tkKW_IN) then Exit(-1);
  // what follows the block of a lambda is a new statement, also when it starts
  // like an operator (`if`, `(`, `-`)
  if (FPos = FLambdaEnd) and (FTokenizer.Tokens[FPos-1].Token in SEPARATORS) then Exit(-1);
  Result := PrecedenceMap.GetDef(Current.Token, def).prec;
end;

function TParser.OperatorAssoc(): Int8;
var def: TOperatorPrecedence = (prec: 0; assoc: 1);
begin
  Result := PrecedenceMap.GetDef(Current.Token, def).assoc;
end;

function TParser.IS_UNARY: Boolean;
var def: TOperatorPrecedence = (prec: -1; assoc: 0);
begin
  Result := UnaryPrecedenceMap.GetDef(Current.Token, def).prec <> -1;
end;

// -- Indentation helpers -------------------------------------------------------

function TParser.TokenIndentAt(Pos: Int32): Int32;
var p: Int32;
begin
  p := Pos;
  while (p < Length(FTokenizer.Tokens)) and
        (FTokenizer.Tokens[p].Token = tkNEWLINE) do
    Inc(p);
  if p < Length(FTokenizer.Tokens) then
    Result := FTokenizer.Tokens[p].DocPos.Column
  else
    Result := -1;
end;

function TParser.CurrentIndent(): Int32;
begin
  Result := TokenIndentAt(FPos);
end;

function TParser.OnSameLine(RefLine: Int32): Boolean;
begin
  // Current token is on the same line and not a newline or EOF.
  Result := (Current.Token <> tkNEWLINE) and
            (Current.Token <> tkUNKNOWN) and
            (DocPos.Line = RefLine);
end;

function TParser.AtEndOfLine(): Boolean;
begin
  Result := (Current.Token = tkNEWLINE) or (Current.Token = tkUNKNOWN);
end;

function TParser.LineStartIndent(Line: Int32): Int32;
var p: Int32;
begin
  p := 0;
  while p < Length(FTokenizer.Tokens) do
  begin
    if (FTokenizer.Tokens[p].Token <> tkNEWLINE) and
       (FTokenizer.Tokens[p].DocPos.Line = Line) then
    begin
      Result := FTokenizer.Tokens[p].DocPos.Column;
      Exit;
    end;
    Inc(p);
  end;
  Result := 0;
end;

// -- Core block parser ---------------------------------------------------------
//
//  ParseBlock(ParentIndent):
//    Skips blank lines, determines block indent from first real token.
//    Parses statements while indent > ParentIndent.
//    Stops (without consuming) when:
//      - indent <= ParentIndent  (dedent - caller's continuation keyword or EOF)
//      - tkUNKNOWN (EOF)
//
function TParser.ParseBlock(ParentIndent: Int32; EndSym:TTokenKindSet=[]): XNodeArray;
var
  blockIndent:  Int32;
  stmt:         XTree_Node;
  initialPos, outer: Int32;
begin
  SetLength(Result, 0);
  // f(lambda() ...): the `)` of the call ends the blocks in the lambda as well
  if FInLambda > 0 then Include(EndSym, tkRPARENTHESES);

  SkipTokens(SEPARATORS);
  if Current.Token = tkUNKNOWN then Exit;

  blockIndent := CurrentIndent();

  // An empty block is valid (e.g. a func with only a comment).
  if blockIndent <= ParentIndent then Exit;

  while True do
  begin
    SkipTokens(SEPARATORS);
    if Current.Token = tkUNKNOWN then break;

    // Dedented back to or past parent - stop, let caller handle it.
    if CurrentIndent() <= ParentIndent then break;

    // the next section of a unit
    if (FSectionIndent >= 0) and (CurrentIndent() = FSectionIndent) and (SectionIndex() >= 0) then
      break;

    // Indented inconsistently (past parent but below block level)
    if CurrentIndent() < blockIndent then
      RaiseException('Inconsistent indentation: unexpected dedent inside block');

    initialPos := FPos;
    outer      := FStatement;
    FStatement := CurrentIndent();
    stmt       := ParseStatement();
    FStatement := outer;

    // Two statements on one line need a `;` between them: `print q q` was
    // read as `print q` and the second q dropped.
    if (stmt <> nil) and (FPos > initialPos) and
       not (Current.Token in SEPARATORS + EndSym + [tkUNKNOWN]) and
       not (FTokenizer.Tokens[FPos-1].Token in SEPARATORS) and
       (Current.DocPos.Line = FTokenizer.Tokens[FPos-1].DocPos.Line) then
      RaiseExpected('`;` or a new line', FPos);

    SkipTokens(SEPARATORS);

    if stmt <> nil then
    begin
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := stmt;
    end;

    if Current.Token in EndSym then
      break;

    if (stmt = nil) and (FPos = initialPos) then
      RaiseException(eUnexpected + ', found: ' + Current.ToString);
  end;
end;

function TParser.ParseBlockAsExprList(ParentIndent: Int32; EndSym:TTokenKindSet=[]): XTree_ExprList;
begin
  Result := XTree_ExprList.Create(ParseBlock(ParentIndent, EndSym), FContext, DocPos);
end;

// -- ParseNSIdent -------------------------------------------------------------

function TParser.ParseNSIdent(DoInc: Boolean = False): TToken;
begin
  Self.SetInsesitive(False);
  Result := Consume(tkIDENT);
  while NextIf(tkCOLONCOLON) do
    Result.Value += '::' + Consume(tkIDENT).Value;
  if not DoInc then Dec(FPos);
  Self.ResetInsesitive();
end;

// -- Generic helpers -----------------------------------------------------------

// Lookahead: are we looking at `< IDENT [:IDENT] [, IDENT [:IDENT]]* > (` ?
// That pattern unambiguously means a generic instantiation, not a comparison.
// Saves and restores FPos unconditionally.
function TParser.IsGenericCallAhead(): Boolean;
var
  saved: Int32;
begin
  Result := False;
  if Current.Token <> tkLT then Exit;
  saved := FPos;
  try
    Next(); // skip <
    if Current.Token <> tkIDENT then Exit;
    Next(); // first type param name
    if Current.Token = tkCOLON then begin Next(); Next(); end; // skip :constraint
    while Current.Token = tkCOMMA do
    begin
      Next(); // skip ,
      if Current.Token <> tkIDENT then Exit;
      Next(); // next type param name
      if Current.Token = tkCOLON then begin Next(); Next(); end;
    end;
    if Current.Token <> tkGT then Exit;
    Next(); // skip >
    Result := Current.Token = tkLPARENTHESES;
  finally
    FPos := saved;
  end;
end;

// Consume `< T[:constraint] [, U[:constraint]]* >`.
// Fills Params with type-param names, Constraints with constraint name ('' = none).
// Returns Params for convenience.
function TParser.ParseTypeParams(): TStringArray;
begin
  Result := [];
  Consume(tkLT);
  repeat
    Result += Consume(tkIDENT, PostInc).Value;
    // optional :constraint
    if NextIf(tkCOLON) then
      Consume(tkIDENT, PostInc); // constraint name consumed but stored via ParseTypeParamsFull
  until not NextIf(tkCOMMA);
  Consume(tkGT);
end;

// Full version that also returns the parallel constraint array.
procedure TParser.ParseTypeParamsFull(out Params: TStringArray; out Constraints: TStringArray);
begin
  Params      := [];
  Constraints := [];
  Consume(tkLT);
  repeat
    Params += Consume(tkIDENT, PostInc).Value;
    if NextIf(tkCOLON) then
    begin
      // allow array constraint
      if Current.Token = tkKW_ARRAY then
         Constraints += Consume(tkKW_ARRAY, PostInc).Value
      else
        // other cases
        Constraints += Consume(tkIDENT, PostInc).Value;
    end
    else
      Constraints += '';
  until not NextIf(tkCOMMA);
  Consume(tkGT);
end;

// Consume `< TypeName [, TypeName]* >` and resolve each name to an XType.
// Used at callsites: Compare<Int>(x, y)
function TParser.ParseTypeParams_Concrete(): XTypeArray;
var
  typ:  XType;
begin
  Result := [];
  Consume(tkLT);
  repeat
    typ := ParseAddType('', False, True); // AllowUntyped=True
    if typ = nil then
      RaiseException('Expected a valid type in generic instantiation');
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := typ;
  until not NextIf(tkCOMMA);
  Consume(tkGT);
end;

// -- print ---------------------------------------------------------------------

function TParser.ParsePrint(): XTree_Print;
var
  exprs: XNodeArray;
  _pos:  TDocPos;
begin
  _pos  := DocPos;
  Consume(tkKW_PRINT);
  exprs := ParseExpressionList(False, True);
  Result := XTree_Print.Create(exprs, FContext, _pos);
  SkipTokens(SEPARATORS);
end;

// -- import --------------------------------------------------------------------

// import 'path/shapes.xpr' or import Shapes, the file by that name (without its
// extension), then `as S`, `as *` or nothing for its own name
function TParser.ParseImport(): XTree_ImportUnit;
var
  UnitPath, UnitAlias: string;
  Named: Boolean;
  Start: TDocPos;
begin
  Consume(tkKW_IMPORT);
  Start := DocPos; // the unit: where an error about it points

  Named := Current.Token = tkIDENT;
  if not Named and (Current.Token <> tkSTRING) then
    RaiseExpected('the name of a unit, or its path as a string literal', FPos);

  UnitPath := Current.Value;
  Next();
  UnitAlias := UnitPath;
  while Named and NextIf(tkDOT) do
  begin
    UnitAlias := Consume(tkIDENT).Value;
    UnitPath  += '.' + UnitAlias;
  end;

  if NextIf(tkKW_AS) then
  begin
    if Current.Token = tkMUL then begin UnitAlias := ''; Next(); end
    else UnitAlias := Consume(tkIDENT).Value;
  end else if not Named then
  begin
    UnitAlias := ChangeFileExt(ExtractFileName(UnitPath), '');
    if UnitAlias = '' then
      RaiseException(
        'Could not determine an alias for the imported unit. Please provide one using "as".');
  end;

  Result := XTree_ImportUnit.Create(UnitPath, UnitAlias, FContext, Start);
end;

// uses SysUtils, Classes: units by their name, as in Pascal. A unit is one for
// the whole program, whoever uses it, and its names are both `SysUtils.Trim`
// and, unless something nearer has that name, `Trim`.
function TParser.ParseUses(): XTree_Node;
var
  Nodes: XNodeArray;
  Import: XTree_ImportUnit;
  Doc: TDocPos;
  Name: string;
begin
  Doc := DocPos;
  Nodes := nil;
  Next();
  repeat
    Name := Consume(tkIDENT).Value;
    while NextIf(tkDOT) do Name += '.' + Consume(tkIDENT).Value;
    Import := XTree_ImportUnit.Create(Name, Name, FContext, Doc);
    Import.UsesUnit := True;
    Nodes += Import;
  until not NextIf(tkCOMMA);
  Result := XTree_ExprList.Create(Nodes, FContext, Doc);
  XTree_ExprList(Result).NoScope := True;
end;

// -- ParseAddType --------------------------------------------------------------
//
//  BlockParentIndent is only meaningful when parsing a record/class type that
//  might open an indented field block.  Pass the column of the enclosing
//  'type' or 'record' keyword so ParseAddType knows what indent a block would
//  start from.
//
{ array[N] of T  |  array[Lo..Hi] of T  |  array[N, M] of T (= array[N] of array[M] of T)
  A fixed-size value type (XType_StaticArray). Bounds are integer literals. }
function TParser.ParseStaticArrayType(AllowUntyped: Boolean): XType;
var
  Los, Counts: array of Int64;
  IndexNames: TStringArray;
  Lo, Hi: Int64;
  k: Int32;

  function Bound(): Int64;
  var Neg: Boolean;
  begin
    Neg := NextIf(tkMINUS);
    if Current.Token <> tkINTEGER then
      RaiseExceptionFmt(eExpectedButFound, ['an integer array bound', Current.Value]);
    Result := StrToInt64(Current.Value);
    if Neg then Result := -Result;
    Next();
  end;

begin
  Consume(tkLSQUARE);
  Los := nil; Counts := nil; IndexNames := nil;
  repeat
    // array[Bool] of T, array[TColor] of T: an item for each value
    SetLength(IndexNames, Length(Los) + 1);
    if Current.Token = tkIDENT then
    begin
      Lo := 0;
      Hi := 0;
      // (a type that is declared later has its bounds filled in by then)
      if not OrdinalBounds(FContext.GetType(Current.Value), Lo, Hi) then
        IndexNames[High(IndexNames)] := Current.Value;
      Next();
      SetLength(Los, Length(Los) + 1); Los[High(Los)] := Lo;
      SetLength(Counts, Length(Counts) + 1); Counts[High(Counts)] := Hi - Lo + 1;
      Continue;
    end;
    Lo := Bound();
    if NextIf(tkDOTDOT) then
    begin
      Hi := Bound();
      if Hi < Lo then
        FContext.RaiseExceptionFmt('Static array upper bound %d is below its lower bound %d', [Hi, Lo], DocPos);
      SetLength(Los, Length(Los) + 1); Los[High(Los)] := Lo;
      SetLength(Counts, Length(Counts) + 1); Counts[High(Counts)] := Hi - Lo + 1;
    end else
    begin
      if Lo <= 0 then
        FContext.RaiseExceptionFmt('Static array length must be positive, got %d', [Lo], DocPos);
      SetLength(Los, Length(Los) + 1); Los[High(Los)] := 0;
      SetLength(Counts, Length(Counts) + 1); Counts[High(Counts)] := Lo;
    end;
  until not NextIf(tkCOMMA);
  Consume(tkRSQUARE);
  Consume(tkKW_OF);

  Result := ParseAddType('', False, AllowUntyped);
  for k := High(Counts) downto 0 do
  begin
    Result := XType_StaticArray.Create(Result, Los[k], Counts[k]);
    XType_StaticArray(Result).IndexTypeName := IndexNames[k];
    FContext.AddManagedType(Result);
  end;
end;

function TParser.ParseAddType(Name: string='';
                              SkipFinalSeparators: Boolean=True;
                              AllowUntyped: Boolean=False;
                              BlockParentIndent: Int32=-1): XType;
var
  i:           Int32;
  Idents:      XIdentNodeList;
  DType:       XType;
  Fields:      XStringList;
  Types:       XTypeList;
  Args:        TStringArray;
  ArgTypes:    XTypeArray;
  ArgPass:     TPassArgsBy;
  RetType:     XType;
  wasCurlyRec, isLambda, isRef, isPacked: Boolean;
  FieldVis: EFieldVisibility;
  Visibilities: array of EFieldVisibility;
  TargetName,  callingConv: string;
  Expr:        XTree_Node;
  kwLine:      Int32;
  recParentIndent: Int32;
  // enum parsing
  EnumNames:   TStringArray;
  EnumValues:  array of Int64;
  EnumNextVal: Int64;
  EnumMember:  string;
  // generic
  ExplicitTypes: XTypeArray;
  MangledName: string;
begin
  Result := nil;
  SetInsesitive();
  SkipNewline();

  if NextIf(tkDEREF) then
    Result := XType_Pointer.Create(ParseAddType('', False))
  else case Current.Token of

    // class of TFoo: TFoo or a descendant, as a value
    tkKW_CLASS:
      begin
        Next();
        Consume(tkKW_OF);
        Result := FContext.ClassRefOf(ParseAddType('', False));
      end;

    tkKW_TYPE:
      begin
        Result      := XType.Create(xtUnknown);
        Result.Name := Current.Value;
        FContext.AddManagedType(Result);
        Next();
      end;

    tkKW_SPECIALIZE:
      begin
        Next(); // consume specialize
        TargetName := ParseNSIdent(True).Value;
        ExplicitTypes := ParseTypeParams_Concrete();

        MangledName := TargetName;
        for i := 0 to High(ExplicitTypes) do
        begin
          if ExplicitTypes[i].BaseType <> xtUnknown then
            FContext.ResolveToFinalType(ExplicitTypes[i]);

          if ExplicitTypes[i].BaseType = xtUnknown then
            MangledName += '_' + ExplicitTypes[i].Name
          else
            MangledName += '_' + TypeArgKey(ExplicitTypes[i]);
        end;

        Result := FContext.GetType(XprCase(MangledName));
        if Result = nil then
          Result := FContext.SpecializeType(TargetName, MangledName, ExplicitTypes, DocPos);
      end;

    tkIDENT:
      begin
        // Syntax: enum(Red, Green = 5, Blue)
        //  Values default to 0, auto-increment after each member.
        //  An explicit "= N" resets the counter; the next member gets N+1.
        if XprCase(Current.Value) = 'enum' then
        begin
          Next();   // consume 'enum'
          Consume(tkLPARENTHESES);

          EnumNames := nil;
          EnumValues := nil;
          EnumNextVal := 0;

          while Current.Token <> tkRPARENTHESES do
          begin
            EnumMember := Consume(tkIDENT).Value;
            if NextIf(tkEQ) then
              EnumNextVal := Consume(tkINTEGER).Value.ToInt64();

            SetLength(EnumNames,  Length(EnumNames)  + 1);
            SetLength(EnumValues, Length(EnumValues) + 1);
            EnumNames[High(EnumNames)]   := EnumMember;
            EnumValues[High(EnumValues)] := EnumNextVal;
            Inc(EnumNextVal);

            NextIf(tkCOMMA);
          end;
          Consume(tkRPARENTHESES);

          Result := XType_Enum.Create(EnumNames, EnumValues);
          FContext.AddManagedType(Result);
        end
        // set of EColor, set of Char, set of enum(Red, Green)
        else if (XprCase(Current.Value) = 'set') and (Peek(1).Token = tkKW_OF) then
        begin
          Next(); Next();
          Result := FContext.NewSetType(ParseAddType('', False), 0, 255, DocPos);
        end
        // ── contextual keyword: typeof ────────────────────────────────────────
        else if (XprCase(Current.Value) = 'typeof') and
                (Peek(1).Token = tkLPARENTHESES) then
        begin
          Next();
          Consume(tkLPARENTHESES);
          Expr := ParseExpression(False, False);
          Consume(tkRPARENTHESES);
          Result            := XType.Create(xtUnknown);
          Result.Name       := '';
          Result.TypeOfExpr := Pointer(Expr.Copy());
          FContext.AddManagedType(Result);
        end
        // ── regular identifier (type name / forward reference) ────────────────
        else
        begin
          TargetName := ParseNSIdent(False).Value;
          Result := FContext.GetType(TargetName);
          if Result = nil then
          begin
            Result      := XType.Create(xtUnknown);
            Result.Name := TargetName;
            FContext.AddManagedType(Result);
          end;
          Next();
        end;
      end;

    // record: inline if tokens follow on same line, block otherwise
    // compact:  TPoint = record x, y: Int
    // block:    TRec = record
    //             s: string
    tkKW_PACKED, tkKW_RECORD, tkLPARENTHESES:
      begin
        isPacked := NextIf(tkKW_PACKED);
        kwLine      := DocPos.Line;
        wasCurlyRec := Next().Token = tkLPARENTHESES;

        Fields.Init([]);
        Types.Init([]);
        Visibilities := nil;

        if wasCurlyRec or OnSameLine(kwLine) then
        begin
          if wasCurlyRec then SkipNewline;
          // Single line form `record`: only parse fields on the same line as 'record'.
          // Do NOT SkipNewline here, that would walk onto the next declaration.
          while (Current.Token = tkIDENT) and (wasCurlyRec or OnSameLine(kwLine)) do
          begin
            ParseVisibility(FieldVis, [tkIDENT]);
            Idents := ParseIdentList(True);
            Consume(tkCOLON);
            // SkipFinalSeparators=False: let us control when to eat the terminator
            DType := ParseAddType('', False, AllowUntyped);
            // Eat an optional semicolon but never a newline - that belongs to the outer loop
            if Current.Token = tkSEMI then Next();
            for i := 0 to Idents.High do
            begin
              Fields.Add(XTree_Identifier(Idents.Data[i]).Name);
              Types.Add(DType);
              Insert(FieldVis, Visibilities, Length(Visibilities));
              Idents.Data[i].Free();
            end;
            if wasCurlyRec then SkipNewline;
          end;

          if wasCurlyRec then Consume(tkRPARENTHESES);
        end else
        begin
          // -- Block form ---------------------------------------------------
          // Body is indented past BlockParentIndent [the 'record' keyword's col].
          // If no BlockParentIndent supplied, use the current indent as parent.
          if BlockParentIndent >= 0 then
            recParentIndent := BlockParentIndent
          else
            recParentIndent := LineStartIndent(kwLine); // DocPos.Column;

          SkipTokens(SEPARATORS);
          while CurrentIndent() > recParentIndent do
          begin
            SkipTokens(SEPARATORS);
            if Current.Token <> tkIDENT then break;
            ParseVisibility(FieldVis, [tkIDENT]);
            Idents := ParseIdentList(True);
            Consume(tkCOLON);
            DType  := ParseAddType('', True, AllowUntyped);
            SkipTokens(SEPARATORS);
            for i := 0 to Idents.High do
            begin
              Fields.Add(XTree_Identifier(Idents.Data[i]).Name);
              Types.Add(DType);
              Insert(FieldVis, Visibilities, Length(Visibilities));
              Idents.Data[i].Free();
            end;
          end;
        end;

        if Fields.Size = 0 then
          RaiseExceptionFmt(eExpectedButFound, ['field variables', 'the end of the record']);

        Result := XType_Record.Create(Fields, Types);
        XType_Record(Result).Aligned := not isPacked;
        for i := 0 to High(Visibilities) do
          if Visibilities[i] <> fvPublic then
          begin
            XType_Record(Result).FieldVisibility := Visibilities;
            Break;
          end;
        FContext.AddManagedType(Result);
      end;

    tkKW_ARRAY:
      begin
        if AllowUntyped and (Peek().Token <> tkKW_OF) then
        begin
          Result      := XType.Create(xtUnknown);
          Result.Name := Current.Value;
          FContext.AddManagedType(Result);
          Next();
        end else
        begin
          Next();
          if Current.Token = tkLSQUARE then
            Result := ParseStaticArrayType(AllowUntyped)
          else
          begin
            Consume(tkKW_OF);
            Result := XType_Array.Create(ParseAddType('', False, AllowUntyped));
            FContext.AddManagedType(Result);
          end;
        end;
      end;

    tkKW_FUNC, tkKW_LAMBDA:
      begin
        isLambda := Next().Token = tkKW_LAMBDA;
        SetLength(Args, 0);
        SetLength(ArgTypes, 0);
        SetLength(ArgPass, 0);
        RetType := nil;

        if NextIf(tkLPARENTHESES) then
        begin
          while Current.Token <> tkRPARENTHESES do
          begin
            isRef  := NextIf(tkKW_REF);
            DType  := ParseAddType('', False);
            SetLength(ArgTypes, Length(ArgTypes) + 1);
            ArgTypes[High(ArgTypes)] := DType;
            SetLength(ArgPass, Length(ArgPass) + 1);
            if isRef then ArgPass[High(ArgPass)] := pbRef
            else          ArgPass[High(ArgPass)] := pbCopy;
            if not NextIf(tkCOMMA) then break;
          end;
          Consume(tkRPARENTHESES);
        end;

        if Current.Token = tkCOLON then
        begin
          Next();
          RetType := ParseAddType('', False);
        end;

        Result := XType_Method.Create('', ArgTypes, ArgPass, RetType, False);

        if Current.Token = tkSEMI then
        begin
          Next();
          if Current.Token = tkIDENT then
          begin
            callingconv := Current.Value;
            Next();
            XType_Method(Result).CallingConvention := XprCase(callingConv);
            if StrToABI(callingConv) <> FFI_UNKNOWN_ABI then
              XType_Method(Result).BaseType := xtExternalMethod;
          end;
        end;

        if isLambda then
        begin
          FContext.AddManagedType(Result);
          Result := FContext.NewLambdaType(Result);
        end else
          FContext.AddManagedType(Result);
      end;

  else
    RaiseExpected('a type', FPos);
  end;

  if Name <> '' then
    FContext.AddType(Name, Result);

  if SkipFinalSeparators then
    SkipTokens(SEPARATORS);

  ResetInsesitive();
end;

// -- if ------------------------------------------------------------------------
//
//  if (cond) then              ← block body (newline after 'then')
//    stmt1
//    stmt2
//  elif (cond2) then           ← continuation at same col as 'if'
//    stmt3
//  else                        ← continuation at same col as 'if'
//    stmt4
//
//  if (cond) then stmt         ← single-statement body (token on same line)
//
function TParser.ParseIf(): XTree_If;
var
  myIndent:   Int32;
  myLine:     Int32;
  Condition:  XTree_Node;
  Conditions: specialize TArrayList<XTree_Node>;
  Bodys:      specialize TArrayList<XTree_Node>;
  ElseBody:   XTree_ExprList;

  function ParseBody(): XTree_ExprList;
  begin
    if AtEndOfLine() then
      // block form
      Result := ParseBlockAsExprList(myIndent)
    else
      // single-statement form: token already on this line
      Result := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);
  end;

begin
  myIndent := DocPos.Column;
  myLine   := DocPos.Line;
  Consume(tkKW_IF);
  //Consume(tkLPARENTHESES);
  Condition := ParseExpression(False);
  //Consume(tkRPARENTHESES);

  Bodys.Init([]);
  Conditions.Init([]);
  ElseBody := nil;

  Consume(tkKW_THEN); // enforce structure
  Bodys.Add(ParseBody());
  Conditions.Add(Condition);

  // Handle elif / else continuations at the same indent level
  while True do
  begin
    SkipTokens(SEPARATORS);
    if CurrentIndent() <> myIndent then break;

    if Current.Token = tkKW_ELIF then
    begin
      Next(); // consume 'elif'
      //Consume(tkLPARENTHESES);
      Condition := ParseExpression(False);
      //Consume(tkRPARENTHESES);
      consume(tkKW_THEN); // enforce structure
      Bodys.Add(ParseBody());
      Conditions.Add(Condition);
    end else if Current.Token = tkKW_ELSE then
    begin
      Next(); // consume 'else'
      ElseBody := ParseBody();
      break;  // else is always the last clause
    end else
      break;
  end;

  Result := XTree_If.Create(
    XNodeArray(Conditions.RawOfManaged()),
    XNodeArray(Bodys.RawOfManaged()),
    ElseBody, FContext, DocPos);
end;

// -- switch/case ---------------------------------------------------------------
//  mini
//  switch expr of
//    case 1:   stmt
//    case 2,3: stmt
//    case 5..9: stmt
//  else
//    stmt
function TParser.ParseSwitch(): XTree_Case;
var
  myIndent:      Int32;
  lbl, Expression:    XTree_Node;
  Branches:      specialize TArrayList<TCaseBranch>;
  CurrentBranch: TCaseBranch;
  ElseBody:      XTree_Node;
  caseIndent:    Int32;  // indent of 'case' / 'else' labels
begin
  myIndent   := DocPos.Column;
  Consume(tkKW_SWITCH);
  Expression := ParseExpression(False);
  Consume(tkKW_OF);

  Branches.Init([]);
  ElseBody := nil;

  // The case labels are indented one level past the switch keyword.
  // We discover that indent from the first label.
  SkipTokens(SEPARATORS);
  if Current.Token = tkUNKNOWN then
  begin
    Result := XTree_Case.Create(Expression, Branches.RawOfManaged(), nil, FContext, DocPos);
    Exit;
  end;

  caseIndent := CurrentIndent();
  if caseIndent <= myIndent then
  begin
    Result := XTree_Case.Create(Expression, Branches.RawOfManaged(), nil, FContext, DocPos);
    Exit;
  end;

  while True do
  begin
    SkipTokens(SEPARATORS);
    if Current.Token = tkUNKNOWN then break;
    if CurrentIndent() < caseIndent then break; // dedented past case labels

    case Current.Token of
      tkKW_CASE:
        begin
          Next(); // consume 'case'
          CurrentBranch.Labels.Init([]);

          // Parse comma-separated labels
          repeat
            SkipNewline;
            lbl := ParseExpression(False, False);
            if lbl = nil then
              RaiseException('Expected case label expression');
            // a range label: case 'a'..'z':
            if NextIf(tkDOTDOT) then
              lbl := XTree_InRanges.Create(nil, [lbl], [ParseExpression(False, False)], FContext, lbl.FDocPos);
            CurrentBranch.Labels.Add(lbl);
          until not NextIf(tkCOMMA);

          Consume(tkCOLON);

          // Body is indented past the 'case' label's column.
          CurrentBranch.Body := ParseBlockAsExprList(caseIndent);
          Branches.Add(CurrentBranch);
        end;

      tkKW_ELSE: // also as one of the labels
        begin
          Next();
          ElseBody := ParseBlockAsExprList(caseIndent);
          Break;
        end;

      tkNEWLINE, tkSEMI:
        Next();
    else
      FContext.RaiseException(eInvalidExpression+' - Dedent expected', DocPos);
    end;
  end;

  if (ElseBody = nil) and (Current.Token = tkKW_ELSE) and (CurrentIndent() = myIndent) then
  begin
    Next(); // consume 'else'
    ElseBody := ParseBlockAsExprList(myIndent);
  end;

  Result := XTree_Case.Create(
    Expression, Branches.RawOfManaged(), ElseBody, FContext, DocPos);
end;

// -- while ---------------------------------------------------------------------
//
//  while (cond) do       ← block (newline after 'do')
//    stmt1
//
//  while (cond) do stmt  ← single statement
//
function TParser.ParseWhile(): XTree_While;
var
  myIndent:  Int32;
  Condition: XTree_Node;
  Body:      XTree_ExprList;
begin
  myIndent  := DocPos.Column;
  Consume(tkKW_WHILE);
  //Consume(tkLPARENTHESES);
  Condition := ParseExpression(False);
  //Consume(tkRPARENTHESES);

  Consume(tkKW_DO); // enforce structure

  Inc(FLooping);
  try
    if AtEndOfLine() then
      Body := ParseBlockAsExprList(myIndent)
    else
      Body := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);
  finally
    Dec(FLooping);
  end;

  Result := XTree_While.Create(Condition, Body, FContext, DocPos);
end;

function TParser.ParsePass(): XTree_Pass;
begin
  Result := XTree_Pass.Create(FContext, DocPos);
  Consume(tkKW_PASS);
end;

// -- repeat-until --------------------------------------------------------------
//
//  repeat            ← block body
//    stmt
//  until (cond)      ← continuation at same col as 'repeat'
//
function TParser.ParseRepeat(): XTree_Repeat;
var
  myIndent:  Int32;
  Condition: XTree_Node;
  Body:      XTree_ExprList;
begin
  myIndent := DocPos.Column;
  Consume(tkKW_REPEAT);

  Inc(FLooping);
  try
    Body := ParseBlockAsExprList(myIndent);

    // 'until' must be at the same column as 'repeat'
    SkipTokens(SEPARATORS);
    if CurrentIndent() <> myIndent then
      RaiseException('`until` must be at the same indentation as `repeat`');
    Consume(tkKW_UNTIL);
    Condition := ParseExpression(False);

    Result := XTree_Repeat.Create(Condition, Body, FContext, DocPos);
  finally
    Dec(FLooping);
  end;
end;

// -- for (C-style) -------------------------------------------------------------

function TParser.ParseFor(): XTree_For;
var
  myIndent:              Int32;
  EntryStmt, Condition,
  LoopStmt:              XTree_Node;
  Body:                  XTree_ExprList;
  OpenML: Boolean;
begin
  myIndent := DocPos.Column;
  Consume(tkKW_FOR);
  OpenML := NextIf(tkLPARENTHESES);
  if OpenML then SkipNewline;

  if Current.Token = tkKW_VAR then
  begin
    EntryStmt := ParseVardecl();
    Consume(tkSEMI);
  end else
    EntryStmt := ParseExpression(True);
  if OpenML then SkipNewline;

  Condition := ParseExpression(True);
  if OpenML then SkipNewline;

  LoopStmt  := ParseExpression(False);
  if OpenML then SkipNewline;

  if OpenML then Consume(tkRPARENTHESES);

  Consume(tkKW_DO);

  Inc(FLooping);
  try
    if AtEndOfLine() then
      Body := ParseBlockAsExprList(myIndent)
    else
      Body := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);
  finally
    Dec(FLooping);
  end;

  Result := XTree_For.Create(EntryStmt, Condition, LoopStmt, Body, FContext, DocPos);
end;

// -- for-in --------------------------------------------------------------------

function TParser.ParseForIn(): XTree_Node;
var
  myIndent, i:   Int32;
  items:      XNodeList;
  collection: XTree_Node;
  body:       XTree_ExprList;
  _pos:       TDocPos;
  OldFPos:    Int32;
  DeclareVar: Byte;
  PatternNode: XTree_Node;
  idents: XIdentNodeList;
  nodes: XNodeArray;
  isInsensitive: Boolean;
begin
  _pos     := DocPos;
  myIndent := DocPos.Column;
  OldFPos  := FPos;

  Consume(tkKW_FOR);
  isInsensitive := NextIf(tkLPARENTHESES); // set line insenstive

  DeclareVar := 0;
  if NextIf(tkKW_VAR) then DeclareVar := 1
  else if NextIf(tkKW_REF) then DeclareVar := 2;

  items.Init([]);

  // Special case: var (x, y) - destructuring pattern inside for-in
  if (DeclareVar = 1) and (Current.Token = tkLPARENTHESES) then
  begin
    Next(); // consume '('
    idents := ParseIdentList(True);
    Consume(tkRPARENTHESES);

    SetLength(nodes, idents.Size);
    for i := 0 to idents.High do
      nodes[i] := idents.Data[i];
    items.Add(XTree_Destructure.Create(nodes, FContext, _pos));
  end else
  begin
    FStopAtIn := True;
    try
      repeat
        items.Add(ParseExpression(isInsensitive, False));
      until (not NextIf(tkCOMMA)) or (DeclareVar = 2);
    finally
      FStopAtIn := False;
    end;
  end;
  
  if not NextIf(tkKW_IN) then
  begin
    FPos := OldFPos;
    Exit(ParseFor());
  end;

  collection := ParseExpression(False);

  if isInsensitive then
    Consume(tkRPARENTHESES);

  Consume(tkKW_DO); // enforce structure

  Inc(FLooping);
  try
    if AtEndOfLine() then
      body := ParseBlockAsExprList(myIndent)
    else
      body := XTree_ExprList.Create(ParseStatement(), FContext, DocPos);
  finally
    Dec(FLooping);
  end;

  if items.Size = 1 then
    Result := XTree_ForIn.Create(items.Data[0], collection, DeclareVar, body, FContext, _pos)
  else
    Result := XTree_ForIn.Create(
      XTree_Destructure.Create(items.RawOfManaged(), FContext, _pos),
      collection, DeclareVar, body, FContext, _pos);
end;

// -- try/except ----------------------------------------------------------------
//
//  try
//    risky()
//  except on e: EType do      ← continuation at same col as 'try'
//    handle()
//  except                     ← catch-all, also at same col
//    fallback()
//
function TParser.ParseTry(): XTree_Node;
var
  myIndent:       Int32;
  TryBody:        XTree_Node;
  ElseBody:       XTree_Node;
  Doc:            TDocPos;
  Handlers:       specialize TArrayList<TExceptionHandler>;
  CurrentHandler: TExceptionHandler;
begin
  Doc      := Self.DocPos;
  myIndent := DocPos.Column;
  Consume(tkKW_TRY);

  TryBody := ParseBlockAsExprList(myIndent);

  Handlers.Init([]);
  ElseBody := nil;
  SkipTokens(SEPARATORS);

  if Current.Token = tkKW_FINALLY then
  begin
    Next(); // consume `finally`
    ElseBody := ParseBlockAsExprList(myIndent);
    Result := XTree_TryFinally.Create(
      TryBody as XTree_ExprList,
      ElseBody as XTree_ExprList,
      FContext, Doc
    );
  end else
  begin
    // 'except' continuations at same indent as 'try'
    while True do
    begin
      SkipTokens(SEPARATORS);
      if CurrentIndent() <> myIndent then break;
      if Current.Token <> tkKW_EXCEPT then break;

      Next(); // consume `except`

      if Current.Token = tkKW_ON then
      begin
        Next(); // consume `on`
        // `on E: EType do`, or `on EType do` when the handler needs no name
        if Peek(1).Token = tkCOLON then
        begin
          CurrentHandler.VarName := ParseNSIdent(True).Value;
          Consume(tkCOLON);
        end else
          CurrentHandler.VarName := '!_e';
        CurrentHandler.ExceptionType := ParseAddType();
        Consume(tkKW_DO); // enforce structure
        CurrentHandler.Body := ParseBlockAsExprList(myIndent);
        Handlers.Add(CurrentHandler);
      end else
      begin
        // catch-all `except` block
        ElseBody := ParseBlockAsExprList(myIndent);
        break;
      end;
    end;

    Result := XTree_Try.Create(
      TryBody as XTree_ExprList,
      Handlers.RawOfManaged(),
      ElseBody, FContext, Doc
    );
  end;
end;



function TParser.ParseWith(): XTree_Node;
var
  Doc: TDocPos;
  myIndent: Int32;
  Body: XTree_ExprList;
  Subjects: XNodeArray;
begin
  Doc      := Self.DocPos;
  myIndent := DocPos.Column;

  Consume(tkKW_WITH);
  Subjects := ParseExpressionList(False,False);
  Consume(tkKW_DO);

  Body := ParseBlockAsExprList(myIndent);

  Result := XTree_With.Create(Subjects, Body, FContext, Doc);
end;




// -- break / continue ---------------------------------------------------------

function TParser.ParseBreak(): XTree_Break;
begin
  Consume(tkKW_BREAK);
  if FLooping <= 0 then RaiseException('`break` is not allowed outside of a loop');
  Result := XTree_Break.Create(FContext, DocPos);
end;

function TParser.ParseContinue(): XTree_Continue;
begin
  Consume(tkKW_CONTINUE);
  if FLooping <= 0 then RaiseException('`continue` is not allowed outside of a loop');
  Result := XTree_Continue.Create(FContext, DocPos);
end;

// -- func ---------------------------------------------------------------------
//
//  func name(params): RetType    ← block body follows on next line(s)
//    stmt
//
//  func name(params): RetType => expr   ← single-expression shorthand
//
//  lambda(params): RetType ...   ← closure
//
//  operator <binop> (LHS, RHS): Res
function TParser.ParseFunction(IsExpression: Boolean = False): XTree_Node;
var
  myIndent:   Int32;
  myLine:     Int32;
  Name:       string;
  TypeName:   string;
  Idents:     TStringArray;
  Args:       TStringArray;
  DType:      XType;
  ByRef:      TPassArgsBy;
  Types:      XTypeArray;
  Body:       XTree_ExprList;
  Ret:        XType;
  HeaderDocPos: TDocPos;
  TypeParams: TStringArray;      // <T, U, ...> from declaration
  TypeConstraints: TStringArray; // parallel constraints: 'numeric', 'array', '' etc.
  Defaults: XNodeArray;          // parallel to Args: nil = required
  isLambda, isConstructor, isProperty, isOperator:   Boolean;
  HasReturn, HasBlockBox:  Boolean;
  TypeMethod: XType;
  Expr:       XTree_Node;
  CallingConv:string;


  procedure ParseParams();
  var i, l: Int32; isRef: Boolean; defaultExpr: XTree_Node;
  begin
    isRef := NextIf(tkKW_REF);
    while Current.Token = tkIDENT do
    begin
      SetLength(Idents, 0);
      Idents := ParseIdentListRaw(True);
      // `ref buffer` without a type: any variable, its memory is given
      if isRef and (Current.Token in [tkSEMI, tkRPARENTHESES]) then
        DType := FContext.UntypedVar()
      else
      begin
        Consume(tkCOLON);
        // AllowUntyped=True so param types named T/U/etc. (xtUnknown) are accepted
        DType := ParseAddType('', True, True);
      end;

      // Optional default value:  param: Type = expr
      defaultExpr := nil;
      if NextIf([tkASGN, tkEQ]) then
        defaultExpr := ParseExpression(False, False);

      SkipTokens(SEPARATORS);
      for i := 0 to High(Idents) do
      begin
        l := Length(Types);
        SetLength(Types,    l + 1);
        SetLength(Args,     l + 1);
        SetLength(ByRef,    l + 1);
        SetLength(Defaults, l + 1);
        Args[l]     := Idents[i];
        if isRef then ByRef[l] := pbRef else ByRef[l] := pbCopy;
        Types[l]    := DType;
        Defaults[l] := defaultExpr;
      end;
      isRef := NextIf(tkKW_REF);
    end;
  end;

begin
  myIndent     := DocPos.Column;
  myLine       := DocPos.Line;
  HeaderDocPos := DocPos;

  SetLength(TypeName, 0);
  SetLength(Args,     0);
  SetLength(ByRef,    0);
  SetLength(Types,    0);
  SetLength(TypeParams, 0);
  SetLength(TypeConstraints, 0);
  SetLength(Defaults, 0);

  isLambda      := False;
  isProperty    := False;
  isConstructor := False;
  isOperator    := False;

  case Current.Token of
    tkKW_FUNC:        begin Consume(tkKW_FUNC); end;
    tkKW_LAMBDA:      begin Consume(tkKW_LAMBDA);      isLambda      := True; end;
    tkKW_PROPERTY:    begin Consume(tkKW_PROPERTY);    isProperty    := True; end;
    tkKW_CONSTRUCTOR: begin Consume(tkKW_CONSTRUCTOR); isConstructor := True; end;
    tkKW_OPERATOR:    begin Consume(tkKW_OPERATOR);    isOperator    := True; end;
  end;

  // (`@static func ...` on one line too: the body is indented past the line)
  myIndent := LineStartIndent(myLine);
  // a.Do(lambda() ..   : the line of the second one starts in the block of the
  //   x()).Then(lambda()    first, and its own is indented past the statement
  if isLambda and (FStatement >= 0) and (FStatement < myIndent) and (FLambdaEnd >= 0) and
     (FTokenizer.Tokens[FLambdaEnd].DocPos.Line = myLine) then
    myIndent := FStatement;

  TypeMethod := nil;
  if not isLambda then
  begin
    if IsExpression then RaiseException('Anonymous function expected!');
    // Parse optional type-method prefix: TypeName.MethodName
    // AllowUntyped=True so generic param names in SelfType parse as xtUnknown
    if isOperator then
      Name := OperatorFuncName(TokenToOperatorArr[Next().Token])
    else
      TypeMethod := ParseAddType('', True, True);

    // Type params can appear in two positions:
    //
    //  BEFORE the dot - method on a generic type:
    //    func TArray<T>.Append(value: T)
    //    func Compare<T>(x,y: T)          ← no dot, T applies to the function itself
    //
    //  AFTER the method name - method with its own type params:
    //    func array.NumericSum<T:numeric>(): T
    //
    // Parse BEFORE the dot here:
    if Current.Token = tkLT then
      ParseTypeParamsFull(TypeParams, TypeConstraints);

    if NextIf(tkDOT) then
    begin
      Name := Consume(tkIDENT, PostInc).Value;

      // Parse AFTER the method name (only if not already parsed before the dot):
      if (Length(TypeParams) = 0) and (Current.Token = tkLT) then
        ParseTypeParamsFull(TypeParams, TypeConstraints);
    end
    else if not isOperator then
    begin
      Name       := TypeMethod.Name;
      TypeMethod := nil;
    end;
  end else
    Name       := '';

  HasReturn := False;
  Consume(tkLPARENTHESES);
  SetInsesitive();
  if Current.Token <> tkRPARENTHESES then ParseParams();
  Consume(tkRPARENTHESES);
  ResetInsesitive();

  if NextIf(tkCOLON) then
  begin
    Ret       := ParseAddType('', True, Length(TypeParams) > 0);
    HasReturn := True;
  end else
    Ret := nil;

  // allow a calling convention
  CallingConv := '';
  // (without a return type its `;` is still there: func Done(); cdecl)
  if (not HasReturn) and (Current.Token = tkSEMI) and (Peek(1).Token = tkIDENT) and
     (Peek(1).DocPos.Line = DocPos.Line) and (ConventionName(Peek(1).Value) <> '') then
    Next();
  if (Peek(-1).Token = tkSEMI) and (Current.Token = tkIDENT) then
  begin
    CallingConv := Current.Value;
    Next();
  end;

  SkipTokens(SEPARATORS);

  // -- Shorthand: func name(): T => expr --------------------------------------
  if HasReturn and NextIf(tkEQ) and (Consume(tkGT).Token = tkGT) then
  begin
    Expr := ParseExpression(False, False);
    Body := XTree_ExprList.Create(
      [XTree_Assign.Create(op_Asgn,
         XTree_Identifier.Create('result', FContext, DocPos),
         Expr, FContext, DocPos)],
      FContext, DocPos);
  end else
  begin
    // -- Block body: indented past the func keyword --------------------------
    HasBlockBox := False;
    if isLambda then HasBlockBox := Nextif(tkLPARENTHESES);

    // We have to control this explicitly, we might be inside a insenstive block
    SetInsesitive(False);

    if isLambda then Inc(FInLambda);
    Body := ParseBlockAsExprList(myIndent, [tkRPARENTHESES]);
    if isLambda then Dec(FInLambda);

    ResetInsesitive();
    if HasBlockBox then Consume(tkRPARENTHESES)
    else if isLambda then FLambdaEnd := FPos;
  end;

  Result := XTree_Function.Create(Name, Args, ByRef, Types, Ret, Body, FContext, HeaderDocPos);
  XTree_Function(Result).CallingConvention := CallingConv;
  XTree_Function(Result).TypeParams        := TypeParams;
  XTree_Function(Result).TypeConstraints   := TypeConstraints;
  XTree_Function(Result).ArgDefaults       := Defaults;
  XTree_Function(Result).isProperty        := isProperty;
  XTree_Function(Result).isConstructor     := isConstructor;

  if TypeMethod <> nil then
    XTree_Function(Result).SelfType := TypeMethod;

  // Wrap in XTree_GenericFunction when type params are declared
  if Length(TypeParams) > 0 then
    Result := XTree_GenericFunction.Create(Result, FContext, HeaderDocPos);

  if isLambda then
    Result := XTree_ClosureFunction.Create(Result as XTree_Function, FContext, HeaderDocPos);
end;

// -- ref declaration -----------------------------------------------------------

function TParser.ParseRefdecl(): XTree_Node;
var
  Identifiers: XIdentNodeList;
begin
  Next();
  Identifiers := ParseIdentList(True);
  Result := XTree_NonLocalDecl.Create(
    Identifiers, FContext, Identifiers.Data[0].FDocPos);
end;

// -- var / const declaration ---------------------------------------------------

function TParser.ParseVardecl(): XTree_Node;
var
  Nodes:   XNodeArray;
  Right:   XTree_Node;
  Pattern: XTree_Node;
  Left:    XIdentNodeList;
  Typ:     XType;
  tok:     TToken;
  i:       Int32;
begin
  tok := Current; // remember 'var' or 'const'
  Next();

  if Current.Token = tkLPARENTHESES then
  begin
    Next();
    Left := ParseIdentList(True);
    Consume(tkRPARENTHESES);
    SetLength(Nodes, Left.Size);
    for i := 0 to High(Nodes) do Nodes[i] := Left.Data[i];
    Pattern := XTree_Destructure.Create(Nodes, FContext, DocPos);
    Consume(tkASGN);
    Right := ParseExpression(False);
    Result := XTree_DestructureDecl.Create(
      Pattern as XTree_Destructure, Right, FContext, Pattern.FDocPos);
    Exit;
  end;

  Left  := ParseIdentList(True);
  Right := nil;
  if NextIf(tkCOLON) then
  begin
    Typ := ParseAddType('', False);
    if NextIf([tkEQ, tkASGN]) then Right := ParseExpression(False)
    else ConsumeSeparator();
  end else
  begin
    Typ := nil;
    Consume(tkASGN);
    Right := ParseExpression(False);
  end;

  Result := XTree_VarDecl.Create(
    Left, Right, Typ, tok.Token = tkKW_CONST, FContext, Left.Data[0].FDocPos);
end;

// -- class declaration ---------------------------------------------------------
//
//  type
//    TFoo = class(TBase)    ← ParentIndent is the 'type' block's parent indent
//      var x: Int           ← class body at TFoo's indent + 1
//      func Create()
//        self.x := 0
//
function TParser.ParseClassDecl(ClassDeclName: string; ParentIndent: Int32;
                                 ATypeParams: TStringArray = nil;
                                 ATypeConstraints: TStringArray = nil): XTree_ClassDecl;
var
  myIndent:   Int32;
  ParentName: string;
  ParentExplicitTypes: XTypeArray;
  TypeDecls:  XNodeArray;
  Fields:     XNodeArray;
  Methods:    XNodeArray;
  Annotation: XTree_ExprList;
  _pos:       TDocPos;
  tmpNode:    XTree_Node;
  AddedMethod, HasVis: Boolean;
  FieldVis:   EFieldVisibility;

  procedure SetFieldVisibility(Node: XTree_Node; Vis: EFieldVisibility);
  var k: Int32;
  begin
    if Node is XTree_VarDecl then
      XTree_VarDecl(Node).Visibility := Vis
    else if Node is XTree_ExprList then
      for k := 0 to High(XTree_ExprList(Node).List) do
        SetFieldVisibility(XTree_ExprList(Node).List[k], Vis);
  end;

begin
  _pos     := DocPos;
  myIndent := ParentIndent;   // column of 'class' keyword

  Consume(tkKW_CLASS);

  ParentName := '';
  SetLength(ParentExplicitTypes, 0);
  if NextIf(tkLPARENTHESES) then
  begin
    ParentName := ParseNSIdent(True).Value;

    // --- Parse generic arguments for parent class ---
    if Current.Token = tkLT then
    begin
      Consume(tkLT);
      repeat
        SetInsesitive();
        SetLength(ParentExplicitTypes, Length(ParentExplicitTypes) + 1);
        ParentExplicitTypes[High(ParentExplicitTypes)] := ParseAddType('', True, True);
        ResetInsesitive();
      until not NextIf(tkCOMMA);
      Consume(tkGT);
    end;
    // ------------------------------------------------

    Consume(tkRPARENTHESES);
  end;

  TypeDecls := nil;
  Fields    := nil;
  Methods   := nil;

  // Body is indented past myIndent.
  SkipTokens(SEPARATORS);
  while CurrentIndent() > myIndent do
  begin
    SkipTokens(SEPARATORS);
    if Current.Token = tkUNKNOWN then break;
    if CurrentIndent() <= myIndent then break;

    Annotation := ParseAnnotation();
    AddedMethod := False;

    // `private var x: Int`: the word applies to that declaration alone
    HasVis := ParseVisibility(FieldVis, [tkKW_VAR, tkKW_CONST, tkKW_FUNC, tkKW_PROPERTY, tkKW_CONSTRUCTOR]);
    if HasVis and (Current.Token in [tkKW_FUNC, tkKW_PROPERTY, tkKW_CONSTRUCTOR]) then
      RaiseException('`public`, `protected` and `private` apply to fields for now, not to methods');

    case Current.Token of
      tkKW_TYPE:
        begin
          tmpNode := ParseTypeDecl();
          if tmpNode is XTree_ExprList then
            TypeDecls := TypeDecls + XTree_ExprList(tmpNode).List
          else
            TypeDecls := TypeDecls + tmpNode;
        end;
      tkKW_VAR, tkKW_CONST:
        begin
          tmpNode := ParseVardecl();
          SetFieldVisibility(tmpNode, FieldVis);
          Fields += tmpNode;
        end;
      tkKW_FUNC, tkKW_PROPERTY, tkKW_CONSTRUCTOR:
      begin
        AddedMethod := True;
        Methods += ParseFunction();
      end;
      tkNEWLINE, tkSEMI:
        Next();
    else
      RaiseExceptionFmt(
        'Unexpected token in class body: `%s`. Expected `type`, `var`, `const`, or `func`.',
        [Current.Value]);
    end;

    if (Annotation <> nil)  and (AddedMethod) then
      XTree_Function(Methods[High(Methods)]).Annotations := Annotation
    else if Annotation <> nil then
      RaiseException(Current.Value + ' does not support annotations.');
  end;

  Result := XTree_ClassDecl.Create(
    ClassDeclName, ParentName, TypeDecls, Fields, Methods, FContext, _pos);
  Result.TypeParams          := ATypeParams;
  Result.TypeConstraints     := ATypeConstraints;
  Result.ParentExplicitTypes := ParentExplicitTypes;
end;

// -- type declaration ----------------------------------------------------------
//
//  Two forms:
//
//  1. Single (backward compat): type TAlias = array of Int
//
//  2. Block form:
//       type
//         TAlias  = array of Int
//         TPoint  = record x, y: Int
//         TRec    = record
//           s: string
//         TFoo    = class(TBase)
//           var x: Int
//           func Create() ...
//
// A type without a name gets that of its declaration, for messages. Not Pointer:
// all share the one there is, and `nil` is of it.
// type TPolygon = type TPointArray, at the second `type`
function TParser.AtDistinct(): Boolean;
begin
  Result := (Current.Token = tkKW_TYPE) and not (Peek(1).Token in SEPARATORS + [tkUNKNOWN]);
  if Result then Next();
end;

procedure TParser.NameType(Typ: XType; const Name: string);
begin
  if (Typ.Name = '') and not ((Typ is XType_Pointer) and not (Typ is XType_Array) and (XType_Pointer(Typ).ItemType = nil)) then
    Typ.Name := Name;
end;

// {$scopedenums off}: const Red = TColor.Red for each member of the enum
function TParser.EnumConstants(const Name: string; Typ: XType): XNodeArray;
var i: Int32;
begin
  Result := nil;
  if not (Typ is XType_Enum) or not FContext.FSettings.UnscopedEnums then Exit;
  for i := 0 to High(XType_Enum(Typ).MemberNames) do
    Result += XTree_VarDecl.Create(XType_Enum(Typ).MemberNames[i],
      XTree_Field.Create(
        XTree_Identifier.Create(Name, FContext, DocPos),
        XTree_Identifier.Create(XType_Enum(Typ).MemberNames[i], FContext, DocPos), FContext, DocPos),
      Typ, True, FContext, DocPos);
end;

function TParser.ParseTypeDecl(): XTree_Node;
var
  myIndent, declIndent: Int32;
  Name:        string;
  SourceName:  string;
  Typ:         XType;
  nodes:       XNodeArray;
  _pos, DeclPos: TDocPos;
  TypeParams:  TStringArray;
  Constraints: TStringArray;
  TypeDecl:    XTree_TypeDecl;
  ExplicitTypes: XTypeArray;
  enumConst:   XTree_Node;
  hasConsts, Distinct: Boolean;
begin
  _pos     := DocPos;
  myIndent := DocPos.Column;
  hasConsts := False;
  Consume(tkKW_TYPE);

  // -- Block form: 'type' alone on line --------------------------------------
  if AtEndOfLine() then
  begin
    SkipTokens(SEPARATORS);
    SetLength(nodes, 0);

    while CurrentIndent() > myIndent do
    begin
      SkipTokens(SEPARATORS);
      if Current.Token = tkUNKNOWN then break;
      if CurrentIndent() <= myIndent then break;

      declIndent := CurrentIndent();
      DeclPos := DocPos;
      Name := Consume(tkIDENT, PostInc).Value;

      // Optional generic type params in block form: TMyClass<K, V> = class
      TypeParams  := nil;
      Constraints := nil;
      if Current.Token = tkLT then
        ParseTypeParamsFull(TypeParams, Constraints);

      Consume(tkEQ, PostInc);

      if Current.Token = tkKW_SPECIALIZE then
      begin
        // type TA = specialize TSource<T1, T2>
        Next(); // consume 'specialize'
        SourceName    := ParseNSIdent(True).Value;
        ExplicitTypes := ParseTypeParams_Concrete();
        nodes += XTree_Specialize.CreateTypeSpec(Name, SourceName, ExplicitTypes, FContext, DocPos);
      end
      else if (Current.Token = tkKW_CLASS) and (Peek(1).Token <> tkKW_OF) then
      begin
        nodes += ParseClassDecl(Name, declIndent, TypeParams, Constraints);
      end
      else
      begin
        Distinct := AtDistinct();
        if Distinct and (Length(TypeParams) > 0) then
          RaiseException('A distinct type cannot have type parameters');
        SetInsesitive();
        Typ := ParseAddType('', True, Length(TypeParams) > 0, declIndent);
        if not Distinct then NameType(Typ, Name);
        ResetInsesitive();
        TypeDecl := XTree_TypeDecl.Create(Name, Typ, FContext, DeclPos);
        TypeDecl.Distinct        := Distinct;
        TypeDecl.TypeParams      := TypeParams;
        TypeDecl.TypeConstraints := Constraints;
        nodes += TypeDecl;
        for enumConst in EnumConstants(Name, Typ) do
        begin
          nodes += enumConst;
          hasConsts := True;
        end;
      end;
      SkipTokens(SEPARATORS);
    end;

    if Length(nodes) = 0 then
      RaiseException('Expected at least one type declaration inside `type` block');

    if Length(nodes) = 1 then
      Result := nodes[0]
    else
      Result := XTree_ExprList.Create(nodes, FContext, _pos);
    if hasConsts then XTree_ExprList(Result).NoScope := True;

    Exit;
  end;

  // -- Single form: type TAlias = ... ----------------------------------------
  declIndent := CurrentIndent();
  DeclPos := DocPos;
  Name := Consume(tkIDENT, PostInc).Value;

  // Optional generic type params: type TArray<T> = array of T
  SetLength(TypeParams, 0);
  SetLength(Constraints, 0);
  if Current.Token = tkLT then
    ParseTypeParamsFull(TypeParams, Constraints);

  Consume(tkEQ, PostInc);

  if Current.Token = tkKW_SPECIALIZE then
  begin
    // type TA = specialize TSource<T1, T2>
    Next(); // consume 'specialize'
    SourceName    := ParseNSIdent(True).Value;
    ExplicitTypes := ParseTypeParams_Concrete();
    Result := XTree_Specialize.CreateTypeSpec(Name, SourceName, ExplicitTypes, FContext, DocPos);
  end
  else if (Current.Token = tkKW_CLASS) and (Peek(1).Token <> tkKW_OF) then
  begin
    Result := ParseClassDecl(Name, myIndent, TypeParams, Constraints);
  end
  else
  begin
    Distinct := AtDistinct();
    if Distinct and (Length(TypeParams) > 0) then
      RaiseException('A distinct type cannot have type parameters');
    SetInsesitive();
    Typ := ParseAddType('', True, Length(TypeParams) > 0, myIndent);
    if not Distinct then NameType(Typ, Name);
    ResetInsesitive();
    TypeDecl := XTree_TypeDecl.Create(Name, Typ, FContext, DeclPos);
    TypeDecl.Distinct        := Distinct;
    TypeDecl.TypeParams      := TypeParams;
    TypeDecl.TypeConstraints := Constraints;
    Result := TypeDecl;
    nodes := EnumConstants(Name, Typ);
    if nodes <> nil then
    begin
      Insert(XTree_Node(TypeDecl), nodes, 0);
      Result := XTree_ExprList.Create(nodes, FContext, _pos);
      XTree_ExprList(Result).NoScope := True;
    end;
  end;
end;

// -- raise ---------------------------------------------------------------------

function TParser.ParseRaise(): XTree_Raise;
var
  name: string;
  _pos: TDocPos;
begin
  _pos := DocPos;
  Next(); // consume 'raise'

  // bare `raise` re-raises the exception being handled
  if (Current.Token in SEPARATORS + [tkUNKNOWN]) or (Current.DocPos.Line <> _pos.Line) then
    Exit(XTree_Raise.Create(nil, FContext, _pos));

  if (Current.Token = tkIDENT) and (Peek(1).Token = tkLPARENTHESES) then
  begin
    Name := ParseNSIdent(True).Value;
    Consume(tkLPARENTHESES);
    Result := XTree_Raise.Create(
      XTree_ClassCreate.Create(name, ParseExpressionList(True, True), FContext, _pos),
      FContext, _pos);
    Consume(tkRPARENTHESES);
  end else
    Result := XTree_Raise.Create(ParseExpression(False), FContext, _pos);
end;

// -- if-expression (ternary) ---------------------------------------------------

function TParser.ParseIfExpr(): XTree_IfExpr;
var
  _pos: TDocPos;
  Cond, ThenN, ElseN: XTree_Node;
begin
  _pos := DocPos;
  Consume(tkKW_IF);
  Consume(tkLPARENTHESES);
  Cond := ParseExpression(False);
  Consume(tkRPARENTHESES);
  ThenN := ParseExpression(False);
  Consume(tkKW_ELSE);
  ElseN := ParseExpression(False, False);
  Result := XTree_IfExpr.Create(Cond, ThenN, ElseN, FContext, _pos);
end;

// -- [1, 2, 3] initializer list -----------------------------------------------

function TParser.ParseInitializerList(): XTree_Node;
var
  Items:    XNodeArray;
  Expr:     XTree_Node;
  DocStart: TDocPos;
  StartExpr, EndExpr: XTree_Node;
  Highs:    XNodeArray;
  HasRange: Boolean;
begin
  HasRange := False;
  Highs := nil;
  Consume(tkLSQUARE);
  SkipTokens(SEPARATORS);
  SetInsesitive();
  try
    Items := nil;
    DocStart := DocPos;

    // inclusive range array generation
    // 1) intarr := [0..100]
    if (Current.Token = tkINTEGER) and (Peek(1).Token = tkDOTDOT) and (Peek(2).Token = tkINTEGER) and
       (Peek(3).Token = tkRSQUARE) then
    begin
      StartExpr := XTree_Int.Create(Current.Value, FContext, Current.DocPos);
      Consume(tkINTEGER);
      Consume(tkDOTDOT);

      EndExpr := XTree_Int.Create(Current.Value, FContext, Current.DocPos);
      Consume(tkINTEGER);
      Consume(tkRSQUARE);

      Exit(XTree_ListComp.Create(
        XTree_Identifier.Create('#', FContext, DocStart),
        nil,
        StartExpr, EndExpr,
        nil,
        XTree_Identifier.Create('#', FContext, DocStart),
        True, True,
        FContext, DocStart)
      );
    end;


    if Current.Token = tkRSQUARE then
    begin
      Next();
      Exit(XTree_InitializerList.Create(Items, FContext, DocStart));
    end;

    repeat
      Expr := ParseExpression(False, False);
      if Expr = nil then RaiseException('Expected an expression inside initializer list.');
      Items += Expr;
      // a range as an item of a set: ['0'..'9', '_']
      SetLength(Highs, Length(Items));
      if NextIf(tkDOTDOT) then
      begin
        HasRange := True;
        Highs[High(Highs)] := ParseExpression(False, False);
        if Highs[High(Highs)] = nil then RaiseException('Expected the end of the range');
      end;
      SkipNewline;
    until not NextIf(tkCOMMA);

    Consume(tkRSQUARE);
    if HasRange then
      Result := XTree_RangeList.Create(Items, Highs, FContext, DocStart)
    else
      Result := XTree_InitializerList.Create(Items, FContext, DocStart);
  finally
    ResetInsesitive();
  end;
end;

// -- Destructure list ---------------------------------------------------------

function TParser.ParseDestructureList(): XTree_Destructure;
var
  IsPattern: Boolean;
  Targets:   XNodeArray;
begin
  Result := nil;
  Targets := ParseExpressionList(True, False);
  SkipNewline;

  if Current.Token <> tkRPARENTHESES then IsPattern := False
  else IsPattern := Peek(1).Token = tkASGN;

  if IsPattern then
  begin
    Consume(tkRPARENTHESES);
    Result := XTree_Destructure.Create(Targets, FContext, DocPos);
  end;
end;

// -- list comprehensions ------------------------------------------------------

function TParser.ParseListComp(): XTree_Node;
var
  _pos:       TDocPos;
  ItemVar:    XTree_Node;
  Collection: XTree_Node;
  StartExpr:  XTree_Node;
  EndExpr:    XTree_Node;
  FilterExpr: XTree_Node;
  YieldExpr:  XTree_Node;
  VarName:    string;
  IsRange:    Boolean;
  idents:     XIdentNodeList;
  nodes:      XNodeArray;
  i:          Int32;
  DeclareVar: Boolean;
begin
  _pos := DocPos;

  Consume(tkLSQUARE);

  Self.SetInsesitive(True);

  Consume(tkKW_FOR);
  DeclareVar := NextIf(tkKW_VAR);  // optional

  FilterExpr := nil;
  Collection := nil;
  StartExpr  := nil;
  EndExpr    := nil;
  ItemVar    := nil;
  IsRange    := False;


  VarName := Consume(tkIDENT, PostInc).Value;

  if Current.Token = tkASGN then
  begin
    IsRange := True;
    Consume(tkASGN);
    StartExpr := ParseExpression(False);
    Consume(tkKW_TO);
    EndExpr := ParseExpression(False);
    ItemVar := XTree_Identifier.Create(VarName, FContext, _pos);
  end
  else
  begin
    ItemVar := XTree_Identifier.Create(VarName, FContext, _pos);
    Consume(tkKW_IN);
    Collection := ParseExpression(False);
  end;


  Consume(tkKW_DO);
  SkipNewline;

  // Optional where clause
  if Current.Token = tkKW_WHERE then
  begin
    Next(); // consume 'where'
    Consume(tkLPARENTHESES);
    FilterExpr := ParseExpression(False);
    Consume(tkRPARENTHESES);
    SkipNewline;
  end;

  // Yield expression
  YieldExpr := ParseExpression(False, False);

  Self.ResetInsesitive();
  Consume(tkRSQUARE);

  Result := XTree_ListComp.Create(
    ItemVar, Collection,
    StartExpr, EndExpr,
    FilterExpr, YieldExpr,
    IsRange, DeclareVar,
    FContext, _pos);
end;

// -- Slice --------------------------------------------------------------------
function TParser.ParseSlice(Left: XTree_Node; LowExpr: XTree_Node): XTree_Node;
var
  HighExpr: XTree_Node;
begin
  Consume(tkDOTDOT);

  if Current.Token <> tkRSQUARE then
    HighExpr := ParseExpression(False)
  else
    HighExpr := XTree_Int.Create('-1', FContext, DocPos);

  if LowExpr = nil then
    LowExpr := XTree_Int.Create('0', FContext, DocPos);

  Consume(tkRSQUARE);

  Result := XTree_Invoke.Create(
    XTree_Identifier.Create('Slice', FContext, DocPos),
    [LowExpr, HighExpr],
    FContext, DocPos);
  XTree_Invoke(Result).SelfExpr := Left;
end;


// -- return -------------------------------------------------------------------

function TParser.ParseReturn(): XTree_Return;
begin
  Consume(tkKW_RETURN);
  Result := XTree_Return.Create(ParseExpression(False), FContext, DocPos);
end;

// -- Identifiers --------------------------------------------------------------

function TParser.ParseIdentRaw(): string;
begin
  Result := Consume(tkIDENT).Value;
end;

function TParser.ParseIdentListRaw(Insensitive: Boolean): TStringArray;
begin
  SetLength(Result, 0);
  SetInsesitive(Insensitive);
  Result += ParseIdentRaw();
  while NextIf(tkCOMMA) do Result += ParseIdentRaw();
  ResetInsesitive();
end;

function TParser.ParseIdent(): XTree_Identifier;
var docstart: TDocPos;
begin
  docstart := DocPos;
  Result   := XTree_Identifier.Create(Self.ParseIdentRaw(), FContext, docstart);
end;

function TParser.ParseIdentList(Insensitive: Boolean): XIdentNodeList;
begin
  SetInsesitive(Insensitive);
  Result.Init([]);
  Result.Add(ParseIdent());
  while NextIf(tkCOMMA) do Result.Add(ParseIdent());
  ResetInsesitive();
end;

// -- Atoms ---------------------------------------------------------------------

function TParser.ParseAtom(): XTree_Node;
begin
  Result := nil;
  case Current.Token of
    tkBOOL:    Result := XTree_Bool.Create(Current.Value, FContext, DocPos);
    tkKW_NIL:  Result := XTree_Pointer.Create(Current.Value, FContext, DocPos);
    tkINTEGER: Result := XTree_Int.Create(Current.Value, FContext, DocPos);
    tkFLOAT:   Result := XTree_Float.Create(Current.Value, FContext, DocPos);
    tkCHAR:    Result := XTree_Char.Create(Current.Value, FContext, DocPos);
    tkSTRING:
    begin
      if Pos('$', Current.Value) > 0 then
        Result := ParseInterpolatedString(Current.Value)
      else
        Result := XTree_String.Create(Current.Value, FContext, DocPos);
    end;
  else
    RaiseException(eUnexpected);
  end;
  Next();
end;

// -- string interpolation ---------------------------------------------------------------------
// 'foo $x' & 'foo ${x+y}'
function TParser.ParseInterpolatedString(const S: string): XTree_Node;
var
  i, Start:   Int32;
  Parts:      XNodeArray;
  ExprStr:    string;
  ExprNode:   XTree_Node;
  InvokeNode: XTree_Invoke;
  TempTok:    TTokenizer;
  TempParser: TParser;
  _pos:       TDocPos;
begin
  _pos := DocPos;
  SetLength(Parts, 0);
  i     := 1;
  Start := 1;

  while i <= Length(S) do
  begin
    // $$ -> literal $
    if (S[i] = '$') and (i < Length(S)) and (S[i+1] = '$') then
    begin
      if i > Start then
        Parts += XTree_String.Create(Copy(S, Start, i - Start), FContext, _pos);
      Parts += XTree_String.Create('$', FContext, _pos);
      Inc(i, 2);
      Start := i;
      Continue;
    end;

    if S[i] = '$' then
    begin
      // deny none variables EG: `'$100'` so we dont have to escape regular use.
      if (i >= Length(S)) or
         not ((S[i+1] in ['a'..'z','A'..'Z','_']) or (S[i+1] = '{')) then
      begin
        Inc(i);
        continue;
      end;

      // flush literal segment before $
      if i > Start then
        Parts += XTree_String.Create(Copy(S, Start, i - Start), FContext, _pos);

      Inc(i); // skip $

      if (i <= Length(S)) and (S[i] = '{') then
      begin
        // ${expression} form
        Inc(i); // skip {
        Start := i;
        while (i <= Length(S)) and (S[i] <> '}') do Inc(i);
        ExprStr := Copy(S, Start, i - Start);
        Inc(i); // skip }
      end else
      begin
        // $ident form - grab identifier chars only
        Start := i;
        while (i <= Length(S)) and (S[i] in ['a'..'z','A'..'Z','0'..'9','_']) do Inc(i);
        ExprStr := Copy(S, Start, i - Start);
      end;

      if ExprStr = '' then
      begin
        // bare $ with nothing after - treat as literal
        Parts += XTree_String.Create('$', FContext, _pos);
      end else
      begin
        // Parse the expression string directly as an expression, not a full block
        TempTok    := Tokenize('__interp__', ExprStr);
        TempParser := TParser.Create(TempTok, FContext);
        try
          ExprNode := TempParser.ParseExpression(False, False);
        finally
          TempParser.Free;
        end;

        // wrap in .ToStr()
        InvokeNode := XTree_Invoke.Create(
          XTree_Identifier.Create('ToStr', FContext, _pos),
          [], FContext, _pos);
        InvokeNode.SelfExpr := ExprNode;
        Parts += InvokeNode;
      end;

      Start := i;
    end else
      Inc(i);
  end;

  // flush trailing literal segment
  if Start <= Length(S) then
    Parts += XTree_String.Create(Copy(S, Start, Length(S) - Start + 1), FContext, _pos);

  if Length(Parts) = 0 then
    Exit(XTree_String.Create('', FContext, _pos));

  // fold into left-associative + chain
  Result := Parts[0];
  for i := 1 to High(Parts) do
    Result := XTree_BinaryOp.Create(op_ADD, Result, Parts[i], FContext, _pos);
end;

// -- Primary expressions -------------------------------------------------------

// Solves O(n^2) parsing in Primary expressions when faced with "("
function TParser.IsDestructureAhead(): Boolean;
var
  p, depth: Int32;
  hasComma: Boolean;
begin
  Result := False;
  p := FPos;
  depth := 1;
  hasComma := False;

  while p < Length(FTokenizer.Tokens) do
  begin
    case FTokenizer.Tokens[p].Token of
      tkLPARENTHESES: Inc(depth);
      tkRPARENTHESES:
        begin
          Dec(depth);
          if depth = 0 then
          begin
            Inc(p);
            while (p < Length(FTokenizer.Tokens)) and
                  (FTokenizer.Tokens[p].Token = tkNEWLINE) do
              Inc(p);
            Result := hasComma and (p < Length(FTokenizer.Tokens)) and
                      (FTokenizer.Tokens[p].Token = tkASGN);
            Exit;
          end;
        end;
      tkCOMMA:
        if depth = 1 then hasComma := True;
      tkUNKNOWN:
        Exit(False);
    end;
    Inc(p);
  end;
end;

function TParser.ParsePrimary(): XTree_Node;
var
  op:            TToken;
  name:          string;
  InitialPos:    Int32;
  prec:          Int32;
  _pos:          TDocPos;
  ExplicitTypes: XTypeArray;
begin
  if IsInsesitive() then SkipNewline;

  if Current.Token in ATOM then
    Result := ParseAtom()
  else if Current.Token = tkKW_INHERITED then
  begin
    Next();
    Consume(tkLPARENTHESES);
    Result := XTree_InheritedCall.Create(
      ParseExpressionList(True, True), FContext, DocPos);
    Consume(tkRPARENTHESES);
  end
  // specialize FuncName<ConcreteType1, ...>
  // Forces specialization of a generic and returns the method pointer.
  else if (Current.Token = tkKW_SPECIALIZE) then
  begin
    _pos := DocPos;
    Consume(tkKW_SPECIALIZE);
    name := ParseNSIdent(True).Value;
    ExplicitTypes := ParseTypeParams_Concrete();
    Result := XTree_Specialize.Create(name, ExplicitTypes, FContext, _pos);
  end
  else if Current.Token = tkIDENT then
    Result := XTree_Identifier.Create(ParseNSIdent(True).Value, FContext, DocPos)
  else if Current.Token = tkLSQUARE then
  begin
    if Peek().Token = tkKW_FOR then
      Result := ParseListComp()
    else
      Result := ParseInitializerList();
  end
  else if Current.Token = tkKW_LAMBDA then
    Result := ParseFunction(True)
  else if Current.Token = tkKW_IF then
    Result := ParseIfExpr()
  else if Current.Token = tkKW_NEW then
  begin
    _pos := DocPos;
    Next();
    Name := ParseNSIdent(True).Value;

    // Optional explicit type params: new TPair<Int, String>(...)
    SetLength(ExplicitTypes, 0);
    if IsGenericCallAhead() then
      ExplicitTypes := ParseTypeParams_Concrete();

    Consume(tkLPARENTHESES);
    Result := XTree_ClassCreate.Create(
      Name, ParseExpressionList(True, True), FContext, _pos);
    XTree_ClassCreate(Result).ExplicitTypeParams := ExplicitTypes;
    Consume(tkRPARENTHESES);
  end
  else if IS_UNARY() then
  begin
    op   := Next(PostInc);
    prec := UnaryPrecedenceMap[op.Token].Prec;
    Result := XTree_UnaryOp.Create(
      AsOperator(op.Token),
      RHSExpr(ParsePrimary(), prec),
      FContext, op.DocPos);
  end
  else if Current.Token = tkLPARENTHESES then
  begin
    Next();
    if IsDestructureAhead() then
      Result := Self.ParseDestructureList()
    else
    begin
      SetInsesitive();
      Result := ParseExpression(False);
      Consume(tkRPARENTHESES);
      ResetInsesitive();
    end;
  end else
    Result := nil;
end;

// -- Operator-precedence expression parser ------------------------------------

function TParser.RHSExpr(Left: XTree_Node; leftPrecedence: Int8=0): XTree_Node;
var
  precedence, nextPrecedence: Int8;
  Right: XTree_Node;
  op:    TToken;

  function Merge(OP: EOperator; Left, Right: XTree_Node; OpPos: TDocPos): XTree_Node;
  var
    exprList: XNodeArray;
    i:        Int32;
    binOp:    EOperator;
  begin
    // every node made here sits at its operator, not at the token after the
    // right operand where the parser now is
    if OP = op_Dot then
      Result := XTree_Field.Create(Left, Right, FContext, OpPos)
    else if OP in CompoundOps then
    begin
      binOp := CompoundToBinaryOp(OP);
      if binOp = op_Unknown then
        RaiseExceptionFmt('Unsupported compound assignment operator: %s',
          [OperatorToStr(OP)]);
      if OP = op_AsgnADD then
        Result := XTree_AddAssign.Create(Left, Right, FContext, OpPos)
      else
        Result := XTree_Assign.Create(
          op_Asgn, Left,
          XTree_BinaryOp.Create(binOp, Left, Right, FContext, OpPos),
          FContext, OpPos);
    end
    else if OP = op_Asgn then
      Result := XTree_Assign.Create(op, Left, Right, FContext, OpPos)
    else if (OP = op_AS) and (Right is XTree_Identifier) then
      Result := XTree_DynCast.Create(Left, Right, FContext, OpPos)
    else if (OP = op_IS) and (Right is XTree_Identifier) then
      Result := XTree_TypeIs.Create(Left, Right, FContext, OpPos)
    else if (OP = op_ISNOT) and (Right is XTree_Identifier) then
      Result := XTree_UnaryOp.Create(
        op_not, XTree_TypeIs.Create(Left, Right, FContext, OpPos),
        FContext, OpPos)
    else
      Result := XTree_BinaryOp.Create(op, Left, Right, FContext, OpPos);
  end;

var
  SpecializeResType: string;
  ExplicitTypeParams: XTypeArray;
  ExplicitTypeName: string;
  ExplicitType: XType;
  k: Int32;
  Exprs: XNodeArray;
  FirstExpr: XTree_Node;
begin
  while True do
  begin
    if IsInsesitive() then SkipNewline;

    // Detect `ident<Type>(` - explicit generic instantiation at callsite.
    // Must be checked BEFORE OperatorPrecedence consumes the '<' as op_LT.
    if (Left is XTree_Identifier) and IsGenericCallAhead() then
    begin
      ExplicitTypeParams := ParseTypeParams_Concrete();
      Consume(tkLPARENTHESES);
      Result := XTree_Invoke.Create(
        Left, ParseExpressionList(True, True), FContext, Left.FDocPos);
      Consume(tkRPARENTHESES);
      XTree_Invoke(Result).ExplicitTypeParams := ExplicitTypeParams;
      Left := Result;
      SetLength(ExplicitTypeParams, 0);
      Continue;
    end;

    // Detect `obj.Method<Type>(` - explicit generic on a field method call.
    if (Left is XTree_Field) and
       (XTree_Field(Left).Right is XTree_Identifier) and
       IsGenericCallAhead() then
    begin
      ExplicitTypeParams := ParseTypeParams_Concrete();
      Consume(tkLPARENTHESES);
      Result := XTree_Invoke.Create(
        XTree_Field(Left).Right,
        ParseExpressionList(True, True), FContext, XTree_Field(Left).Right.FDocPos);
      XTree_Invoke(Result).SelfExpr := XTree_Field(Left).Left;
      Consume(tkRPARENTHESES);
      XTree_Invoke(Result).ExplicitTypeParams := ExplicitTypeParams;
      Left := Result;
      SetLength(ExplicitTypeParams, 0);
      Continue;
    end;

    precedence := OperatorPrecedence();
    if precedence < leftPrecedence then Exit(Left);

    op := Next(PostInc);

    // a line that ends with a binary operator goes on below. What is there has
    // to be indented under the statement, else its right operand is missing
    if (precedence >= FIRST_BINARY) and (precedence <= LAST_BINARY) and
       (Current.Token = tkNEWLINE) and (CurrentIndent() > FStatement) then
      SkipNewline;

    if AsOperator(op.Token) = op_DEREF then
    begin
      Left := XTree_UnaryOp.Create(op_DEREF, Left, FContext, op.DocPos);
      Continue;
    end;


    if AsOperator(op.Token) = op_Index then
    begin
      SkipNewline;
      // a[..j]
      if Current.Token = tkDOTDOT then
        Left := ParseSlice(Left, nil)
      else
      begin
        FirstExpr := ParseExpression(False);

        // a[i..j] or a[i..]
        if Current.Token = tkDOTDOT then
          Left := ParseSlice(Left, FirstExpr)
        else
        begin
          Exprs := [FirstExpr];
          SkipNewline;
          if NextIf(tkCOMMA) then
            Exprs += ParseExpressionList(True);

          Result := XTree_Index.Create(Left, Exprs, FContext, op.DocPos);
          Consume(tkRSQUARE);
          Left := Result;
        end;
      end;
      Continue;
    end;

    if AsOperator(op.Token) = op_Invoke then
    begin
      if Left is XTree_Field then
      begin
        // a.Method() or a.Len().ToStr() - extract SelfExpr from the field node
        // so the object side goes through PushArgsToStack's temp-spill path
        Result := XTree_Invoke.Create(
          XTree_Field(Left).Right,            // method name identifier
          ParseExpressionList(True, True), FContext, XTree_Field(Left).Right.FDocPos);
        XTree_Invoke(Result).SelfExpr := XTree_Field(Left).Left;  // the object
      end
      else
        Result := XTree_Invoke.Create(
          Left, ParseExpressionList(True, True), FContext, Left.FDocPos);

      Consume(tkRPARENTHESES);
      if NextIf(tkCOLON) then
      begin
        SpecializeResType := ParseNSIdent(True).Value;
        XTree_Invoke(Result).SpecializeResType := SpecializeResType;
      end;
      Left := Result;
      SpecializeResType := '';
      Continue;
    end;

    // 'expr as func(T): R' - overload selection by signature
    // Intercept before ParsePrimary since 'func' is a keyword, not an identifier.
    if (AsOperator(op.Token) = op_AS) and
       (Current.Token in [tkKW_FUNC, tkKW_LAMBDA{, tkLPARENTHESES}]) then
    begin
      Result := XTree_FuncSelect.Create(Left, ParseAddType('', False, False), FContext, op.DocPos);
      Left := Result;
      Continue;
    end;

    // `[1,2] as record` to create an anonymous record
    if (AsOperator(op.Token) = op_AS) and (Current.Token = tkKW_RECORD) then
    begin
      Next;
      Result := XTree_TypeCast.Create(FContext.GetType('!AnonRecord'), Left, FContext, op.DocPos);
      Left := Result;
      Continue;
    end;

    Right := ParsePrimary();
    if Right = nil then FContext.RaiseException(eInvalidExpression, DocPos);

    // Dot operator never recurses right - each segment is just one identifier.
    // The outer loop handles a.B().C() by converting Field+Invoke repeatedly.
    if AsOperator(op.Token) <> op_Dot then
    begin
      nextPrecedence := OperatorPrecedence();
      if precedence < nextPrecedence then
        Right := RHSExpr(Right, precedence + 1)
      else if precedence = nextPrecedence then
        Right := RHSExpr(Right, precedence + OperatorAssoc());
    end;
    
    // c in ['0'..'9', '_']: compared with each, no set is made
    if (Right is XTree_RangeList) and (op.Token in [tkKW_IN, tkKW_NOTIN]) then
    begin
      Left := XTree_InRanges.Create(Left, XTree_RangeList(Right).Lo, XTree_RangeList(Right).Hi, FContext, op.DocPos);
      if op.Token = tkKW_NOTIN then
        Left := XTree_UnaryOp.Create(op_not, Left, FContext, op.DocPos);
    end
    else if op.Token = tkKW_NOTIN then
      Left := XTree_UnaryOp.Create(
        op_not,
        XTree_BinaryOp.Create(op_IN, Left, Right, FContext, op.DocPos),
        FContext, op.DocPos)
    else
      Left := Merge(AsOperator(op.Token), Left, Right, op.DocPos);
  end;

  Result := Left;
end;

function TParser.ParseExpression(ExpectSeparator: Boolean=True;
                                  PostParse: Boolean=True): XTree_Node;
begin
  Result := ParsePrimary();
  if Result <> nil then Result := RHSExpr(Result);

  if not PostParse then Exit;

  if (not IsInsesitive()) and (Current.Token = tkNEWLINE) then
  begin
    Next();
    Exit;
  end;

  if ExpectSeparator then ConsumeSeparator();
end;

function TParser.ParseExpressionList(Insensitive: Boolean;
                                      AllowEmpty: Boolean=False): XNodeArray;
var
  expr:    XTree_Node;
  top:     Int32;
  argName: string;
  _pos:    TDocPos;
begin
  Result := nil;
  SetInsesitive(Insensitive);
  top := 0;

  // Empty list (e.g. empty call parens)
  if AllowEmpty and (Current.Token = tkRPARENTHESES) then
  begin
    ResetInsesitive();
    Exit;
  end;

  while True do
  begin
    _pos := DocPos;

    // Bare comma or ')' at start of slot → nil (use default for this position)
    if Current.Token = tkRPARENTHESES then break;

    if Current.Token = tkCOMMA then
    begin
      // Consecutive comma: this slot is skipped (nil = use default)
      SetLength(Result, top + 1);
      Result[top] := nil;
      Inc(top);
      Next(); // consume the comma
      Continue;
    end;

    // pass keyword → explicit default slot
    if Current.Token = tkKW_PASS then
    begin
      Next();
      SetLength(Result, top + 1);
      Result[top] := nil;  // nil = use default
      Inc(top);
    end
    // named arg: IDENT := expr   or   IDENT := pass
    else if (Current.Token = tkIDENT) and (Peek(1).Token = tkASGN) then
    begin
      argName := Current.Value;
      Next(); // consume ident
      Next(); // consume :=
      if Current.Token = tkKW_PASS then
      begin
        Next();
        expr := nil;
      end else
        expr := ParseExpression(False, False);
      SetLength(Result, top + 1);
      Result[top] := XTree_NamedArg.Create(argName, expr, FContext, _pos);
      Inc(top);
    end
    // normal expression
    else
    begin
      expr := ParseExpression(False);
      if expr = nil then
      begin
        if not AllowEmpty then RaiseException(eInvalidExpression);
        break;
      end;
      SetLength(Result, top + 1);
      Result[top] := expr;
      Inc(top);
    end;

    // After each slot: consume comma separator if present, else stop
    if not NextIf(tkCOMMA) then break;
  end;

  ResetInsesitive();
end;

// -- Annotations --------------------------------------------------------------

function TParser.ParseAnnotation(): XTree_ExprList;
var
  AnnotationNode: XTree_Annotation;
begin
  if Current.Token <> tkAT then Exit(nil);

  Result := XTree_ExprList.Create([], FContext, DocPos);
  while Current.Token = tkAT do
  begin
    Next();
    if not (Current.Token in [tkKW_OVERLOAD, tkKW_OVERRIDE]) then
      Expect(tkIDENT);

    AnnotationNode            := XTree_Annotation.Create(FContext, DocPos);
    AnnotationNode.Identifier := XTree_Identifier.Create(Current.Value, FContext, DocPos);
    if not (Current.Token in [tkKW_OVERLOAD, tkKW_OVERRIDE]) then
      Consume(tkIDENT)
    else
      Next; //override, overload .. etc whatever is in that list

    if Current.Token = tkLPARENTHESES then
    begin
      Next();
      case Current.Token of
        tkSTRING, tkINTEGER, tkFLOAT, tkBOOL:
          AnnotationNode.Value := ParseExpression(False);
      else
        RaiseException(
          'A simple literal (string, number, or boolean) is expected as an annotation argument.');
      end;
      Consume(tkRPARENTHESES);
    end;

    SetLength(Result.List, Length(Result.List) + 1);
    Result.List[High(Result.List)] := AnnotationNode;
    SkipTokens(SEPARATORS);
  end;
end;

// @static func T.Name(): called on the type, T.Name(), and it has no self. It is
// a plain function by the name `!T.Name` (see TCompilerContext.FindStatic).
procedure TParser.MakeStatic(Func: XTree_Function; Annotation: XTree_ExprList);
var
  i: Int32;
  IsStatic: Boolean;
  Owner: string;
begin
  IsStatic := False;
  for i := 0 to High(Annotation.List) do
    IsStatic := IsStatic or (XprCase(XTree_Identifier(XTree_Annotation(Annotation.List[i]).Identifier).Name) = 'static');
  if not IsStatic then Exit;
  Owner := '';
  if Func.SelfType <> nil then Owner := Func.SelfType.Name;
  if (Func.SelfType <> nil) and (Func.SelfType.Name = '') and (Func.SelfType.BaseType in XprSimpleTypes + XprStringTypes) then
    Owner := BT2S(Func.SelfType.BaseType);
  if Owner = '' then
    FContext.RaiseException('`@static` needs a function of a named type: @static func TFoo.Name()', Func.FDocPos);
  Func.Name     := FContext.StaticName(Owner, Func.Name);
  Func.SelfType := nil;
end;

// -- ParseStatement ------------------------------------------------------------

function TParser.ParseStatement(): XTree_Node;
var
  Annotation: XTree_ExprList;
  hadDirective: Boolean;
  First: Int32;
begin
  Result := nil;
  SkipNewline;

  hadDirective := False;
  while Current.Token = tkDIRECTIVE do
  begin
    FContext.ProcessDirective(Current.Value, Current.DocPos);
    Next();
    hadDirective := True;
  end;

  // Return nil so ParseBlock loops back, calls SkipTokens(SEPARATORS),
  // checks CurrentIndent() <= ParentIndent, and correctly stops.
  if hadDirective then
    Exit(nil);

  if (Current.Token = tkIDENT) and (XprCase(Current.Value) = 'uses') and
     (Peek().Token = tkIDENT) and (Peek().DocPos.Line = Current.DocPos.Line) then
    Exit(ParseUses());

  First := FPos;
  Annotation := ParseAnnotation();

  case Current.Token of
    tkKW_IMPORT:   Result := ParseImport();
    tkKW_TYPE:     Result := ParseTypeDecl();
    tkKW_RAISE:    Result := ParseRaise();
    tkKW_REF:      Result := ParseRefdecl();
    tkKW_VAR:      Result := ParseVardecl();
    tkKW_CONST:    Result := ParseVardecl();
    tkKW_FUNC, tkKW_CONSTRUCTOR: Result := ParseFunction();
    tkKW_PROPERTY: Result := ParseFunction();
    tkKW_OPERATOR: Result := ParseFunction();
    tkKW_PRINT:    Result := ParsePrint();
    tkKW_IF:       Result := ParseIf();
    tkKW_SWITCH:   Result := ParseSwitch();
    tkKW_WHILE:    Result := ParseWhile();
    tkKW_PASS:     Result := ParsePass();
    tkKW_REPEAT:   Result := ParseRepeat();
    tkKW_FOR:      Result := ParseForIn();
    tkKW_RETURN:   Result := ParseReturn();
    tkKW_TRY:      Result := ParseTry();
    tkKW_WITH:     Result := ParseWith();
    tkKW_BREAK:    Result := ParseBreak();
    tkKW_CONTINUE: Result := ParseContinue();
  else
    Result := ParseExpression(False);
  end;

  if (Result is XTree_Annotating) and (Annotation <> nil) then
  begin
    XTree_Annotating(Result).Annotations := Annotation;
    if Result is XTree_Function then
      MakeStatic(XTree_Function(Result), Annotation);
  end
  else if (Result is XTree_GenericFunction) and (Annotation <> nil) then
    XTree_GenericFunction(Result).GenericFunction.Annotations := Annotation
  else if Annotation <> nil then
    RaiseException(Current.Value + ' does not support annotations.');

  if FContext.RecordUnits then KeepTemplates(Result, First);

  SkipTokens(SEPARATORS);
end;

// Keeps the tokens of a statement (from First to here) that declares generics:
// what a precompiled unit has of them.
procedure TParser.KeepTemplates(Node: XTree_Node; First: Int32);
var
  i, n: Int32;
  Generics: XNodeArray;
begin
  Generics := nil;
  ListGenerics(Node, Generics);
  for i := 0 to High(Generics) do
  begin
    n := Length(FContext.Templates);
    SetLength(FContext.Templates, n + 1);
    FContext.Templates[n].Node   := Generics[i];
    FContext.Templates[n].UnitID := 0;
    FContext.Templates[n].Tokens := System.Copy(FTokenizer.Tokens, First, FPos - First);
  end;
end;

end.
