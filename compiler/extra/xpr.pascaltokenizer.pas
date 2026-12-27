unit xpr.PascalTokenizer;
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
{$hints off}

interface

uses
  Classes, SysUtils,
  xpr.Tokenizer,
  xpr.Dictionary,
  xpr.Utils,
  xpr.Types,
  xpr.CompilerContext;

const
  PROGRAM_START = '!program';
  RAISE_ERROR   = '!error';     // {$!error text}: an error, unless it is skipped

// SearchPaths: more folders for {$I file}, after PascalIncludePaths (the
// unit search paths of the context that compiles the file)
function TokenizePascal(filename, script: string; const SearchPaths: TStringArray = nil; IncludedFiles: PStringArray = nil): TTokenizer;
type
  // What a host adds to the directives (TExpress.PascalHost). Called as the
  // source is read, in its order, and not for what a conditional leaves out. In
  // the branches of an {$IF} or {$IFDECL} that depends on declarations it is
  // called for all of them: only the parser knows which is taken. An exception
  // of theirs is an error of the program at the directive.
  TPascalHost = class(TObject)
  public
    // The file that {$I Name} in FromFile names, '' to have it searched for
    function FindFile(const Name, FromFile: string): string; virtual;
    // {$MACRO Name(Arg)}: the source that takes its place. False: not the host's
    function Macro(const Name, Arg: string; const DocPos: TDocPos; out Value: string): Boolean; virtual;
    // Name(Arg) within an {$IF}: what stands for it there, as True or False
    function Func(const Name, Arg: string; const DocPos: TDocPos; out Value: string): Boolean; virtual;
    // Any other directive. True: it was the host's, and Text, when there is
    // any, is read in its place as a file of the name TextName
    function Directive(const Name, Arg: string; const DocPos: TDocPos; out TextName, Text: string): Boolean; virtual;
  end;

// A program with the host's source in front: one stream, each token with its own
// file and position. A PROGRAM_START directive comes between the two.
function TokenizePascalHost(const Host: THostSources; filename, script: string; const SearchPaths: TStringArray; Hooks: TPascalHost = nil): TTokenizer;
// the defines every Pascal file starts with: EXPRESS, LAPE and the platform's
function PascalPlatformDefines(): TStringArray;

var
  // where {$I file} looks after the including file's folder and the current
  // folder (FPC's -Fi)
  PascalIncludePaths: TStringArray;
  // more names for {$IFDEF}, as FPC's -d. A source written for FPC wants 'FPC'
  PascalDefines: TStringArray;

implementation

var
  PascalKeywordMap: TKeywordMap;

function TPascalHost.FindFile(const Name, FromFile: string): string;
begin
  Result := '';
end;

function TPascalHost.Macro(const Name, Arg: string; const DocPos: TDocPos; out Value: string): Boolean;
begin
  Value  := '';
  Result := False;
end;

function TPascalHost.Func(const Name, Arg: string; const DocPos: TDocPos; out Value: string): Boolean;
begin
  Value  := '';
  Result := False;
end;

function TPascalHost.Directive(const Name, Arg: string; const DocPos: TDocPos; out TextName, Text: string): Boolean;
begin
  TextName := '';
  Text     := '';
  Result   := False;
end;

procedure InitPascalKeywords;
begin
  PascalKeywordMap := TKeywordMap.Create(@HashStr);

  // -- OPERATORS --------------------------------------------------------------
  PascalKeywordMap.Add('and',    tkAND);
  PascalKeywordMap.Add('div',    tkDIV);
  PascalKeywordMap.Add('in',     tkIN);
  PascalKeywordMap.Add('is',     tkKW_IS);
  PascalKeywordMap.Add('as',     tkKW_AS);
  PascalKeywordMap.Add('mod',    tkMOD);
  PascalKeywordMap.Add('not',    tkNOT);
  PascalKeywordMap.Add('or',     tkOR);
  PascalKeywordMap.Add('shl',    tkSHL);
  PascalKeywordMap.Add('shr',    tkSHR);
  PascalKeywordMap.Add('xor',    tkXOR);

  // -- STRUCTURAL KEYWORDS ----------------------------------------------------
  PascalKeywordMap.Add('array',     tkKW_ARRAY);
  PascalKeywordMap.Add('begin',     tkKW_BEGIN);
  PascalKeywordMap.Add('break',     tkKW_BREAK);
  PascalKeywordMap.Add('case',      tkKW_CASE);
  PascalKeywordMap.Add('class',     tkKW_CLASS);
  PascalKeywordMap.Add('const',     tkKW_CONST);
  PascalKeywordMap.Add('constructor', tkKW_CONSTRUCTOR);
  PascalKeywordMap.Add('continue',  tkKW_CONTINUE);
  PascalKeywordMap.Add('destructor',tkKW_FUNC);    // treated as a procedure
  PascalKeywordMap.Add('do',        tkKW_DO);
  PascalKeywordMap.Add('downto',    tkKW_DOWNTO);
  PascalKeywordMap.Add('else',      tkKW_ELSE);
  PascalKeywordMap.Add('end',       tkKW_END);
  PascalKeywordMap.Add('except',    tkKW_EXCEPT);
  PascalKeywordMap.Add('finally',   tkKW_FINALLY);
  PascalKeywordMap.Add('for',       tkKW_FOR);
  PascalKeywordMap.Add('function',  tkKW_FUNC);
  PascalKeywordMap.Add('generic',   tkKW_GENERIC);
  PascalKeywordMap.Add('if',        tkKW_IF);
  PascalKeywordMap.Add('inherited', tkKW_INHERITED);
  PascalKeywordMap.Add('object',    tkKW_CLASS);   // legacy 'object' = class
  PascalKeywordMap.Add('of',        tkKW_OF);
  PascalKeywordMap.Add('on',        tkKW_ON);
  PascalKeywordMap.Add('operator',  tkKW_OPERATOR);
  PascalKeywordMap.Add('packed',    tkKW_PACKED);
  PascalKeywordMap.Add('procedure', tkKW_FUNC);
  PascalKeywordMap.Add('program',   tkKW_PROGRAM);
  PascalKeywordMap.Add('property',  tkKW_PROPERTY);
  PascalKeywordMap.Add('raise',     tkKW_RAISE);
  PascalKeywordMap.Add('record',    tkKW_RECORD);
  PascalKeywordMap.Add('repeat',    tkKW_REPEAT);
  PascalKeywordMap.Add('specialize',tkKW_SPECIALIZE);
  PascalKeywordMap.Add('then',      tkKW_THEN);
  PascalKeywordMap.Add('to',        tkKW_TO);
  PascalKeywordMap.Add('try',       tkKW_TRY);
  PascalKeywordMap.Add('type',      tkKW_TYPE);
  PascalKeywordMap.Add('until',     tkKW_UNTIL);
  PascalKeywordMap.Add('var',       tkKW_VAR);
  PascalKeywordMap.Add('threadvar', tkKW_VAR);     // one thread's globals: plain globals here
  PascalKeywordMap.Add('resourcestring', tkKW_CONST);
  PascalKeywordMap.Add('while',     tkKW_WHILE);
  PascalKeywordMap.Add('with',      tkKW_WITH);

  // -- MAGIC BUILT-INS --------------------------------------------------------
  PascalKeywordMap.Add('writeln',   tkKW_PRINT);
  PascalKeywordMap.Add('write',     tkKW_PRINT);

  // -- CONSTANTS --------------------------------------------------------------
  PascalKeywordMap.Add('nil',   tkKW_NIL);
  PascalKeywordMap.Add('true',  tkBOOL);
  PascalKeywordMap.Add('false', tkBOOL);
end;

operator + (Left, Right: TStringArray): TStringArray;
var i: Int32;
begin
  SetLength(Result, Length(Left)+Length(Right));
  for i:=0 to High(Left) do Result[i] := Left[i];
  for i:=0 to High(Right) do Result[Length(Left)+i] := Right[i];
end;

type
  TMacroDef = record
    Name, Value: string;
  end;
  TMacroDefs = array of TMacroDef;

const
  MAX_INCLUDE_DEPTH = 32;

type
  // What the files of one program share while they are read
  TPascalSource = record
    Defines, Included, SearchPaths: TStringArray;
    Macros: TMacroDefs;
    Host: TPascalHost;
    // how many {$IF} and {$IFDECL} that the parser decides are open
    Undecided: Int32;
  end;

function TokenizePascalWith(filename, script: string; var Source: TPascalSource; Depth: Int32): TTokenizer; forward;

// The file {$I Name} names: next to the including file, then as given, then
// in PascalIncludePaths, then in SearchPaths; '' when there is none. Without an extension .inc,
// .pp and .pas are tried too, as FPC does.
function ResolveInclude(const Name, FromFile: string; const SearchPaths: TStringArray): string;
var
  Dirs, Names: TStringArray;
  i, j: Int32;
begin
  Result := '';
  Dirs := [ExtractFilePath(FromFile), ''] + PascalIncludePaths + SearchPaths;
  Names := [Name];
  if ExtractFileExt(Name) = '' then
    Names := Names + [Name + '.inc', Name + '.pp', Name + '.pas'];
  for i := 0 to High(Dirs) do
    for j := 0 to High(Names) do
    begin
      if (Dirs[i] <> '') and not ((Names[j][1] in ['/', '\']) or ((Length(Names[j]) > 1) and (Names[j][2] = ':'))) then
        Result := IncludeTrailingPathDelimiter(Dirs[i]) + Names[j]
      else
        Result := Names[j];
      if FileExists(Result) then
        Exit(ExpandFileName(Result));
    end;
  Result := '';
end;

function PascalPlatformDefines(): TStringArray;
begin
  Result := ['EXPRESS', 'LAPE'];                                            // We are express, and speak Lape
  {$IFDEF AARCH32}  Result := Result + ['ARM32', 'AARCH32']; {$ENDIF}      // ARM-32
  {$IFDEF AARCH64}  Result := Result + ['ARM64', 'AARCH64']; {$ENDIF}      // ARM-64
  {$IFDEF CPUARM}   Result := Result + ['CPUARM', 'ARM32', 'AARCH32']; {$ENDIF}       // ARM-32, FPC's name
  {$IFDEF CPUAARCH64}Result := Result + ['CPUAARCH64', 'ARM64', 'AARCH64']; {$ENDIF}  // ARM-64, FPC's name
  {$IFDEF CPU386}   Result := Result + ['CPU386']; {$ENDIF}                // x86
  {$IFDEF CPUX64}   Result := Result + ['CPUX64']; {$ENDIF}                // x86-64
  {$IFDEF CPUX86_64}Result := Result + ['CPUX86_64', 'CPUAMD64']; {$ENDIF}  // x86-64, FPC's names
  {$IFDEF CPUI386}  Result := Result + ['CPUI386']; {$ENDIF}               // x86, FPC's name
  {$IFDEF CPU64}    Result := Result + ['CPU64'];  {$ENDIF}                // 64bit (generic)
  {$IFDEF CPU32}    Result := Result + ['CPU32'];  {$ENDIF}                // 32bit (generic)
  {$IFDEF MSWINDOWS}Result := Result + ['MSWINDOWS', 'WINDOWS']; {$ENDIF}  // OS windows
  {$IFDEF UNIX}     Result := Result + ['UNIX']; {$ENDIF}                  // OS generic unix
  {$IFDEF LINUX}    Result := Result + ['LINUX']; {$ENDIF}                 // Linux
  {$IFDEF DARWIN}   Result := Result + ['DARWIN', 'MACOS']; {$ENDIF}       // MACOS
  Result := Result + PascalDefines;
end;

procedure InitSource(out Source: TPascalSource; const SearchPaths: TStringArray; Host: TPascalHost);
begin
  Source.Defines     := PascalPlatformDefines();
  Source.Included    := nil;
  Source.SearchPaths := SearchPaths;
  Source.Host        := Host;
  Source.Undecided   := 0;
  Source.Macros      := nil;
  SetLength(Source.Macros, 1);
  Source.Macros[0].Name  := 'SIMBACOMMIT';
  Source.Macros[0].Value := '''f79e177''';
end;

function TokenizePascalHost(const Host: THostSources; filename, script: string; const SearchPaths: TStringArray; Hooks: TPascalHost): TTokenizer;
var
  Source: TPascalSource;
  All: TTokenArray;
  Part: TTokenizer;
  i, Count: Int32;

  // all but the closing tkUNKNOWN
  procedure Take(const Tokens: TTokenArray; N: Int32);
  var j: Int32;
  begin
    if Count + N > Length(All) then SetLength(All, 2 * (Count + N));
    for j := 0 to N - 1 do
      All[Count + j] := Tokens[j];
    Inc(Count, N);
  end;

begin
  InitSource(Source, SearchPaths, Hooks);
  All   := nil;
  Count := 0;
  for i := 0 to High(Host) do
  begin
    Part := TokenizePascalWith(Host[i].Name, Host[i].Text, Source, 0);
    Take(Part.Tokens, Part.FArrHigh - 1);
  end;
  Result := TokenizePascalWith(filename, script, Source, 0);
  SetLength(All, Count + 1 + Result.FArrHigh);
  All[Count].Token  := tkDIRECTIVE;
  All[Count].Value  := PROGRAM_START;
  All[Count].DocPos := Result.Tokens[0].DocPos;
  Inc(Count);
  Take(Result.Tokens, Result.FArrHigh);
  Result.Tokens   := All;
  Result.FArrHigh := Count;
end;

function TokenizePascal(filename, script: string; const SearchPaths: TStringArray = nil; IncludedFiles: PStringArray = nil): TTokenizer;
var
  Source: TPascalSource;
begin
  InitSource(Source, SearchPaths, nil);
  Result := TokenizePascalWith(filename, script, Source, 0);
  if IncludedFiles <> nil then IncludedFiles^ := Source.Included;
  NoteIncludes(filename, Source.Included);
end;

{ Evaluates a {$IF} made of defined(X), not, and, or, parentheses, true and
  false only. False when the expression holds anything else (the parser then
  decides it). }
function EvalDefinedExprWith(const Expr: string; const Defines: TStringArray; out Value: Boolean): Boolean;
var
  P: Int32;
  Ok: Boolean;

  function Word_: string;
  var S: Int32;
  begin
    while (P <= Length(Expr)) and (Expr[P] in [' ', #9, #10, #13]) do Inc(P);
    S := P;
    if (P <= Length(Expr)) and (Expr[P] in ['(', ')']) then
    begin
      Inc(P);
      Exit(Expr[S]);
    end;
    while (P <= Length(Expr)) and (Expr[P] in ['a'..'z', 'A'..'Z', '0'..'9', '_']) do Inc(P);
    Result := LowerCase(Copy(Expr, S, P - S));
    if (Result = '') and (P <= Length(Expr)) then
    begin
      Ok := False; // an operator or literal this does not decide
      Inc(P);
    end;
  end;

  function PeekWord: string;
  var Save: Int32;
  begin
    Save := P;
    Result := Word_();
    P := Save;
  end;

  function Defined_(const Name: string): Boolean;
  var i: Int32;
  begin
    Result := False;
    for i := 0 to High(Defines) do
      if XprCase(Defines[i]) = XprCase(Name) then Exit(True);
  end;

  function ParseOr: Boolean; forward;

  function ParseAtom: Boolean;
  var W: string;
  begin
    Result := False;
    W := Word_();
    if W = 'not' then Exit(not ParseAtom());
    if W = '(' then
    begin
      Result := ParseOr();
      if Word_() <> ')' then Ok := False;
      Exit;
    end;
    if W = 'true' then Exit(True);
    if W = 'false' then Exit(False);
    if W = 'defined' then
    begin
      if Word_() <> '(' then begin Ok := False; Exit; end;
      W := Word_();
      Result := Defined_(W);
      if Word_() <> ')' then Ok := False;
      Exit;
    end;
    Ok := False;
  end;

  function ParseAnd: Boolean;
  begin
    Result := ParseAtom();
    while Ok and (PeekWord() = 'and') do
    begin
      Word_();
      Result := ParseAtom() and Result;
    end;
  end;

  function ParseOr: Boolean;
  begin
    Result := ParseAnd();
    while Ok and (PeekWord() = 'or') do
    begin
      Word_();
      Result := ParseAnd() or Result;
    end;
  end;

begin
  P := 1;
  Ok := True;
  Value := ParseOr();
  while (P <= Length(Expr)) and (Expr[P] in [' ', #9, #10, #13]) do Inc(P);
  Result := Ok and (P > Length(Expr));
end;

function TokenizePascalWith(filename, script: string; var Source: TPascalSource; Depth: Int32): TTokenizer;
var
  c: Char;
  litStr: string;
  startPos, startLine, P, P2: Int32;
  tokPos, DirPos: TDocPos;
  identStr, dir, dirName, arg: string;
  tok: ETokenKind;
  IfdefDepth, SkipDepth: Int32;
  // levels opened by {$IF}/{$IFDECL}: the parser decides them, so their
  // {$ELSE}/{$ENDIF} are passed on as directive tokens
  Deferred: array of Boolean;
  MacName, MacVal: string;
  Octal: Int64;
  IncPath, HostText: string;
  MacroExpansions: Int32;
  InAsm: Boolean;
  Taken: array of Boolean;
  Cond: Boolean;
  Seen: Boolean;
  SL: TStringList;

  function IsDefined(const Name: string): Boolean;
  var i: Int32;
  begin
    Result := False;
    for i := 0 to High(Source.Defines) do
      if XprCase(Source.Defines[i]) = XprCase(Name) then Exit(True);
  end;

  function EvalDefinedExpr(const Expr: string; out Value: Boolean): Boolean;
  begin
    Result := EvalDefinedExprWith(Expr, Source.Defines, Value);
  end;

  procedure DefineMacro(const AName, AValue: string);
  var i: Int32;
  begin
    for i := 0 to High(Source.Macros) do
      if XprCase(Source.Macros[i].Name) = XprCase(AName) then
      begin
        Source.Macros[i].Value := AValue;
        Exit;
      end;
    SetLength(Source.Macros, Length(Source.Macros) + 1);
    Source.Macros[High(Source.Macros)].Name := AName;
    Source.Macros[High(Source.Macros)].Value := AValue;
  end;

  // The text of {$DEFINE Name := text}
  function DefinedText(const Name: string): string;
  var i: Int32;
  begin
    Result := '';
    for i := 0 to High(Source.Macros) do
      if XprCase(Source.Macros[i].Name) = XprCase(Name) then
        Exit(Source.Macros[i].Value);
  end;

  // The parser raises it when it gets there: that may be a branch it skips. If
  // not, the host is not asked for more
  procedure Fail(const Msg: string);
  begin
    Result.Append(tkDIRECTIVE, RAISE_ERROR + ' ' + Msg);
    if Source.Undecided = 0 then Source.Host := nil;
  end;

  // Name(Arg) -> Name, Arg. False without parentheses
  function SplitCall(const S: string; out Name, CallArg: string): Boolean;
  var P, Q: Int32;
  begin
    P := Pos('(', S);
    Q := P;
    while (Q <= Length(S)) and (Q > 0) and (S[Q] <> ')') do Inc(Q);
    Result  := (P > 0) and (Q <= Length(S));
    Name    := S;
    CallArg := '';
    if not Result then Exit;
    Name    := Trim(Copy(S, 1, P - 1));
    CallArg := Copy(S, P + 1, Q - P - 1);
  end;

  // {$MACRO Name} and {$MACRO Name(Arg)}: the source it stands for
  function GetMacro(const S: string): string;
  var
    Name, CallArg: string;
  begin
    SplitCall(S, Name, CallArg);
    Result := '';
    if Source.Host <> nil then
    try
      // on one line: the lines after it keep their numbers
      if Source.Host.Macro(Name, CallArg, DirPos, Result) then
        Exit(StringReplace(StringReplace(Result, #13, ' ', [rfReplaceAll]), #10, ' ', [rfReplaceAll]));
    except
      on E: Exception do
      begin
        Fail(E.Message);
        Exit('');
      end;
    end;
    Result := DefinedText(Name);
    if (Result <> '') or IsDefined(Name) then Exit;
    case XprCase(Name) of
      'on', 'off', '+', '-', '': ; // FPC's switch
    else
      Fail('Unknown macro `' + Name + '`');
    end;
  end;

  // The host's functions in an {$IF}, with what they give in their place
  function CallFuncs(const Expr: string): string;
  var
    From, P: Int32;
    Name, CallArg, Value: string;
  begin
    Result := Expr;
    if Source.Host = nil then Exit;
    From := 1;
    try
      while From <= Length(Result) do
      begin
        if not (Result[From] in ['a'..'z', 'A'..'Z', '_']) then
        begin
          Inc(From);
          Continue;
        end;
        P := From;
        while (P <= Length(Result)) and (Result[P] in ['a'..'z', 'A'..'Z', '0'..'9', '_']) do Inc(P);
        if (P <= Length(Result)) and (Result[P] = '(') and
           SplitCall(Copy(Result, From, Length(Result)), Name, CallArg) and
           Source.Host.Func(Name, CallArg, DirPos, Value) then
        begin
          Delete(Result, From, P + Length(CallArg) + 2 - From);
          System.Insert(Value, Result, From);
          P := From + Length(Value);
        end;
        From := P;
      end;
    except
      on E: Exception do
      begin
        Fail(E.Message);
        Result := 'False';
      end;
    end;
  end;

  // The tokens of another text, where the directive stands
  procedure TakeText(const Name, Text: string);
  var
    Sub: TTokenizer;
    i: Int32;
  begin
    Sub := TokenizePascalWith(Name, Text, Source, Depth + 1);
    for i := 0 to Sub.FArrHigh - 2 do // all but the closing tkUNKNOWN
    begin
      if Result.FArrHigh >= Length(Result.Tokens) then
        SetLength(Result.Tokens, 2 * Length(Result.Tokens) + 1);
      Result.Tokens[Result.FArrHigh] := Sub.Tokens[i];
      Inc(Result.FArrHigh);
    end;
  end;

  // Was it one of the host's?
  function HostDirective(): Boolean;
  begin
    Result := False;
    if Source.Host = nil then Exit;
    case dir of
      'define', 'undef', 'macro', 'i', 'include', 'include_once': Exit;
    end;
    try
      Result := Source.Host.Directive(dirName, arg, DirPos, IncPath, HostText);
    except
      on E: Exception do
      begin
        Fail(E.Message);
        Exit(True);
      end;
    end;
    if Result and (HostText <> '') then
      TakeText(IncPath, HostText);
  end;

begin
  InAsm := False;
  MacroExpansions := 0;
  Result.Data     := script + #0#0#0;
  Result.Pos      := 1;
  Result.LineStart := 1;
  Result.DocPos.Document := filename;
  Result.DocPos.Line     := 1;

  SetLength(Result.Tokens, 1);
  Result.FArrHigh := 0;

  if PascalKeywordMap = nil then InitPascalKeywords();


  IfdefDepth := 0;
  SkipDepth  := 0;

  while Result.Data[Result.Pos] <> #0 do
  begin
    Result.DocPos.Column := Result.Pos - Result.LineStart;
    c := Result.Current;

    // -- newlines --
    if (c = #13) or (c = #10) then
    begin
      if (c = #13) and (Result.Peek(1) = #10) then Inc(Result.Pos);
      if SkipDepth = 0 then Result.AppendInc(tkNEWLINE, '', 1)
      else Inc(Result.Pos);
      Inc(Result.DocPos.Line);
      Result.LineStart := Result.Pos;
      Continue;
    end;

    // -- comments & conditional preprocessor directives --
        if c = '{' then
    begin
      if Result.Test('{$') then
      begin
        startPos := Result.Pos + 2; // skip {$
        Inc(Result.Pos, 2);
        while (Result.Data[Result.Pos] <> '}') and (Result.Data[Result.Pos] <> #0) do
          Inc(Result.Pos);
        identStr := Copy(Result.Data, startPos, Result.Pos - startPos);
        if Result.Data[Result.Pos] = '}' then Inc(Result.Pos);

        DirPos  := Result.DocPos;
        dirName := Trim(identStr);
        P := Pos(' ', dirName);
        if P > 0 then
        begin
          arg     := Trim(Copy(dirName, P + 1, Length(dirName)));
          dirName := Trim(Copy(dirName, 1, P - 1));
        end else
          arg := '';
        dir := XprCase(dirName);

        if ((dir = 'if') and (SkipDepth = 0)) or
           ((dir = 'elseif') and (IfdefDepth > 0) and ((SkipDepth = 0) or
            ((SkipDepth = IfdefDepth) and not Deferred[IfdefDepth] and not Taken[IfdefDepth]))) then
        begin
          arg      := CallFuncs(arg);
          identStr := dirName + ' ' + arg;
        end;

        // {$IF} of defined(), not, and, or alone: decided here, like {$IFDEF},
        // so the {$DEFINE}s in its branches only count when taken
        if (dir = 'if') and EvalDefinedExpr(arg, Cond) then
        begin
          Inc(IfdefDepth);
          SetLength(Deferred, IfdefDepth + 1);
          SetLength(Taken, IfdefDepth + 1);
          Deferred[IfdefDepth] := False;
          Taken[IfdefDepth] := Cond or (SkipDepth <> 0);
          if (SkipDepth = 0) and not Cond then SkipDepth := IfdefDepth;
          Continue;
        end
        else if (dir = 'elseif') and (IfdefDepth > 0) and (IfdefDepth < Length(Deferred)) and
                not Deferred[IfdefDepth] then
        begin
          if SkipDepth = 0 then
            SkipDepth := IfdefDepth
          else if (SkipDepth = IfdefDepth) and not Taken[IfdefDepth] and
                  EvalDefinedExpr(arg, Cond) and Cond then
          begin
            SkipDepth := 0;
            Taken[IfdefDepth] := True;
          end;
          Continue;
        end
        else if (dir = 'if') or (dir = 'ifdecl') or (dir = 'ifndecl') or (dir = 'ifopt') then
        begin
          Inc(IfdefDepth);
          SetLength(Deferred, IfdefDepth + 1);
          Deferred[IfdefDepth] := True;
          Inc(Source.Undecided);
          if SkipDepth = 0 then Result.Append(tkDIRECTIVE, identStr);
          Continue;
        end
        else if ((dir = 'else') or (dir = 'elseif') or (dir = 'endif') or (dir = 'ifend')) and
                (IfdefDepth > 0) and (IfdefDepth < Length(Deferred)) and Deferred[IfdefDepth] then
        begin
          if SkipDepth = 0 then Result.Append(tkDIRECTIVE, identStr);
          if (dir = 'endif') or (dir = 'ifend') then
          begin
            Deferred[IfdefDepth] := False;
            Dec(Source.Undecided);
            Dec(IfdefDepth);
          end;
          Continue;
        end
        else if dir = 'ifdef' then
        begin
          Inc(IfdefDepth);
          SetLength(Deferred, IfdefDepth + 1);
          Deferred[IfdefDepth] := False;
          SetLength(Taken, IfdefDepth + 1);
          Taken[IfdefDepth] := IsDefined(arg) or (SkipDepth <> 0);
          if (SkipDepth = 0) and not IsDefined(arg) then SkipDepth := IfdefDepth;
          Continue;
        end
        else if dir = 'ifndef' then
        begin
          Inc(IfdefDepth);
          SetLength(Deferred, IfdefDepth + 1);
          Deferred[IfdefDepth] := False;
          SetLength(Taken, IfdefDepth + 1);
          Taken[IfdefDepth] := (not IsDefined(arg)) or (SkipDepth <> 0);
          if (SkipDepth = 0) and IsDefined(arg) then SkipDepth := IfdefDepth;
          Continue;
        end
        else if dir = 'else' then
        begin
          // If we were skipping because of THIS level and no branch was taken, start executing.
          if (SkipDepth = IfdefDepth) and not ((IfdefDepth < Length(Taken)) and Taken[IfdefDepth]) then
            SkipDepth := 0
          // If we were executing, we now need to skip.
          else if SkipDepth = 0 then SkipDepth := IfdefDepth;
          Continue;
        end
        else if (dir = 'endif') or (dir = 'ifend') then
        begin
          if SkipDepth = IfdefDepth then SkipDepth := 0;
          if IfdefDepth > 0 then Dec(IfdefDepth);
          Continue;
        end
        else if dir = 'define' then
        begin
          if SkipDepth = 0 then
          begin
            P2 := Pos(':=', arg);
            if P2 > 0 then
            begin
              MacName := Trim(Copy(arg, 1, P2 - 1));
              MacVal  := Trim(Copy(arg, P2 + 2, Length(arg)));
              DefineMacro(MacName, MacVal);
              if not IsDefined(MacName) then Source.Defines := Source.Defines + [MacName];
            end
            else
            begin
              if not IsDefined(arg) then Source.Defines := Source.Defines + [arg];
            end;
            Result.Append(tkDIRECTIVE, identStr);
          end;
          Continue;
        end
        else if dir = 'undef' then
        begin
          if SkipDepth = 0 then
          begin
            for P := 0 to High(Source.Defines) do
              if XprCase(Source.Defines[P]) = XprCase(arg) then
              begin
                Source.Defines[P] := Source.Defines[High(Source.Defines)];
                SetLength(Source.Defines, Length(Source.Defines) - 1);
                Break;
              end;
            for P := 0 to High(Source.Macros) do
              if XprCase(Source.Macros[P].Name) = XprCase(arg) then
              begin
                Source.Macros[P] := Source.Macros[High(Source.Macros)];
                SetLength(Source.Macros, Length(Source.Macros) - 1);
                Break;
              end;
            Result.Append(tkDIRECTIVE, identStr);
          end;
          Continue;
        end
        else if dir = 'macro' then
        begin
          if SkipDepth = 0 then
          begin
            MacVal := GetMacro(arg);
            if MacVal <> '' then
            begin
              // Instantly materialize the macro value into the parsing stream
              System.Insert(MacVal, Result.Data, Result.Pos);
            end;
          end;
          Continue;
        end;

        // {$I %LINE%}: a text about where it is, or of the environment
        if (SkipDepth = 0) and ((dir = 'i') or (dir = 'include')) and
           (Length(arg) > 2) and (arg[1] = '%') and (arg[Length(arg)] = '%') then
        begin
          arg := Copy(arg, 2, Length(arg) - 2);
          case XprCase(arg) of
            'line':    arg := IntToStr(Result.DocPos.Line);
            'linenum': begin Result.Append(tkINTEGER, IntToStr(Result.DocPos.Line)); Continue; end;
            'file':    arg := ExtractFileName(filename);
            'date':    arg := FormatDateTime('yyyy/mm/dd', Now());
            'time':    arg := FormatDateTime('hh:nn:ss', Now());
            'fpcversion':   arg := '3.2.2';
            'fpctarget', 'fpctargetcpu': arg := {$I %FPCTARGETCPU%};
            'fpctargetos':  arg := {$I %FPCTARGETOS%};
            'currentroutine': arg := '';
          else
            arg := GetEnvironmentVariable(arg);
          end;
          Result.Append(tkSTRING, arg);
          Continue;
        end;

        // {$I file}: the file's tokens take the directive's place, read with
        // the defines and macros as they stand here; {$I %DATE%} and a file
        // that is not found stay a directive
        if (SkipDepth = 0) and ((dir = 'i') or (dir = 'include') or (dir = 'include_once')) and
           (arg <> '') and (arg[1] <> '%') and (Depth < MAX_INCLUDE_DEPTH) then
        begin
          if (Length(arg) >= 2) and (arg[1] in ['''', '"']) and (arg[Length(arg)] = arg[1]) then
            arg := Copy(arg, 2, Length(arg) - 2);
          IncPath := '';
          if Source.Host <> nil then
          begin
            IncPath := Source.Host.FindFile(arg, filename);
            if (IncPath <> '') and FileExists(IncPath) then
            begin
              IncPath  := ExpandFileName(IncPath);
              identStr := dirName + ' ' + IncPath;
            end else
              IncPath := '';
          end;
          if IncPath = '' then
            IncPath := ResolveInclude(arg, filename, Source.SearchPaths);
          // an Express file stays a directive: it is imported in its own language
          if LowerCase(ExtractFileExt(IncPath)) = '.xpr' then IncPath := '';
          if IncPath <> '' then
          begin
            Seen := False;
            for P := 0 to High(Source.Included) do
              if Source.Included[P] = IncPath then Seen := True;
            if not Seen then Source.Included := Source.Included + [IncPath];
            if (dir <> 'include_once') or not Seen then
            begin
              SL := TStringList.Create();
              try
                SL.LoadFromFile(IncPath);
                TakeText(IncPath, SL.Text);
              finally
                SL.Free();
              end;
            end;
            Continue;
          end;
        end;

        // Regular compiler directives (e.g. {$rangechecks on})
        if (SkipDepth = 0) and not HostDirective() then
          Result.Append(tkDIRECTIVE, identStr);
        Continue;
      end
      else
      begin
        Result.HandleComment();
        Continue;
      end;
    end;

    if (c = '(') and Result.Test('(*') then
    begin
      Result.HandleComment();
      Continue;
    end;

    if (c = '/') and Result.Test('//') then
    begin
      Result.HandleComment();
      Continue;
    end;

    // -- EXCLUDED BLOCK SKIPPER --
    if SkipDepth > 0 then
    begin
      Inc(Result.Pos);
      Continue;
    end;

    // -- asm .. end: nothing of what is between them is kept --
    if InAsm then
    begin
      startPos := Result.Pos;
      while Result.Current in ['a'..'z', 'A'..'Z', '0'..'9', '_', '.', '@', '%', '$'] do
        Inc(Result.Pos);
      if Result.Pos = startPos then
        Inc(Result.Pos)
      else if XprCase(Copy(Result.Data, startPos, Result.Pos - startPos)) = 'end' then
      begin
        Result.Append(tkKW_END, 'end');
        InAsm := False;
      end;
      Continue;
    end;

    // -- standard token evaluation --
    case c of
      #1..#9, #11..#12, #14..#32:
        Result.Next();

      // -- punctuation --
      ';': Result.AppendInc(tkSEMI,    ';', 1);
      ',': Result.AppendInc(tkCOMMA,   ',', 1);
      '^': Result.AppendInc(tkDEREF,   '^', 1);
      '@': Result.AppendInc(tkAT,      '@', 1);

      '(': Result.AppendInc(tkLPARENTHESES, '(', 1);
      ')': Result.AppendInc(tkRPARENTHESES, ')', 1);
      '[': Result.AppendInc(tkLSQUARE, '[', 1);
      ']': Result.AppendInc(tkRSQUARE, ']', 1);

      // -- arithmetic --
      '+':
        if Result.Test('+=') then
          Result.AppendInc(tkPLUS_ASGN, '+=', 2)
        else
          Result.AppendInc(tkPLUS,  '+', 1);
      '-':
        if Result.Test('-=') then
          Result.AppendInc(tkMINUS_ASGN, '-=', 2)
        else
          Result.AppendInc(tkMINUS, '-', 1);
      '*':
        if Result.Test('*=') then
          Result.AppendInc(tkMUL_ASGN, '*=', 2)
        else
        if Result.Test('**') then Result.AppendInc(tkPOW, '**', 2)
        else Result.AppendInc(tkMUL, '*', 1);
      '/':
        if Result.Test('/=') then
          Result.AppendInc(tkDIV_ASGN, '/=', 2)
        else Result.AppendInc(tkDIV, '/', 1);

      // -- dots --
      '.':
        if Result.Test('..') then Result.AppendInc(tkDOTDOT, '..', 2)
        else Result.AppendInc(tkDOT, '.', 1);

      // -- colon / assignment --
      ':':
        if Result.Test(':=') then Result.AppendInc(tkASGN,  ':=', 2)
        else Result.AppendInc(tkCOLON, ':', 1);

      // -- comparisons --
      '=': Result.AppendInc(tkEQ, '=', 1);

      '<':
        if Result.Test('<=') then Result.AppendInc(tkLTE, '<=', 2)
        else if Result.Test('<>') then Result.AppendInc(tkNE, '<>', 2)
        else Result.AppendInc(tkLT, '<', 1);

      '>':
        if Result.Test('>=') then Result.AppendInc(tkGTE, '>=', 2)
        else Result.AppendInc(tkGT, '>', 1);

      // -- string literals --
      // A literal is a run of quoted parts and #nn / #$hh char codes with
      // nothing between them: 'a'#65'b' = 'aAb'. Doubled quotes escape a
      // quote. A literal of exactly one character is a Char, as in Pascal.
      '''', '#':
        begin
          startLine := Result.DocPos.Line;
          litStr := '';
          while Result.Current in ['''', '#'] do
          begin
            if Result.Current = '''' then
            begin
              Inc(Result.Pos);
              while True do
              begin
                if Result.Current in [#0, #10, #13] then
                  Result.Error('Unterminated string literal: no closing '' before the end of the line', startLine);
                if Result.Current = '''' then
                begin
                  if Result.Peek(1) = '''' then
                  begin
                    litStr += '''';
                    Inc(Result.Pos, 2);
                    Continue;
                  end;
                  Inc(Result.Pos);
                  Break;
                end;
                litStr += Result.Current;
                Inc(Result.Pos);
              end;
            end else
            begin
              Inc(Result.Pos); // '#'
              startPos := Result.Pos;
              if Result.Current = '$' then
              begin
                Inc(Result.Pos);
                while Result.Current in ['0'..'9', 'a'..'f', 'A'..'F'] do Inc(Result.Pos);
              end else
                while Result.Current in ['0'..'9'] do Inc(Result.Pos);
              P := StrToIntDef(Copy(Result.Data, startPos, Result.Pos - startPos), -1);
              if (P < 0) or (P > 255) then
                Result.Error('Invalid character literal: `#` needs a number from 0 to 255');
              litStr += Chr(P);
            end;
          end;
          if Length(litStr) = 1 then
            Result.Append(tkCHAR, litStr)
          else
            Result.Append(tkSTRING, litStr);
        end;

      // Lape: "..." is the text as it is up to the next ", line breaks too.
      // Always a string, also of one character.
      '"':
        begin
          startLine := Result.DocPos.Line;
          tokPos    := Result.DocPos;
          Inc(Result.Pos);
          startPos  := Result.Pos;
          while Result.Current <> '"' do
          begin
            if Result.Current = #0 then
              Result.Error('Unterminated string literal: no closing " before the end of the file', startLine);
            Result.Next_CheckNewline();
          end;
          Result.Append(tkSTRING, Copy(Result.Data, startPos, Result.Pos - startPos));
          Result.Tokens[Result.FArrHigh - 1].DocPos := tokPos; // where it starts
          Inc(Result.Pos);
        end;

      // -- numbers --
      '$': Result.AddHexNumber();
      '0'..'9': Result.AddNumber();

      // &644 is octal, and &type a name that is otherwise a keyword
      '&':
        begin
          tokPos := Result.DocPos;
          Inc(Result.Pos);
          startPos := Result.Pos;
          while Result.Current in ['a'..'z', 'A'..'Z', '0'..'9', '_'] do
            Inc(Result.Pos);
          identStr := Copy(Result.Data, startPos, Result.Pos - startPos);
          if identStr = '' then
            Result.Error('Invalid symbol `&`');
          if identStr[1] in ['0'..'9'] then
          begin
            Octal := 0;
            for P := 1 to Length(identStr) do
              if identStr[P] in ['0'..'7'] then
                Octal := Octal * 8 + Ord(identStr[P]) - Ord('0')
              else
                Result.Error('`&' + identStr + '` is no octal number');
            Result.Append(tkINTEGER, IntToStr(Octal));
          end
          else
            Result.Append(tkIDENT, identStr);
        end;

      // -- identifiers & keywords --
      'a'..'z', 'A'..'Z', '_':
        begin
          startPos := Result.Pos;
          while Result.Current in ['a'..'z', 'A'..'Z', '0'..'9', '_'] do
            Inc(Result.Pos);
          identStr := Copy(Result.Data, startPos, Result.Pos - startPos);

          // {$DEFINE NAME := text} ({$macro on}): the text in place of the name
          if (Length(Source.Macros) > 0) and (MacroExpansions < 100000) then
          begin
            MacVal := DefinedText(identStr);
            if MacVal <> '' then
            begin
              Inc(MacroExpansions);
              System.Insert(' ' + MacVal + ' ', Result.Data, Result.Pos);
              Continue;
            end;
          end;

          if PascalKeywordMap.Get(XprCase(identStr), tok) then
          begin
            // Stream.Write, procedure Write(..), ESwitch.On: a name
            if (tok in [tkKW_PRINT, tkKW_ON]) and (Result.FArrHigh > 0) and
               (Result.Tokens[Result.FArrHigh - 1].Token in [tkDOT, tkKW_FUNC]) then
              tok := tkIDENT;
            Result.Append(tok, identStr);
          end
          else
          begin
            InAsm := (XprCase(identStr) = 'asm') and (Result.FArrHigh > 0) and
                     (Result.Tokens[Result.FArrHigh - 1].Token in [tkNEWLINE, tkSEMI, tkKW_BEGIN]);
            // (a variable of that name, which Lape allows)
            P := Result.Pos;
            while Result.Data[P] = ' ' do Inc(P);
            if Result.Data[P] in [':', '=', '.', ',', '[', '(', ')', ';', '^'] then InAsm := False;
            Result.Append(tkIDENT, identStr);
          end;
        end;

      #0: Break;
    else
      Result.Error('Invalid symbol `' + c + '`');
    end;
  end;

  Result.Append(tkUNKNOWN, '');
  SetLength(Result.Tokens, Result.FArrHigh);
end;

initialization
  XprDefines := @PascalPlatformDefines;

end.
