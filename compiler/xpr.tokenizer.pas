unit xpr.Tokenizer;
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
  A straight forward tokenizer
}

interface
{$I header.inc}
{$hints off}

uses
  Classes, SysUtils, 
  xpr.Dictionary;

type
  ETokenKind = (
    tkUNKNOWN, tkNEWLINE,

    //keywords
    tkKW_AS,
    tkKW_AT,
    tkKW_ARRAY,
    tkKW_BEGIN, //unused - pascal parse
    tkKW_BREAK,
    tkKW_CASE,
    tkKW_CONST,
    tkKW_CONSTRUCTOR,
    tkKW_CONTINUE,
    tkKW_CLASS,
    tkKW_DO,
    tkKW_DOWNTO, //unused - pascal parse
    tkKW_ELSE,
    tkKW_ELIF,
    tkKW_END,
    tkKW_EXCEPT,
    tkKW_FINALLY,
    tkKW_FOR,
    tkKW_FUNC,
    tkKW_GENERIC,
    tkKW_IF,
    tkKW_IMPORT,
    tkKW_IN,
    tkKW_INHERITED,
    tkKW_IS,
    tkKW_ISNOT,
    tkKW_LAMBDA,
    tkKW_NEW,
    tkKW_NIL,
    tkKW_NOTIN,
    tkKW_OF,
    tkKW_ON,
    tkKW_OPERATOR,
    tkKW_OVERLOAD,
    tkKW_OVERRIDE,
    tkKW_PACKED,
    tkKW_PASS,
    tkKW_PRINT,
    tkKW_PROGRAM,
    tkKW_PROPERTY,
    tkKW_RAISE,
    tkKW_RECORD,
    tkKW_REF,
    tkKW_REPEAT,
    tkKW_RETURN,
    tkKW_SPECIALIZE,
    tkKW_SWITCH,
    tkKW_THEN,
    tkKW_TO,
    tkKW_TRY,
    tkKW_TYPE,
    tkKW_UNTIL,
    tkKW_VAR,
    tkKW_WHERE,
    tkKW_WHILE,
    tkKW_WITH,
    
    //atoms
    tkIDENT, tkCHAR, tkBOOL, tkINTEGER, tkFLOAT, tkSTRING,
    
    //operators
    tkAND, tkAT, tkBND, tkBOR, tkDEREF, tkDIV, tkEQ, tkGT, tkGTE, tkIN,
    tkINV, tkLT, tkLTE, tkMINUS, tkMUL, tkMOD, tkNE, tkNOT, tkOR, tkPLUS, tkPOW,
    tkSAR, tkSHL, tkSHR, tkXOR, tkUMINUS,

    //assignment operators
    tkASGN, tkBND_ASGN, tkBOR_ASGN, tkDIV_ASGN, tkMINUS_ASGN, tkMOD_ASGN,
    tkMUL_ASGN, tkPLUS_ASGN, tkXOR_ASGN, tkSHL_ASGN, tkSHR_ASGN,

    //incdec
    tkPLUS_PLUS, tkMINUS_MINUS,

    //symbols
    tkLPARENTHESES, tkRPARENTHESES, tkLSQUARE, tkRSQUARE,
    tkSEMI, tkDOT, tkDOTDOT, tkCOMMA, tkCOLON, tkCOLONCOLON,

    //directive
    tkDIRECTIVE
  );
  TTokenKindSet = set of ETokenKind;

  TDocPos = packed record
    Document: string;
    Line, Column: Int32;
    function ToString: string;
  end;
  TDocPosArray = array of TDocPos;

  TToken = record
    Token: ETokenKind;
    Value: string;
    DocPos: TDocPos;
    function ToString: string;
    // for error messages: `identifier `foo``, `end of line`, `)`
    function Describe: string;
    // how many characters of source the token spans
    function TextLength: Int32;
  end;
  TTokenArray = array of TToken;
  

  (*
    Tokenizer, used to turn text into an array of TTokens
  *)
  TTokenizer = record
  public
    FArrHigh: Int32;

    Data: String;
    Pos, LineStart: Int32;
    Tokens: TTokenArray;
    DocPos: TDocPos;
    Conditions: Int32; // open {$ifdef}s, whose code is compiled

    function Next(): Char; inline;
    function Peek(n:Int32=1): Char; inline;
    function Test(Value: String): Boolean; inline;
    function Current: Char; inline;
    function Prev: Char; inline;
    function Next_CheckNewline: Char; inline;

    procedure Append(token: ETokenKind; value:string=''); inline;
    procedure AppendInc(token: ETokenKind; value:string=''; n:Int32=1); inline;
    procedure Extend(t:TTokenizer); inline;
    procedure AddToken(cases:array of string; token: ETokenKind);
    procedure Error(Msg: string; Line: Int32 = -1);
    procedure AddIdent(); inline;
    procedure AddHexNumber(); inline;
    procedure AddNumber(); inline;
    procedure AddChar(); inline;
    procedure AddString(); inline;
    procedure HandleComment(); inline;
    procedure HandleDirective(); inline;
    function HandleConditional(const Text: string): Boolean;
    procedure SkipBranch(ToElse: Boolean);
    procedure Tokenize(FileName, Expr: string);
  end;

  
  (*
    Types needed to store reserved words
  *)
  TKeywordMap = specialize TDictionary<string, ETokenKind>;
  
  TReservedName = record
    Value: string;
    Token: ETokenKind;
  end;

const
    TokenAssignOps = [tkASGN..tkSHR_ASGN];

var
  // the names that an {$ifdef} knows (xpr.PascalTokenizer sets it)
  XprDefines: function(): TStringArray = nil;

function Tokenize(filename, script: string): TTokenizer;
function Token(AToken: ETokenKind; AValue:string=''): TToken; inline;
function TokenToString(x: ETokenKind): string;
// what a token kind looks like in source, for error messages: `)`, `an identifier`
function TokenDescr(x: ETokenKind): string;

operator = (L,R:TToken): Boolean; inline;
operator = (L:TToken; R:ETokenKind): Boolean; inline;
operator in (L:ETokenKind; R:array of ETokenKind): Boolean; inline;

function isNoDocPos(Pos: TDocPos): Boolean; inline;

const
  NoDocPos:TDocPos = (Document:'__main__'; Line:-1; Column:-1);
  tkINDEX = tkLSQUARE;

  ReservedWords: array [0..63] of TReservedName = (
      (Value: 'as';       Token: tkKW_AS),
      (Value: 'at';       Token: tkKW_AT),
      (Value: 'array';    Token: tkKW_ARRAY),
      (Value: 'begin';    Token: tkKW_BEGIN),
      (Value: 'break';    Token: tkKW_BREAK),
      (Value: 'case';     Token: tkKW_CASE),
      (Value: 'const';    Token: tkKW_CONST),
      (Value: 'constructor'; Token: tkKW_CONSTRUCTOR),
      (Value: 'continue'; Token: tkKW_CONTINUE),
      (Value: 'class';    Token: tkKW_CLASS),
      (Value: 'do';       Token: tkKW_DO),
      (Value: 'downto';   Token: tkKW_DOWNTO),
      (Value: 'else';     Token: tkKW_ELSE),
      (Value: 'elif';     Token: tkKW_ELIF),
      (Value: 'end';      Token: tkKW_END),
      (Value: 'except';   Token: tkKW_EXCEPT),
      (Value: 'finally';  Token: tkKW_FINALLY),
      (Value: 'for';      Token: tkKW_FOR),
      (Value: 'func';     Token: tkKW_FUNC),
      (Value: 'generic';  Token: tkKW_GENERIC),
      (Value: 'if';       Token: tkKW_IF),
      (Value: 'import';   Token: tkKW_IMPORT),
      (Value: 'in';       Token: tkKW_IN),
      (Value: 'inherited'; Token: tkKW_INHERITED),
      (Value: 'is';       Token: tkKW_IS),
      (Value: 'lambda';   Token: tkKW_LAMBDA),
      (Value: 'new';      Token: tkKW_NEW),
      (Value: 'nil';      Token: tkKW_NIL),
      (Value: 'of';       Token: tkKW_OF),
      (Value: 'on';       Token: tkKW_ON),
      (Value: 'operator'; Token: tkKW_OPERATOR),
      (Value: 'overload'; Token: tkKW_OVERLOAD),
      (Value: 'override'; Token: tkKW_OVERRIDE),
      (Value: 'packed';   Token: tkKW_PACKED),
      (Value: 'pass';     Token: tkKW_PASS),
      (Value: 'print';    Token: tkKW_PRINT),
      (Value: 'program';  Token: tkKW_PROGRAM),
      (Value: 'property'; Token: tkKW_PROPERTY),
      (Value: 'raise';    Token: tkKW_RAISE),
      (Value: 'record';   Token: tkKW_RECORD),
      (Value: 'ref';      Token: tkKW_REF),
      (Value: 'repeat';   Token: tkKW_REPEAT),
      (Value: 'return';   Token: tkKW_RETURN),
      (Value: 'specialize'; Token: tkKW_SPECIALIZE),
      (Value: 'switch';   Token: tkKW_SWITCH),
      (Value: 'then';     Token: tkKW_THEN),
      (Value: 'to';       Token: tkKW_TO),
      (Value: 'try';      Token: tkKW_TRY),
      (Value: 'type';     Token: tkKW_TYPE),
      (Value: 'until';    Token: tkKW_UNTIL),
      (Value: 'var';      Token: tkKW_VAR),
      (Value: 'where';    Token: tkKW_WHERE),
      (Value: 'while';    Token: tkKW_WHILE),
      (Value: 'with';     Token: tkKW_WITH),

      (Value: 'true';     Token: tkBOOL),
      (Value: 'false';    Token: tkBOOL),

      (Value: 'and';   Token: tkAND),
      (Value: 'or';    Token: tkOR),
      (Value: 'div';   Token: tkDIV),
      (Value: 'shl';   Token: tkSHL),
      (Value: 'shr';   Token: tkSHR),
      (Value: 'sar';   Token: tkSAR),
      (Value: 'xor';   Token: tkXOR),
      (Value: 'not';   Token: tkNOT)
  );

  TokenString: array[ETokenKind] of string = (
    '', #10#13,
    //keywords
    'as',
    'at',
    'array',
    'begin',     // not used but owned
    'break',
    'case',
    'const',
    'constructor',
    'continue',
    'class',
    'do',
    'downto',
    'else',
    'elif',
    'end',       // not used but owned
    'except',
    'finally',
    'for',
    'func',
    'generic',
    'if',
    'import',
    'in',
    'inherited',
    'is',
    'is not',
    'lambda',
    'new',
    'nil',
    'not in',
    'of',
    'on',
    'operator',
    'overload',  // not used but owned
    'override',  // not used but owned
    'packed',
    'pass',
    'print',
    'program',   // not used but owned
    'property',
    'raise',
    'record',
    'ref',
    'repeat',
    'return',
    'specialize',
    'switch',
    'then',
    'to',
    'try',
    'type',
    'until',
    'var',
    'where',   // list comprehensions
    'while',
    'with',    // not implemented

    //atoms
    '<ident>', '<char>', '<bool>', '<int>', '<float>', '<string>',
    //operators
    'and', '@', '&', '|', '^', '/', '=', '>', '>=', 'in',
    '~', '<', '<=', '-', '*', '%', '!=', 'not', 'or', '+', '**',
    'sar', 'shl', 'shr', 'xor','-',
    //assignment operators                      {remove xorasgn, conflicts with deref}
    ':=', '&=', '|=', '/=', '-=', '%=', '*=', '+=', '^=', '<<=', '>>=',
    //incdec
    '++', '--',
    //symbols
    '(', ')', '[', ']',
    ';', '.', '..', ',', ':','::',
    '{$}'
  );
  
var
  KeywordMap: TKeywordMap;


const
  tkNAMESPACE = tkCOLONCOLON;

type
  TStringRefDict = specialize TDictionary<string, string>;

var __StringInternRef: TStringRefDict;

implementation

uses
  xpr.Utils, xpr.Types, xpr.Errors;


function InternString(const S: string): string;
var existing: string;
begin
  if __StringInternRef.Get(S, existing) then
  begin
    Result := existing;  // return same FPC string reference
  end else
  begin
    __StringInternRef.Add(S, S);
    Result := S;
  end;
end;


function TDocPos.ToString(): string;
begin
  // the column is kept from 0 and shown from 1, as editors count it
  Result := Format('%s:%d:%d', [self.document, self.line, self.column + 1]);
end;

function isNoDocPos(Pos: TDocPos): Boolean;
begin
  Result := (Pos.Line = NoDocPos.Line) and (Pos.Column = NoDocPos.Column);
end;


function TTokenizer.Next(): Char;
begin
  Result := data[pos+1];
  Inc(pos);
end;

function TTokenizer.Peek(n:Int32=1): Char;
begin
  Result := data[pos+n];
end;

function TTokenizer.Test(Value: string): Boolean;
begin 
  Result := Copy(data,pos,Length(Value)) = Value;
end;

function TTokenizer.Current: Char;
begin
  Result := data[pos];
end;

function TTokenizer.Prev: Char;
begin
  if pos-1 >= 0 then
    Result := data[pos-1]
  else
    Result := #0;
end;

function TTokenizer.Next_CheckNewline: Char;
begin
  if (Current+Peek() = #13#10) then
  begin
    Inc(DocPos.line);
    Inc(pos);
    lineStart := pos+1;
  end else if (Current = #10) or (Current = #13) then
  begin
    Inc(DocPos.line);
    lineStart := pos+1;
  end;

  Inc(pos);
  Result := data[pos];
end;

procedure TTokenizer.Append(token: ETokenKind; value: string='');
begin
  if FArrHigh >= Length(Tokens) then
    SetLength(Tokens, 2 * Length(Tokens));
  Tokens[FArrHigh].value := InternString(value);
  Tokens[FArrHigh].token := token;
  Tokens[FArrHigh].DocPos := DocPos;
  Inc(FArrHigh);
end;

procedure TTokenizer.AppendInc(token: ETokenKind; value: string=''; n:Int32=1);
var i:Int32;
begin
  if FArrHigh >= Length(tokens) then
    SetLength(tokens, 2 * Length(tokens));
  tokens[FArrHigh].value := InternString(value);
  tokens[FArrHigh].token := token;
  tokens[FArrHigh].docpos := DocPos;
  Inc(FArrHigh);
  
  for i:=0 to n-1 do
    Next();
end;


procedure TTokenizer.Extend(t:TTokenizer);
var i:Int32;
begin
  for i:=0 to t.FArrHigh-1 do
    self.Append(t.tokens[i].token,t.tokens[i].value);
end;


// A positioned SyntaxError at the token being read, with its source line.
// Line overrides the line, for tokens that span lines (strings, comments).
procedure TTokenizer.Error(Msg: string; Line: Int32 = -1);
var
  P: TDocPos;
begin
  P := DocPos;
  if Line > 0 then P.Line := Line;
  RaiseSourceError(Msg, P, data);
end;

procedure TTokenizer.AddToken(cases: array of string; token: ETokenKind);
var i:Int32;
begin
  for i:=0 to High(cases) do
    if Copy(data, pos, Length(cases[i])) = cases[i] then
    begin
      self.Append(token,cases[i]);
      Inc(pos, Length(cases[i]));
      Exit;
    end;
  Error('Undefined symbol');
end;


procedure TTokenizer.AddIdent();
var
  i: Int32;
  tmp: String;
  tok: ETokenKind;
begin
  i := pos;
  Inc(pos);
  while Current in ['a'..'z','A'..'Z','_','0'..'9'] do Inc(pos);
  tmp := Copy(data, i, pos-i);
  tok := KeywordMap.GetDef(XprCase(tmp), tkIdent);

  if (FArrHigh > 0) and (tok = tkNOT) and (self.Tokens[FArrHigh-1].Token = tkKW_IS) then
  begin
    self.Tokens[FArrHigh-1].Token := tkKW_ISNOT;
    self.Tokens[FArrHigh-1].Value := 'is not';
  end else
  if (FArrHigh > 0) and (tok = tkKW_IN) and (self.Tokens[FArrHigh-1].Token = tkNOT) then
  begin
    self.Tokens[FArrHigh-1].Token := tkKW_NOTIN;
    self.Tokens[FArrHigh-1].Value := 'not in';
  end else
    self.Append(tok, tmp);
end;


procedure TTokenizer.AddHexNumber();
var
  i: Int32;
  c: Char;
begin
  i := pos;
  Inc(pos); // Move past the '$'

  while True do
  begin
    c := Current;
    if (c in ['0'..'9', 'a'..'f', 'A'..'F']) then
      Inc(pos)
    else
      break;
  end;

  if (pos - i) = 1 then
    Error('Invalid hexadecimal number: `$` needs hex digits after it');

  // Append as a standard INTEGER token. The parser will handle the conversion from hex.
  // Prepend the '$' to the value so the parser knows it's a hex literal.
  self.Append(tkINTEGER, '$' + Copy(data, i + 1, pos - (i + 1)));
end;


procedure TTokenizer.AddNumber();
var
  i: Int32;
  isFloat: Boolean;
begin
  i := pos;

  isFloat := False;
  while (self.Current in ['0'..'9', #32]) do Inc(pos);

  if (self.Current = '.') and (Peek() in ['0'..'9', #32]) then
  begin
    isFloat := True;
    Inc(pos); // Move past the '.'
    while (self.Current in ['0'..'9', #32]) do Inc(pos);
  end;

  // Handle Scientific Notation
  if (self.Current in ['e', 'E']) then
  begin
    if (Peek() in ['0'..'9', '+', '-', #32]) then
    begin
      isFloat := True;
      Inc(pos);
      if (self.Current in ['+', '-']) then Inc(pos);
      while (self.Current in ['0'..'9', #32]) do Inc(pos);
    end;
  end;

  if isFloat then
  begin
    self.Append(tkFLOAT, StringReplace(Copy(data, i, pos - i), #32, '', [rfReplaceAll]))
  end
  else
  begin
    self.Append(tkINTEGER, StringReplace(Copy(data, i, pos - i), #32, '', [rfReplaceAll]));
  end;
end;

procedure TTokenizer.AddChar();
var
  i: Int32;
  val: Int64;
  numStr: string;
begin
  i := pos;
  Inc(pos);
  if self.Current = '$' then
  begin
    Inc(pos);
    while self.Current in ['0'..'9', 'a'..'f', 'A'..'F'] do Inc(pos);
    if pos = i + 2 then
      Error('Invalid character literal: `#$` needs hex digits after it');
    numStr := '$' + Copy(data, i + 2, pos - i - 2);
  end else
  begin
    while self.Current in ['0'..'9'] do Inc(pos);
    if pos = i + 1 then
      Error('Invalid character literal: `#` needs a number after it');
    numStr := Copy(data, i + 1, pos - i - 1);
  end;

  val := StrToInt64Def(numStr, -1);
  if (val < 0) or (val > 255) then
    Error('Character literal #' + numStr + ' is out of range (0..255)');

  self.Append(tkCHAR, Chr(val));
end;


procedure TTokenizer.AddString();
var
  i, startLine: Int32;
  str: string;
begin
  i := pos;
  startLine := DocPos.Line;
  Inc(pos);
  while (Current <> data[i]) and (Current <> #0) do Next_CheckNewline;
  if Current = #0 then
    Error('Unterminated string literal: no closing ' + data[i] + ' before the end of the file', startLine);
  str := Copy(data, i+1, pos-i-1);
  Self.Append(tkSTRING, str);
  Inc(pos);
end;


procedure TTokenizer.HandleComment();
var
  CommentDepth, startLine: Integer;
begin
  // Case 1: Single-line comment `// ...`
  if (data[pos] = '/') and (Peek(1) = '/') then
  begin
    Inc(pos, 2);
    while not (Current in [#10, #13, #0]) do
      Inc(pos);
    Exit;
  end;

  // Case 2: Brace-style comments `{ ... }`
  if data[pos] = '{' then
  begin
    startLine := DocPos.Line;
    CommentDepth := 1;
    Inc(pos);

    while (Current <> #0) and (CommentDepth > 0) do
    begin
      if Current = '{' then
        Inc(CommentDepth)
      else if Current = '}' then
        Dec(CommentDepth);

      Next_CheckNewline;
    end;

    if CommentDepth > 0 then
      Error('Unterminated comment: `{` has no closing `}`', startLine);

    Exit;
  end;

  // Case 3: Parenthesis-star comments `(* ... *)`
  if (data[pos] = '(') and (Peek(1) = '*') then
  begin
    startLine := DocPos.Line;
    CommentDepth := 1;
    Inc(pos, 2);

    while (Current <> #0) and (CommentDepth > 0) do
    begin
      if (Current = '(') and (Peek(1) = '*') then
      begin
        Inc(CommentDepth);
        Inc(pos, 2);
        Continue;
      end;

      if (Current = '*') and (Peek(1) = ')') then
      begin
        Dec(CommentDepth);
        Inc(pos, 2);
        Continue;
      end;

      Next_CheckNewline;
    end;

    if CommentDepth > 0 then
      Error('Unterminated comment: `(*` has no closing `*)`', startLine);

    Exit;
  end;
end;

// Goes on behind the {$endif} of the {$ifdef} it is in, or behind its {$else}.
// What is skipped is no Express at all, as far as this knows.
procedure TTokenizer.SkipBranch(ToElse: Boolean);
var
  Depth, Stop: Int32;
  Word: string;
begin
  Depth := 0;
  while Current <> #0 do
  begin
    if (Current = #10) or ((Current = #13) and (Peek(1) <> #10)) then
    begin
      Inc(DocPos.Line);
      lineStart := pos + 1;
    end
    else if Test('{$') then
    begin
      Stop := pos + 2;
      while data[Stop] in ['a'..'z', 'A'..'Z'] do Inc(Stop);
      Word := LowerCase(Copy(data, pos + 2, Stop - pos - 2));
      if (Word = 'ifdef') or (Word = 'ifndef') then
        Inc(Depth)
      else if (Word = 'endif') or ((Word = 'else') and (Depth = 0) and ToElse) then
      begin
        Dec(Depth);
        if Depth < 0 then
        begin
          while not (Current in [#0, '}']) do Inc(pos);
          if Current = '}' then Inc(pos);
          if Word = 'endif' then Dec(Conditions);
          Exit;
        end;
      end;
    end;
    Inc(pos);
  end;
  Error('An `{$ifdef}` has no `{$endif}`');
end;

// {$ifdef WINDOWS} .. {$else} .. {$endif}, and {$ifndef}. The names are those
// that the Pascal source of the same program has.
function TTokenizer.HandleConditional(const Text: string): Boolean;
var
  Word, Name: string;
  Names: array of string;
  i, p: Int32;
  Known: Boolean;
begin
  p := System.Pos(' ', Text + ' ');
  Word := LowerCase(Copy(Text, 1, p - 1));
  Name := Trim(Copy(Text, p, Length(Text)));
  Result := True;
  case Word of
    'ifdef', 'ifndef':
      begin
        if Name = '' then Error('`{$' + Word + '}` wants a name');
        Known := False;
        if XprDefines <> nil then
        begin
          Names := XprDefines();
          for i := 0 to High(Names) do
            if CompareText(Names[i], Name) = 0 then Known := True;
        end;
        Inc(Conditions);
        if Known <> (Word = 'ifdef') then SkipBranch(True);
      end;
    'else', 'endif':
      begin
        if Conditions = 0 then Error('`{$' + Word + '}` without an `{$ifdef}`');
        if Word = 'else' then SkipBranch(False) else Dec(Conditions);
      end;
  else
    Result := False;
  end;
end;

procedure TTokenizer.HandleDirective();
var
  DirectiveText: string;
  startPos: Integer;
begin
  // Assumes the current position is at the '{' of a '{$'
  Inc(pos, 2); // Consume '{$'
  startPos := pos;

  // Scan forward until we find the closing '}'
  while (Current <> #0) and (Current <> '}') do
  begin
    // Unlike a comment, we do NOT check for newlines here.
    // A directive is typically expected to be on a single line.
    Inc(pos);
  end;

  // Extract the text between '{$' and '}'
  DirectiveText := Copy(data, startPos, pos - startPos);

  if Current = '}' then
    Inc(pos) // Consume the final '}'
  else
    // This is a syntax error: unclosed directive
    Error('Unterminated compiler directive: `{$` has no closing `}`');

  if HandleConditional(Trim(DirectiveText)) then Exit;

  // Add the directive as a single, special token.
  Self.Append(tkDIRECTIVE, Trim(DirectiveText));
end;


procedure TTokenizer.Tokenize(filename: string; Expr: string);
begin
  SetLength(tokens, 1);
  FArrHigh := 0;
  data := Expr + #0#0#0;
  pos  := 1;

  DocPos.Document := filename;
  DocPos.Line := 1;
  lineStart   := 1;
  Conditions  := 0;

  while (data[pos] <> #0) do
  begin
    DocPos.column := Pos - lineStart;
    case data[pos] of
      '\':
        begin
          // Check if the backslash is followed by a newline sequence
          // Escape expression termination!
          if (Peek(1) = #10) or (Peek(1) = #13) then
          begin
            Inc(pos);

            if (Current = #13) and (Peek(1) = #10) then
              Inc(pos, 2)
            else
              Inc(pos);

            Inc(DocPos.line);
            lineStart := pos;

            continue;
          end else
            Error('Invalid symbol `\`: a backslash only continues a line when it ends one');
        end;

      #13, #10:
        begin
          // To handle Windows (\r\n), Unix (\n), and old Mac (\r) newlines robustly:
          if (Current = #13) and (Peek(1) = #10) then
          begin
            Inc(pos);
            continue;
          end;

          // Now we have a standalone \n or \r. Treat it as a single newline token.
          self.AppendInc(tkNewline, '', 1);
          Inc(DocPos.line);
          lineStart := pos;
        end;
      #1..#9: Next;
      #11..#12, #14..#32: Next;
      ';': 
        self.AppendInc(tkSEMI, data[pos], 1);
      '.':
        if Test('..') then
        begin
          self.AppendInc(tkDOTDOT, data[pos]+data[pos+1], 2)
        end
        else
          self.AppendInc(tkDOT, data[pos], 1);
      ',':
        self.AppendInc(tkCOMMA, data[pos], 1);
      ':':
        if Test(':=') then
          self.AppendInc(tkASGN, data[pos]+data[pos+1], 2)
        else if Test('::') then
          self.AppendInc(tkCOLONCOLON, data[pos]+data[pos+1], 2)
        else
          self.AppendInc(tkCOLON, data[pos], 1);
      
      (* compare operators *)
      '<':if Test('<=') then
            self.AppendInc(tkLTE, data[pos]+data[pos+1], 2)
          else if Test('<<=') then
            self.AppendInc(tkSHL_ASGN, data[pos]+data[pos+1]+data[pos+2], 3)
          else
            self.AppendInc(tkLT, data[pos], 1);
      '>':if Test('>=') then
            self.AppendInc(tkGTE, data[pos]+data[pos+1], 2)
          else if Test('>>=') then
            self.AppendInc(tkSHR_ASGN, data[pos]+data[pos+1]+data[pos+2], 3)
          else
            self.AppendInc(tkGT, data[pos], 1);
      '!':if Test('!=') then
            self.AppendInc(tkNE, data[pos]+data[pos+1], 2)
          else
            Error('Invalid symbol `'+data[pos]+'`');
        //else
        //  self.AppendInc(tkINV, data[pos], 1);
      '=':
        self.AppendInc(tkEQ, data[pos], 1);

      
      (* bitwise *)
      '&':if Test('&=') then
            self.AppendInc(tkBND_ASGN, data[pos]+data[pos+1], 2)
          else
            self.AppendInc(tkBND, data[pos], 1);
      '|':if Test('|=') then
            self.AppendInc(tkBOR_ASGN, data[pos]+data[pos+1], 2)
          else
            self.AppendInc(tkBOR, data[pos], 1);
      '^':
          self.AppendInc(tkDEREF, data[pos], 1);
      '~':
          self.AppendInc(tkINV, data[pos], 1);
      
      (* sum and factorial, comment.. *)
      '+':if Test('+=') then
            self.AppendInc(tkPLUS_ASGN, data[pos]+data[pos+1], 2)
          else if Test('++') then
            self.AppendInc(tkPLUS_PLUS, data[pos]+data[pos+1], 2)
          else
            self.AppendInc(tkPLUS, data[pos], 1);
      '-':if Test('-=') then
            self.AppendInc(tkMINUS_ASGN, data[pos]+data[pos+1], 2)
          else if Test('--') then
            self.AppendInc(tkMINUS_MINUS, data[pos]+data[pos+1], 2)
          else
            self.AppendInc(tkMINUS, data[pos], 1);
      '*':if Test('*=') then
            self.AppendInc(tkMUL_ASGN, data[pos]+data[pos+1], 2)
          else if Test('**') then
            self.AppendInc(tkPOW, data[pos]+data[pos+1], 2)
          else
            self.AppendInc(tkMUL, data[pos], 1);
      '/':if Test('/=') then
            self.AppendInc(tkDIV_ASGN, data[pos]+data[pos+1], 2)
          else if Test('//') then
            self.HandleComment()
          else
            self.AppendInc(tkDIV, data[pos], 1);
      '%':if Test('%=') then
            self.AppendInc(tkMOD_ASGN, data[pos]+data[pos+1], 2)
          else
            self.AppendInc(tkMOD, data[pos], 1);
      
      (* the rest... *)
      '(':if Test('(*') then
            self.HandleComment()
          else
            self.AppendInc(tkLPARENTHESES, data[pos], 1);
      
      ')': self.AppendInc(tkRPARENTHESES, data[pos], 1);
      '[': self.AppendInc(tkLSQUARE, data[pos], 1);
      ']': self.AppendInc(tkRSQUARE, data[pos], 1);
      '{': if Test('{$') then
             self.HandleDirective()
           else
             self.HandleComment();
      '@': self.AppendInc(tkAT, data[pos], 1);
      '$': self.AddHexNumber();
      'a'..'z','A'..'Z','_':
        self.AddIdent();
      '0'..'9':
        self.AddNumber();
      '#':
        self.AddChar();
      #34,#39:
        self.AddString();
      #0:
        break;
      else
        Error('Invalid symbol `'+data[pos]+'`');
    end;
  end;
  
  if Conditions > 0 then Error('An `{$ifdef}` has no `{$endif}`');
  Self.Append(tkUnknown,'');
  SetLength(tokens, FArrHigh);
end;


function Tokenize(filename: string; script: string): TTokenizer;
begin
  Result.Pos := 0;
  Result.Tokenize(filename, script);
end;

function TokenToString(x: ETokenKind): string;
begin
  WriteStr(Result, x);
end;

function TokenDescr(x: ETokenKind): string;
begin
  case x of
    tkUNKNOWN:   Result := 'end of file';
    tkNEWLINE:   Result := 'end of line';
    tkIDENT:     Result := 'an identifier';
    tkCHAR:      Result := 'a character';
    tkBOOL:      Result := 'a boolean';
    tkINTEGER:   Result := 'an integer';
    tkFLOAT:     Result := 'a number';
    tkSTRING:    Result := 'a string';
    tkDIRECTIVE: Result := 'a compiler directive';
    tkUMINUS:    Result := '`-`';
    else
      Result := '`' + TokenString[x] + '`';
  end;
end;

function TToken.Describe: string;
begin
  case Token of
    tkUNKNOWN, tkNEWLINE: Result := TokenDescr(Token);
    tkIDENT:   Result := 'identifier `' + Value + '`';
    tkSTRING:  Result := 'string ''' + Value + '''';
    tkCHAR:    Result := 'a character';
    tkINTEGER, tkFLOAT: Result := 'number `' + Value + '`';
    tkDIRECTIVE: Result := 'directive `{$' + Value + '}`';
    else
      if Value <> '' then Result := '`' + Value + '`'
      else Result := TokenDescr(Token);
  end;
end;

function TToken.TextLength: Int32;
begin
  case Token of
    tkSTRING: Result := Length(Value) + 2;
    tkCHAR:   Result := 1;
    tkNEWLINE, tkUNKNOWN: Result := 0;
    else      Result := Length(Value);
  end;
end;

function Token(AToken: ETokenKind; AValue: string=''): TToken;
begin
  Result.Token := AToken;
  if AValue = '' then
    Result.Value := TokenString[AToken]
  else
    Result.Value := AValue;
end;


function TToken.ToString(): String;
begin
  WriteStr(Result, self.token);
  Result += '("'+self.value+'")';
end;

operator = (L, R: TToken): Boolean;
begin
  Result := (L.Value = R.Value) and (R.Token = L.Token);
end;

operator = (L: TToken; R: ETokenKind): Boolean;
begin
  Result := (L.Token = R);
end;

operator in (L:ETokenKind; R:array of ETokenKind): Boolean;
var i:Int32;
begin
  Result := False;
  for i:=0 to High(R) do
    if L = R[i] then Exit(True);
end;

procedure xprInitKeywordMap;
var
  i: Int32;
begin
  KeywordMap := TKeywordMap.Create(@HashStr);
  for i := 0 to High(ReservedWords) do
    if ReservedWords[i].Value <> '' then
      KeywordMap.Add(Xprcase(ReservedWords[i].Value), ReservedWords[i].Token);
end;

procedure xprFreeKeywordMap;
begin
  KeywordMap.Free;
end;

initialization
  xprInitKeywordMap();
  __StringInternRef := TStringRefDict.Create(@HashStr);

finalization
  xprFreeKeywordMap();
  __StringInternRef.Free();

end.
