unit xpr.Errors;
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
  Error handling - In part adopted from https://github.com/nielsAD/lape/
  This file is mostly for simple helpers when dealing with error handling.
}
{$I header.inc}

interface

uses
  SysUtils, Math, xpr.Types, xpr.Tokenizer;

type
  ExpressError = class(Exception)
    DocPos: TDocPos;
    // the message alone, without position or source excerpt: for hosts and
    // editors that show the position themselves
    Detail: string;
    constructor Create(Msg: string; ADocPos: TDocPos); overload;
  end;
  SyntaxError     = class(ExpressError);
  RuntimeError    = class(ExpressError);
  OutOfRangeError = class(ExpressError);
  UnknownError    = class(ExpressError);

  // Raised by a native (Halt) to stop the script: it unwinds as for a soft
  // stop, running finally blocks and cleanups but no except handlers.
  EXprHalt = class(Exception);

  // Errors the runtime raises itself, so they reach the script as the right class
  EXprInvalidCast    = class(RuntimeError);  // EInvalidCast
  EXprNilCall        = class(RuntimeError);  // EAccessViolation
  EXprAbstractCall   = class(RuntimeError);  // EAbstractError
  EXprStackOverflow  = class(RuntimeError);  // EStackOverflow

  EExceptionType = (eGeneralError, eUnknownError, eSyntaxError, eRuntimeError);

  // Hints and warnings: compiling goes on. A host can take them through
  // TCompilerContext.OnDiagnostic; without one they go to stderr.
  EDiagnosticKind = (dkHint, dkWarning);
  TDiagnostic = record
    Kind: EDiagnosticKind;
    Msg: string;
    DocPos: TDocPos;
    // `file:line:col: hint: msg`
    function ToString: string;
  end;
  TDiagnosticArray = array of TDiagnostic;
  TDiagnosticEvent = procedure(const Diag: TDiagnostic) of object;

  // What a program writes (Write, WriteLn, print), and an error that it did not
  // handle. Set on TExpress; without one they go to stdout. A program with
  // threads calls them from those threads too, and they must not raise.
  TOutputEvent       = procedure(const Text: string; NewLine: Boolean) of object;
  TRuntimeErrorEvent = procedure(const Msg: string; const DocPos: TDocPos; const Trace: string) of object;
  
resourcestring
  eExpectedButFound      = 'Expected %s but found %s';
  eExpected              = 'Expected `%s`';
  eExpectedVar           = 'Expected variable';
  eInvalidExpression     = 'Invalid expression';
  eExpectedArgCount      = 'Function `%s` expected `%d` arguments';
  eIndexOutOfRange       = 'Index out of range (index:%d; length:%d)';
  eNotImplemented        = 'Not implemented';
  eNotCompatible1        = 'Operation `%s` is not compatible with (`%s`)';
  eNotCompatible2        = 'Operation is not compatible with (`%s`, `%s`)';
  eNotCompatible3        = 'Operation `%s` is not compatible with (`%s`, `%s`)';
  eNotAllowedOutsideLoop = '`%s` is not allowed outside a loop';
  eUnexpected            = 'An unexpected error occurred';
  eUnexpectedOperation   = 'Unexpected operation `%s`';
  eUnexpectedKeyword     = 'Unexpected keyword `%s`';
  eUndefinedIdentifier   = 'Identifier `%s` is not defined';
  eUndefinedType         = 'Type `%s` is not defined';
  eIdentifierExists      = 'Identifier `%s` has already been declared';


function AtPos(Pos: TDocPos): string;
function DocPosStr(Pos: TDocPos): string;
function SourceLine(const Text: string; Line: Int32): string;
function SourceSnippet(const LineText: string; Line, Column: Int32): string;
function SuggestName(const Name: string; const Candidates: array of string): string;
function DidYouMean(const Name: string; const Candidates: array of string): string;
procedure RaiseSourceError(Msg: string; DocPos: TDocPos; const SourceText: string);
procedure RaiseException(Msg:string);
procedure RaiseException(Msg:string; DocPos: TDocPos);
procedure RaiseExceptionFmt(Msg:string; Args: array of const; DocPos: TDocPos);
procedure RaiseException(Typ:EExceptionType; Msg:string; DocPos: TDocPos);
procedure RaiseExceptionFmt(Typ:EExceptionType; Msg:string; Args: array of const; DocPos: TDocPos);

// The script class that stands for an error of the runtime or of a native
function NativeErrorKind(E: Exception): ENativeErrorKind;

implementation

function TDiagnostic.ToString: string;
const
  KindStr: array[EDiagnosticKind] of string = ('hint', 'warning');
begin
  Result := DocPosStr(DocPos) + ': ' + KindStr[Kind] + ': ' + Msg;
end;

constructor ExpressError.Create(Msg:string; ADocPos: TDocPos); overload;
begin
  DocPos := ADocPos;
  Detail := Msg;
  inherited Create(Msg);
end;
  
{$IF DEFINED(Delphi) AND (CompilerVersion <= 21.00)}
function ReturnAddress: Pointer;
asm
  MOV  EAX, [EBP+4]
end;
{$IFEND}

procedure _RaiseException(e:ExpressError); inline;
{$IFDEF FPC}
begin
  raise e at get_caller_addr(get_frame);
end;
{$ELSE}
begin
  raise e at ReturnAddress;
end;
{$ENDIF}

function RelativeDocument(const Doc: string): string;
var
  cwd: string;
begin
  cwd := IncludeTrailingPathDelimiter(GetCurrentDir);
  if Doc.StartsWith(cwd) then
    Result := Copy(Doc, Length(cwd) + 1, MaxInt)
  else
    Result := Doc;
end;

// `file:line:col`, the column counted from 1 as editors do (TDocPos keeps it
// from 0). Without a position only the file is given.
function DocPosStr(Pos: TDocPos): string;
begin
  Result := RelativeDocument(Pos.Document);
  if not isNoDocPos(Pos) then
    Result += ':' + IntToStr(Pos.Line) + ':' + IntToStr(Pos.Column + 1);
end;

// The prefix of every compiler error: `file:line:col: error: `, the form
// compilers such as GCC and FPC use, so editors can jump to it.
function AtPos(Pos: TDocPos): string;
begin
  if isNoDocPos(Pos) and ((Pos.Document = '') or (Pos.Document = NoDocPos.Document)) then
    Result := 'error: '
  else
    Result := DocPosStr(Pos) + ': error: ';
end;

// Line `Line` (from 1) of Text, any of CRLF, LF and CR ending it
function SourceLine(const Text: string; Line: Int32): string;
var
  i, n, start: Int32;
begin
  Result := '';
  if Line < 1 then Exit;
  n := 1;
  i := 1;
  while (n < Line) and (i <= Length(Text)) do
  begin
    if Text[i] = #13 then
    begin
      if (i < Length(Text)) and (Text[i+1] = #10) then Inc(i);
      Inc(n);
    end else if Text[i] = #10 then
      Inc(n);
    Inc(i);
  end;
  if n < Line then Exit;
  start := i;
  while (i <= Length(Text)) and not (Text[i] in [#10, #13, #0]) do Inc(i);
  Result := Copy(Text, start, i - start);
end;

// How many characters the token at LineText[Column+1] spans, for the caret
function TokenWidth(const LineText: string; Column: Int32): Int32;
const
  OpChars = ['=', '<', '>', '*', '/', '+', '-', '.', ':', '&', '|', '!'];
var
  i: Int32;
  q: Char;
begin
  i := Column + 1;
  if (i < 1) or (i > Length(LineText)) then Exit(1);
  // a negative number: `-200`
  if (LineText[i] = '-') and (i < Length(LineText)) and (LineText[i+1] in ['0'..'9']) then
    Exit(1 + TokenWidth(LineText, Column + 1));
  case LineText[i] of
    'a'..'z', 'A'..'Z', '_', '0'..'9', '$', '#':
      begin
        Inc(i);
        while (i <= Length(LineText)) and (LineText[i] in ['a'..'z', 'A'..'Z', '_', '0'..'9']) do Inc(i);
        // a float such as 1.5
        if (LineText[Column+1] in ['0'..'9']) and (i < Length(LineText)) and
           (LineText[i] = '.') and (LineText[i+1] in ['0'..'9']) then
        begin
          Inc(i);
          while (i <= Length(LineText)) and (LineText[i] in ['0'..'9', 'e', 'E']) do Inc(i);
        end;
      end;
    '''', '"':
      begin
        q := LineText[i];
        Inc(i);
        while (i <= Length(LineText)) and (LineText[i] <> q) do Inc(i);
        if i <= Length(LineText) then Inc(i);
      end;
    else
      begin
        Inc(i);
        if LineText[i-1] in OpChars then
          while (i <= Length(LineText)) and (i - (Column + 1) < 3) and (LineText[i] in OpChars) do Inc(i);
      end;
  end;
  Result := i - (Column + 1);
  if Result < 1 then Result := 1;
end;

// The source line with a caret under the token at Column (from 0):
//     2 | print cuont
//       |       ^~~~~
function SourceSnippet(const LineText: string; Line, Column: Int32): string;
var
  gutter, pad: string;
  i, w: Int32;
begin
  Result := '';
  if (Line < 1) or (Column < 0) then Exit;
  gutter := IntToStr(Line);
  Result := '  ' + gutter + ' | ' + LineText + LineEnding;
  pad := '';
  // keep tabs, so the caret lines up however wide the reader shows a tab
  for i := 1 to Column do
    if (i <= Length(LineText)) and (LineText[i] = #9) then pad += #9 else pad += ' ';
  w := TokenWidth(LineText, Column);
  Result += '  ' + StringOfChar(' ', Length(gutter)) + ' | ' + pad + '^' + StringOfChar('~', w - 1);
end;

function EditDistance(const A, B: string): Int32;
var
  d: array of array of Int32;
  i, j, c: Int32;
begin
  SetLength(d, Length(A) + 1, Length(B) + 1);
  for i := 0 to Length(A) do d[i][0] := i;
  for j := 0 to Length(B) do d[0][j] := j;
  for i := 1 to Length(A) do
    for j := 1 to Length(B) do
    begin
      if A[i] = B[j] then c := 0 else c := 1;
      d[i][j] := Min(Min(d[i-1][j] + 1, d[i][j-1] + 1), d[i-1][j-1] + c);
      // a swap of two neighbours counts as one edit
      if (i > 1) and (j > 1) and (A[i] = B[j-1]) and (A[i-1] = B[j]) then
        d[i][j] := Min(d[i][j], d[i-2][j-2] + 1);
    end;
  Result := d[Length(A)][Length(B)];
end;

// The candidate closest to Name, ignoring case, or '' when none is close enough
// to be a likely typo: one edit for short names, about a third of a longer one.
function SuggestName(const Name: string; const Candidates: array of string): string;
var
  i, d, best, limit: Int32;
  lname, cand: string;
begin
  Result := '';
  if Length(Name) <= 2 then Exit;
  lname := LowerCase(Name);
  limit := Length(Name) div 3;
  if limit < 1 then limit := 1;
  best := limit + 1;
  for i := 0 to High(Candidates) do
  begin
    cand := Candidates[i];
    // compiler-made names are not something to suggest
    if (cand = '') or (cand[1] in ['!', '_', '@', '$', '#']) or
       (Pos('$', cand) > 0) or (Pos('::', cand) > 0) or (Pos('!', cand) > 0) then Continue;
    if Abs(Length(cand) - Length(Name)) > limit then Continue;
    if LowerCase(cand) = lname then Continue;
    d := EditDistance(lname, LowerCase(cand));
    if d < best then
    begin
      best := d;
      Result := cand;
    end;
  end;
end;

// `; did you mean `count`?` or '', to append to an error message
function DidYouMean(const Name: string; const Candidates: array of string): string;
var
  s: string;
begin
  s := SuggestName(Name, Candidates);
  if s = '' then Result := ''
  else Result := '; did you mean `' + s + '`?';
end;

// An error in source text that no compiler context holds yet, such as one the
// tokenizer finds: raised as a SyntaxError with the source line under it.
procedure RaiseSourceError(Msg: string; DocPos: TDocPos; const SourceText: string);
var
  E: ExpressError;
  snip: string;
begin
  snip := SourceSnippet(SourceLine(SourceText, DocPos.Line), DocPos.Line, DocPos.Column);
  if snip <> '' then snip := LineEnding + snip;
  E := SyntaxError.Create(AtPos(DocPos) + Msg + snip, DocPos);
  E.Detail := Msg;
  raise E at get_caller_addr(get_frame);
end;

procedure RaiseException(Msg:string);
begin
  _RaiseException(ExpressError.Create(Msg, NoDocPos));
end;

procedure RaiseException(Msg:string; DocPos: TDocPos);
begin
  _RaiseException(ExpressError.Create(AtPos(DocPos) + Msg, DocPos));
end;

procedure RaiseExceptionFmt(Msg:string; Args: array of const; DocPos: TDocPos);
begin
  _RaiseException(ExpressError.Create(AtPos(DocPos) + Format(Msg, Args), DocPos));
end;

procedure RaiseException(Typ:EExceptionType; Msg:string; DocPos: TDocPos);
begin
  case typ of
    eGeneralError: _RaiseException(ExpressError.Create(AtPos(DocPos) + Msg, DocPos));
    eRuntimeError: _RaiseException(RuntimeError.Create(AtPos(DocPos) + Msg, DocPos));
    eSyntaxError:  _RaiseException(SyntaxError.Create( AtPos(DocPos) + Msg, DocPos));
    eUnknownError: _RaiseException(UnknownError.Create(AtPos(DocPos) + Msg, DocPos));
  end;
end;

procedure RaiseExceptionFmt(Typ:EExceptionType; Msg:string; Args: array of const; DocPos: TDocPos);
begin
  case typ of
    eGeneralError: _RaiseException(ExpressError.Create(AtPos(DocPos) + Format(Msg, Args), DocPos));
    eRuntimeError: _RaiseException(RuntimeError.Create(AtPos(DocPos) + Format(Msg, Args), DocPos));
    eSyntaxError:  _RaiseException(SyntaxError.Create( AtPos(DocPos) + Format(Msg, Args), DocPos));
    eUnknownError: _RaiseException(UnknownError.Create(AtPos(DocPos) + Format(Msg, Args), DocPos));
  end;
end;

function NativeErrorKind(E: Exception): ENativeErrorKind;
begin
  if E is EDivByZero then Result := nekDivByZero
  else if E is EAccessViolation then Result := nekAccessViolation
  else if E is EXprNilCall then Result := nekAccessViolation
  else if E is EInvalidCast then Result := nekInvalidCast
  else if E is EXprInvalidCast then Result := nekInvalidCast
  else if E is EIntOverflow then Result := nekIntOverflow
  else if E is EStackOverflow then Result := nekStackOverflow
  else if E is EXprStackOverflow then Result := nekStackOverflow
  else if E is EOutOfMemory then Result := nekOutOfMemory
  else if E is EConvertError then Result := nekConvert
  else if E is EAbstractError then Result := nekAbstract
  else if E is EXprAbstractCall then Result := nekAbstract
  else if E is ERangeError then Result := nekRange
  else Result := nekGeneric;
end;

end.
