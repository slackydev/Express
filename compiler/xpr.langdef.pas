unit xpr.Langdef;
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
  SysUtils, xpr.Dictionary, xpr.Types, xpr.Tokenizer, xpr.Intermediate, xpr.Bytecode;

type
  TOperatorPrecedence = record
    Prec, Assoc: Int8;
  end;
  TOperatorPrecedenceMap = specialize TDictionary<ETokenKind, TOperatorPrecedence>;

  TOperatorDef = record
    OP: ETokenKind;
    Prec, Assoc: Int8;
  end;

const
  BinPrecedence: array [0..41] of TOperatorDef = (
    // Level 0: Assignments
    (OP:tkASGN;       Prec:0;   Assoc:-1),
    (OP:tkPLUS_ASGN;  Prec:0;   Assoc:-1),
    (OP:tkMINUS_ASGN; Prec:0;   Assoc:-1),
    (OP:tkMUL_ASGN;   Prec:0;   Assoc:-1),
    (OP:tkDIV_ASGN;   Prec:0;   Assoc:-1),
    (OP:tkBND_ASGN;   Prec:0;   Assoc:-1),
    (OP:tkBOR_ASGN;   Prec:0;   Assoc:-1),
    (OP:tkXOR_ASGN;   Prec:0;   Assoc:-1),
    (OP:tkMOD_ASGN;   Prec:0;   Assoc:-1),
    (OP:tkSHL_ASGN;   Prec:0;   Assoc:-1),
    (OP:tkSHR_ASGN;   Prec:0;   Assoc:-1),
    
    // Level 1: Ternary If Expression
    (OP:tkKW_IF;Prec:1;   Assoc:-1),

     // Level 2 & 3: Logical Operators
    (OP:tkOR;   Prec:2;   Assoc: 1),
    (OP:tkAND;  Prec:3;   Assoc: 1),

    // level 4: Dynamic cast
    (OP:tkKW_AS;Prec:4;   Assoc: 1),

    // Level 5: Equality Operators
    (OP:tkEQ;         Prec:5;   Assoc:1),
    (OP:tkNE;         Prec:5;   Assoc:1),
    (OP:tkKW_IS;      Prec:5;   Assoc:1),
    (OP:tkKW_ISNOT;   Prec:5;   Assoc:1),
    (OP:tkIN;         Prec:5;   Assoc:1),
    (OP:tkKW_IN;      Prec:5;   Assoc:1),
    (OP:tkKW_NOTIN;      Prec:5;   Assoc:1),
    
    // Level 6: Relational Operators
    (OP:tkLT;         Prec:6;   Assoc:1),
    (OP:tkGT;         Prec:6;   Assoc:1),
    (OP:tkLTE;        Prec:6;   Assoc:1),
    (OP:tkGTE;        Prec:6;   Assoc:1),

    // Level 7: Bitwise Operators
    (OP:tkBOR;        Prec:7;   Assoc:1),
    (OP:tkBND;        Prec:7;   Assoc:1),
    (OP:tkXOR;        Prec:7;   Assoc:1),

    // Level 8: Additive Operators
    (OP:tkPLUS;       Prec:8;   Assoc:1),
    (OP:tkMINUS;      Prec:8;   Assoc:1),

    // Level 9: Multiplicative and Shift Operators
    (OP:tkMUL;        Prec:9;   Assoc:1),
    (OP:tkDIV;        Prec:9;   Assoc:1),
    (OP:tkMOD;        Prec:9;   Assoc:1),
    (OP:tkSHL;        Prec:9;   Assoc:1),
    (OP:tkSHR;        Prec:9;   Assoc:1),
    (OP:tkSAR;        Prec:9;   Assoc:1),

    // Level 10: Hidden, unary operators own this space.

    // Level 11: Exponentiation
    (OP:tkPOW;        Prec:11;  Assoc:0),
    
    // Level 12: Other high precedence
    
    
    // Level 13: Member Access and Function Call (highest precedence)
    (OP:tkDOT;         Prec:13;  Assoc:1),
    (OP:tkINDEX;       Prec:13;  Assoc:1),
    (OP:tkLPARENTHESES;Prec:13;  Assoc:-1),
    (OP:tkDEREF;       Prec:13;  Assoc:1)
  );
  
  // `or` to `**`: not assignments, `if`, and what is written after a value
  FIRST_BINARY = 2;
  LAST_BINARY  = 11;

  UnaryPrecedence: array [0..4] of TOperatorDef = (
  //(OP:tkInc;   Prec:0;  Assoc:0),
  //(OP:tkDec;   Prec:0;  Assoc:0),
    (OP:tkPLUS;  Prec:10;  Assoc:0),
    (OP:tkMINUS; Prec:10;  Assoc:0),

    (OP:tkINV;   Prec:10;  Assoc:0),
    (OP:tkNOT;   Prec:10;  Assoc:0),
    (OP:tkAT;    Prec:10;  Assoc:0)
  );

var
  PrecedenceMap: TOperatorPrecedenceMap;
  UnaryPrecedenceMap: TOperatorPrecedenceMap;

function OP2IC(OP: EOperator): EIntermediate;
function GetEvalRes(OP: EOperator; Left, Right: EExpressBaseType): EExpressBaseType; inline;
function AlignOffset(Offset, Alignment: SizeInt): SizeInt; inline;

var
  op2instruct: array [EOperator, EExpressBaseType, EExpressBaseType] of EByteCode;

implementation

uses
  Math, xpr.CompilerContext;

function AlignOffset(Offset, Alignment: SizeInt): SizeInt;
begin
  if Alignment <= 1 then Exit(Offset);
  Result := (Offset + (Alignment - 1)) and not (Alignment - 1);
end;

function OP2IC(OP: EOperator): EIntermediate;
begin
  case OP of
    op_AS:    Result := icDYNCAST;
    op_Addr:  Result := icADDR;
    op_IS:    Result := icIS;
    op_AND:   Result := icJZ;    // logical AND compiled to “jump if zero”
    op_OR:    Result := icJNZ;   // logical OR compiled to “jump if not zero”
    op_Deref: Result := icDREF;
    op_Asgn:  Result := icMOV;
    op_ADD:   Result := icADD;
    op_BND:   Result := icBND;
    op_BOR:   Result := icBOR;
    op_DIV:   Result := icDIV;
    op_EQ:    Result := icEQ;
    op_GT:    Result := icGT;
    op_GTE:   Result := icGTE;
    op_IN:    Result := icNOOP;
    op_IF:    Result := icNOOP;
    op_INV:   Result := icINV;
    op_LT:    Result := icLT;
    op_LTE:   Result := icLTE;
    op_MUL:   Result := icMUL;
    op_MOD:   Result := icMOD;
    op_NEQ:   Result := icNEQ;
    op_NOT:   Result := icNOT;
    op_POW:   Result := icPOW;
    op_SAR:   Result := icSAR;
    op_SHL:   Result := icSHL;
    op_SHR:   Result := icSHR;
    op_SUB:   Result := icSUB;
    op_XOR:   Result := icXOR;
    op_USUB:  Result := icUSUB;
  else
    Result := icNOOP;
  end;
end;

function GetEvalRes(OP: EOperator; Left, Right: EExpressBaseType): EExpressBaseType;
const
  // CommonArithmeticCast treats these as plain integers (their address).
  // Mixing them with another type in a built-in operator is never valid;
  // only raw Pointer arithmetic and comparisons against nil are.
  OPAQUE = [xtAnsiString, xtUnicodeString, xtRecord, xtArray, xtMethod, xtExternalMethod, xtClass];
begin
  if (Left <> Right) and (Right <> xtUnknown) and ((Left in OPAQUE) or (Right in OPAQUE)) then
  begin
    if not ((OP in ComparisonOps) and ((Left = xtPointer) or (Right = xtPointer))) then
      Exit(xtUnknown);
  end;

  if (OP in ArithOps) then
    Result := CommonArithmeticCast(Left, Right)
  else if (OP in [op_AND, op_OR]) then
  begin
    if (Left in XprBoolTypes) and (Right in XprBoolTypes) then
      Result := xtBool
    else
      Result := xtUnknown;
  end
  else if (OP in ComparisonOps) then
  begin
    if CommonArithmeticCast(Left, Right) <> xtUnknown then
      Result := xtBool
    else
      Result := xtUnknown;
  end
  else if (OP = op_USUB) and (Left in XprIntTypes) then
    Result := xtInt
  else if (OP = op_USUB) and (Left in XprFloatTypes) then
    Result := xtFloat
  else if (OP = op_USUB) then
    Result := xtUnknown
  else if (OP = op_DEREF) then
    Result := Left
  else
    Result := xtUnknown;
end;

function HashEToken(constref x:ETokenKind): UInt32;
begin
  Result := Ord(x);
end;


procedure InitUnit();
var
  i: Int32;
  myOperator: TOperatorPrecedence;
begin
  (* load Operators: Assoc, and Precedence *)
  PrecedenceMap := TOperatorPrecedenceMap.Create(@HashEToken);
  for i:=0 to High(BinPrecedence) do
  begin
    myOperator.Assoc := BinPrecedence[i].Assoc;
    myOperator.Prec  := BinPrecedence[i].Prec;
    PrecedenceMap.Add(BinPrecedence[i].OP, myOperator);
  end;
  
  UnaryPrecedenceMap := TOperatorPrecedenceMap.Create(@HashEToken);
  for i:=0 to High(UnaryPrecedence) do
  begin
    myOperator.Assoc := UnaryPrecedence[i].Assoc;
    myOperator.Prec  := UnaryPrecedence[i].Prec;
    UnaryPrecedenceMap.Add(UnaryPrecedence[i].OP, myOperator);
  end;

  (* load some arrays *)
  {$I op2instr.inc}
end;

initialization
  InitUnit();

finalization
  UnaryPrecedenceMap.Free();
  PrecedenceMap.Free();

end.
