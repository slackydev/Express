unit xpr.Linker;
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
  Makes one program of the units it was compiled from.

  Each imported file is a unit (TCodeUnit) with globals, constants and strings
  of its own, numbered from its own start. Its code is in sections
  (TCodeSection): the top-level code, what runs at program exit, and one per
  function. Jumps stay inside their section.

  An address in the code names the unit as well (UnitAddr), so code can use
  another unit's globals. Constants and strings are always the unit's own.
  Linking places the units' globals one after the other, joins the tables and
  the code, and turns the addresses into offsets.

  Class IDs, and the addresses of native routines, are still those of this
  process and pass through as they are.
}
{$I header.inc}

interface

uses
  SysUtils, xpr.Types, xpr.Intermediate, xpr.CompilerContext;

// Links everything ctx has compiled into ctx.Intermediate.
procedure LinkUnits(ctx: TCompilerContext);

implementation

uses
  xpr.Dictionary, xpr.Tokenizer;

type
  TLinker = record
    ctx: TCompilerContext;
    ConstBase, FrameVarBase: array of Int32; // by unit
    StringIndex: array of array of Int32;    // by unit and string
    SectionStart: array of Int32;            // by section
    CodeSize: Int32;

    procedure JoinTables();
    procedure PlaceSections();
    function Resolve(UnitID: Int32; const Arg: TInstructionData): Int64;
    procedure CopySection(Index: Int32);
    procedure JoinCode();
  end;

procedure Fail(const Msg: string);
begin
  raise Exception.Create('Internal linker error: ' + Msg);
end;

// One table of constants, of strings (each once) and of frame layouts.
procedure TLinker.JoinTables();
var
  u, i, n: Int32;
  Index: SizeInt;
  Seen: TStringToIntDict;
  S: string;
begin
  n := Length(ctx.Units);
  SetLength(ConstBase, n);
  SetLength(FrameVarBase, n);
  SetLength(StringIndex, n);

  Seen := TStringToIntDict.Create(@HashStr);
  try
    for u := 1 to High(ctx.Units) do
    begin
      ConstBase[u] := ctx.Intermediate.Constants.Size;
      for i := 0 to ctx.Units[u].Constants.High do
        ctx.Intermediate.Constants.Add(ctx.Units[u].Constants.Data[i]);

      SetLength(StringIndex[u], Length(ctx.Units[u].StringTable));
      for i := 0 to High(ctx.Units[u].StringTable) do
      begin
        S := ctx.Units[u].StringTable[i];
        if not Seen.Get(S, Index) then
        begin
          Index := Length(ctx.Intermediate.StringTable);
          SetLength(ctx.Intermediate.StringTable, Index + 1);
          ctx.Intermediate.StringTable[Index] := S;
          Seen[S] := Index;
        end;
        StringIndex[u][i] := Index;
      end;

      FrameVarBase[u] := Length(ctx.Intermediate.FrameVars);
      SetLength(ctx.Intermediate.FrameVars, FrameVarBase[u] + Length(ctx.Units[u].FrameVars));
      for i := 0 to High(ctx.Units[u].FrameVars) do
        ctx.Intermediate.FrameVars[FrameVarBase[u] + i] := ctx.Units[u].FrameVars[i];
    end;
  finally
    Seen.Free();
  end;
end;

// The program's top-level code is first, as it starts there. Then the other
// top-level code, each part with a jump back behind it, then the functions:
// a function is known by its NEWFRAME, and what is before the first of those
// is top-level code to all that reads the IR.
procedure TLinker.PlaceSections();
var
  s, Pass: Int32;
begin
  SetLength(SectionStart, Length(ctx.Sections));
  CodeSize := 0;
  for Pass := 0 to 1 do
    for s := 0 to High(ctx.Sections) do
    begin
      if (ctx.Sections[s].Kind = skFunction) <> (Pass = 1) then Continue;
      SectionStart[s] := CodeSize;
      Inc(CodeSize, ctx.Sections[s].Code.Size);
      if (s > 0) and (Pass = 0) then Inc(CodeSize);
    end;
end;

function TLinker.Resolve(UnitID: Int32; const Arg: TInstructionData): Int64;
begin
  Result := Arg.Arg;
  case Arg.Pos of
    mpLocal, mpGlobal:
      // of unit 0: an offset in a function's frame
      if UnitOfAddr(Result) <> 0 then
      begin
        if (UnitOfAddr(Result) < 0) or (UnitOfAddr(Result) > High(ctx.Units)) then
          Fail('a global of no unit');
        Result := ctx.LinkedAddr(Result);
      end;

    mpConst:
      begin
        if UnitOfAddr(Result) <> UnitID then
          Fail('a constant of another unit');
        if Arg.BaseType in XprStringTypes then
          Result := StringIndex[UnitID][OffsetOfAddr(Result)]
        else
          Result := ConstBase[UnitID] + OffsetOfAddr(Result);
      end;
  end;
end;

procedure TLinker.CopySection(Index: Int32);
var
  i, k, At, UnitID: Int32;
  P: ^TInstruction;
begin
  UnitID := ctx.Sections[Index].UnitID;
  for i := 0 to ctx.Sections[Index].Code.High do
  begin
    At := SectionStart[Index] + i;
    ctx.Intermediate.Code.Data[At]     := ctx.Sections[Index].Code.Data[i];
    ctx.Intermediate.DocPos.Data[At]   := ctx.Sections[Index].DocPos.Data[i];
    ctx.Intermediate.Settings.Data[At] := ctx.Sections[Index].Settings.Data[i];

    P := @ctx.Intermediate.Code.Data[At];
    for k := 0 to High(P^.Args) do
      if k < P^.nArgs then
        P^.Args[k].Arg := Resolve(UnitID, P^.Args[k]);

    case P^.Code of
      icJMP, icIncTry:
        Inc(P^.Args[0].Arg, SectionStart[Index]);
      icNEWFRAME:
        if P^.Args[3].Arg > 0 then
          Inc(P^.Args[3].Arg, FrameVarBase[UnitID]);
    end;
  end;
end;

procedure TLinker.JoinCode();
var
  s, i, At, Stop, Target: Int32;
begin
  SetLength(ctx.Intermediate.Code.Data,     CodeSize);
  SetLength(ctx.Intermediate.DocPos.Data,   CodeSize);
  SetLength(ctx.Intermediate.Settings.Data, CodeSize);
  ctx.Intermediate.Code.FTop     := CodeSize - 1;
  ctx.Intermediate.DocPos.FTop   := CodeSize - 1;
  ctx.Intermediate.Settings.FTop := CodeSize - 1;

  for s := 0 to High(ctx.Sections) do
  begin
    CopySection(s);
    if ctx.Sections[s].Kind = skFunction then
    begin
      i := Length(ctx.Intermediate.FunctionTable);
      SetLength(ctx.Intermediate.FunctionTable, i + 1);
      ctx.Intermediate.FunctionTable[i].CodeLocation := SectionStart[s];
      ctx.Intermediate.FunctionTable[i].DataLocation := ctx.LinkedAddr(ctx.Sections[s].DataLocation);
      ctx.Intermediate.FunctionTable[i].ClassID      := ctx.Sections[s].ClassID;
      ctx.Intermediate.FunctionTable[i].VMTIndex     := ctx.Sections[s].VMTIndex;
    end;
  end;

  // where a section is run: a jump there, and one back behind its end
  for s := 0 to High(ctx.Sections) do
    for i := 0 to ctx.Sections[s].Code.High do
      if ctx.Sections[s].Code.Data[i].Code = icSECTION then
      begin
        At     := SectionStart[s] + i;
        Target := ctx.Sections[s].Code.Data[i].Args[0].Arg;
        // compiled only to be written to files (TCodeUnit.Linked)
        if Target < 0 then
        begin
          ctx.Intermediate.Code.Data[At] := GetInstr(icRELJMP, [Immediate(0)]);
          Continue;
        end;
        Stop   := SectionStart[Target] + ctx.Sections[Target].Code.Size;

        ctx.Intermediate.Code.Data[At]       := GetInstr(icRELJMP, [Immediate(SectionStart[Target] - At - 1)]);
        ctx.Intermediate.Code.Data[Stop]     := GetInstr(icRELJMP, [Immediate(At - Stop)]);
        ctx.Intermediate.DocPos.Data[Stop]   := ctx.Intermediate.DocPos.Data[At];
        ctx.Intermediate.Settings.Data[Stop] := ctx.Intermediate.Settings.Data[At];
      end;
end;

procedure LinkUnits(ctx: TCompilerContext);
var
  Linker: TLinker;
begin
  ctx.StoreSection();

  Linker := Default(TLinker);
  Linker.ctx := ctx;
  Linker.JoinTables();
  Linker.PlaceSections();
  Linker.JoinCode();

  SetLength(ctx.Intermediate.StackPosArr, 1);
  ctx.Intermediate.StackPosArr[0] := ctx.UnitBase[0];

  if not ctx.KeepUnits then ctx.DropUnits();
end;

end.
