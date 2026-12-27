// objects in one place of a variant record, seen from their destructor
program rd;{$mode objfpc}{$modeswitch advancedrecords} uses SysUtils;
type
  TB=class; TS=class; TG = class; TT=class; 
  TMP = (mpN, mpV, mpM, mpS);
  TVP = record isP: Boolean; Offs: Integer; case MemPos: TMP of mpV: (StackVar: TS); mpM: (GlobalVar: TG); mpS: (X: Boolean) end;
  TRV = record VT: TT; VarPos: TVP; class function New(A: TB): TRV; static; end;
  TB = class T: TT; destructor Destroy; override; end;
  TT = class procedure Fin(A: TRV; var O: Integer; Z: Boolean=True); overload; virtual; procedure Fin(A: TB; Z: Boolean=False); overload; virtual; end;
  TS = class(TB) end;
  TG = class(TB) N: Integer; P: Pointer; constructor Create(AT: TT; I: Integer); virtual; destructor Destroy; override; end;
  TN = class D: TObject; R: TG; function Ev: TG; procedure Go; constructor Create; end;
const Null: TRV = (VT: nil; VarPos: (isP: False; Offs: 0; MemPos: mpN; GlobalVar: nil));
var c: Integer;
class function TRV.New(A: TB): TRV; begin Result := Null; if A <> nil then begin Result.VT := A.T;
  if A is TS then begin Result.VarPos.MemPos := mpV; Result.VarPos.StackVar := A as TS end
  else if A is TG then begin Result.VarPos.MemPos := mpM; Result.VarPos.GlobalVar := A as TG end; end; end;
procedure TT.Fin(A: TRV; var O: Integer; Z: Boolean=True);
var e, t: TRV; begin Assert(A.VT = Self); if (A.VarPos.MemPos = Null.VarPos.MemPos) or (c > -1) then Exit; e := Null; t := e end;
procedure TT.Fin(A: TB; Z: Boolean=False); var o: Integer; begin o := -1; Fin(TRV.New(A), o, Z) end;
destructor TB.Destroy; begin inherited; end;
constructor TG.Create(AT: TT; I: Integer); begin T := AT; N := I; P := AllocMem(8) end;
destructor TG.Destroy; begin Inc(c); if c > 9 then Halt; WriteLn('D', N); if P <> nil then begin T.Fin(Self, False); FreeMem(P) end; inherited; end;
constructor TN.Create; begin end;
function TN.Ev: TG;
var tmp: TG; i: Integer; t: TT;
begin
  t := TT.Create; Result := TG.Create(t, 0);
  for i := 1 to 2 do begin tmp := Result; Result := TG.Create(t, i); tmp.Free; end;
  R := Result;
end;
procedure TN.Go; var g: TG; begin g := Ev(); g := nil; Write('.'); FreeAndNil(R); WriteLn(R = nil) end;
begin with TN.Create do Go; WriteLn(c) end.
