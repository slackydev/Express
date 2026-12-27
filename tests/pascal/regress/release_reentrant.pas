// An object that takes itself out of its parent while the parent lets it go
program own;
{$mode objfpc}
type
  TBase = class
    FParent: TBase; Name: string;
    constructor Create(N: string);
    destructor Destroy; override;
    procedure SetParent(P: TBase);
    procedure DeleteChild(C: TBase); virtual;
  end;
  TInv = class(TBase)
    FExpr, FReal: TBase;
    procedure DeleteChild(C: TBase); override;
    procedure SetReal(N: TBase);
    destructor Destroy; override;
  end;
constructor TBase.Create(N: string); begin Name := N; end;
destructor TBase.Destroy; begin WriteLn('destroy ', Name); SetParent(nil); inherited; end;
procedure TBase.SetParent(P: TBase);
begin
  if (FParent <> nil) and (FParent <> P) then FParent.DeleteChild(Self);
  FParent := P;
end;
procedure TBase.DeleteChild(C: TBase); begin end;
procedure TInv.DeleteChild(C: TBase);
begin
  WriteLn('delete ', C.Name, ' ', Ord(FExpr = C), Ord(FReal = C));
  if FExpr = C then FExpr := nil;
  if FReal = C then FReal := nil;
end;
procedure TInv.SetReal(N: TBase);
begin
  if (FReal <> nil) and (FReal <> N) and (FReal <> FExpr) then begin FExpr.SetParent(Self); FReal.Free(); end;
  FReal := N;
  if N <> nil then N.SetParent(Self);
end;
destructor TInv.Destroy;
begin
  if (FExpr <> nil) and (FExpr.FParent = Self) then FExpr.Free();
  if (FReal <> nil) and (FReal.FParent = Self) then FReal.Free();
  inherited;
end;
var I: TInv; E: TBase;
begin
  I := TInv.Create('inv');
  E := TBase.Create('expr'); I.FExpr := E; E.SetParent(I); E := nil;
  I.SetReal(TBase.Create('real1'));
  I.SetReal(TBase.Create('real2'));
  WriteLn('free');
  I.Free;
  WriteLn('end');
end.
