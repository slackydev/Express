// visibility sections, fields written through the implicit Self, and
// non-strict private fields used elsewhere in the same file (as in Delphi)
program Visibility;

type
  TAccount = class
  private
    FBalance: Integer;
  strict private
    FPin: Integer;
  protected
    FLimit: Integer;
  public
    Owner: string;
    constructor Create(const AOwner: string);
    procedure Deposit(X: Integer);
    function CheckPin(P: Integer): Boolean;
  end;

  TSaver = class(TAccount)
  public
    function Limit: Integer;
  end;

  TPoint = record
  private
    Tag: Integer;
  public
    X, Y: Integer;
  end;

constructor TAccount.Create(const AOwner: string);
begin
  Owner := AOwner;
  FBalance := 10;
  FPin := 1234;
  FLimit := 3;
end;

procedure TAccount.Deposit(X: Integer);
begin
  FBalance := FBalance + X;
end;

function TAccount.CheckPin(P: Integer): Boolean;
begin
  Result := P = FPin;
end;

function TSaver.Limit: Integer;
begin
  Result := FLimit;
end;

var
  A: TAccount;
  S: TSaver;
  P: TPoint;
begin
  A := TAccount.Create('ann');
  A.Deposit(5);
  WriteLn(A.Owner, ' ', A.FBalance);  // private, but this file declares it
  WriteLn(A.CheckPin(1234));
  S := TSaver.Create('bob');
  WriteLn(S.Limit);
  P.X := 1;
  P.Tag := 2;
  WriteLn(P.X + P.Tag);
end.
