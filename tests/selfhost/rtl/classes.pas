unit Classes;
{$zerobasedstrings off}
// Stand-in for FPC's Classes: what Express's own source uses.
interface

type
  TStringList = class
    Items: array of string;
    function Count: Int32;
    procedure Add(const S: string);
    procedure LoadFromFile(const FileName: string);
    function Text: string;
  end;

implementation

function TStringList.Count: Int32;
begin
  Result := Length(Items);
end;

procedure TStringList.Add(const S: string);
begin
  SetLength(Items, Length(Items) + 1);
  Items[High(Items)] := S;
end;

procedure TStringList.LoadFromFile(const FileName: string);
begin
  // reading files is the host's business: left out here
end;

function TStringList.Text: string;
var i: Int32;
begin
  Result := '';
  for i := 0 to High(Items) do
    Result += Items[i] + #10;
end;

end.
