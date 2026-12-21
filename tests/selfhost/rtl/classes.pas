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

  // a stream held in memory, on Express's ReadFile/WriteFile. Untyped
  // buffers are not supported: the buffer is the first char of a string
  TMemoryStream = class
    FData: string;
    FPos: Int64;
    function GetSize: Int64;
    property Size: Int64 read GetSize;
    property Position: Int64 read FPos write FPos;
    procedure LoadFromFile(const FileName: string);
    procedure SaveToFile(const FileName: string);
    procedure ReadBuffer(var Buffer: Char; Count: Int64);
    procedure WriteBuffer(var Buffer: Char; Count: Int64);
  end;

implementation

function TMemoryStream.GetSize: Int64;
begin
  Result := Length(FData);
end;

procedure TMemoryStream.LoadFromFile(const FileName: string);
begin
  FData := ReadFile(FileName);
  FPos := 0;
end;

procedure TMemoryStream.SaveToFile(const FileName: string);
begin
  if not WriteFile(FileName, FData) then
    raise Exception.Create('Cannot write ' + FileName);
end;

procedure TMemoryStream.ReadBuffer(var Buffer: Char; Count: Int64);
begin
  if FPos + Count > Length(FData) then
    raise Exception.Create('Stream read error');
  if Count > 0 then Move(FData[FPos + 1], Buffer, Count);
  FPos := FPos + Count;
end;

procedure TMemoryStream.WriteBuffer(var Buffer: Char; Count: Int64);
begin
  if FPos + Count > Length(FData) then
    SetLength(FData, FPos + Count);
  if Count > 0 then Move(Buffer, FData[FPos + 1], Count);
  FPos := FPos + Count;
end;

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
var T, Line: string; i: Int32;
begin
  Items := nil;
  T := ReadFile(FileName);
  Line := '';
  for i := 1 to Length(T) do
    if T[i] = #10 then
    begin
      if (Length(Line) > 0) and (Line[Length(Line)] = #13) then SetLength(Line, Length(Line) - 1);
      Add(Line);
      Line := '';
    end else
      Line := Line + T[i];
  if Line <> '' then Add(Line);
end;

function TStringList.Text: string;
var i: Int32;
begin
  Result := '';
  for i := 0 to High(Items) do
    Result += Items[i] + #10;
end;

end.
