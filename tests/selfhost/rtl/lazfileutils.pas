unit LazFileUtils;
{$zerobasedstrings off}
interface

function FilenameIsAbsolute(const TheFilename: string): Boolean;
function CreateAbsoluteSearchPath(const SearchPath, BaseDirectory: string): string;

implementation

function FilenameIsAbsolute(const TheFilename: string): Boolean;
begin
  Result := (Length(TheFilename) > 0) and (TheFilename[1] = '/');
end;

function CreateAbsoluteSearchPath(const SearchPath, BaseDirectory: string): string;
begin
  if FilenameIsAbsolute(SearchPath) or (BaseDirectory = '') then
    Exit(SearchPath);
  if BaseDirectory[Length(BaseDirectory)] = '/' then
    Result := BaseDirectory + SearchPath
  else
    Result := BaseDirectory + '/' + SearchPath;
end;

end.
