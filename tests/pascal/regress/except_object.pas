// ExceptObject and AcquireExceptionObject
{$mode objfpc}
uses SysUtils;
var o: Exception; k: TObject;
procedure Log; begin if ExceptObject is Exception then writeln('log ', Exception(ExceptObject).Message) else writeln('none'); end;
begin Log;
try raise EConvertError.Create('a'); except Log; writeln(ExceptObject.ClassName); o := Exception(AcquireExceptionObject()); end;
writeln(o.Message); Log;
try raise Exception.Create('b'); except on E: Exception do begin writeln(E = ExceptObject); Log; end; end;
try try raise Exception.Create('c'); finally writeln('fin'); end; except k := ExceptObject; if (o = nil) or (ExceptObject <> o) then writeln('other'); end;
end.
