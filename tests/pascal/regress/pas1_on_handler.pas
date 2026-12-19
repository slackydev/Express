// PAS-1: on E: T do with a class declared in the program
type
  EMy = class(Exception);
begin
  try
    raise EMy.Create('x');
  except
    on E: EMy do WriteLn('caught ' + E.Message);
  end;
  try
    raise EMy.Create('y');
  except
    on E: Exception do WriteLn('base ' + E.Message);
  end;
end.
