// TObject and ClassName, runtime errors raised as their own class, on..do
// with else, and a bare raise
program Exceptions;

type
  TAnimal = class(TObject)
    Legs: Integer;
  end;
  TCat = class(TAnimal)
  end;
  EMine = class(Exception)
  end;

function Classify(Kind: Integer): string;
var
  Zero: Integer;
  A: TAnimal;
begin
  Zero := 0;
  A := nil;
  try
    case Kind of
      0: WriteLn(10 div Zero);
      1: WriteLn(A.Legs);
      2: raise EMine.Create('mine');
      3: raise ERangeError.Create('range');
    end;
    Result := 'none';
  except
    on E: EDivByZero do Result := E.ClassName;
    on E: EAccessViolation do Result := E.ClassName;
    on E: EMine do Result := E.ClassName + ' ' + E.Message;
  else
    Result := 'else';
  end;
end;

function Reraise: string;
begin
  try
    try
      raise EMine.Create('again');
    except
      on E: EMine do raise;
    end;
  except
    on E: Exception do Result := 'outer ' + E.ClassName + ' ' + E.Message;
  end;
end;

var
  A: TAnimal;
begin
  A := TCat.Create;
  WriteLn(A.ClassName);
  WriteLn(A is TObject);
  WriteLn(Classify(0));
  WriteLn(Classify(1));
  WriteLn(Classify(2));
  WriteLn(Classify(3));
  WriteLn(Reraise);
end.
