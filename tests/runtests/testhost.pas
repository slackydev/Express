unit testhost;
// A host that uses the VM without a run, before it, and after it.

{$i header.inc}

interface

// How many checks failed
function RunHostTests(): Int32;

implementation

uses
  SysUtils, xpr.Types, xpr.Tokenizer, xpr.Express;

const
  SOURCE =
    '{$hints off}' + LineEnding +
    'var n: Int' + LineEnding +
    'type TOther = class' + LineEnding +
    '  func Add()' + LineEnding +
    '    n := 99' + LineEnding +
    'func Add()' + LineEnding +
    '  n += 1' + LineEnding +
    'func Bad()' + LineEnding +
    '  var zero := n - n' + LineEnding +
    '  print 1 div zero' + LineEnding +
    'while n < 9 do n += 1';

type
  TErrors = class
    Count: Int32;
    procedure Add(const Msg: string; const Pos: TDocPos; const Trace: string);
  end;

procedure TErrors.Add(const Msg: string; const Pos: TDocPos; const Trace: string);
begin
  Inc(Count);
end;

function RunHostTests(): Int32;
var
  Script: TExpress;
  Errors: TErrors;
  Failed: Int32;

  procedure Check(OK: Boolean; const Name: string);
  begin
    if OK then
      WriteLn('ok   ', Name)
    else
    begin
      WriteLn('FAIL ', Name);
      Inc(Failed);
    end;
  end;

  function N(): Int64;
  begin
    Result := Script.GetVar('n');
  end;

begin
  Failed := 0;
  Errors := TErrors.Create();
  Script := TExpress.Create();
  try
    Script.Context.LibrarySearchPaths.Add('../../');
    Script.OnRuntimeError := @Errors.Add;
    Script.Compile(SOURCE, 'host');

    Script.SetupVM();
    Check(N() = 0, 'SetupVM runs nothing');
    Script.Run();
    Check(N() = 9, 'Run after SetupVM');
    Script.SetupVM();
    Check(Script.Call('Add', []) and (N() = 1), 'Call after SetupVM: the function, not a method of its name');
    Check((not Script.Call('Bad', [])) and (Errors.Count = 1), 'an error there');
    Check(Script.Call('Add', []) and (N() = 2), 'Call after the error');
    Script.SetupVM();
    Script.SetupVM();
    Script.Run();
    Check(Script.Call('Add', []) and (N() = 10), 'Call after Run');
    Script.SetupVM(); // and freed as it is
  except
    on E: Exception do Check(False, E.Message);
  end;
  Script.Free();
  Errors.Free();
  Result := Failed;
end;

end.
