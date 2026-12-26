// Classes: threads, Synchronize, WaitFor
program c4;
{$mode objfpc}{$H+}
uses {$ifdef unix}cthreads,{$endif} SysUtils, Classes;
type
  TWork = class(TThread)
    N, Sum: Integer;
    procedure Tell; 
    procedure Execute; override;
  end;
  TH = class procedure Done(Sender: TObject); end;
var InMain: Integer;
procedure TWork.Tell; begin Inc(InMain); end;
procedure TWork.Execute;
var i: Integer;
begin
  for i := 1 to N do begin if Terminated then Exit; Sum := Sum + i; end;
  Synchronize(@Tell);
  ReturnValue := 42;
end;
procedure TH.Done(Sender: TObject); begin WriteLn('done ', TWork(Sender).Sum); end;
type TEndless = class(TThread) procedure Execute; override; end;
procedure TEndless.Execute; begin while not Terminated do Sleep(1); end;
type TBad = class(TThread) procedure Execute; override; end;
procedure TBad.Execute; begin raise Exception.Create('oops'); end;
var W: array[0..3] of TWork; i: Integer; E: TEndless; h: TH; B: TBad;
begin
  h := TH.Create;
  for i := 0 to 3 do begin W[i] := TWork.Create(True); W[i].N := (i + 1) * 100; end;
  W[0].OnTerminate := @h.Done;
  for i := 0 to 3 do W[i].Start;
  for i := 0 to 3 do begin WriteLn(W[i].WaitFor, ' ', W[i].Sum); end;
  WriteLn(InMain, ' ', W[0].Finished);
  for i := 0 to 3 do W[i].Free;
  E := TEndless.Create(False); Sleep(5); E.Terminate; E.WaitFor; WriteLn(E.Terminated); E.Free;
  E := TEndless.Create(False); E.Free; WriteLn('freed');
  B := TBad.Create(False); B.WaitFor; WriteLn(Exception(B.FatalException).Message); B.Free;
end.
