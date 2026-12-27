// Classes: items leave their collection
{$mode objfpc}{$H+}
uses Classes;
type TI = class(TCollectionItem) destructor Destroy; override; end;
destructor TI.Destroy; begin Write('i'); inherited; end;
var c: TCollection;
begin
  c := TCollection.Create(TI); c.Insert(0); WriteLn('a'); c.Free; WriteLn; 
  c := TCollection.Create(TI); c.Add; c.Add; c.Exchange(0, 1); WriteLn('b'); c.Free; WriteLn; 
  c := TCollection.Create(TI); c.Add; c.Add; c.Move(1, 0); WriteLn('c'); c.Free; WriteLn; 
  c := TCollection.Create(TI); c.Add; c.Insert(0); WriteLn('d'); c.Free; WriteLn; 
  c := TCollection.Create(TI); c.Add; c.Insert(0); c.Insert(0); WriteLn('e'); c.Free; WriteLn; 
  WriteLn('end');
end.
