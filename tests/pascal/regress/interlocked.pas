// FPC's Interlocked* under its own names, from several threads
program Interlocked;
type
  PNode = ^TNode;
  TNode = record
    Value: Integer;
    Next: PNode;
  end;
var
  Count, Taken: LongInt;
  Big: Int64;
  U: Cardinal;
  P: Pointer;
  N: TNode;
  Head: PNode;
  Ids: array[0..2] of TThreadID;
  i: Integer;

function Work(Arg: Pointer): PtrInt;
var i: Integer;
begin
  for i := 1 to 50000 do
  begin
    InterlockedIncrement(Count);
    InterlockedExchangeAdd64(Big, 3);
    InterlockedDecrement(U);
  end;
  if InterlockedCompareExchange(Taken, 1, 0) = 0 then
    WriteLn('one thread was first');
  Result := 0;
end;

begin
  for i := 0 to 2 do Ids[i] := BeginThread(@Work, nil);
  for i := 0 to 2 do WaitForThreadTerminate(Ids[i], 0);
  WriteLn(Count, ' ', Big, ' ', LongInt(U));
  WriteLn(InterlockedExchange(Count, 7), ' ', InterlockedDecrement(Count), ' ', Count);
  WriteLn(InterlockedCompareExchange64(Big, 1, 450000), ' ', Big);
  P := nil;
  WriteLn(InterlockedCompareExchange(P, @N, nil) = nil, ' ', P = @N);
  N.Value := 5;
  Head := nil;
  WriteLn(InterlockedExchange(Pointer(Head), @N) = nil, ' ', Head^.Value);
end.
