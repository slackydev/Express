unit xpr.Cycles;
{
  Frees objects that keep only each other alive, which counting references
  cannot.

  Only objects of a class that can form a cycle are listed here
  (TCompilerContext.FinishClasses decides). A collection counts, per listed
  object, the references that come from other listed objects. An object with
  more references than that is held from outside: a variable, a temporary, an
  object that is not listed. It stays, with all it reaches. The rest is freed.

  A reference the walk does not see (from a raw pointer) counts as one from
  outside, so not seeing one keeps an object, never frees it.

  Nothing is collected while another thread is inside the VM, whoever started
  it: a script, the host or a native callback. Threads count themselves through
  XprEnterVM and XprLeaveVM. Native code that changes reference counts without
  going through TInterpreter.RunSafe has to call them too.
}
{$I header.inc}

interface

uses SysUtils, xpr.Types;

type
  TCycleHeap = class(TObject)
    Objs:  array of Pointer; // an object's slot here is in its size word
    Count: SizeInt;
    Limit: SizeInt;          // collect when Count gets here

    constructor Create();
    procedure Add(Obj: Pointer);
    procedure Remove(Obj: Pointer);
    function Collect(): SizeInt;
  end;

var
  XprVMThreads: Int32 = 0; // threads inside the VM

procedure XprEnterVM(Counted: Boolean = False); // Counted: by who started the thread
procedure XprLeaveVM();

// Around a wait in native code: the thread is outside of the VM until it steps
// in again, so the others can collect. The references it holds are counted, so
// they keep what they refer to.
function XprStepOut(): Int32;
procedure XprStepIn(Outside: Int32);

implementation

uses xpr.Interpreter;

const
  MIN_LIMIT = 4096;

var
  Lock: TRTLCriticalSection; // over the lists, and to come in during a collection

threadvar
  Depth: Int32; // of this thread's calls into the VM

procedure XprEnterVM(Counted: Boolean = False);
var D: PInt32;
begin
  D := @Depth; // once: to find a threadvar takes a call
  if (D^ = 0) and not Counted then
  begin
    EnterCriticalSection(Lock);
    InterlockedIncrement(XprVMThreads);
    LeaveCriticalSection(Lock);
  end;
  Inc(D^);
end;

procedure XprLeaveVM();
var D: PInt32;
begin
  D := @Depth;
  Dec(D^);
  if D^ = 0 then InterlockedDecrement(XprVMThreads);
end;

function XprStepOut(): Int32;
var D: PInt32;
begin
  D := @Depth;
  Result := D^;
  D^ := 0;
  if Result > 0 then InterlockedDecrement(XprVMThreads);
end;

procedure XprStepIn(Outside: Int32);
begin
  if Outside <= 0 then Exit;
  XprEnterVM();
  Depth := Outside;
end;

function Slot(Obj: Pointer): PSizeInt; inline;
begin
  Result := PSizeInt(Obj - SizeOf(SizeInt));
end;

function RefCount(Obj: Pointer): PSizeInt; inline;
begin
  Result := PSizeInt(Obj - 2*SizeOf(SizeInt));
end;

constructor TCycleHeap.Create();
begin
  Limit := MIN_LIMIT;
end;

procedure TCycleHeap.Add(Obj: Pointer);
begin
  EnterCriticalSection(Lock);
  if Count >= Limit then Collect();
  if Count = Length(Objs) then SetLength(Objs, 2 * Count + 64);
  Objs[Count] := Obj;
  Slot(Obj)^  := Count;
  Inc(Count);
  LeaveCriticalSection(Lock);
end;

procedure TCycleHeap.Remove(Obj: Pointer);
begin
  EnterCriticalSection(Lock);
  Dec(Count);
  Objs[Slot(Obj)^] := Objs[Count];
  Slot(Objs[Count])^ := Slot(Obj)^;
  if (Limit > MIN_LIMIT) and (Count < Limit div 4) then Limit := Limit div 2;
  LeaveCriticalSection(Lock);
end;

function TCycleHeap.Collect(): SizeInt;
type
  EVisit = (viCount, viRestore, viKeep);
var
  Outside: array of SizeInt; // references not found yet, by slot
  Work: array of Pointer;
  i, Top: SizeInt;

  // Visits the listed objects that the fields at Base refer to. viCount takes
  // one reference off each, viKeep puts each on Work once. An array may have
  // several owners: viCount counts its references down too, and looks at the
  // items when none are left, so all came from here. viRestore puts them back.
  procedure Visit(Base: Pointer; const Fields: TManagedFields; First, Last: Int32; What: EVisit);
  var
    k: Int32;
    n: SizeInt;
    P: Pointer;
    Inside: Boolean;
  begin
    for k := First to Last do
    begin
      if Fields[k].BaseType = xtRecord then // a static array
      begin
        for n := 0 to Fields[k].Count - 1 do
          Visit(Base + Fields[k].Offset + n * Fields[k].ItemSize, Fields, Fields[k].ItemFirst, Fields[k].ItemLast, What);
        Continue;
      end;
      P := PPointer(Base + Fields[k].Offset)^;
      if P = nil then Continue;
      if Fields[k].BaseType = xtArray then
      begin
        if (Fields[k].ItemLast < Fields[k].ItemFirst) or (RefCount(P)^ < 0) then Continue; // < 0: a constant
        Inside := (What = viKeep) or (RefCount(P)^ = Ord(What = viCount));
        if What = viCount   then Dec(RefCount(P)^);
        if What = viRestore then Inc(RefCount(P)^);
        if Inside then
          for n := 0 to PSizeInt(P - SizeOf(SizeInt))^ do
            Visit(P + n * Fields[k].ItemSize, Fields, Fields[k].ItemFirst, Fields[k].ItemLast, What);
      end
      else if (Fields[k].BaseType = xtClass) and (What <> viRestore) then
      begin
        n := Slot(P)^; // or a size, for an object that is not listed
        if (n < 0) or (n >= Count) or (Objs[n] <> P) then Continue;
        if What = viCount then
          Dec(Outside[n])
        else if Outside[n] = 0 then
        begin
          Outside[n] := 1;
          Work[Top] := P;
          Inc(Top);
        end;
      end;
    end;
  end;

  procedure VisitObject(Obj: Pointer; What: EVisit);
  var VMT: TVirtualMethodTable;
  begin
    VMT := GActiveVMTs^.Data[PSizeInt(Obj - 3*SizeOf(SizeInt))^];
    Visit(Obj, VMT.ManagedFields, 0, VMT.ManagedCount - 1, What);
  end;

begin
  Result := 0;
  if GActiveVMTs = nil then Exit;
  EnterCriticalSection(Lock);
  if Count = 0 then
  begin
    Objs := nil;
    LeaveCriticalSection(Lock);
    Exit;
  end;
  if XprVMThreads > Ord(Depth > 0) then
  begin
    LeaveCriticalSection(Lock);
    Exit;
  end;

  SetLength(Outside, Count);
  SetLength(Work, Count);
  for i := 0 to Count - 1 do Outside[i] := RefCount(Objs[i])^;
  for i := 0 to Count - 1 do VisitObject(Objs[i], viCount);
  for i := 0 to Count - 1 do VisitObject(Objs[i], viRestore);

  Top := 0;
  for i := 0 to Count - 1 do
    if Outside[i] <> 0 then
    begin
      Work[Top] := Objs[i];
      Inc(Top);
    end;
  while Top > 0 do
  begin
    Dec(Top);
    VisitObject(Work[Top], viKeep);
  end;

  // An extra reference on each keeps them all in place while their fields go
  for i := 0 to Count - 1 do
    if Outside[i] = 0 then
    begin
      Inc(RefCount(Objs[i])^);
      Work[Result] := Objs[i];
      Inc(Result);
    end;
  for i := 0 to Result - 1 do XprFinalizeObject(Work[i]);
  for i := 0 to Result - 1 do FreeMem(Work[i] - 3*SizeOf(SizeInt));

  Limit := 2 * Count;
  if Limit < MIN_LIMIT then Limit := MIN_LIMIT;
  LeaveCriticalSection(Lock);
end;

initialization
  InitCriticalSection(Lock);

finalization
  DoneCriticalSection(Lock);

end.
