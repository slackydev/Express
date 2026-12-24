{ ============================================================================ }
{                              ATOMIC OPERATIONS                               }
{ ============================================================================ }
// File: xpr.inc.import.atomic.inc
//
// What scripts get as Interlocked* and Atomic*. All of them order the memory
// around them, as the strongest setting of other languages does.
//
// Two things are done under one lock that all of them share:
// * 64-bit values on a 32-bit CPU, where FPC has no 64-bit Interlocked*
// * values at an address that is no multiple of their size, on other CPUs than
//   x86, which fault on it. The fields of a class lie side by side, so they can be
// An address always takes the same way, so these are atomic to each other, but
// not to a plain read or write.

{$IF (defined(CPUX86_64) or defined(CPUI386)) and not defined(xpr_LockAtomics)}
  {$DEFINE xpr_AtomicX86}
{$ENDIF}
{$IF defined(CPU64) and not defined(xpr_LockAtomics)}
  {$DEFINE xpr_NativeAtomic64}
{$ENDIF}

var
  // never done away with: a thread may still run when the program ends
  AtomicLock: TRTLCriticalSection;

// FPC's Interlocked* order nothing on ARM. On x86 they do, and plain loads need no help.
procedure AtomicFence(); inline;
begin
  {$IF not (defined(xpr_AtomicX86) or defined(EXPRESS))}
  ReadWriteBarrier();
  {$ENDIF}
end;

function AtomicMisaligned(P: Pointer; Size: SizeInt): Boolean; inline;
begin
  Result := (PtrUInt(P) and PtrUInt(Size - 1)) <> 0;
end;

function AtomicNeedsLock(P: Pointer; Size: SizeInt): Boolean; inline;
begin
  {$IFDEF xpr_AtomicX86}
  Result := False;
  {$ELSE}
  Result := AtomicMisaligned(P, Size);
  {$ENDIF}
end;

// What is at P becomes NewValue if it is Old. The result is what was there
function AtomicCAS32(P: PInt32; NewValue, Old: Int32): Int32;
begin
  if not AtomicNeedsLock(P, 4) then
  begin
    AtomicFence();
    Result := InterlockedCompareExchange(P^, NewValue, Old);
    AtomicFence();
    Exit;
  end;
  EnterCriticalSection(AtomicLock);
  Result := P^;
  if Result = Old then P^ := NewValue;
  LeaveCriticalSection(AtomicLock);
end;

function AtomicCAS64(P: PInt64; NewValue, Old: Int64): Int64;
begin
  {$IFDEF xpr_NativeAtomic64}
  if not AtomicNeedsLock(P, 8) then
  begin
    AtomicFence();
    Result := InterlockedCompareExchange64(P^, NewValue, Old);
    AtomicFence();
    Exit;
  end;
  {$ENDIF}
  EnterCriticalSection(AtomicLock);
  Result := P^;
  if Result = Old then P^ := NewValue;
  LeaveCriticalSection(AtomicLock);
end;

// FPC has none for 1 or 2 bytes: done on the 4 bytes that they are in
function AtomicCASSmall(P: PByte; Size: SizeInt; NewValue, Old: UInt32): UInt32;
var
  Whole: PInt32;
  First, Shift: Int32;
  Current, Mask, Changed: UInt32;
begin
  if AtomicNeedsLock(P, Size) then
  begin
    EnterCriticalSection(AtomicLock);
    Result := PUInt16(P)^;
    if Result = Old then PUInt16(P)^ := UInt16(NewValue);
    LeaveCriticalSection(AtomicLock);
    Exit;
  end;

  First := Int32(PtrUInt(P) and 3);
  if First + Size > 4 then First := 1; // across two words: x86 takes any address
  Whole := PInt32(PtrUInt(P) - PtrUInt(First));
  Shift := First * 8;
  {$IFDEF ENDIAN_BIG}
  Shift := 32 - Int32(Size) * 8 - Shift;
  {$ENDIF}
  Mask := $FF;
  if Size = 2 then Mask := $FFFF;
  repeat
    Current := UInt32(AtomicCAS32(Whole, 0, 0)); // a load
    Result  := (Current shr Shift) and Mask;
    if Result <> Old then Exit;
    Changed := (Current and not (Mask shl Shift)) or (NewValue shl Shift);
  until UInt32(AtomicCAS32(Whole, Int32(Changed), Int32(Current))) = Current;
end;

// The value at P, of 1 or 2 bytes
function SmallValue(P: Pointer; Size: SizeInt): UInt32;
begin
  if Size = 1 then Result := PByte(P)^ else Result := PUInt16(P)^;
end;

// These give what was there before
function AtomicExchange32(P: PInt32; Value: Int32): Int32;
begin
  if not AtomicNeedsLock(P, 4) then
  begin
    AtomicFence();
    Result := InterlockedExchange(P^, Value);
    AtomicFence();
    Exit;
  end;
  EnterCriticalSection(AtomicLock);
  Result := P^;
  P^ := Value;
  LeaveCriticalSection(AtomicLock);
end;

function AtomicExchange64(P: PInt64; Value: Int64): Int64;
begin
  {$IFDEF xpr_NativeAtomic64}
  if not AtomicNeedsLock(P, 8) then
  begin
    AtomicFence();
    Result := InterlockedExchange64(P^, Value);
    AtomicFence();
    Exit;
  end;
  {$ENDIF}
  EnterCriticalSection(AtomicLock);
  Result := P^;
  P^ := Value;
  LeaveCriticalSection(AtomicLock);
end;

function AtomicExchangeAdd32(P: PInt32; Value: Int32): Int32;
begin
  if not AtomicNeedsLock(P, 4) then
  begin
    AtomicFence();
    Result := InterlockedExchangeAdd(P^, Value);
    AtomicFence();
    Exit;
  end;
  EnterCriticalSection(AtomicLock);
  Result := P^;
  P^ := Result + Value;
  LeaveCriticalSection(AtomicLock);
end;

function AtomicExchangeAdd64(P: PInt64; Value: Int64): Int64;
begin
  {$IFDEF xpr_NativeAtomic64}
  if not AtomicNeedsLock(P, 8) then
  begin
    AtomicFence();
    Result := InterlockedExchangeAdd64(P^, Value);
    AtomicFence();
    Exit;
  end;
  {$ENDIF}
  EnterCriticalSection(AtomicLock);
  Result := P^;
  P^ := Result + Value;
  LeaveCriticalSection(AtomicLock);
end;

// -----------------------------------
// FPC's Interlocked*, one set for each size. The value is a script's `ref`
// -----------------------------------
procedure _InterlockedIncrement32(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := AtomicExchangeAdd32(PInt32(Params^[0]), 1) + 1;
end;

procedure _InterlockedDecrement32(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := AtomicExchangeAdd32(PInt32(Params^[0]), -1) - 1;
end;

procedure _InterlockedExchange32(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := AtomicExchange32(PInt32(Params^[0]), PInt32(Params^[1])^);
end;

procedure _InterlockedExchangeAdd32(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := AtomicExchangeAdd32(PInt32(Params^[0]), PInt32(Params^[1])^);
end;

procedure _InterlockedCompareExchange32(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := AtomicCAS32(PInt32(Params^[0]), PInt32(Params^[1])^, PInt32(Params^[2])^);
end;

procedure _InterlockedIncrement64(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt64(Result)^ := AtomicExchangeAdd64(PInt64(Params^[0]), 1) + 1;
end;

procedure _InterlockedDecrement64(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt64(Result)^ := AtomicExchangeAdd64(PInt64(Params^[0]), -1) - 1;
end;

procedure _InterlockedExchange64(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt64(Result)^ := AtomicExchange64(PInt64(Params^[0]), PInt64(Params^[1])^);
end;

procedure _InterlockedExchangeAdd64(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt64(Result)^ := AtomicExchangeAdd64(PInt64(Params^[0]), PInt64(Params^[1])^);
end;

procedure _InterlockedCompareExchange64(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt64(Result)^ := AtomicCAS64(PInt64(Params^[0]), PInt64(Params^[1])^, PInt64(Params^[2])^);
end;

// -----------------------------------
// Atomic*. AtomicAdd gives the new value
// -----------------------------------
procedure _AtomicAdd32(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := AtomicExchangeAdd32(PInt32(Params^[0]), PInt32(Params^[1])^) + PInt32(Params^[1])^;
end;

procedure _AtomicAdd64(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt64(Result)^ := AtomicExchangeAdd64(PInt64(Params^[0]), PInt64(Params^[1])^) + PInt64(Params^[1])^;
end;

// For any type of 1, 2, 4 or 8 bytes, by address: the generic routines in
// system/atomics.xpr take the addresses, and see to it that the type is a plain one.
// (p, res: Pointer; size: Int)
procedure _AtomicLoad(const Params: PParamArray); cdecl;
var
  p, res: Pointer;
  Size: SizeInt;
begin
  p    := PPointer(Params^[0])^;
  res  := PPointer(Params^[1])^;
  Size := PSizeInt(Params^[2])^;
  if AtomicMisaligned(p, Size) {$IFNDEF xpr_NativeAtomic64}or (Size = 8){$ENDIF} then
  begin
    // x86 may read such a value in two steps. A CAS that puts back what it finds does not
    case Size of
      2: PUInt16(res)^ := UInt16(AtomicCASSmall(p, 2, 0, 0));
      4: PInt32(res)^  := AtomicCAS32(PInt32(p), 0, 0);
      8: PInt64(res)^  := AtomicCAS64(PInt64(p), 0, 0);
    end;
    Exit;
  end;
  AtomicFence();
  case Size of
    1: PByte(res)^   := PByte(p)^;
    2: PUInt16(res)^ := PUInt16(p)^;
    4: PInt32(res)^  := PInt32(p)^;
    8: PInt64(res)^  := PInt64(p)^;
  end;
  AtomicFence();
end;

// (p, value, res: Pointer; size: Int): res is what was there
procedure _AtomicExchange(const Params: PParamArray); cdecl;
var
  p, value, res: Pointer;
  Size: SizeInt;
  Old, Seen: UInt32;
begin
  p     := PPointer(Params^[0])^;
  value := PPointer(Params^[1])^;
  res   := PPointer(Params^[2])^;
  Size  := PSizeInt(Params^[3])^;
  case Size of
    1, 2:
      begin
        Seen := SmallValue(p, Size);
        repeat
          Old  := Seen;
          Seen := AtomicCASSmall(p, Size, SmallValue(value, Size), Old);
        until Seen = Old;
        if Size = 1 then PByte(res)^ := Byte(Old) else PUInt16(res)^ := UInt16(Old);
      end;
    4: PInt32(res)^ := AtomicExchange32(PInt32(p), PInt32(value)^);
    8: PInt64(res)^ := AtomicExchange64(PInt64(p), PInt64(value)^);
  end;
end;

// (p, expected, value: Pointer; size: Int): Bool
procedure _AtomicCAS(const Params: PParamArray; const Result: Pointer); cdecl;
var
  p, expected, value: Pointer;
  Size: SizeInt;
  Done: Boolean;
begin
  p        := PPointer(Params^[0])^;
  expected := PPointer(Params^[1])^;
  value    := PPointer(Params^[2])^;
  Size     := PSizeInt(Params^[3])^;
  Done     := False;
  case Size of
    1, 2:
       Done := AtomicCASSmall(p, Size, SmallValue(value, Size), SmallValue(expected, Size)) = SmallValue(expected, Size);
    4: Done := AtomicCAS32(PInt32(p), PInt32(value)^, PInt32(expected)^) = PInt32(expected)^;
    8: Done := AtomicCAS64(PInt64(p), PInt64(value)^, PInt64(expected)^) = PInt64(expected)^;
  end;
  PBoolean(Result)^ := Done;
end;

procedure ImportAtomics(ctx: TCompilerContext);
var
  Decls: string;
  Bindings: array of TNativeBinding;

  // FPC's five for a type
  procedure AddInterlocked(const Suffix, T: string; IncFunc, DecFunc, ExchangeFunc, AddFunc, CompareFunc: Pointer);

    procedure Add(const Name, Args: string; ArgCount: Int32; Func: Pointer);
    var
      Types: XTypeArray;
      i: Int32;
    begin
      Decls := Decls + 'func ' + Name + Suffix + '(ref target: ' + T + Args + '): ' + T + LineEnding;
      SetLength(Types, ArgCount);
      for i := 0 to High(Types) do Types[i] := ctx.GetType(T);
      SetLength(Bindings, Length(Bindings) + 1);
      Bindings[High(Bindings)] := BindOverload(Name + Suffix, Func, Types);
    end;

  begin
    Add('InterlockedIncrement',       '', 1, IncFunc);
    Add('InterlockedDecrement',       '', 1, DecFunc);
    Add('InterlockedExchange',        '; source: ' + T, 2, ExchangeFunc);
    Add('InterlockedExchangeAdd',     '; source: ' + T, 2, AddFunc);
    Add('InterlockedCompareExchange', '; newValue, comperand: ' + T, 3, CompareFunc);
  end;

  procedure AddInterlocked32(const T: string);
  begin
    AddInterlocked('', T, @_InterlockedIncrement32, @_InterlockedDecrement32, @_InterlockedExchange32,
      @_InterlockedExchangeAdd32, @_InterlockedCompareExchange32);
  end;

  procedure AddInterlocked64(const Suffix, T: string);
  begin
    AddInterlocked(Suffix, T, @_InterlockedIncrement64, @_InterlockedDecrement64, @_InterlockedExchange64,
      @_InterlockedExchangeAdd64, @_InterlockedCompareExchange64);
  end;

begin
  Decls    := '';
  Bindings := nil;
  AddInterlocked32('Int32');
  AddInterlocked32('UInt32');
  AddInterlocked64('64', 'Int64');
  AddInterlocked64('64', 'UInt64');
  {$IFDEF CPU64}
  AddInterlocked64('', 'Pointer');
  {$ELSE}
  AddInterlocked32('Pointer');
  {$ENDIF}
  ctx.ParseNativeDecls(Decls, Bindings);

  ctx.ParseNativeDecls(
    'func __atomic_load(p, res: Pointer; size: Int)'                         + LineEnding +
    'func __atomic_exchange(p, value, res: Pointer; size: Int)'              + LineEnding +
    'func __atomic_cas(p, expected, value: Pointer; size: Int): Bool'        + LineEnding +
    'func AtomicAdd(ref x: Int32; n: Int32): Int32'                          + LineEnding +
    'func AtomicAdd(ref x: UInt32; n: UInt32): UInt32'                       + LineEnding +
    'func AtomicAdd(ref x: Int64; n: Int64): Int64'                          + LineEnding +
    'func AtomicAdd(ref x: UInt64; n: UInt64): UInt64'                       + LineEnding,
    [Bind('__atomic_load',     @_AtomicLoad),
     Bind('__atomic_exchange', @_AtomicExchange),
     Bind('__atomic_cas',      @_AtomicCAS),
     BindOverload('AtomicAdd', @_AtomicAdd32, [ctx.GetType('Int32'),  ctx.GetType('Int32')]),
     BindOverload('AtomicAdd', @_AtomicAdd32, [ctx.GetType('UInt32'), ctx.GetType('UInt32')]),
     BindOverload('AtomicAdd', @_AtomicAdd64, [ctx.GetType('Int64'),  ctx.GetType('Int64')]),
     BindOverload('AtomicAdd', @_AtomicAdd64, [ctx.GetType('UInt64'), ctx.GetType('UInt64')])]
  );
end;
