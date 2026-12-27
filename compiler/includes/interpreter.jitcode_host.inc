{
  Copyright 2026 Jarl K. Holta

  Licensed under the Apache License, Version 2.0 (the "License");
  you may not use this file except in compliance with the License.
  You may obtain a copy of the License at

     http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS,
  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
  See the License for the specific language governing permissions and
  limitations under the License.
}
//----------------------------------------------------------------------------
// What compiled code calls in the host. An instruction the JIT has no code of
// its own for is run by a routine here, so that a function can be compiled
// whole, whatever is in it.
//
// These routines may raise, run script code and use a lot of stack, none of
// which works on the JIT's own stack (see PrepareJitContext). They are called
// through the thunk (see BuildJitThunks), which runs them on the thread's
// stack. An exception never leaves them: they make it the script's current
// one and return JIT_RAISED, and the compiled code goes on in its handler, or
// returns JIT_RAISED to its own caller, down to the interpreter.
//
// Compiled by Express itself they would be bytecode, which native code can't
// call: there a block holds only what the JIT has code for.
//----------------------------------------------------------------------------
{$IFNDEF EXPRESS}
type
  PJitContext = ^TJitContext;

  // An instruction for the routines below. A copy: compiling overwrites the
  // first instruction of every block. A routine that only has to know where it
  // is gets that instead: most places in the code are of that kind.
  PJitOp = ^TJitOp;
  TJitOp = record
    Instr: TBytecodeInstruction;
    Loc: PBytecodeInstruction;  // where it is in the program
  end;

const
  JIT_OPS_CHUNK = 256;  // see TInterpreter.JitOps

type
  // (the frame it runs in, the first free byte of the VM stack)
  TJitHostFunc = function(Ctx: PJitContext; Op: PJitOp; Frame, Top: PByte): PtrInt;
  TJitLocFunc  = function(Ctx: PJitContext; Loc: PBytecodeInstruction; Frame, Top: PByte): PtrInt;

// The instruction at Loc raised, CurrentException and RunCode are set.
function JitRaisedAt(I: PInterpreter; Loc: PBytecodeInstruction): PtrInt;
begin
  I^.ProgramRawLocation := Loc;
  I^.TraceRaise(Loc);
  Result := JIT_RAISED;
end;

// Makes a native exception the script's own, as RunSafe does
function JitTranslate(I: PInterpreter; E: Exception; Loc: PBytecodeInstruction): PtrInt;
begin
  if E is EXprHalt then
  begin
    I^.HaltRequested := True;
    I^.RunCode := VM_SOFT_STOP;
  end else
  begin
    if I^.RunCode <> VM_SOFT_STOP then I^.RunCode := VM_EXCEPTION;
    I^.TranslateNativeException(E, Loc);
  end;
  Result := JitRaisedAt(I, Loc);
end;

type
  // the part of the interpreter that depends on the frame that runs
  TJitSavedFrame = record
    BasePtr, StackPtr, Local, StackTop: PByte;
  end;

procedure JitEnterFrame(I: PInterpreter; Frame, Top: PByte; out Saved: TJitSavedFrame); inline;
begin
  Saved.BasePtr  := I^.BasePtr;
  Saved.StackPtr := I^.StackPtr;
  Saved.Local    := I^.MemBases[mpLocal];
  Saved.StackTop := I^.JitCtx.StackTop;
  I^.BasePtr  := Frame;
  I^.StackPtr := Top;
  I^.MemBases[mpLocal] := Frame;
end;

procedure JitLeaveFrame(I: PInterpreter; const Saved: TJitSavedFrame); inline;
begin
  I^.BasePtr  := Saved.BasePtr;
  I^.StackPtr := Saved.StackPtr;
  I^.MemBases[mpLocal] := Saved.Local;
  I^.JitCtx.StackTop   := Saved.StackTop;
end;

// Runs an instruction that can not raise (or only for want of memory)
function JitExecQuiet(Ctx: PJitContext; Op: PJitOp; Frame, Top: PByte): PtrInt;
var
  I: PInterpreter;
  Saved: TJitSavedFrame;
begin
  I := Ctx^.Interp;
  JitEnterFrame(I, Frame, Top, Saved);
  Result := I^.ExecInstruction(@Op^.Instr, PBytecode(Ctx^.BC)^);
  JitLeaveFrame(I, Saved);
  if Result < 0 then JitRaisedAt(I, Op^.Loc);
end;

// Runs any other
function JitExec(Ctx: PJitContext; Op: PJitOp; Frame, Top: PByte): PtrInt;
var
  I: PInterpreter;
  Saved: TJitSavedFrame;
begin
  I := Ctx^.Interp;
  JitEnterFrame(I, Frame, Top, Saved);
  try
    Result := I^.ExecInstruction(@Op^.Instr, PBytecode(Ctx^.BC)^);
    if Result < 0 then JitRaisedAt(I, Op^.Loc);
  except
    on E: Exception do Result := JitTranslate(I, E, Op^.Loc);
  end;
  JitLeaveFrame(I, Saved);
end;

// A bad pointer: the fault map sent the code here (see JitRedirectFault)
function JitFaulted(Ctx: PJitContext; Loc: PBytecodeInstruction; Frame, Top: PByte): PtrInt;
var E: Exception;
begin
  E := EAccessViolation.Create(SAccessViolation);
  Result := JitTranslate(Ctx^.Interp, E, Loc);
  E.Free;
end;

// A native call has no room left for its frame
function JitOverflow(Ctx: PJitContext; Loc: PBytecodeInstruction; Frame, Top: PByte): PtrInt;
var E: Exception;
begin
  E := EXprStackOverflow.CreateFmt('Stack overflow in JIT compiled calls (stack size %d KB)',
    [Length(PInterpreter(Ctx^.Interp)^.Data) div 1024]);
  Result := JitTranslate(Ctx^.Interp, E, Loc);
  E.Free;
end;

// The callee raised: its call goes into the error's trace
function JitCallRaised(Ctx: PJitContext; Loc: PBytecodeInstruction; Frame, Top: PByte): PtrInt;
var I: PInterpreter;
begin
  I := Ctx^.Interp;
  I^.TraceCall(Loc);
  I^.ProgramRawLocation := Loc; // no RET_RAISE of the callee's: see TraceExit
  Result := JIT_RAISED;
end;

// A jump back found RunCode not VM_RUNNING: a stop, or a pause to wait out
function JitStop(Ctx: PJitContext; Op: PJitOp; Frame, Top: PByte): PtrInt;
begin
  if PInterpreter(Ctx^.Interp)^.MustStop() then Result := JIT_RAISED
  else                                          Result := 0;
end;

// RET_RAISE: the cleanup is done, the exception goes on to the caller
function JitReraise(Ctx: PJitContext; Op: PJitOp; Frame, Top: PByte): PtrInt;
var I: PInterpreter;
begin
  I := Ctx^.Interp;
  if I^.SoftStopPending then
    I^.RunCode := VM_SOFT_STOP
  else if I^.RunCode <> VM_SOFT_STOP then
    I^.RunCode := VM_EXCEPTION;
  Result := JIT_RAISED;
end;

// May the handler run? A script that stops runs its cleanups and finally
// blocks, but no except block (see RunSafe).
//   Args[0]: where the frame keeps ArgStack.Count from the try, or -1
//   Args[1]: 1 for a finally block, Args[2]: 1 for an except block
function JitEnterHandler(Ctx: PJitContext; Op: PJitOp; Frame, Top: PByte): PtrInt;
var I: PInterpreter;
begin
  I := Ctx^.Interp;
  if I^.RunCode = VM_SOFT_STOP then
  begin
    if (Op^.Instr.Args[2].Data.Arg = 1) and
       not (I^.HaltRequested and (Op^.Instr.Args[1].Data.Arg = 1)) then
      Exit(JIT_RAISED);
    I^.SoftStopPending := True;
  end;
  I^.SetRunning();
  if Op^.Instr.Args[0].Data.Addr >= 0 then
    I^.ArgStack.Count := PSizeInt(Frame + Op^.Instr.Args[0].Data.Addr)^;
  Result := 0;
end;

// Room for more on the ArgStack, called by an inlined push that found none
function JitGrowArgs(Ctx: PJitContext; Op: PJitOp; Frame, Top: PByte): PtrInt;
begin
  with PInterpreter(Ctx^.Interp)^.ArgStack do
  begin
    Capacity := Max(Capacity * 2, 16);
    SetLength(Data, Capacity);
  end;
  Result := 0;
end;

// Is there room on the thread's stack to run an interpreter inside another?
function JitHostStackLow(): Boolean;
var Here, Bottom: PtrUInt;
begin
  Here   := PtrUInt(@Here);
  Bottom := PtrUInt(StackBottom);
  Result := (Here > Bottom) and (Here - Bottom < 256 * 1024);
end;

// Runs a function that has no native body, on a frame that is set up and has
// its arguments (see JitPrepareCall). Called as a native body is.
function JitRunInterpreted(Frame: PByte; Ctx: PJitContext): PtrInt;
var
  I: PInterpreter;
  Saved: TJitSavedFrame;
  Header: PBytecodeInstruction;
  First: Int32;
  SavedCallTop, SavedTryTop, SavedDepth: Int32;
  SavedLoc: Pointer;
  Ending: array[0..1] of TBytecodeInstruction;
  E: Exception;
begin
  I := Ctx^.Interp;
  Header := Ctx^.CalleeFrame;
  First  := Ctx^.CalleeStart;

  if JitHostStackLow() then
  begin
    E := EXprStackOverflow.Create('Stack overflow: too many calls from compiled into interpreted code');
    Result := JitTranslate(I, E, Header);
    E.Free;
    Exit;
  end;

  SavedCallTop := I^.CallStack.Top;
  SavedTryTop  := I^.TryStack.Top;
  SavedDepth   := I^.RecursionDepth;
  SavedLoc     := I^.ProgramRawLocation;

  // Its RET lands on a RET without a caller, which halts Run. A RET_RAISE
  // must find a caller: without one it would halt as well.
  FillChar(Ending, SizeOf(Ending), 0);
  Ending[0].Code := bcNOOP;
  Ending[1].Code := bcRET;
  I^.CallStack.Push(nil, I^.StackPtr, I^.BasePtr, 0);
  I^.CallStack.Push(@Ending[0], I^.StackPtr, I^.BasePtr, 0);
  Inc(I^.RecursionDepth, 2);
  JitEnterFrame(I, Frame, Frame + Header^.Args[0].Data.Addr, Saved);
  I^.ProgramCounter := First;

  repeat
    try
      I^.Run(PBytecode(Ctx^.BC)^);
      if not (I^.RunCode in [VM_RUNNING, VM_HALTED]) then I^.TraceExit();
    except
      on E: Exception do JitTranslate(I, E, I^.ProgramRawLocation);
    end;
    if I^.RunCode in [VM_RUNNING, VM_HALTED] then
    begin
      I^.SetRunning();
      Result := 0;
      Break;
    end;
    Result := JIT_RAISED;
  until not I^.UnwindTo(SavedTryTop, PBytecode(Ctx^.BC)^);

  if Result < 0 then
    for First := I^.CallStack.Top downto SavedCallTop + 1 do
      I^.TraceCall(I^.CallStack.Frames[First].ReturnAddress);
  I^.CallStack.Top  := SavedCallTop;
  I^.TryStack.Top   := SavedTryTop;
  I^.RecursionDepth := SavedDepth;
  if Result = 0 then I^.ProgramRawLocation := SavedLoc;
  JitLeaveFrame(I, Saved);
end;

function JitPrepareFailed(I: PInterpreter; Kind: Int32; Loc: PBytecodeInstruction): PtrInt;
var E: Exception;
begin
  case Kind of
    0: E := EXprNilCall.Create('Access violation: method call on a nil object');
    1: E := EXprAbstractCall.Create('Abstract method called or invalid VMT');
    2: E := EXprNilCall.Create('Access violation: call of a nil routine');
    else E := EXprStackOverflow.CreateFmt('Stack overflow in JIT compiled calls (stack size %d KB)',
                [Length(I^.Data) div 1024]);
  end;
  JitTranslate(I, E, Loc);
  E.Free;
  Result := 0;
end;

// A call whose target is only known now: INVOKE_VIRTUAL, and INVOKE through a
// variable. Does what INVOKE, NEWFRAME and the callee's pops do, with the
// frame at Top, and returns the code to call. 0: it raised.
function JitPrepareCall(Ctx: PJitContext; Op: PJitOp; Frame, Top: PByte): PtrInt;
var
  I: PInterpreter;
  BC: PBytecode;
  pc, p, Header: PBytecodeInstruction;
  Obj, Src: Pointer;
  Entry, VMTIndex: PtrInt;
begin
  I  := Ctx^.Interp;
  BC := Ctx^.BC;
  pc := @Op^.Instr;

  if pc^.Code = bcINVOKE_VIRTUAL then
  begin
    Obj := PPointer(I^.ArgStack.Data[(I^.ArgStack.Count - pc^.Args[1].Data.i32) + pc^.Args[2].Data.i32])^;
    if Obj = nil then Exit(JitPrepareFailed(I, 0, Op^.Loc));
    VMTIndex := PPtrInt(Obj - SizeOf(Pointer) * 3)^;
    if PtrUInt(VMTIndex) >= PtrUInt(BC^.ClassVMTs.Size) then Exit(JitPrepareFailed(I, 1, Op^.Loc));
    Entry := BC^.ClassVMTs.Data[VMTIndex].Methods[pc^.Args[0].Data.i32];
    if Entry = -1 then Exit(JitPrepareFailed(I, 1, Op^.Loc));
  end
  else if pc^.Args[0].Pos = mpLocal then
    Entry := PPtrInt(Frame + pc^.Args[0].Data.Addr)^
  else
    Entry := PPtrInt(I^.MemBases[pc^.Args[0].Pos] + pc^.Args[0].Data.Addr)^;

  if (Entry < 0) or (Entry >= BC^.Code.High) or (BC^.Code.Data[Entry + 1].Code <> bcNEWFRAME) then
    Exit(JitPrepareFailed(I, 2, Op^.Loc));

  Header := @BC^.Code.Data[Entry + 1];
  if PtrUInt(Top) + PtrUInt(Header^.Args[0].Data.Addr) + SizeOf(Pointer) > PtrUInt(Ctx^.StackEnd) then
    Exit(JitPrepareFailed(I, 3, Op^.Loc));
  InitFrame(Top, Header);

  p := Header + 1;
  while p^.Code in [bcPOP, bcPOPH] do
  begin
    Dec(I^.ArgStack.Count);
    Src := I^.ArgStack.Data[I^.ArgStack.Count];
    if p^.Code = bcPOPH then
      PPointer(Top + p^.Args[0].Data.Addr)^ := Src
    else
      case p^.Args[0].Data.Addr of
        8: PInt64(Top + p^.Args[1].Data.Addr)^ := PInt64(Src)^;
        4: PInt32(Top + p^.Args[1].Data.Addr)^ := PInt32(Src)^;
        1: PInt8 (Top + p^.Args[1].Data.Addr)^ := PInt8(Src)^;
        else Move(Src^, (Top + p^.Args[1].Data.Addr)^, p^.Args[0].Data.Addr);
      end;
    Inc(p);
  end;

  if Header^.RefArgs and JIT_IS_BODY <> 0 then
  begin
    Result := Header^.Args[1].Data.Addr;
    if Header^.RefArgs and JIT_HAS_STUB <> 0 then
      Inc(Result, NATIVE_ENTRY_STUB); // on the JIT's stack already
  end else
  begin
    Ctx^.CalleeFrame := Header;
    Ctx^.CalleeStart := (PtrUInt(p) - PtrUInt(@BC^.Code.Data[0])) div SizeOf(TBytecodeInstruction);
    Result := PtrInt(I^.JitInterpEntry);
  end;
end;

//----------------------------------------------------------------------------
// The fault map. Compiled code that follows a script's pointer can hit a bad
// one. The exception FPC makes of that would leave the native frames without
// running their handlers, and on Win64 there are no unwind tables for them, so
// the process would die. Instead the fault is sent on, inside the block, to
// code that raises the script's exception (see ckFault in EmitJITBlock).
//----------------------------------------------------------------------------
{$IFDEF CPUX86_64}
{$IF DEFINED(LINUX) or DEFINED(WINDOWS)}{$DEFINE xpr_JitFaultMap}{$ENDIF}
{$ENDIF}

{$IFDEF xpr_JitFaultMap}
type
  PJitFaultTable = ^TJitFaultTable;
  TJitFaultTable = record
    Entries: array of TJitFault; // ordered by Lo
    Next: PJitFaultTable;
  end;

var
  JitFaultTables: PJitFaultTable = nil;
  JitFaultLock: TRTLCriticalSection;
  JitFaultHooked: Boolean = False;

// The code for a fault at IP, or nil. Runs in a signal handler.
function JitRedirectFault(IP: PByte): PByte;
var
  T: PJitFaultTable;
  lo, hi, mid: Int32;
begin
  Result := nil;
  T := JitFaultTables;
  while T <> nil do
  begin
    lo := 0;
    hi := High(T^.Entries);
    while lo < hi do
    begin
      mid := (lo + hi + 1) div 2;
      if T^.Entries[mid].Lo <= IP then lo := mid else hi := mid - 1;
    end;
    if (IP >= T^.Entries[lo].Lo) and (IP < T^.Entries[lo].Hi) then
      Exit(T^.Entries[lo].Code);
    T := T^.Next;
  end;
end;

{$IFDEF LINUX}
var
  JitOldSegv, JitOldBus: SigActionRec;

procedure JitSignalHandler(Sig: cint; Info: PSigInfo; Context: PSigContext); cdecl;
var
  Code: PByte;
  Old: ^SigActionRec;
begin
  Code := JitRedirectFault(PByte(Context^.rip));
  if Code <> nil then
  begin
    Context^.rip := PtrUInt(Code);
    Exit;
  end;
  if Sig = SIGBUS then Old := @JitOldBus else Old := @JitOldSegv;
  if (Pointer(Old^.sa_handler) = Pointer(SIG_DFL)) or (Pointer(Old^.sa_handler) = Pointer(SIG_IGN)) then
    fpSigAction(Sig, Old, nil) // it faults again, without us
  else
    Old^.sa_handler(Sig, Info, Context);
end;

procedure HookFaults();
var Act: SigActionRec;
begin
  FillChar(Act, SizeOf(Act), 0);
  Act.sa_handler := SigActionHandler(@JitSignalHandler);
  Act.sa_flags   := SA_SIGINFO;
  fpSigAction(SIGSEGV, @Act, @JitOldSegv);
  fpSigAction(SIGBUS,  @Act, @JitOldBus);
end;
{$ELSE}
const
  JIT_CONTINUE_EXECUTION = -1;
  JIT_CONTINUE_SEARCH    = 0;

function AddVectoredExceptionHandler(First: LongWord; Handler: Pointer): Pointer; stdcall; external 'kernel32.dll';

function JitVectoredHandler(Info: PExceptionPointers): LongInt; stdcall;
var Code: PByte;
begin
  Result := JIT_CONTINUE_SEARCH;
  if Info^.ExceptionRecord^.ExceptionCode <> DWORD(EXCEPTION_ACCESS_VIOLATION) then Exit;
  Code := JitRedirectFault(PByte(Info^.ContextRecord^.Rip));
  if Code = nil then Exit;
  Info^.ContextRecord^.Rip := PtrUInt(Code);
  Result := JIT_CONTINUE_EXECUTION;
end;

procedure HookFaults();
begin
  AddVectoredExceptionHandler(1, @JitVectoredHandler);
end;
{$ENDIF}

procedure SortFaults(var A: array of TJitFault);
  procedure QSort(L, R: Int32);
  var
    a1, b1: Int32;
    piv: PByte;
    t: TJitFault;
  begin
    while L < R do
    begin
      a1 := L; b1 := R; piv := A[(L + R) div 2].Lo;
      repeat
        while A[a1].Lo < piv do Inc(a1);
        while A[b1].Lo > piv do Dec(b1);
        if a1 <= b1 then
        begin
          t := A[a1]; A[a1] := A[b1]; A[b1] := t;
          Inc(a1); Dec(b1);
        end;
      until a1 > b1;
      if b1 - L < R - a1 then begin QSort(L, b1); L := a1; end
      else begin QSort(a1, R); R := b1; end;
    end;
  end;
begin
  QSort(0, High(A));
end;
{$ENDIF}

// The compiled code is about to run: its faults are ours from now on
procedure TInterpreter.PublishFaults();
{$IFDEF xpr_JitFaultMap}
var T: PJitFaultTable;
begin
  if JitFaultCount = 0 then Exit;
  SetLength(JitFaults, JitFaultCount);
  SortFaults(JitFaults);
  System.New(T);
  T^.Entries := JitFaults;
  JitFaults  := nil;
  JitFaultCount := 0;
  EnterCriticalSection(JitFaultLock);
  if not JitFaultHooked then
  begin
    HookFaults();
    JitFaultHooked := True;
  end;
  T^.Next := JitFaultTables;
  JitFaultTables := T;
  LeaveCriticalSection(JitFaultLock);
  JitFaultTable := T;
end;
{$ELSE}
begin
end;
{$ENDIF}

procedure TInterpreter.RetractFaults();
{$IFDEF xpr_JitFaultMap}
var P: ^PJitFaultTable;
begin
  JitFaults := nil;
  JitFaultCount := 0;
  if JitFaultTable = nil then Exit;
  EnterCriticalSection(JitFaultLock);
  P := @JitFaultTables;
  while (P^ <> nil) and (P^ <> JitFaultTable) do P := @P^^.Next;
  if P^ <> nil then P^ := P^^.Next;
  LeaveCriticalSection(JitFaultLock);
  Dispose(PJitFaultTable(JitFaultTable));
  JitFaultTable := nil;
end;
{$ELSE}
begin
end;
{$ENDIF}
{$ENDIF}

// Two small routines blocks use, made before any of them:
//
// JitThunk calls the routine in rax on the thread's own stack, with the
// arguments as they are and JitCtx in r11. JitCtx.HostStack is where that
// stack was left, 0 while on it. What the routine runs may enter compiled code
// again, which then has the JIT's stack from here down (AltStackTop).
//
// JitInterpEntry is JitRunInterpreted, to be called as a native body.
//
// JitGrowThunk is JitGrowArgs with JitCtx in r11. It changes no register but
// r8 to r11: an inlined push has the others in use.
procedure TInterpreter.BuildJitThunks();
{$IFNDEF EXPRESS}
var
  E: TJitEmitter;
  Func: Pointer;
  r: Int32;
begin
  JitThunk := NewCode(512);
  if JitThunk = nil then Exit;
  E.Init(JitThunk, nil);
  E.WriteBytes([$55]);                         // push rbp
  E.WriteBytes([$48, $89, $E5]);               // mov rbp, rsp
  E.WriteBytes([$41, $53]);                    // push r11
  E.WriteBytes([$41, $FF, $73, $18]);          // push [r11+24]   AltStackTop
  E.WriteBytes([$41, $FF, $73, $28]);          // push [r11+40]   HostStack
  E.WriteBytes([$4D, $8B, $53, $28]);          // mov r10, [r11+40]
  E.WriteBytes([$4D, $85, $D2]);               // test r10, r10
  E.WriteBytes([$74, $1C]);                    // jz +28
  E.WriteBytes([$4C, $8D, $54, $24, $80]);     //   lea r10, [rsp-128]
  E.WriteBytes([$49, $83, $E2, $F0]);          //   and r10, -16
  E.WriteBytes([$4D, $89, $53, $18]);          //   mov [r11+24], r10
  E.WriteBytes([$4D, $8B, $53, $28]);          //   mov r10, [r11+40]
  E.WriteBytes([$49, $C7, $43, $28, 0,0,0,0]); //   mov qword [r11+40], 0
  E.WriteBytes([$4C, $89, $D4]);               //   mov rsp, r10
  E.WriteBytes([$48, $83, $E4, $F0]);          // and rsp, -16
  E.WriteBytes([$48, $83, $EC, $20]);          // sub rsp, 32     (Win64 shadow space)
  E.WriteBytes([$FF, $D0]);                    // call rax
  E.WriteBytes([$48, $8D, $65, $E8]);          // lea rsp, [rbp-24]
  E.WriteBytes([$59, $5A, $41, $5B]);          // pop rcx; pop rdx; pop r11
  E.WriteBytes([$49, $89, $4B, $28]);          // mov [r11+40], rcx
  E.WriteBytes([$49, $89, $53, $18]);          // mov [r11+24], rdx
  E.WriteBytes([$5D, $C3]);                    // pop rbp; ret

  JitInterpEntry := E.CurrentPosition;
  Func := @JitRunInterpreted;
  {$IFDEF WINDOWS}
  E.WriteBytes([$49, $89, $D3]);               // mov r11, rdx    JitCtx
  {$ELSE}
  E.WriteBytes([$49, $89, $F3]);               // mov r11, rsi
  {$ENDIF}
  E.MOV_Reg_Imm64(rax, Int64(PtrInt(Func)));
  E.WriteBytes([$49, $BA]);                    // mov r10, JitThunk
  E.WriteBytes(@JitThunk, 8);
  E.WriteBytes([$41, $FF, $E2]);               // jmp r10

  JitGrowThunk := E.CurrentPosition;
  Func := @JitGrowArgs;
  E.WriteBytes([$50, $51, $52, $56, $57]);     // push rax, rcx, rdx, rsi, rdi
  E.WriteBytes([$48, $81, $EC, $80, 0, 0, 0]); // sub rsp, 128
  for r := 0 to 7 do
    E.WriteBytes([$0F, $11, $44 or (r shl 3), $24, r * 16]); // movups [rsp+16*r], xmm(r)
  {$IFDEF WINDOWS}
  E.WriteBytes([$4C, $89, $D9]);               // mov rcx, r11
  {$ELSE}
  E.WriteBytes([$4C, $89, $DF]);               // mov rdi, r11
  {$ENDIF}
  E.MOV_Reg_Imm64(rax, Int64(PtrInt(Func)));
  E.WriteBytes([$49, $BA]);                    // mov r10, JitThunk
  E.WriteBytes(@JitThunk, 8);
  E.WriteBytes([$41, $FF, $D2]);               // call r10
  for r := 0 to 7 do
    E.WriteBytes([$0F, $10, $44 or (r shl 3), $24, r * 16]);
  E.WriteBytes([$48, $81, $C4, $80, 0, 0, 0]); // add rsp, 128
  E.WriteBytes([$5F, $5E, $5A, $59, $58, $C3]); // pop them; ret
  KeepCode(E.CurrentPosition - PByte(JitThunk));
end;
{$ELSE}
begin
end;
{$ENDIF}

//----------------------------------------------------------------------------
// Where a call whose target is only known when it is made enters a native
// body: JitEntries[code location of the function]. Called as the body is, with
// the frame not set up and the arguments on the ArgStack. It does what NEWFRAME
// and the pops do and goes on in the body. Without room for the frame it
// returns JIT_NOT_CALLED, having done nothing: JitPrepareCall raises the error.
// A function without an entry is called through JitPrepareCall as well.
//----------------------------------------------------------------------------
procedure TInterpreter.EmitDynamicEntry(var BC: TBytecode; NewFrame: Int32);
{$IFNDEF EXPRESS}
const
  {$IFDEF WINDOWS}
  FRAME = rcx; CTX = rdx;
  {$ELSE}
  FRAME = rdi; CTX = rsi;
  {$ENDIF}
var
  E: TJitEmitter;
  Header, pop: PBytecodeInstruction;
  Code: PByte;
  Size, Dst, At, Total: SizeInt;
  n, p: Int32;
  Full: PInt32;
  Target: PtrInt;

  procedure CtxField(const Code: array of Byte; const Field);
  var d: Int32;
  begin
    d := PtrInt(@Field) - PtrInt(@Self.JitCtx);
    E.WriteBytes(Code);
    E.WriteBytes(@d, 4);
  end;

  // stores rax over [Lo, Hi) of the frame, both multiples of 8
  procedure Fill(Lo, Hi: SizeInt);
  var Loop: PByte; loc: PInt32;
  begin
    if Hi - Lo > NATIVE_CALL_ZERO_INLINE then
    begin
      E.MOV_Reg_Reg(r9, FRAME);
      if Lo > 0 then E.ADD_Reg_Imm32(r9, Lo);
      E.MOV_Reg_Imm32(r10, (Hi - Lo) div 8);
      Loop := E.CurrentPosition;
      E.MOV_Mem_Reg_i64(r9, 0, rax);
      E.ADD_Reg_Imm32(r9, 8);
      E.ADD_Reg_Imm32(r10, -1);
      loc  := E.Jcc_Rel32(jne);
      loc^ := PtrInt(Loop) - PtrInt(loc) - 4;
    end else
      while Lo < Hi do
      begin
        E.MOV_Mem_Reg_i64(FRAME, Lo, rax);
        Inc(Lo, 8);
      end;
  end;

begin
  Header := @BC.Code.Data[NewFrame];
  n := 0;
  while (Header + 1 + n)^.Code in [bcPOP, bcPOPH] do
  begin
    pop := Header + 1 + n;
    if (pop^.Code = bcPOP) and (pop^.Args[0].Data.Addr > NATIVE_CALL_COPY_INLINE) then Exit;
    Inc(n);
  end;

  Code := NewCode(NATIVE_CALL_CODE * 2 + n * PARAM_CODE);
  if Code = nil then Exit;
  E.Init(Code, MemBases[mpConst]);

  Total := Header^.Args[0].Data.Addr + SizeOf(Pointer);
  E.MOV_Reg_Reg(r9, FRAME);
  E.ADD_Reg_Imm32(r9, Total);
  E.CMP_Reg_Mem_i64(r9, CTX, 0);                // JitCtx.StackEnd
  Full := E.Jcc_Rel32(ja);

  {$IFDEF xpr_PoisonFrames}
  E.MOV_Reg_Imm64(rax, Int64(XPR_FRAME_POISON) * $0101010101010101);
  Fill(0, (Total div 8) * 8);
  {$ENDIF}
  if Header^.Args[4].Data.Arg <> 0 then
  begin
    E.XOR_Reg_Reg(rax, rax);
    Fill(FrameZeroLo(Header^.Args[4].Data.Arg), FrameZeroHi(Header^.Args[4].Data.Arg));
    Fill(FrameZeroLo(Header^.Args[3].Data.Arg), FrameZeroHi(Header^.Args[3].Data.Arg));
  end;

  if n > 0 then
  begin
    E.MOV_Reg_Reg(r11, CTX);
    CtxField([$4D, $8B, $83], ArgStack.Data);   // mov r8, Data
    CtxField([$4D, $8B, $8B], ArgStack.Count);  // mov r9, Count
    E.WriteBytes([$4F, $8D, $04, $C8]);         // lea r8, [r8+r9*8]
    CtxField([$49, $81, $AB], ArgStack.Count);  // sub Count, n
    E.WriteBytes(@n, 4);
  end;
  for p := 1 to n do
  begin
    pop := Header + p;
    E.MOV_Reg_Mem_i64(r9, r8, -p * SizeOf(Pointer));
    if pop^.Code = bcPOPH then
    begin
      E.MOV_Mem_Reg_i64(FRAME, pop^.Args[0].Data.Addr, r9);
      Continue;
    end;
    Size := pop^.Args[0].Data.Addr;
    Dst  := pop^.Args[1].Data.Addr;
    At   := 0;
    while At < Size do
      if Size - At >= 8 then
      begin
        E.MOV_Reg_Mem_i64(rax, r9, At);
        E.MOV_Mem_Reg_i64(FRAME, Dst + At, rax);
        Inc(At, 8);
      end
      else if Size - At >= 4 then
      begin
        E.MOV_Reg_Mem_i32(rax, r9, At);
        E.MOV_Mem_Reg_i32(FRAME, Dst + At, rax);
        Inc(At, 4);
      end else
      begin
        E.MOVZX_Reg_Mem_i8(rax, r9, At);
        E.MOV_Mem_Reg_i8(FRAME, Dst + At, rax);
        Inc(At);
      end;
  end;

  Target := Header^.Args[1].Data.Addr;
  if Header^.RefArgs and JIT_HAS_STUB <> 0 then Inc(Target, NATIVE_ENTRY_STUB); // on the JIT's stack already
  E.MOV_Reg_Imm64(rax, Target);
  E.WriteBytes([$FF, $E0]);                     // jmp rax

  Full^ := PtrInt(E.CurrentPosition) - PtrInt(Full) - 4;
  E.MOV_Reg_Imm64(rax, JIT_NOT_CALLED);
  E.WriteBytes([$C3]);

  KeepCode(E.CurrentPosition - Code);
  JitEntries[NewFrame - 1] := Code;
end;
{$ELSE}
begin
end;
{$ENDIF}

//----------------------------------------------------------------------------
// The instructions blocks have run for them
//----------------------------------------------------------------------------
function HostOpOf(const Instr: TBytecodeInstruction): EHostOp;
begin
  Result := hoNone;
  {$IFNDEF EXPRESS}
  case Instr.Code of
    bcPUSH, bcPUSHREF:
      if Instr.Args[0].Pos in [mpLocal, mpConst, mpGlobal] then Result := hoPush;
    bcPOPH:
      if Instr.Args[0].Pos = mpLocal then Result := hoPop;
    bcPOP:
      if Instr.Args[1].Pos = mpLocal then Result := hoPop;
    bcINVOKE, bcINVOKE_VIRTUAL, bcCALL:
      Result := hoCall;
    bcIncTry, bcDecTry:
      Result := hoTry;
    bcRET_RAISE:
      Result := hoReraise;
    bcPUSH_FP, bcPUSH_CLOSURE,
    bcLOAD_GLOBAL, bcCOPY_GLOBAL, bcFILL, bcSET_ERRHANDLER,
    bcGET_EXCEPTION, bcUNSET_EXCEPTION, bcRAISE,
    bcNEW, bcRELEASE, bcIS, bcCLASSREF,
    bcINCLOCK, bcDECLOCK, bcREFCNT, bcUNIQUE_LIT, bcBCHK,
    bcLOAD_STR, bcLOAD_USTR, bcADD_STR, bcADD_USTR, bcCh2Str, bcCh2UStr,
    bcPOW_f32, bcPOW_f64, bcMOD_f32, bcMOD_f64, bcNOOP:
      Result := hoQuiet;
    bcDYNCAST, bcINVOKEX, bcFFICALL, bcFFICALL_DYN, bcCREATE_CALLBACK, bcSPAWN, bcPRINT,
    bcRPOP, bcDREF, bcMOV, bcSTORE, bcADD..bcSAR,
    bcDIV_i32..bcDIV_u64, bcMOD_i32..bcMOD_u64, bcPOW_i32..bcPOW_u64:
      Result := hoRaise;
  end;
  {$ENDIF}
end;
