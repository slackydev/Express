unit xpr.Interpreter;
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
{$I header.inc}
{$hints off}
{$R-}

// A superinstruction is code copied from between the interpreter's labels, and
// called: the return address is on the stack then. On 32-bit the interpreter's
// variables must be reached from ebp, from esp they would be off by 4.
{$IF Defined(CPUI386) and not Defined(EXPRESS)}
  {$OPTIMIZATION NOSTACKFRAME}
{$ENDIF}

interface

uses
  SysUtils,
  xpr.Types,
  xpr.Bytecode,
  xpr.Intermediate,
  xpr.BytecodeEmitter,
  xpr.Tokenizer,
  xpr.Errors;

const
  // Returned by a block: something in it raised (see TJitMethod)
  JIT_RAISED = -2;
  // Returned by a block compiled without calls into the host: a native call
  // in it overflowed a stack
  JIT_STACK_OVERFLOW = -1;

  // STACK_SIZE (16MB, main stack: globals and every frame) comes from xpr.BytecodeEmitter.
  // A thread gets a stack of its own for its frames; globals stay on the main one.
  // 2MB fits the largest static array a frame may hold (1MB) with room to spare.
  THREAD_STACK_SIZE = 2 * 1024 * 1024;
  MAX_RECURSION_DEPTH = 10000;   // Recursion depth limit
  MAX_ERROR_TRACE = 12;          // places shown for an error nobody caught

// VM Execution States (RunCode)
const
  VM_RUNNING   = 0;   // Normal execution state
  VM_EXCEPTION = 1;   // An exception was raised; currently unwinding to find a catch block
  VM_SOFT_STOP = 2;   // External termination requested; unwinding memory cleanups only
  VM_PAUSED    = 4;   // Told to wait: see PauseRequested
  VM_HALTED    = 255; // Execution has completely finished, or fatally crashed

type
  // Raised by a native (Halt) to stop the script: the VM unwinds as for a soft
  // stop, running finally blocks and cleanups but no except handlers.
  EXprHalt = class(Exception);

  // Errors the VM raises itself, so they reach the script as the right class
  EXprInvalidCast    = class(RuntimeError);  // EInvalidCast
  EXprNilCall        = class(RuntimeError);  // EAccessViolation
  EXprAbstractCall   = class(RuntimeError);  // EAbstractError
  EXprStackOverflow  = class(RuntimeError);  // EStackOverflow

type
  TByteArray = array of Byte;
  PByteArray = ^TByteArray;

  TTranslateArray = array[EBytecode] of PtrUInt;
  TArrayRec = record Refcount, High: SizeInt; end;

  // ArgStack exists purely for function-calls
  // All call arguments are pushed onto this stack
  TArgStack = record
    Data:     array of Pointer;
    Count:    SizeInt;
    Capacity: SizeInt;

    procedure Init(ACapacity: SizeInt = 256);
    procedure Push(ref: Pointer); inline;
    function Pop(): Pointer; inline;
  end;

  { Managed thread arguments that the spawning thread holds an extra
    reference to until the new thread ends (see TransferArgsFromInterp). }
  TThreadHeldArg = record
    P: Pointer;
    BaseType: EExpressBaseType;
  end;
  TThreadHeldArgs = array of TThreadHeldArg;

  // What the host is told of an error that no one handled
  TErrorReport = record
    Msg, Trace: string;
    Pos: TDocPos;
  end;

  // Callframe is maintains frame data, this is used for calls but also for
  // exception handling frames (try-except).
  TCallFrame = packed record
    ReturnAddress: Pointer;
    FrameBase: PByte;
    StackPtr: PByte;
    FunctionHeaderPC: PtrUInt;
    // Try frames only: CallStack.Top when the frame was pushed (-2: unknown).
    // A function with nothing to clean up has no try frame, so the handler
    // that catches must cut the call stack back to this depth itself.
    CallTop: Int32;
    // Try frames only: ArgStack.Count when the frame was pushed (-1: unknown).
    // An error between a call's pushes and the call itself (a virtual call
    // on nil) leaves its arguments there; the handler drops them.
    ArgCount: SizeInt;
  end;

  // Maintain a stack of all frames, used for calls and for try
  //
  TCallStack = record
    Frames: array of TCallFrame;
    Top: Int32;
    Capacity: Int32;

    procedure Init(ACapacity: Int32 = 64);
    procedure Push(ReturnAddr: Pointer; StackPtr, FrameBase: PByte; FuncHeaderPC: PtrUInt; ACallTop: Int32 = -2); inline;
    function Pop: TCallFrame; inline;
    function Peek: TCallFrame; inline;
  end;

  // Superinstructions, and the x64 jit.
  TSuperMethod = procedure();
  // A JIT block runs on BasePtr. It returns 0 when it falls through, i+1
  // when it leaves at trace index i (a bail-out, or a RET), and a negative
  // value when a native call inside it overflowed a stack (JIT_STACK_OVERFLOW)
  // or something in it raised (JIT_RAISED: the exception is set, as after a
  // bcRAISE). Ctx is the interpreter's JitCtx, for calls out of the block.
  // (compiled by Express: native code, which the FFI calls)
  TJitMethod   = function(BasePtr: Pointer; Ctx: Pointer): Int32{$IFDEF EXPRESS}; cdecl{$ENDIF};

  // What native calls between JIT bodies use. The layout is read by the
  // generated code (see EmitJITBlock, EmitNativeCall and its entry stub).
  TJitContext = record
    StackEnd: PByte;        // end of the VM stack (Data)
    NativeLimit: PtrUInt;   // lowest rsp a native call may run at
    StackTop: PByte;        // StackPtr when the block was entered: where a
                            // call from a trace places the callee's frame
    AltStackTop: PByte;     // the native stack blocks that make calls run on
    Interp: Pointer;        // the interpreter this is part of
    HostStack: PtrUInt;     // rsp of the thread's stack while on AltStack, else 0
    BC: Pointer;            // PBytecode
    // for JitInterpEntry: what JitPrepareCall made ready
    CalleeFrame: PBytecodeInstruction;
    CalleeStart: Int32;
  end;

  // An instruction in compiled code that follows a script's pointer, and
  // where the code goes on when that is a bad one (see JitRedirectFault)
  TJitFault = record
    Lo, Hi, Code: PByte;
  end;

  // How the host runs an instruction for compiled code, see HostOpOf
  EHostOp = (
    hoNone,     // it does not: the JIT has code for it
    hoQuiet,    // can not raise
    hoRaise,
    hoPush,     // PUSH, PUSHREF onto the ArgStack
    hoPop,      // POP, POPH after the first instructions, which are the caller's to run
    hoCall,     // INVOKE, INVOKE_VIRTUAL and CALL, through JitPrepareCall
    hoTry,      // IncTry, DecTry
    hoReraise   // RET_RAISE, of a native body
  );

  PCallbackError = ^TCallbackError; // see TInterpreter.KeepCallbackError
  TCallbackError = record
    Obj: Pointer; // the exception, with the callback's reference to it
    Trace: array[0..MAX_ERROR_TRACE-1] of PBytecodeInstruction;
    TraceCount: Int32;
  end;

  TInterpreter = record
    MemBases: array[EMemPos] of PByte;
    ArgStack: TArgStack;
    CallStack: TCallStack;
    TryStack: TCallStack;

    // The template object each kind of runtime error is raised from (borrowed
    // pointers to globals of system/exception.xpr), and the exception in flight.
    NativeTemplates: array[ENativeErrorKind] of Pointer;
    CurrentException: Pointer;

    RunCode: Int32;
    // The host has paused the script. It waits at its next jump back, where a
    // stop is seen too: the host sets RunCode to VM_PAUSED to have it look.
    PauseRequested: Boolean;
    // A host soft stop seen by Run. Run resets RunCode on each re-entry so
    // cleanup code can finish; this keeps the stop alive across those runs.
    SoftStopPending: Boolean;
    StopRequested: Boolean;  // by the host: seen where a thread waits, see xpr.Waiting
    Root: Pointer;           // the interpreter of the script that this one belongs to
    HaltRequested: Boolean;  // the soft stop is the script's own Halt()
    UnhandledError: Boolean; // set by RunSafe when a script error went unhandled
    Report: TErrorReport;    // of RunSafe, which sends it when it is done
    RecursionDepth: Int32;
    ProgramStart: PtrUInt;
    JitCtx: TJitContext;
    JitHasCalls: Boolean;   // some JIT block makes native calls: they need JitAltStack
    JitAltStack: Pointer;
    NativeCallOK: array of Boolean; // bcCALLs a trace may make natively, while the JIT is built
    FnIndex: array of Int32;        // the function table by DataLocation, while the JIT is built
    GlobalSlot: array of Int32;     // see FindGlobalSlots, while the JIT is built
    HostCall: array of Int32;       // see FindHostCalls, while the JIT is built
    TryNode: array of Int32;        // see FindTryNodes, while the JIT is built
    TryNodes: array of record
      Parent: Int32;        // the try around it, -1 for none
      Handler, Depth: Int32;
      IsFinally: Boolean;
    end;
    ForceHost: array of Boolean;    // the JIT gave up on it: run by the host, see JitOp
    AliasOf: array of Int32;        // see FindAliases, while the JIT is built
    Aliases: array of TFrameRanges;
    HostCallsOK: Boolean;   // blocks may make calls whose target is not known
    JitLeaves: Boolean;     // the block last emitted has a jump to code past it
    JitUsesCtx: Boolean;    // ... and calls that need JitCtx
    JitTryBase: PtrInt;     // where the frame of the body being compiled has its try slots
    JitThunk, JitInterpEntry, JitGrowThunk: Pointer;  // see BuildJitThunks
    JitEntries: array of Pointer;       // by code index, see EmitDynamicEntry
    JitOps: array of Pointer;           // the TJitOps in compiled code, JIT_OPS_CHUNK in each
    JitOpCount, JitOpsKept: Int32;      // all of them, those of finished blocks
    JitFaults: array of TJitFault;      // see PublishFaults
    JitFaultCount: Int32;
    JitFaultTable: Pointer;
    JitHeapUsed: SizeInt;               // what the compiled code keeps on the heap
    // Where the current error was raised, then the calls it has left since,
    // innermost first. ErrorTraceOf is the exception it is about: raising that
    // one again (after a finally, from a handler) does not start a new trace.
    ErrorTrace: array[0..MAX_ERROR_TRACE-1] of PBytecodeInstruction;
    ErrorTraceCount: Int32;   // all of them, also those there was no room for
    ErrorTraceOf: Pointer;
    CodeChunks: array of record    // the memory the JIT's code is in, see NewCode
      Base: PByte;
      Size, Used: SizeInt;
    end;
    JitFailAt: Int32;       // the instruction EmitJITBlock gave up on (from the block's start)

    // Tracking
    ProgramRawLocation, ProgramBase: Pointer;
    HasCreatedJIT: Boolean;
    IsThread: Boolean;

    // the stack
    Data: TByteArray;      // the VM stack: STACK_SIZE, or THREAD_STACK_SIZE in a thread
    BasePtr: PByte;        // Base pointer for stack
    StackPtr: PByte;       // Pointer to current stack position
    GlobalTop: PByte;      // end of the globals: host calls never start their frame below it
    GlobalBase: PByte;
    ConstPtr: PByte;

    // JIT and superinstrutions
    JumpTable, JumpTable_LC, JumpTable_CL: TTranslateArray;
    hot_condition: TSuperMethod;
    JitBranchOffset: Int32;

    // The host's, see xpr.errors. Last: compiled code knows where the rest is.
    OnOutput: TOutputEvent;
    OnRuntimeError: TRuntimeErrorEvent;

    // An error in a callback can't unwind through the C function that called
    // it. It waits at the interpreter that called C, and is raised there when
    // the C function has returned.
    IsCallback: Boolean;            // runs a callback, nothing else
    InNativeCall: Boolean;          // it is in a native function now
    CallbackError: PCallbackError;  // what waits, nil for none

    procedure StackInit(Stack: TStackArray; StackPos: SizeInt);
    function GetProgramCounter(): Int32;
    procedure SetProgramCounter(pc: Int32);

    constructor New(Emitter: TBytecodeEmitter; StartPos: PtrUInt; Opt:EOptimizerFlags);
    constructor NewForThread(MainInterp: TInterpreter; EntryPC: Int32; BCSize: Int32; ThreadStackSize: SizeInt = THREAD_STACK_SIZE);

    procedure Free(var BC: TBytecode);

    function Global(offset: PtrUInt): Pointer; inline;
    function AsString(): string;

    {$IFNDEF xpr_DisableJIT}
    function  NewCode(MaxSize: SizeInt): Pointer;
    procedure KeepCode(CodeSize: SizeInt);
    procedure SealCode();
    procedure BeginJIT();
    procedure EndJIT();
    procedure FreeJIT(var BC: TBytecode);
    function EmitCodeBlock(CodeList: PBytecodeInstruction; Translation: TTranslateArray; Count: Int32; var TotalSize: SizeInt): Pointer;
    function EmitJITBlock(CodeList: PBytecodeInstruction; Count: Int32; var TotalSize: SizeInt; Settings:PCompilerSettings; CanJMP:Boolean=False;
                          FrameSize: SizeInt = -1; NativeBC: PBytecode = nil): Pointer;
    procedure FindGlobalSlots(var BC: TBytecode);
    procedure FindHostCalls(var BC: TBytecode);
    procedure FindAliases(var BC: TBytecode);
    function FindTryNodes(var BC: TBytecode; Start, Stop: Int32): Boolean;
    function JitOp(var BC: TBytecode; Idx: Int32; Jumps: Boolean; out Host: EHostOp): Boolean;
    procedure DropHostCalls(At: Int32);
    procedure BuildJitThunks();
    procedure EmitDynamicEntry(var BC: TBytecode; NewFrame: Int32);
    {$IFNDEF EXPRESS}
    procedure PublishFaults();
    procedure RetractFaults();
    {$ENDIF}
    function CanTraceOp(var BC: TBytecode; Idx: Int32; Jumps: Boolean): Boolean;
    procedure BuildFunctionIndex(const BC: TBytecode);
    function NativeCalleeFrame(const BC: TBytecode; DataLoc: PtrInt): Int32;
    procedure ResolveAutoJIT(var BC: TBytecode);
    procedure CompileNativeBodies(var BC: TBytecode);
    procedure GenerateSuperInstructions(var BC: TBytecode; Translation: TTranslateArray);
    procedure x86_64_Compile(var BC: TBytecode; AllowJumps: Boolean);
    {$ENDIF}

    function CallFunction(var BC: TBytecode; Location: PtrUInt; Args: array of Pointer): Int32;
    procedure RunSafe(var BC: TBytecode; ResetExceptions:Boolean=True);
    procedure Run(var BC: TBytecode);

    // error handling
    function BuildStackTraceString(const BC: TBytecode): string;
    procedure TranslateNativeException(const FpcException: Exception; Loc: PBytecodeInstruction);
    procedure KeepCallbackError(var Callback: TInterpreter);
    procedure RaiseCallbackError(Loc: PBytecodeInstruction);
    procedure DropCallbackError();
    procedure RaiseFromTemplate(Template: Pointer; const Message: string);
    procedure ReleaseException(var Obj: Pointer);
    procedure DropReference(Obj: Pointer);
    function GetCurrentExceptionString(): string;
    procedure WriteExceptionStr(ToExceptionClass: Pointer; Message: string);

    procedure TraceRaise(Loc: PBytecodeInstruction);
    procedure TraceCall(Loc: PBytecodeInstruction);
    procedure TraceExit();
    function FunctionNameAt(const BC: TBytecode; pc: PtrInt): string;
    function ErrorTraceString(const BC: TBytecode): string;
    function UnwindTo(Floor: Int32; var BC: TBytecode): Boolean;

    // runtime
    function ExecInstruction(pc: PBytecodeInstruction; var BC: TBytecode): PtrInt;
    procedure CallExternal(FuncPtr: Pointer; ArgCount: UInt16; hasReturn: Boolean); inline;
    function BoundsCheck(pc: PBytecodeInstruction): Int32;
    procedure HandleMOV(pc: PBytecodeInstruction);
    procedure HandleSTORE(pc: PBytecodeInstruction);
    procedure HandleBinary(pc: PBytecodeInstruction);
    // Kept out of Run so FPC can hold pc in a register there (see Run).
    // The string ops and raises need managed temporaries, which would give
    // Run an implicit try/finally (a setjmp frame on every entry).
    procedure HandleStringOp(pc: PBytecodeInstruction; var BC: TBytecode);
    procedure HandlePrint(pc: PBytecodeInstruction);
    procedure WriteOutput(const Text: string; NewLine: Boolean);
    procedure RaiseStackOverflow();
    procedure RaiseNilCall();
    procedure RaiseJitStackOverflow();
    procedure PrepareJitContext(var BC: TBytecode);
    procedure FreeJitStack();
    procedure PushTryFrame(pc: PBytecodeInstruction);
    function EnterCall(pc: PBytecodeInstruction; var BC: TBytecode): PBytecodeInstruction;
    procedure RaiseNotImplemented(pc: PBytecodeInstruction);
    function IsA(const ClassVMTs: TVMTList; CurrentID, TargetID: Int32): Boolean; inline;
    function ClassIDOf(const ClassVMTs: TVMTList; Obj: Pointer): Int32;
    procedure DynCastOpcode(const ClassVMTs: TVMTList; const pc: PBytecodeInstruction);
    function GetVirtualMethod(const ClassVMTs: TVMTList; SelfPtr: Pointer; MethodIndex: Int32): PtrInt;

    { Increment the reference count for a managed value.
      Unified implementation via FPC's dynarray function, which works
      for strings, arrays, and classes alike since all share the same
      rc field offset (ptr - 2*SizeOf(SizeInt)). }
    procedure IncRef(Left: Pointer; BaseType: EExpressBaseType);

    { Decrement the reference count and free the allocation when rc reaches 0.
      Zeroes the caller's pointer after freeing. Dispatches by BaseType:
      - Arrays/strings → FPC RTL (handles freeing + nil)
      - Classes        → manual dec + FreeMem if zero (no virtual destructor;
                         the Collect path handles destructor dispatch) }
    procedure DecRef(var Left: Pointer; BaseType: EExpressBaseType);

    { Manage refcounts for a heap-slot overwrite (e.g. a[i] := newVal).
      Increments the new value's rc, decrements the old value's rc.
      Uses pointer identity — not value comparison — to detect self-assignment. }
    procedure ArrayRefcount(var Left: Pointer; Right: Pointer; BaseType: EExpressBaseType);

    procedure PushClosure(ClosureRec: Pointer);
    procedure RunThreadOpcode(pc: PBytecodeInstruction; var bc: TBytecode);
    // SetRunning: RunCode := VM_RUNNING, and still paused if it was
    procedure SetRunning();
    procedure Pause();
    procedure Resume();
    // At a jump back with RunCode not VM_RUNNING: waits out a pause, False if
    // that was all
    function MustStop(): Boolean;
    function NewObject(var BC: TBytecode; ClassID, Size: SizeInt): Pointer;
    procedure NewClassOpcode(pc: PBytecodeInstruction; var bc: TBytecode);
    procedure TransferArgsFromInterp(var Src: TInterpreter; var BC: TBytecode; ArgCount: Int32; var Held: TThreadHeldArgs);
    function CreateFFICallback(pc: PBytecodeInstruction; Lambda, CallbackType: Pointer): Pointer;
    property ProgramCounter: Int32 read GetProgramCounter write SetProgramCounter;
  end;



threadvar
  // VMTs of the program running on this thread (set by TInterpreter.Run).
  GActiveVMTs: ^TVMTList;
  // The exception that this thread is handling, or nil (Pascal's ExceptObject)
  GHandledException: Pointer;

// Releases the managed fields of a class instance by its runtime class, so a
// field declared in a subclass is released even when the object is freed
// through a variable of a parent type.
procedure XprFinalizeObject(Obj: Pointer);
procedure XprReleaseManaged(var P: Pointer; BaseType: EExpressBaseType; const Fields: TManagedFields; Index: Int32);

function XprReleaseObject(Obj: Pointer; Done: Boolean): Pointer;
function XprFreeBody(Obj: Pointer): PtrInt;
function XprMarkDestroyed(Obj: Pointer): Boolean;
function XprFinishDestroyed(Obj: Pointer): Pointer;

implementation

uses
  Math,
  xpr.Utils,
  xpr.Cycles,
  xpr.ffi,
  TypInfo
  {$IFNDEF xpr_DisableJIT},
    xpr.x64, JIT_x64
    {$IFDEF WINDOWS},
    Windows
    {$ENDIF}
    {$IFDEF UNIX},
    BaseUnix, Unix
    {$ENDIF}
    {$IFNDEF EXPRESS},
    SysConst, ctypes
    {$ENDIF}
  {$ENDIF};

{$IFNDEF xpr_DisableJIT}
const
  PROT_READ  = $1;
  PROT_WRITE = $2;
  PROT_EXEC  = $4;

  MAP_PRIVATE   = $0002;
  MAP_ANONYMOUS = $1000;
  MAP_FAILED    = Pointer(-1);
{$ENDIF}


{$DEFINE BASEPTR_0 := (BasePtr + pc^.Args[0].Data.Addr)}
{$DEFINE BASEPTR_1 := (BasePtr + pc^.Args[1].Data.Addr)}
{$DEFINE BASEPTR_2 := (BasePtr + pc^.Args[2].Data.Addr)}
{$DEFINE BASEPTR_3 := (BasePtr + pc^.Args[3].Data.Addr)}
{$DEFINE MEMBASE_0 := (MemBases[pc^.Args[0].Pos] + pc^.Args[0].Data.Addr)}
{$DEFINE MEMBASE_1 := (MemBases[pc^.Args[1].Pos] + pc^.Args[1].Data.Addr)}
{$DEFINE MEMBASE_2 := (MemBases[pc^.Args[2].Pos] + pc^.Args[2].Data.Addr)}
{$DEFINE MEMBASE_3 := (MemBases[pc^.Args[3].Pos] + pc^.Args[3].Data.Addr)}
{$DEFINE MEMBASE_4 := (MemBases[pc^.Args[4].Pos] + pc^.Args[4].Data.Addr)}

// Used within the copy-patch-JIT
{$DEFINE JIT_OFF0 := UInt32($BABE0000)}
{$DEFINE JIT_OFF1 := UInt32($BABE0001)}
{$DEFINE JIT_OFF2 := UInt32($BABE0002)}
{$DEFINE JIT_OFF3 := UInt32($BABE0003)}
{$DEFINE JITMASK_BASEPTR_0 := (BasePtr + JIT_OFF0)}
{$DEFINE JITMASK_BASEPTR_1 := (BasePtr + JIT_OFF1)}
{$DEFINE JITMASK_BASEPTR_2 := (BasePtr + JIT_OFF2)}
{$DEFINE JITMASK_BASEPTR_3 := (BasePtr + JIT_OFF3)}

{$DEFINE JIT_CONST0 := UInt32($CABE0000)}
{$DEFINE JIT_CONST1 := UInt32($CABE0001)}
{$DEFINE JITMASK_CONSTPTR_0 := (ConstPtr + JIT_CONST0)}
{$DEFINE JITMASK_CONSTPTR_1 := (ConstPtr + JIT_CONST1)}


// =============================================================================
// Internal FPC memory manager hooks
// We piggyback heavily on FPCs native refcounting for strings and arrays.
// It saves us writing a lot of garbage collection logic from scratch.
// =============================================================================

{$IFDEF EXPRESS}
// Compiled by Express: no FPC runtime to link against. The values are the
// running Express's own strings and arrays, so its own assignments keep the
// counts: a string slot is taken over by a local (released when it ends)
// or copied into one (counted up), then the local is let go raw.
procedure fpc_dynarray_incr_ref(p: Pointer);
begin
  if (p <> nil) and (PSizeInt(p - 2*SizeOf(SizeInt))^ > 0) then
    Inc(PSizeInt(p - 2*SizeOf(SizeInt))^);
end;

procedure fpc_dynarray_decr_ref(var p: Pointer; typeinfo: Pointer);
begin
  // an array of the script: its items are released by the script's own code
  if (p <> nil) and (PSizeInt(p - 2*SizeOf(SizeInt))^ > 0) then
  begin
    Dec(PSizeInt(p - 2*SizeOf(SizeInt))^);
    if PSizeInt(p - 2*SizeOf(SizeInt))^ = 0 then
      FreeMem(p - 2*SizeOf(SizeInt));
  end;
  p := nil;
end;

procedure fpc_ansistr_incr_ref(s: Pointer);
var h: AnsiString;
begin
  h := PAnsiString(@s)^;  // counted up
  PPointer(@h)^ := nil;   // and let go without counting down
end;

procedure fpc_ansistr_decr_ref(var s: Pointer);
var h: AnsiString;
begin
  PPointer(@h)^ := s;     // h owns the reference now, released at the end
  s := nil;
end;

procedure fpc_unicodestr_incr_ref(s: Pointer);
var h: UnicodeString;
begin
  h := PUnicodeString(@s)^;
  PPointer(@h)^ := nil;
end;

procedure fpc_unicodestr_decr_ref(var s: Pointer);
var h: UnicodeString;
begin
  PPointer(@h)^ := s;
  s := nil;
end;
{$ELSE}
procedure fpc_dynarray_incr_ref(p: Pointer);
  [external name 'FPC_DYNARRAY_INCR_REF'];

procedure fpc_dynarray_decr_ref(var p: Pointer; typeinfo: Pointer);
  [external name 'FPC_DYNARRAY_DECR_REF'];

procedure fpc_ansistr_incr_ref(s: Pointer);
  [external name 'FPC_ANSISTR_INCR_REF'];

procedure fpc_ansistr_decr_ref(var s: Pointer);
  [external name 'FPC_ANSISTR_DECR_REF'];

procedure fpc_unicodestr_incr_ref(s: Pointer);
  [external name 'FPC_UNICODESTR_INCR_REF'];

procedure fpc_unicodestr_decr_ref(var s: Pointer);
  [external name 'FPC_UNICODESTR_DECR_REF'];
{$ENDIF}

// Copy-on-write for literals only. Slot is the address of an AnsiString
// variable. A constant string (a literal from the string table, or a Pascal
// constant) gets its own copy; any other string, shared or not, is written
// in place as before.
procedure UniqueLiteralStr(Slot: Pointer); inline;
var
  S: Pointer;
begin
  S := PPointer(Slot)^;
  if (S <> nil) and XprStrIsConst(S) then
    UniqueString(PAnsiString(Slot)^);
end;

threadvar
  GDying:     Pointer; // objects to free, linked through their refcount words
  GReleasing: Boolean;

// a routine of its own: a threadvar takes a call, which Run stays free of
procedure NoteHandled(Obj: Pointer);
begin
  GHandledException := Obj;
end;

// Queues an object whose last reference is gone. The + 1 keeps its count from
// being 0, which a cycle collection would take for garbage.
procedure QueueDying(Obj: Pointer);
begin
  PSizeInt(Obj - 2*SizeOf(SizeInt))^ := SizeInt(GDying) + 1;
  GDying := Obj;
end;

function NextDying(): Pointer;
begin
  Result := GDying;
  GDying := Pointer(PSizeInt(Result - 2*SizeOf(SizeInt))^ - 1);
end;

// Frees an object whose last reference is gone, then those it alone kept.
// One after the other: a long list would overflow the stack if nested.
// Used where no script can run, so their Free is not called.
procedure XprDestroyObject(Obj: Pointer);
var
  Last: Pointer;
begin
  Last := GDying; // a release further out handles these
  QueueDying(Obj);
  if GReleasing then Exit;
  GReleasing := True;
  try
    while GDying <> Last do
    begin
      Obj := NextDying();
      XprFinalizeObject(Obj);
      FreeMem(Obj - 3*SizeOf(SizeInt));
    end;
  finally
    GReleasing := False;
  end;
end;

// Frees the objects that wait, up to one whose Free has to run: that is returned
function ReleaseDying(): Pointer;
var Obj: Pointer;
begin
  Result := nil;
  while (GDying <> nil) and (Result = nil) do
  begin
    Obj := NextDying();
    if XprFreeBody(Obj) <> -1 then
    begin
      PSizeInt(Obj - 2*SizeOf(SizeInt))^ := 1;
      Result := Obj;
    end else
    begin
      XprFinalizeObject(Obj);
      FreeMem(Obj - 3*SizeOf(SizeInt));
    end;
  end;
end;

// The same for a script: stops at an object whose class has a Free, and returns
// it with its count at 1. The script runs that, then calls again with Done set.
// (No try..finally, it costs too much here: the next call resets GReleasing.)
function XprReleaseObject(Obj: Pointer; Done: Boolean): Pointer;
begin
  Result := nil;
  if Done then
  begin
    if {$IFDEF CPU64}InterlockedDecrement64(PInt64(Obj - 2*SizeOf(SizeInt))^)
       {$ELSE}InterlockedDecrement(PLongInt(Obj - 2*SizeOf(SizeInt))^){$ENDIF} > 0 then
      Obj := nil; // its Free stored it somewhere: it lives on
  end
  else if XprFreeBody(Obj) <> -1 then
    Exit(Obj);

  GReleasing := True;
  if Obj <> nil then
  begin
    XprFinalizeObject(Obj);
    FreeMem(Obj - 3*SizeOf(SizeInt));
  end;
  Result := ReleaseDying();
  GReleasing := False;
end;

// In the size word of an object whose Destroy has run while references to it
// were left (Pascal: x.Free). It only waits for those to go.
const
  DESTROYED = -2;

// Code location of the Free of an object's runtime class, -1 if it has none
// that is still to run
function XprFreeBody(Obj: Pointer): PtrInt;
begin
  Result := -1;
  if (GActiveVMTs <> nil) and (PSizeInt(Obj - SizeOf(SizeInt))^ <> DESTROYED) then
    Result := GActiveVMTs^.Data[PSizeInt(Obj - 3*SizeOf(SizeInt))^].FreeAddr;
end;

// Before the Destroy of a Pascal object runs: it runs only once, however many
// references are left. False for an object that has none to run at once.
function XprMarkDestroyed(Obj: Pointer): Boolean;
var
  VMTIndex: SizeInt;
  VMT: TVirtualMethodTable;
begin
  Result := False;
  if GActiveVMTs = nil then Exit;
  VMTIndex := PSizeInt(Obj - 3*SizeOf(SizeInt))^;
  if (VMTIndex < 0) or (PSizeInt(Obj - SizeOf(SizeInt))^ = DESTROYED) then Exit;
  VMT := GActiveVMTs^.Data[VMTIndex];
  if not VMT.DestroyOnFree then Exit;
  if VMT.Cycles <> nil then TCycleHeap(VMT.Cycles).Remove(Obj);
  PSizeInt(Obj - SizeOf(SizeInt))^ := DESTROYED;
  Result := True;
end;

// After it: gives up what the object refers to, while its own memory stays for
// the references that are left. Returns an object whose Free has to run first.
function XprFinishDestroyed(Obj: Pointer): Pointer;
begin
  GReleasing := True;
  XprFinalizeObject(Obj);
  Result := ReleaseDying();
  GReleasing := False;
end;

procedure XprReleaseFields(Base: Pointer; const Fields: TManagedFields; First, Last: Int32); forward;

// Fields[Index] describes P; without one (Index -1) array items are not released.
procedure XprReleaseManaged(var P: Pointer; BaseType: EExpressBaseType; const Fields: TManagedFields; Index: Int32);
var
  k: SizeInt;
begin
  if P = nil then Exit;
  case BaseType of
    xtAnsiString:    fpc_ansistr_decr_ref(P);
    xtUnicodeString: fpc_unicodestr_decr_ref(P);
    xtArray:
      begin
        // header is [refcount][high] before the elements, as __array_setlength
        // builds it; a negative refcount marks a constant
        if PSizeInt(P - 2*SizeOf(SizeInt))^ > 0 then
        {$IFDEF CPU64}
          if InterlockedDecrement64(PInt64(P - 2*SizeOf(SizeInt))^) = 0 then
        {$ELSE}
          if InterlockedDecrement(PLongInt(P - 2*SizeOf(SizeInt))^) = 0 then
        {$ENDIF}
          begin
            if (Index >= 0) and (Fields[Index].ItemLast >= Fields[Index].ItemFirst) then
              for k := 0 to PSizeInt(P - SizeOf(SizeInt))^ do
                XprReleaseFields(P + k * Fields[Index].ItemSize, Fields, Fields[Index].ItemFirst, Fields[Index].ItemLast);
            FreeMem(P - 2*SizeOf(SizeInt));
          end;
      end;
    xtClass:
      begin
        {$IFDEF CPU64}
        if InterlockedDecrement64(PInt64(P - 2*SizeOf(SizeInt))^) <= 0 then
        {$ELSE}
        if InterlockedDecrement(PLongInt(P - 2*SizeOf(SizeInt))^) <= 0 then
        {$ENDIF}
          XprDestroyObject(P);
      end;
  end;
  P := nil;
end;

procedure XprReleaseFields(Base: Pointer; const Fields: TManagedFields; First, Last: Int32);
var
  k: Int32;
  n: SizeInt;
  Slot: PPointer;
begin
  for k := First to Last do
  begin
    if Fields[k].BaseType = xtRecord then // a static array
    begin
      for n := 0 to Fields[k].Count - 1 do
        XprReleaseFields(Base + Fields[k].Offset + n * Fields[k].ItemSize, Fields, Fields[k].ItemFirst, Fields[k].ItemLast);
      Continue;
    end;
    Slot := PPointer(Base + Fields[k].Offset);
    XprReleaseManaged(Slot^, Fields[k].BaseType, Fields, k);
  end;
end;

procedure XprFinalizeObject(Obj: Pointer);
var
  VMTIndex: SizeInt;
  VMT: TVirtualMethodTable;
begin
  if (Obj = nil) or (GActiveVMTs = nil) then Exit;
  VMTIndex := PSizeInt(Obj - 3*SizeOf(SizeInt))^;
  if (VMTIndex < 0) or (VMTIndex > GActiveVMTs^.High()) then Exit;
  VMT := GActiveVMTs^.Data[VMTIndex];
  if VMT = nil then Exit;
  if (VMT.Cycles <> nil) and (PSizeInt(Obj - SizeOf(SizeInt))^ <> DESTROYED) then
    TCycleHeap(VMT.Cycles).Remove(Obj);
  XprReleaseFields(Obj, VMT.ManagedFields, 0, VMT.ManagedCount - 1);
end;

{$I interpreter.functions.inc}


// =============================================================================
// Threading Support
// Handles spinning up a new OS thread running its own interpreter instance
// =============================================================================

type
  TThreadData = record
    Interp: ^TInterpreter;
    BC:     ^TBytecode;
    Held:   TThreadHeldArgs;
  end;
  PThreadData = ^TThreadData;

function XprThreadEntry(Data: Pointer): PtrInt;
var
  TD: PThreadData;
  i: Int32;
begin
  TD := PThreadData(Data);
  XprEnterVM(True);
  TD^.Interp^.RunSafe(TD^.BC^, False);
  XprClearCurrentContext(); // the interpreter is freed below
  // the exception the thread raised last (handled or reported) is its own
  if TD^.Interp^.CurrentException <> nil then
  begin
    TD^.Interp^.ReleaseException(TD^.Interp^.CurrentException);
    TD^.Interp^.CurrentException := nil;
  end;
  for i := 0 to High(TD^.Held) do
    XprReleaseManaged(TD^.Held[i].P, TD^.Held[i].BaseType, nil, -1);
  SetLength(TD^.Held, 0);
  TD^.Interp^.FreeJitStack();
  SetLength(TD^.Interp^.Data,             0);  // thread stack
  SetLength(TD^.Interp^.CallStack.Frames, 0);  // call stack
  SetLength(TD^.Interp^.TryStack.Frames,  0);  // try stack
  SetLength(TD^.Interp^.ArgStack.Data,    0);  // arg stack
  FreeMem(TD^.Interp);
  FreeMem(TD);
  XprLeaveVM();
  // Return, don't call EndThread: on Unix it detaches the thread, and the
  // script's ThreadJoin would then join a detached (maybe freed) thread.
  Result := 0;
end;

// ============================================================================
// Stack Implementations
// Basic fast array wrappers because using classes here would be too slow
// ============================================================================

procedure TArgStack.Init(ACapacity: SizeInt = 256);
begin
  SetLength(Data, ACapacity);
  Capacity := ACapacity;
  Count := 0;
end;

procedure TArgStack.Push(ref: Pointer);
begin
  if Count >= Capacity then
  begin
    Capacity := Max(Capacity * 2, 16);
    SetLength(Data, Capacity);
  end;
  Data[Count] := ref;
  Inc(Count);
end;

function TArgStack.Pop(): Pointer;
begin
  Dec(Count);
  Result := Data[Count];
end;

procedure TCallStack.Init(ACapacity: Int32 = 64);
begin
  SetLength(Frames, ACapacity);
  Capacity := ACapacity;
  Top := -1;
end;

procedure TCallStack.Push(ReturnAddr: Pointer; StackPtr, FrameBase: PByte; FuncHeaderPC: PtrUInt; ACallTop: Int32 = -2);
begin
  Inc(Top);
  if Top >= Capacity then
  begin
    Capacity := Capacity * 2;
    SetLength(Frames, Capacity);
  end;
  Frames[Top].ReturnAddress    := ReturnAddr;
  Frames[Top].StackPtr         := StackPtr;
  Frames[Top].FrameBase        := FrameBase;
  Frames[Top].FunctionHeaderPC := FuncHeaderPC;
  Frames[Top].CallTop          := ACallTop;
  Frames[Top].ArgCount         := -1;
end;

function TCallStack.Pop: TCallFrame;
begin
  Assert(Top >= 0, 'Call stack underflow');
  Result := Frames[Top];
  Dec(Top);
end;

function TCallStack.Peek: TCallFrame;
begin
  Assert(Top >= 0, 'Call stack underflow');
  Result := Frames[Top];
end;


// ============================================================================
// Interpreter Initialization and Teardown
// Setting up the virtual machine state
// ============================================================================

constructor TInterpreter.New(Emitter: TBytecodeEmitter; StartPos: PtrUInt; Opt:EOptimizerFlags);
var
  i,j: Int32;
begin
  //stackptr = after global allocations
  //baseptr  = Data[0]
  StackInit(Emitter.Stack, Emitter.UsedStackSize);

  CallStack.Init(MAX_RECURSION_DEPTH);
  ArgStack.Init(4096);
  TryStack.Init();

  RecursionDepth := 0;
  ProgramStart   := StartPos;
  FillByte(JitCtx, SizeOf(JitCtx), 0);
  JitHasCalls := False;
  JitAltStack := nil;
  JitFaultTable := nil;
  JitFaultCount := 0;
  JitOpCount := 0;
  JitOpsKept := 0;
  JitHeapUsed := 0;
  ErrorTraceCount := 0;
  ErrorTraceOf := nil;
  OnOutput := nil;
  OnRuntimeError := nil;
  PauseRequested := False;
  StopRequested  := False;
  Root           := nil;
  IsCallback     := False;
  InNativeCall   := False;
  CallbackError  := nil;

  IsThread := False;

  GlobalBase := @Data[0];
end;

constructor TInterpreter.NewForThread(MainInterp: TInterpreter; EntryPC: Int32; BCSize: Int32; ThreadStackSize: SizeInt = THREAD_STACK_SIZE);
begin
  // Fresh stack for the thread's own frames
  SetLength(Data, ThreadStackSize);
  //FillByte(Data[0], ThreadStackSize, 0);

  // BasePtr points into the MAIN thread's stack for global access
  // StackPtr starts at zero offset — no globals owned here
  BasePtr  := MainInterp.BasePtr;      // locals live here in main thread
  StackPtr := @Data[0];                // thread-local stack starts fresh
  GlobalTop := StackPtr;
  GlobalBase := MainInterp.GlobalBase; // Global variables

  CallStack.Init(32);
  TryStack.Init(32);
  ArgStack.Init(32);

  RecursionDepth := 0;
  RunCode := VM_EXCEPTION;
  FillByte(JitCtx, SizeOf(JitCtx), 0); // set by the thread's own first Run
  JitHasCalls := MainInterp.JitHasCalls;
  JitAltStack := nil;                  // a stack of its own, made on first Run
  JitInterpEntry := MainInterp.JitInterpEntry;
  JitFaultTable  := nil;               // the main interpreter's
  ErrorTraceCount := 0;
  ErrorTraceOf    := nil;
  OnOutput        := MainInterp.OnOutput;
  OnRuntimeError  := MainInterp.OnRuntimeError;
  PauseRequested  := False;
  StopRequested   := False;
  Root            := MainInterp.Root;
  IsCallback      := False;
  InNativeCall    := False;
  CallbackError   := nil;

  ProgramStart := EntryPC;
  ProgramBase  := MainInterp.ProgramBase;
  ProgramCounter := EntryPC;

  JumpTable      := MainInterp.JumpTable;   // read-only, safe to share
  hot_condition  := MainInterp.hot_condition;
  HasCreatedJIT  := MainInterp.HasCreatedJIT;
  // A thread starts with no exception of its own. Sharing the spawner's
  // took no reference, so either side could free it under the other.
  CurrentException := nil;
  NativeTemplates  := MainInterp.NativeTemplates;

  IsThread       := True;

  // Push a sentinel call frame
  CallStack.Push(nil, StackPtr, BasePtr, ProgramStart);
end;

procedure TInterpreter.Free(var BC: TBytecode);
begin
  if Self.CurrentException <> nil then
  begin
    Self.ReleaseException(Self.CurrentException);
    Self.CurrentException := nil;
  end;

  {$IFNDEF xpr_DisableJIT}
  Self.FreeJIT(BC);
  {$ENDIF}
  Self.FreeJitStack();
end;

{$IFNDEF xpr_DisableJIT}
{$I interpreter.jitcode.inc}
{$ENDIF}

procedure TInterpreter.StackInit(Stack: TStackArray; StackPos: SizeInt);
begin
  SetLength(Data, STACK_SIZE);
  if Length(Stack) > 0 then
    Move(Stack[0], Data[0], Min(STACK_SIZE, Length(Stack)));

  BasePtr  := @Data[0];
  StackPtr := @Data[0] + StackPos;
  GlobalTop := StackPtr;
end;


// ============================================================================
// State tracking and basic memory access
// ============================================================================

function TInterpreter.GetProgramCounter(): Int32;
begin
  Result := (PtrUInt(Self.ProgramRawLocation)-PtrUInt(Self.ProgramBase)) div SizeOf(TBytecodeInstruction);
end;

procedure TInterpreter.SetProgramCounter(pc: Int32);
begin
  Self.ProgramRawLocation := Pointer(PtrUInt(Self.ProgramBase) + pc * SizeOf(TBytecodeInstruction));
end;

function TInterpreter.Global(offset: PtrUInt): Pointer;
begin
  Result := GlobalBase + offset;
end;

function TInterpreter.AsString(): string;
var i,i32: Int32; i64: Int64; p: PtrInt;
begin
  Result := '';
  // Debug dumping code, mostly disabled these days unless things get real bad
  (*
  i := 0;
  for p:=PtrInt(Self.BasePtr) to PtrInt(Self.StackPtr)-1 do
  begin
    if i mod 4 = 0 then begin
      Result += '>>> BasePtr+'+IntToStr(i) + ' ('+IntToStr(p)+'): ';
      Move(Pointer(p)^, i32, 4);
      Result += ' (i32 = '+IntTostr(i32) +')';
    end;

    if i mod 8 = 0 then begin
      Move(Pointer(p)^, i64, 8);
      Result += ' (i64 = '+IntTostr(i64) +')';
    end;

    if i mod 4 = 0 then Result += LineEnding;
    Inc(i);
  end;
  *)
end;


// =============================================================================
// Memory Management & Refcounting
// We need to make sure arrays and strings are handled carefully here so they
// don't leak or blow up. FPC's built-in tools help a lot.
// =============================================================================

procedure TInterpreter.IncRef(Left: Pointer; BaseType: EExpressBaseType);
var rc: SizeInt;
begin
  (*
    Note: strings in FPC are VERY different from dynarray, so special care must
    be taken at all times.
  *)
  if Left = nil then Exit;

  case BaseType of
    xtAnsiString:
      fpc_ansistr_incr_ref(Left);

    xtUnicodeString:
      fpc_unicodestr_incr_ref(Left);

    xtArray:
      fpc_dynarray_incr_ref(Left);

    xtClass:
      begin
        {$IFDEF CPU64}
        rc := InterlockedIncrement64(PInt64(Left - 2*SizeOf(SizeInt))^);
        {$ELSE}
        rc := InterlockedIncrement(PLongInt(Left - 2*SizeOf(SizeInt))^);
        {$ENDIF}
        if rc <= 0 then
        begin
          FreeMem(Pointer(PtrUInt(Left) - 3*SizeOf(SizeInt)));
          Left := nil;
        end;
      end;
  end;
end;

procedure TInterpreter.DecRef(var Left: Pointer; BaseType: EExpressBaseType);
var rc: SizeInt;
begin
  if Left = nil then Exit;
  case BaseType of
    xtAnsiString:
      fpc_ansistr_decr_ref(Left);

    xtUnicodeString:
      fpc_unicodestr_decr_ref(Left);

    xtArray:
      fpc_dynarray_decr_ref(Left, nil);

    xtClass:
      begin
        {$IFDEF CPU64}
        rc := InterlockedDecrement64(PInt64(Left - 2*SizeOf(SizeInt))^);
        {$ELSE}
        rc := InterlockedDecrement(PLongInt(Left - 2*SizeOf(SizeInt))^);
        {$ENDIF}
        if rc <= 0 then
        begin
          XprDestroyObject(Left);
          Left := nil;
        end;
      end;
  end;
end;

procedure TInterpreter.ArrayRefcount(var Left: Pointer; Right: Pointer; BaseType: EExpressBaseType);
begin
  { Pointer identity check: if Left and Right already point to the same
    allocation, nothing changes. This covers both the self-assignment case
    (a[i] := a[i]) and nil := nil. }
  if Left = Right then Exit;

  { IncRef the incoming value first. This order matters: if an exception
    occurs between IncRef and DecRef (theoretically), the new value is
    protected. More importantly, for the case Right=nil, we skip IncRef
    and only DecRef the outgoing value. }
  if Right <> nil then
    IncRef(Right, BaseType);

  if Left <> nil then
    DecRef(Left, BaseType);

  { DecRef zeroes Left if it freed the allocation. For the non-freed case
    (rc > 1 after decrement), Left still holds the old value — but that's
    fine because the bcMOV/store that follows ArrayRefcount will overwrite
    the slot with Right immediately. }
end;


// =============================================================================
// OOP, Classes, Casting and VMTs
// Dynamic class casting and VMT lookups for method resolution
// =============================================================================

function TInterpreter.IsA(const ClassVMTs: TVMTList; CurrentID, TargetID: Int32): Boolean;
var
  i: Int32;
begin
  for i := 0 to High(ClassVMTs.Data[CurrentID].Interfaces) do
    if ClassVMTs.Data[CurrentID].Interfaces[i] = TargetID then Exit(True);

  // This loop walks up the inheritance chain using the ParentID from the VMT.
  while CurrentID <> -1 do // -1 indicates no parent (base class)
  begin
    if CurrentID = TargetID then Exit(True);
    CurrentID := ClassVMTs.Data[CurrentID].ParentID;
  end;
  Result := False;
end;

// The class of an object that is not nil. A constant object (xpr.ConstObject)
// has none, and asking for it is a mistake.
function TInterpreter.ClassIDOf(const ClassVMTs: TVMTList; Obj: Pointer): Int32;
var VMTIndex: SizeInt;
begin
  VMTIndex := PSizeInt(Obj - 3*SizeOf(SizeInt))^;
  if VMTIndex < 0 then
    raise EXprInvalidCast.Create('Invalid class cast: a constant address is an object of no class');
  Result := ClassVMTs.Data[VMTIndex].SelfID;
end;

procedure TInterpreter.DynCastOpcode(const ClassVMTs: TVMTList; const pc: PBytecodeInstruction);
var
  DestAddr: PtrInt;
  SourcePtr: Pointer;
  ActualClassID, TargetClassID: Integer;
begin
  // Args from Instruction^: [DestVar], [SourceVar], [TargetClassID]
  DestAddr      := PtrInt(MEMBASE_0);
  SourcePtr     := PPointer(MEMBASE_1)^;
  TargetClassID := pc^.Args[2].Data.i32;

  if SourcePtr = nil then
  begin
    PPointer(DestAddr)^ := nil;
    Exit;
  end;

  ActualClassID := ClassIDOf(ClassVMTs, SourcePtr);

  if IsA(ClassVMTs, ActualClassID, TargetClassID) then
  begin
    PPointer(DestAddr)^ := SourcePtr;
    IncRef(SourcePtr, xtClass); // produces a new reference
  end else
  begin
    // Failure: The cast is invalid. Raise a runtime error.
    raise EXprInvalidCast.Create(
      Format('Invalid class cast: cannot cast an object of class %s to %s',
        [ClassVMTs.Data[ActualClassID].Name, ClassVMTs.Data[TargetClassID].Name])
    );
  end;
end;

function TInterpreter.GetVirtualMethod(const ClassVMTs: TVMTList; SelfPtr: Pointer; MethodIndex: Int32): PtrInt;
var
  VMTIndex: Int32;
begin
  SelfPtr := Pointer(SelfPtr^);

  // Safety check: calling a method on a nil object.
  if SelfPtr = nil then
    raise EXprNilCall.Create('Access violation: method call on a nil object');

  VMTIndex := SizeInt(((SelfPtr-SizeOf(Pointer)*3))^);
  if (VMTIndex < 0) or (VMTIndex > ClassVMTs.High()) then
    raise RuntimeError.Create('Invalid Class ID found in object: '+IntTostr(VMTIndex));

  Result := ClassVMTs.Data[VMTIndex].Methods[MethodIndex];
  if Result = -1 then
    raise EXprAbstractCall.Create('Abstract method called or invalid VMT');
end;


// =============================================================================
// External calls, FFI and Closures
// Bridging the gap between our VM and the outside world
// =============================================================================

procedure TInterpreter.CallExternal(FuncPtr: Pointer; ArgCount: UInt16; hasReturn: Boolean);
begin
  if (ArgCount > 0) then
  begin
    if hasReturn then
      TExternalFunc(FuncPtr)(@ArgStack.Data[1 + (ArgStack.Count - ArgCount)], ArgStack.Data[ArgStack.Count-ArgCount])
    else
      TExternalProc(FuncPtr)(@ArgStack.Data[ArgStack.Count - ArgCount]);

    ArgStack.Count -= ArgCount;
  end
  else
    TExternalProc(FuncPtr)(nil);
end;

procedure TInterpreter.PushClosure(ClosureRec: Pointer);
type TClosureRec = packed record Func: Pointer; Size: SizeInt; Refs: array of Pointer; end;
var
  i: Int32;
begin
  for i:=0 to High(TClosureRec(ClosureRec^).Refs) do
    Self.ArgStack.Push(TClosureRec(ClosureRec^).Refs[i]);
end;

procedure TInterpreter.TransferArgsFromInterp(var Src: TInterpreter; var BC: TBytecode; ArgCount: Int32; var Held: TThreadHeldArgs);
{ Moves the spawn's arguments from Src's ArgStack into this (thread)
  interpreter. The callee's prologue (the bcPOP/bcPOPH run after its
  bcNEWFRAME) says how each argument is taken:
    bcPOP  copies Args[0] bytes, so the value is copied at its real size into
           the thread's own stack; a managed value gets an extra reference,
           released when the thread ends, so the spawner may drop its own
           before the thread has taken one.
    bcPOPH takes the address itself (captures, ref parameters), so the
           pointer is passed through unchanged and writes are shared.
  Prologue pops run last argument first. }
var
  i, k, n, base: Int32;
  SrcPtr: Pointer;
  pc: PBytecodeInstruction;
  Pops: array of PBytecodeInstruction;
  sz: SizeInt;
  bt: EExpressBaseType;
begin
  // find the callee's prologue
  SetLength(Pops, 0);
  k := Self.ProgramStart;
  while (k < BC.Code.Size) and (k <= Self.ProgramStart + 1) and (BC.Code.Data[k].Code <> bcNEWFRAME) do
    Inc(k);
  if (k < BC.Code.Size) and (BC.Code.Data[k].Code = bcNEWFRAME) then
  begin
    Inc(k);
    n := 0;
    while (k < BC.Code.Size) and (Length(Pops) < ArgCount) and (n < 8*ArgCount + 16) do
    begin
      pc := @BC.Code.Data[k];
      if pc^.Code in [bcPOP, bcPOPH] then
      begin
        SetLength(Pops, Length(Pops) + 1);
        Pops[High(Pops)] := pc;
      end
      else if pc^.Code in [bcIncTry, bcRET, bcRET_RAISE, bcNEWFRAME] then
        Break;
      Inc(k); Inc(n);
    end;
  end;

  if ArgCount > ArgStack.Capacity then
    ArgStack.Init(ArgCount);

  base := Src.ArgStack.Count - ArgCount;
  for i := 0 to ArgCount - 1 do
  begin
    SrcPtr := Src.ArgStack.Data[base + i];

    if Length(Pops) = ArgCount then
      pc := Pops[ArgCount - 1 - i]
    else
      pc := nil; // prologue not recognized: fall back to an 8-byte copy

    if (pc <> nil) and (pc^.Code = bcPOPH) then
    begin
      ArgStack.Data[i] := SrcPtr;
      Continue;
    end;

    if pc <> nil then sz := pc^.Args[0].Data.Addr else sz := 8;
    if PtrUInt(StackPtr - @Data[0]) + PtrUInt(sz) + 8 > PtrUInt(Length(Data)) then
      raise RuntimeError.CreateFmt('Thread arguments do not fit in the thread stack (%d KB)', [Length(Data) div 1024]);

    Move(SrcPtr^, StackPtr^, sz);
    ArgStack.Data[i] := StackPtr;

    if pc <> nil then
    begin
      bt := pc^.Args[1].BaseType;
      if (bt in [xtAnsiString, xtUnicodeString, xtArray, xtClass]) and (PPointer(StackPtr)^ <> nil) then
      begin
        Self.IncRef(PPointer(StackPtr)^, bt);
        SetLength(Held, Length(Held) + 1);
        Held[High(Held)].P := PPointer(StackPtr)^;
        Held[High(Held)].BaseType := bt;
      end;
    end;

    StackPtr += (sz + 7) and not SizeInt(7);
  end;
  ArgStack.Count := ArgCount;
  Src.ArgStack.Count -= ArgCount;
end;

function TInterpreter.CreateFFICallback(pc: PBytecodeInstruction; Lambda, CallbackType: Pointer): Pointer;
var
  left, right: Pointer;
begin
  Left  := Pointer(MEMBASE_0);  // pointer TO closure record
  Right := PXprCallbackTypeInfo(pc^.Args[1].Data.Addr);

  // a function with a calling convention: Left points to its code address
  if PXprCallbackTypeInfo(Right)^.Shared then
    Exit(XprSharedCallback(PPtrInt(Left)^, Right));

  // Pass the Lambda record 'Left' directly!
  Right := XprCreateClosureFromTypeInfo(Left, Right);

  if Right <> nil then
  begin
    XprRegisterClosure(Right);
    Result := PXprClosureData(Right)^.FFIFuncPtr;
  end else
    Result := nil;
end;


// =============================================================================
// Exceptions & Stack Traces
// Handlers for when things go terribly wrong
// =============================================================================

function TInterpreter.BuildStackTraceString(const BC: TBytecode): string;
var
  i: Integer;
  Frame: TCallFrame;
  CurrentFuncHeaderPC, CallSitePC: PtrUInt;
  FuncName, LineInfo: string;
begin
  Result := 'Stack Trace:' + LineEnding;

  // --- Step 1: The current, failing function ---
  if CallStack.Top < 0 then
    FuncName := ''
  else
  begin
    CurrentFuncHeaderPC := CallStack.Peek.FunctionHeaderPC;

    // Get the name from the header and the line info from the actual error location.
    if BC.Code.Data[CurrentFuncHeaderPC].Code = bcNOOP then
      FuncName := BC.StringTable[BC.Code.Data[CurrentFuncHeaderPC].Args[0].Data.Addr]
    else
      FuncName := '<Unknown Function>';
  end;

  LineInfo := BC.Docpos.Data[Self.ProgramCounter].ToString();
  Result += Format('  at  %s (%s) [pc=%d]', [FuncName, LineInfo, Self.ProgramCounter]) + LineEnding;

  // --- Step 2: Walk the rest of the call stack for the callers ---
  for i := CallStack.Top downto 1 do
  begin
    Frame := CallStack.Frames[i];
    if Frame.ReturnAddress = nil then Exit; // a callback: called by native code

    // The function name is directly available from the stored header PC.
    FuncName := BC.StringTable[BC.Code.Data[CallStack.Frames[i-1].FunctionHeaderPC].Args[0].Data.Addr];

    // The location of the call is the instruction *before* the return address.
    CallSitePC := (PtrUInt(Frame.ReturnAddress) - PtrUInt(@BC.Code.Data[0])) div SizeOf(TBytecodeInstruction);
    LineInfo := BC.Docpos.Data[CallSitePC].ToString();

    Result += Format('  from %s (%s) [pc=%d]', [FuncName, LineInfo, CallSitePC]) + LineEnding;
  end;

  Frame := CallStack.Frames[0];
  if Frame.ReturnAddress <> nil then
  begin
    FuncName := '';
    CallSitePC := (PtrUInt(Frame.ReturnAddress) - PtrUInt(@BC.Code.Data[0])) div SizeOf(TBytecodeInstruction);
    LineInfo := BC.Docpos.Data[CallSitePC].ToString();

    Result += Format('  from (%s) [pc=%d]', [LineInfo, CallSitePC]) + LineEnding;
  end;
end;

// CurrentException was raised at Loc
procedure TInterpreter.TraceRaise(Loc: PBytecodeInstruction);
begin
  if (CurrentException <> nil) and (CurrentException = ErrorTraceOf) then Exit;
  ErrorTraceOf    := CurrentException;
  ErrorTrace[0]   := Loc;
  ErrorTraceCount := 1;
end;

// ... and left the function called at Loc
procedure TInterpreter.TraceCall(Loc: PBytecodeInstruction);
begin
  if (Loc = nil) or (Loc^.Code = bcNOOP) then Exit; // not a call in the script
  if ErrorTraceCount <= High(ErrorTrace) then
    ErrorTrace[ErrorTraceCount] := Loc;
  Inc(ErrorTraceCount);
end;

// Run ended with an error: it raised, or left a function by its RET_RAISE,
// which has popped the frame. (Not done in Run: a few more calls there made
// scripts up to 15% slower.)
procedure TInterpreter.TraceExit();
begin
  if (PBytecodeInstruction(ProgramRawLocation)^.Code = bcRET_RAISE) and (CallStack.Top + 1 <= High(CallStack.Frames)) then
    TraceCall(CallStack.Frames[CallStack.Top + 1].ReturnAddress)
  else
    TraceRaise(ProgramRawLocation);
end;

// The function the instruction is in, '' for top-level code. Every function
// starts with a NOOP that has its name, and all of them are behind the
// top-level code.
function TInterpreter.FunctionNameAt(const BC: TBytecode; pc: PtrInt): string;
begin
  Result := '';
  while pc >= 0 do
  begin
    if (BC.Code.Data[pc].Code = bcNOOP) and (BC.Code.Data[pc].nArgs = 1) and
       (BC.Code.Data[pc].Args[0].BaseType = xtString) then
      Exit(BC.StringTable[BC.Code.Data[pc].Args[0].Data.Addr]);
    Dec(pc);
  end;
end;

// The calls from the error out, a line for each
function TInterpreter.ErrorTraceString(const BC: TBytecode): string;
var
  i: Int32;
  pc: PtrInt;
  Name: string;
begin
  Result := '';
  for i := 0 to Min(ErrorTraceCount, Length(ErrorTrace)) - 1 do
  begin
    pc   := (PtrUInt(ErrorTrace[i]) - PtrUInt(@BC.Code.Data[0])) div SizeOf(TBytecodeInstruction);
    Name := FunctionNameAt(BC, pc);
    if Name <> '' then Name += ' ';
    if i = 0 then Result += 'from ' else Result += '  at ';
    Result += Name + '(' + BC.Docpos.Data[pc].ToString() + ') [pc=' + IntToStr(pc) + ']' + LineEnding;
  end;
  if ErrorTraceCount > Length(ErrorTrace) then
    Result += '  ... and ' + IntToStr(ErrorTraceCount - Length(ErrorTrace)) + ' more calls' + LineEnding;
end;

// For an interpreter that runs inside compiled code (JitRunInterpreted): makes
// the handler of the innermost try the next to run. False when there is none
// above Floor; the exception is then the compiled caller's to handle.
// The same as in RunSafe.
function TInterpreter.UnwindTo(Floor: Int32; var BC: TBytecode): Boolean;
var
  TryFrame: TCallFrame;
  i: Int32;
begin
  repeat
    if TryStack.Top <= Floor then Exit(False);
    TryFrame := TryStack.Pop();
  until (Self.RunCode <> VM_SOFT_STOP) or
        (BC.Code.Data[PtrUInt(TryFrame.ReturnAddress)].Code <> bcGET_EXCEPTION) or
        (Self.HaltRequested and (TryFrame.FunctionHeaderPC = 1));
  if Self.RunCode = VM_SOFT_STOP then Self.SoftStopPending := True;

  if (TryFrame.CallTop >= -1) and (TryFrame.CallTop < CallStack.Top) then
  begin
    for i := CallStack.Top downto TryFrame.CallTop + 1 do
      TraceCall(CallStack.Frames[i].ReturnAddress);
    Dec(RecursionDepth, CallStack.Top - TryFrame.CallTop);
    CallStack.Top := TryFrame.CallTop;
  end;

  StackPtr := TryFrame.StackPtr;
  BasePtr  := TryFrame.FrameBase;
  if TryFrame.ArgCount >= 0 then
    ArgStack.Count := TryFrame.ArgCount;
  ProgramCounter := PtrUInt(TryFrame.ReturnAddress);
  Result := True;
end;

(*
  A native error (an FPC exception from the VM, the JIT or a native routine)
  becomes a script exception of the matching class: EDivByZero,
  EAccessViolation, ... (all ENativeError), or ERangeError. A kind whose
  template is not declared falls back to ENativeError.
  When it left a native function (at Loc) in which a callback failed, the
  callback's own exception is raised instead.
*)
procedure TInterpreter.TranslateNativeException(const FpcException: Exception; Loc: PBytecodeInstruction);
var
  Kind: ENativeErrorKind;
  Template: Pointer;
begin
  InNativeCall := False;
  if CallbackError <> nil then
  begin
    RaiseCallbackError(Loc);
    Exit;
  end;

  if FpcException is EDivByZero then                 Kind := nekDivByZero
  else if FpcException is EAccessViolation then      Kind := nekAccessViolation
  else if FpcException is EXprNilCall then           Kind := nekAccessViolation
  else if FpcException is EInvalidCast then          Kind := nekInvalidCast
  else if FpcException is EXprInvalidCast then       Kind := nekInvalidCast
  else if FpcException is EIntOverflow then          Kind := nekIntOverflow
  else if FpcException is EStackOverflow then        Kind := nekStackOverflow
  else if FpcException is EXprStackOverflow then     Kind := nekStackOverflow
  else if FpcException is EOutOfMemory then          Kind := nekOutOfMemory
  else if FpcException is EConvertError then         Kind := nekConvert
  else if FpcException is EAbstractError then        Kind := nekAbstract
  else if FpcException is EXprAbstractCall then      Kind := nekAbstract
  else if FpcException is ERangeError then           Kind := nekRange
  else                                               Kind := nekGeneric;

  Template := Self.NativeTemplates[Kind];
  if Template = nil then
    Template := Self.NativeTemplates[nekGeneric];
  RaiseFromTemplate(Template, FpcException.Message);
end;

// Callback has failed inside the native function this interpreter is in. The
// function goes on, and may call back again: the first error is the one kept.
procedure TInterpreter.KeepCallbackError(var Callback: TInterpreter);
var i: Int32;
begin
  if CallbackError <> nil then
    Callback.ReleaseException(Callback.CurrentException)
  else
  begin
    CallbackError := GetMem(SizeOf(TCallbackError));
    CallbackError^.Obj        := Callback.CurrentException;
    CallbackError^.TraceCount := Callback.ErrorTraceCount;
    for i := 0 to High(ErrorTrace) do
      CallbackError^.Trace[i] := Callback.ErrorTrace[i];
  end;
  Callback.CurrentException := nil;
  Callback.ErrorTraceOf     := nil;
end;

// Makes it the current exception, with its trace. Loc: the native call
procedure TInterpreter.RaiseCallbackError(Loc: PBytecodeInstruction);
var i: Int32;
begin
  if CurrentException <> nil then
    ReleaseException(CurrentException);
  CurrentException := CallbackError^.Obj;
  ErrorTraceOf     := CurrentException;
  ErrorTraceCount  := CallbackError^.TraceCount;
  for i := 0 to High(ErrorTrace) do
    ErrorTrace[i] := CallbackError^.Trace[i];
  FreeMem(CallbackError);
  CallbackError := nil;
  TraceCall(Loc);
end;

procedure TInterpreter.DropCallbackError();
begin
  ReleaseException(CallbackError^.Obj);
  FreeMem(CallbackError);
  CallbackError := nil;
end;

(*
  Drops the interpreter's reference to an exception object. The native DecRef
  frees class memory without finalizing fields, so when this is the last
  reference, release Message first: it is the first field of every
  Exception subclass. Without this each range error leaked its message.
*)
procedure TInterpreter.ReleaseException(var Obj: Pointer);
begin
  if Obj = nil then Exit;
  if Obj = ErrorTraceOf then ErrorTraceOf := nil; // handled
  if PSizeInt(Obj - 2*SizeOf(SizeInt))^ <= 1 then
    PAnsiString(Obj)^ := '';
  Self.DecRef(Obj, xtClass);
end;

// Drops one of several references, so Obj stays
procedure TInterpreter.DropReference(Obj: Pointer);
begin
  if Obj <> nil then Self.DecRef(Obj, xtClass);
end;

(*
  Makes a fresh exception object of the template's class (ENativeError,
  ERangeError) and makes it the current exception. The template itself is
  never handed out: sharing it let a second native error inside a handler
  overwrite the outer E.Message, and its refcount was never balanced.
  Only the header is copied; fields other than Message start zeroed, which
  is all the built-in templates have.
*)
procedure TInterpreter.RaiseFromTemplate(Template: Pointer; const Message: string);
const
  HDR = 3 * SizeOf(SizeInt); // [VMT index][refcount][size] precede the fields
var
  Obj: Pointer;
  Size: SizeInt;
begin
  if Template = nil then Exit;

  Size := PSizeInt(Template - SizeOf(SizeInt))^;
  Obj  := AllocMem(Size);
  Move((Template - HDR)^, Obj^, HDR);
  Inc(Obj, HDR);
  PSizeInt(Obj - 2*SizeOf(SizeInt))^ := 1; // owned by CurrentException
  PAnsiString(Obj)^ := Message;

  if Self.CurrentException <> nil then
    Self.ReleaseException(Self.CurrentException);
  Self.CurrentException := Obj;
end;

function TInterpreter.GetCurrentExceptionString(): string;
begin
  if Self.CurrentException <> nil then
    Result := PAnsiString(Self.CurrentException)^
  else
    Result := 'Interrupted with no exception handling (82526289)';
end;

procedure TInterpreter.WriteExceptionStr(ToExceptionClass: Pointer; Message: string);
begin
  if ToExceptionClass <> nil then
    PAnsiString(ToExceptionClass)^ := Message;
end;


// =============================================================================
// Opcode Helpers
// Minor handlers pulled out to keep the main run loop slightly cleaner
// =============================================================================

//XXX: strings store len, delphi everything is len, keep in mind
//     FPC stores .High for dynarray, .Len for strings
//     Pascal world is a mess of compatibility layers, no uniform agreement.
function TInterpreter.BoundsCheck(pc: PBytecodeInstruction): Int32;
var
  Arr: Pointer;
  Index, High: PtrInt;
begin
  Result := 0;
  arr := PPointer(MEMBASE_0)^;

  if arr = nil then
  begin
    Self.RaiseFromTemplate(PPointer(MEMBASE_2)^, 'Out of range, array is empty!');
    Exit(1);
  end;

  case BaseIntType(pc^.Args[1].BaseType) of
    xtInt8:   Index := PInt8(Pointer(MEMBASE_1))^;
    xtInt16:  Index := PInt16(Pointer(MEMBASE_1))^;
    xtInt32:  Index := PInt32(Pointer(MEMBASE_1))^;
    xtInt64:  Index := PInt64(Pointer(MEMBASE_1))^;
    xtUInt8:  Index := PUInt8(Pointer(MEMBASE_1))^;
    xtUInt16: Index := PUInt16(Pointer(MEMBASE_1))^;
    xtUInt32: Index := PUInt32(Pointer(MEMBASE_1))^;
    xtUInt64: Index := PUInt64(Pointer(MEMBASE_1))^;
    else
      raise Exception.Create('Impossible illegal index-operand');
  end;

  // Strings store their Length where arrays store High.
  High := TArrayRec((arr-SizeOf(SizeInt)*2)^).High;
  if pc^.Args[0].BaseType in XprStringTypes then
    Dec(High);

  // Negative also catches UInt64 indexes >= 2^63.
  if (Index < 0) or (Index > High) then
  begin
    Self.RaiseFromTemplate(PPointer(MEMBASE_2)^, Format('Out of range: Index=%d for Array[0..%d]', [Index, High]));
    Exit(1);
  end;
end;

procedure TInterpreter.HandleMOV(pc: PBytecodeInstruction);
begin
  // No base types should be handled here, this is assignment between equal datasizes
  // Again: MEMBASE_0 and MEMBASE_1 must be same size, or MEMBASE_0 larger than MEMBASE_1.
  // Third argument is the datasize.
  case pc^.Args[0].BaseType of
    xtDouble:
      case pc^.Args[1].BaseType of
         xtInt8:   PFloat64(MEMBASE_0)^ := PInt8(MEMBASE_1)^;
         xtUInt8:  PFloat64(MEMBASE_0)^ := PUInt8(MEMBASE_1)^;
         xtInt16:  PFloat64(MEMBASE_0)^ := PInt16(MEMBASE_1)^;
         xtUInt16: PFloat64(MEMBASE_0)^ := PUInt16(MEMBASE_1)^;
         // Bool/Char sources were no-ops here (the JIT converted them)
         xtBool:        PFloat64(MEMBASE_0)^ := PUInt8(MEMBASE_1)^;
         xtAnsiChar:    PFloat64(MEMBASE_0)^ := PUInt8(MEMBASE_1)^;
         xtUnicodeChar: PFloat64(MEMBASE_0)^ := PUInt16(MEMBASE_1)^;
       end;
    xtSingle:
       case pc^.Args[1].BaseType of
         xtInt8:   PFloat32(MEMBASE_0)^ := PInt8(MEMBASE_1)^;
         xtUInt8:  PFloat32(MEMBASE_0)^ := PUInt8(MEMBASE_1)^;
         xtInt16:  PFloat32(MEMBASE_0)^ := PInt16(MEMBASE_1)^;
         xtUInt16: PFloat32(MEMBASE_0)^ := PUInt16(MEMBASE_1)^;
         // Bool/Char sources were no-ops here (the JIT converted them)
         xtBool:        PFloat32(MEMBASE_0)^ := PUInt8(MEMBASE_1)^;
         xtAnsiChar:    PFloat32(MEMBASE_0)^ := PUInt8(MEMBASE_1)^;
         xtUnicodeChar: PFloat32(MEMBASE_0)^ := PUInt16(MEMBASE_1)^;
       end;
    else
      Move(MEMBASE_1^, MEMBASE_0^, pc^.Args[2].Data.i32);
  end;
end;

procedure TInterpreter.HandleSTORE(pc: PBytecodeInstruction);
begin
  // No base types should be handled here, this is assignment between equal datasizes
  // Again: MEMBASE_0 and MEMBASE_1 must be same size, or MEMBASE_0 larger than MEMBASE_1.
  // Third argument is the datasize.
  case pc^.Args[0].BaseType of
    xtDouble:
      case pc^.Args[1].BaseType of
         xtInt8:   PFloat64(Pointer(MEMBASE_0)^)^ := PInt8(MEMBASE_1)^;
         xtUInt8:  PFloat64(Pointer(MEMBASE_0)^)^ := PUInt8(MEMBASE_1)^;
         xtInt16:  PFloat64(Pointer(MEMBASE_0)^)^ := PInt16(MEMBASE_1)^;
         xtUInt16: PFloat64(Pointer(MEMBASE_0)^)^ := PUInt16(MEMBASE_1)^;
         // Bool/Char sources were no-ops here (the JIT converted them)
         xtBool:        PFloat64(Pointer(MEMBASE_0)^)^ := PUInt8(MEMBASE_1)^;
         xtAnsiChar:    PFloat64(Pointer(MEMBASE_0)^)^ := PUInt8(MEMBASE_1)^;
         xtUnicodeChar: PFloat64(Pointer(MEMBASE_0)^)^ := PUInt16(MEMBASE_1)^;
       end;
    xtSingle:
       case pc^.Args[1].BaseType of
         xtInt8:   PFloat32(Pointer(MEMBASE_0)^)^ := PInt8(MEMBASE_1)^;
         xtUInt8:  PFloat32(Pointer(MEMBASE_0)^)^ := PUInt8(MEMBASE_1)^;
         xtInt16:  PFloat32(Pointer(MEMBASE_0)^)^ := PInt16(MEMBASE_1)^;
         xtUInt16: PFloat32(Pointer(MEMBASE_0)^)^ := PUInt16(MEMBASE_1)^;
         // Bool/Char sources were no-ops here (the JIT converted them)
         xtBool:        PFloat32(Pointer(MEMBASE_0)^)^ := PUInt8(MEMBASE_1)^;
         xtAnsiChar:    PFloat32(Pointer(MEMBASE_0)^)^ := PUInt8(MEMBASE_1)^;
         xtUnicodeChar: PFloat32(Pointer(MEMBASE_0)^)^ := PUInt16(MEMBASE_1)^;
       end;
    else
      Move(MEMBASE_1^, PPointer(MEMBASE_0)^^, pc^.Args[2].Data.i32); // MEMBASE_0 is a PByte: the slot holds the address
  end;
end;

// The lowest Int32 by -1 is itself, and leaves nothing. 64-bit code divides in 64
// bits and gets there by itself; in 32 bits the processor stops on it, as if it
// was divided by zero.
function Div32(A, B: Int32): Int32; inline;
begin
  {$IFDEF CPU32}
  if B = -1 then Exit(-A);
  {$ENDIF}
  Result := A div B;
end;

function Mod32(A, B: Int32): Int32; inline;
begin
  {$IFDEF CPU32}
  if B = -1 then Exit(0);
  {$ENDIF}
  Result := A mod B;
end;

procedure TInterpreter.HandleBinary(pc: PBytecodeInstruction);
var
  Kind: EExpressBaseType;
begin
  // Type dispatch
  Kind := BaseIntType(pc^.Args[0].BaseType);
  // characters are ordered by their code, 0 and up, as compiled code has it
  if pc^.Args[0].BaseType = xtAnsiChar then Kind := xtUInt8
  else if pc^.Args[0].BaseType = xtUnicodeChar then Kind := xtUInt16;
  case Kind of
    xtInt8:
      case pc^.Code of
        bcADD: PInt8(MEMBASE_2)^ := PInt8(MEMBASE_0)^ + PInt8(MEMBASE_1)^;
        bcSUB: PInt8(MEMBASE_2)^ := PInt8(MEMBASE_0)^ - PInt8(MEMBASE_1)^;
        bcMUL: PInt8(MEMBASE_2)^ := PInt8(MEMBASE_0)^ * PInt8(MEMBASE_1)^;
        bcDIV: PInt8(MEMBASE_2)^ := PInt8(MEMBASE_0)^ div PInt8(MEMBASE_1)^;
        bcMOD: PInt8(MEMBASE_2)^ := PInt8(MEMBASE_0)^ mod PInt8(MEMBASE_1)^;
        bcPOW: PInt8(MEMBASE_2)^ := Power(PInt8(MEMBASE_0)^, PInt8(MEMBASE_1)^);

        bcEQ:  PBoolean(MEMBASE_2)^ := PInt8(MEMBASE_0)^ = PInt8(MEMBASE_1)^;
        bcNE:  PBoolean(MEMBASE_2)^ := PInt8(MEMBASE_0)^ <> PInt8(MEMBASE_1)^;
        bcGT:  PBoolean(MEMBASE_2)^ := PInt8(MEMBASE_0)^ > PInt8(MEMBASE_1)^;
        bcLT:  PBoolean(MEMBASE_2)^ := PInt8(MEMBASE_0)^ < PInt8(MEMBASE_1)^;
        bcGTE: PBoolean(MEMBASE_2)^ := PInt8(MEMBASE_0)^ >= PInt8(MEMBASE_1)^;
        bcLTE: PBoolean(MEMBASE_2)^ := PInt8(MEMBASE_0)^ <= PInt8(MEMBASE_1)^;

        bcBND: PInt8(MEMBASE_2)^ := PInt8(MEMBASE_0)^ and PInt8(MEMBASE_1)^;
        bcBOR: PInt8(MEMBASE_2)^ := PInt8(MEMBASE_0)^ or  PInt8(MEMBASE_1)^;
        bcXOR: PInt8(MEMBASE_2)^ := PInt8(MEMBASE_0)^ xor PInt8(MEMBASE_1)^;
        bcSHR: PInt8(MEMBASE_2)^ := PInt8(MEMBASE_0)^ shr PInt8(MEMBASE_1)^;
        bcSHL: PInt8(MEMBASE_2)^ := PInt8(MEMBASE_0)^ shl PInt8(MEMBASE_1)^;
        bcSAR: PInt8(MEMBASE_2)^ := Sar(PInt8(MEMBASE_0)^, PInt8(MEMBASE_1)^);
      end;

    xtUInt8:
      case pc^.Code of
        bcADD: PUInt8(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ + PUInt8(MEMBASE_1)^;
        bcSUB: PUInt8(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ - PUInt8(MEMBASE_1)^;
        bcMUL: PUInt8(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ * PUInt8(MEMBASE_1)^;
        bcDIV: PUInt8(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ div PUInt8(MEMBASE_1)^;
        bcMOD: PUInt8(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ mod PUInt8(MEMBASE_1)^;
        bcPOW: PUInt8(MEMBASE_2)^ := Power(PUInt8(MEMBASE_0)^, PUInt8(MEMBASE_1)^);
        bcEQ:  PBoolean(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ = PUInt8(MEMBASE_1)^;
        bcNE:  PBoolean(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ <> PUInt8(MEMBASE_1)^;
        bcGT:  PBoolean(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ > PUInt8(MEMBASE_1)^;
        bcLT:  PBoolean(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ < PUInt8(MEMBASE_1)^;
        bcGTE: PBoolean(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ >= PUInt8(MEMBASE_1)^;
        bcLTE: PBoolean(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ <= PUInt8(MEMBASE_1)^;
        bcBND: PUInt8(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ and PUInt8(MEMBASE_1)^;
        bcBOR: PUInt8(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ or  PUInt8(MEMBASE_1)^;
        bcXOR: PUInt8(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ xor PUInt8(MEMBASE_1)^;
        bcSHR: PUInt8(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ shr PUInt8(MEMBASE_1)^;
        bcSHL: PUInt8(MEMBASE_2)^ := PUInt8(MEMBASE_0)^ shl PUInt8(MEMBASE_1)^;
        bcSAR: PUInt8(MEMBASE_2)^ := Sar(PUInt8(MEMBASE_0)^, PUInt8(MEMBASE_1)^);
      end;

    xtInt16:
      case pc^.Code of
        bcADD: PInt16(MEMBASE_2)^ := PInt16(MEMBASE_0)^ + PInt16(MEMBASE_1)^;
        bcSUB: PInt16(MEMBASE_2)^ := PInt16(MEMBASE_0)^ - PInt16(MEMBASE_1)^;
        bcMUL: PInt16(MEMBASE_2)^ := PInt16(MEMBASE_0)^ * PInt16(MEMBASE_1)^;
        bcDIV: PInt16(MEMBASE_2)^ := PInt16(MEMBASE_0)^ div PInt16(MEMBASE_1)^;
        bcMOD: PInt16(MEMBASE_2)^ := PInt16(MEMBASE_0)^ mod PInt16(MEMBASE_1)^;
        bcPOW: PInt16(MEMBASE_2)^ := Power(PInt16(MEMBASE_0)^, PInt16(MEMBASE_1)^);
        bcEQ:  PBoolean(MEMBASE_2)^ := PInt16(MEMBASE_0)^ = PInt16(MEMBASE_1)^;
        bcNE:  PBoolean(MEMBASE_2)^ := PInt16(MEMBASE_0)^ <> PInt16(MEMBASE_1)^;
        bcGT:  PBoolean(MEMBASE_2)^ := PInt16(MEMBASE_0)^ > PInt16(MEMBASE_1)^;
        bcLT:  PBoolean(MEMBASE_2)^ := PInt16(MEMBASE_0)^ < PInt16(MEMBASE_1)^;
        bcGTE: PBoolean(MEMBASE_2)^ := PInt16(MEMBASE_0)^ >= PInt16(MEMBASE_1)^;
        bcLTE: PBoolean(MEMBASE_2)^ := PInt16(MEMBASE_0)^ <= PInt16(MEMBASE_1)^;
        bcBND: PInt16(MEMBASE_2)^ := PInt16(MEMBASE_0)^ and PInt16(MEMBASE_1)^;
        bcBOR: PInt16(MEMBASE_2)^ := PInt16(MEMBASE_0)^ or  PInt16(MEMBASE_1)^;
        bcXOR: PInt16(MEMBASE_2)^ := PInt16(MEMBASE_0)^ xor PInt16(MEMBASE_1)^;
        bcSHR: PInt16(MEMBASE_2)^ := PInt16(MEMBASE_0)^ shr PInt16(MEMBASE_1)^;
        bcSHL: PInt16(MEMBASE_2)^ := PInt16(MEMBASE_0)^ shl PInt16(MEMBASE_1)^;
        bcSAR: PInt16(MEMBASE_2)^ := Sar(PInt16(MEMBASE_0)^, PInt16(MEMBASE_1)^);
      end;

    xtUInt16:
      case pc^.Code of
        bcADD: PUInt16(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ + PUInt16(MEMBASE_1)^;
        bcSUB: PUInt16(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ - PUInt16(MEMBASE_1)^;
        bcMUL: PUInt16(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ * PUInt16(MEMBASE_1)^;
        bcDIV: PUInt16(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ div PUInt16(MEMBASE_1)^;
        bcMOD: PUInt16(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ mod PUInt16(MEMBASE_1)^;
        bcPOW: PUInt16(MEMBASE_2)^ := Power(PUInt16(MEMBASE_0)^, PUInt16(MEMBASE_1)^);
        bcEQ:  PBoolean(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ = PUInt16(MEMBASE_1)^;
        bcNE:  PBoolean(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ <> PUInt16(MEMBASE_1)^;
        bcGT:  PBoolean(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ > PUInt16(MEMBASE_1)^;
        bcLT:  PBoolean(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ < PUInt16(MEMBASE_1)^;
        bcGTE: PBoolean(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ >= PUInt16(MEMBASE_1)^;
        bcLTE: PBoolean(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ <= PUInt16(MEMBASE_1)^;
        bcBND: PUInt16(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ and PUInt16(MEMBASE_1)^;
        bcBOR: PUInt16(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ or  PUInt16(MEMBASE_1)^;
        bcXOR: PUInt16(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ xor PUInt16(MEMBASE_1)^;
        bcSHR: PUInt16(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ shr PUInt16(MEMBASE_1)^;
        bcSHL: PUInt16(MEMBASE_2)^ := PUInt16(MEMBASE_0)^ shl PUInt16(MEMBASE_1)^;
        bcSAR: PUInt16(MEMBASE_2)^ := Sar(PUInt16(MEMBASE_0)^, PUInt16(MEMBASE_1)^);
      end;
  end;
end;

procedure TInterpreter.RunThreadOpcode(pc: PBytecodeInstruction; var bc: TBytecode);

  procedure Hold(P: Pointer; BaseType: EExpressBaseType; var Held: TThreadHeldArgs);
  begin
    if P = nil then Exit;
    Self.IncRef(P, BaseType);
    SetLength(Held, Length(Held) + 1);
    Held[High(Held)].P        := P;
    Held[High(Held)].BaseType := BaseType;
  end;

  // What a lambda uses, for as long as the thread runs: the spawner may let
  // go of the lambda before the thread has started.
  // Its record: [method][size][args: array of Pointer][owner: object]
  procedure HoldLambda(Lambda: PPointer; var Held: TThreadHeldArgs);
  begin
    Hold(Lambda[2], xtArray, Held);
    Hold(Lambda[3], xtClass, Held);
  end;

  // the arguments that are lambdas, by the bits of Args[3]
  procedure HoldArgs(Count: Int32; var Held: TThreadHeldArgs);
  var i: Int32;
  begin
    for i := 0 to pc^.Args[2].Data.u16 - 1 do
      if (i < 32) and ((pc^.Args[3].Data.Addr shr i) and 1 <> 0) then
        HoldLambda(Self.ArgStack.Data[Self.ArgStack.Count - Count + i], Held);
  end;

  procedure RunFromLambda();
  var
    Lambda, argsArray: Pointer;
    captureCount: SizeInt;
    TD: ^TThreadData;
    Handle: TThreadID;
    ci: Int32;
  begin
    Lambda := Pointer(MEMBASE_0);

    TD         := AllocMem(SizeOf(TThreadData));
    TD^.Interp := AllocMem(SizeOf(TInterpreter));
    TD^.Interp^ := TInterpreter.NewForThread(Self, PtrInt(Lambda^), BC.Code.Size);
    TD^.BC     := @BC;

    // Push closure captures onto main ArgStack so TransferArgsFromInterp
    // can move them to the thread stack.
    // Closure record layout: [method: PtrInt][size: Int64][args: dynarray ptr]
    captureCount := PSizeInt(PByte(Lambda) + SizeOf(PtrInt))^;
    argsArray    := PPointer(PByte(Lambda) + SizeOf(PtrInt) + SizeOf(SizeInt))^;
    if (captureCount > 0) and (argsArray <> nil) then
      for ci := 0 to captureCount - 1 do
        ArgStack.Push(PPointerArray(argsArray)^[ci]);

    // Transfer explicit args + captures, total must match lambda's full param count
    HoldArgs(pc^.Args[2].Data.u16 + captureCount, TD^.Held);
    HoldLambda(Lambda, TD^.Held);
    TD^.Interp^.TransferArgsFromInterp(Self, BC, pc^.Args[2].Data.u16 + captureCount, TD^.Held);

    InterlockedIncrement(XprVMThreads);
    Handle := BeginThread(@XprThreadEntry, TD);
    PtrInt(Pointer(MEMBASE_1)^) := PtrInt(Handle);
  end;

  procedure RunFromFunc();
  var
    Method: Pointer;
    TD: ^TThreadData;
    Handle: TThreadID;
  begin
    Method := Pointer(MEMBASE_0);

    TD         := AllocMem(SizeOf(TThreadData));
    TD^.Interp := AllocMem(SizeOf(TInterpreter));
    TD^.Interp^ := TInterpreter.NewForThread(Self, PtrInt(Method^), BC.Code.Size);
    TD^.BC     := @BC;

    HoldArgs(pc^.Args[2].Data.u16, TD^.Held);
    // Transfer explicit args + captures, total must match method's full param count
    TD^.Interp^.TransferArgsFromInterp(Self, BC, pc^.Args[2].Data.u16, TD^.Held);

    InterlockedIncrement(XprVMThreads);
    Handle := BeginThread(@XprThreadEntry, TD);
    PtrInt(Pointer(MEMBASE_1)^) := PtrInt(Handle);
  end;
begin
  if pc^.Args[0].BaseType = xtMethod then
    RunFromFunc()
  else
    RunFromLambda();
end;

// Changes RunCode, unless the script has changed it in the meantime
procedure SwapRunCode(var RunCode: Int32; Old, Value: Int32);
begin
  {$IFDEF EXPRESS}
  if RunCode = Old then RunCode := Value;
  {$ELSE}
  InterlockedCompareExchange(RunCode, Value, Old);
  {$ENDIF}
end;

// A stop that came just before is kept: the next jump back sees it. Only the
// cleanups after one (SoftStopPending) run as usual.
procedure TInterpreter.SetRunning();
begin
  RunCode := VM_RUNNING;
  if StopRequested and not SoftStopPending then RunCode := VM_SOFT_STOP;
  if PauseRequested then SwapRunCode(RunCode, VM_RUNNING, VM_PAUSED);
end;

procedure TInterpreter.Pause();
begin
  PauseRequested := True;
  SwapRunCode(RunCode, VM_RUNNING, VM_PAUSED);
end;

procedure TInterpreter.Resume();
begin
  PauseRequested := False;
  SwapRunCode(RunCode, VM_PAUSED, VM_RUNNING);
end;

function TInterpreter.MustStop(): Boolean;
begin
  while PauseRequested and (RunCode = VM_PAUSED) do
    Sleep(5);
  SwapRunCode(RunCode, VM_PAUSED, VM_RUNNING);
  Result := RunCode <> VM_RUNNING;
end;

// Size is with the header, which is before the address this returns
function TInterpreter.NewObject(var BC: TBytecode; ClassID, Size: SizeInt): Pointer;
var left: Pointer;
begin
  left := AllocMem(Size);

  // VMT index
  SizeInt(Pointer(left)^) := ClassID;
  Inc(left, SizeOf(SizeInt));

  // Refcount: starts at 1. The result slot returned to the caller
  // is the initial owner. ManageMemory will IncRef for named var
  // assignment; statement-boundary cleanup will Collect the temp
  // if the result is never assigned. Either path is correct with rc=1.
  SizeInt(Pointer(left)^) := 1;
  Inc(left, SizeOf(SizeInt));

  // Object size
  SizeInt(Pointer(left)^) := Size;
  Inc(left, SizeOf(SizeInt));

  if BC.ClassVMTs.Data[ClassID].Cycles <> nil then
    TCycleHeap(BC.ClassVMTs.Data[ClassID].Cycles).Add(left);

  Result := left;
end;

procedure TInterpreter.NewClassOpcode(pc: PBytecodeInstruction; var bc: TBytecode);
begin
  PPointer(MEMBASE_0)^ := NewObject(bc, pc^.Args[1].Data.i32, pc^.Args[2].Data.i32);
end;


// =============================================================================
// Core Execution Loop
// The engine room. We try to keep things super lean here.
// =============================================================================

function TInterpreter.CallFunction(var BC: TBytecode; Location: PtrUInt; Args: array of Pointer): Int32;
{ Runs one script function from the host, usually after the main program
  has run. It goes through RunSafe, so script exceptions are handled (or
  reported) and native errors don't escape into the host. A sentinel frame
  makes the function's RET halt, and the interpreter's stacks and registers
  are put back afterwards, so calls can be repeated. Returns the RunCode:
  VM_HALTED on success. }
var
  i: Int32;
  SavedStackPtr, SavedBasePtr: PByte;
  SavedCallTop, SavedTryTop, SavedDepth: Int32;
  SavedArgCount: SizeInt;
  SavedStart, SavedPC: PtrUInt;
  SavedIsThread: Boolean;
begin
  SavedStackPtr := Self.StackPtr;
  SavedBasePtr  := Self.BasePtr;
  SavedCallTop  := Self.CallStack.Top;
  SavedTryTop   := Self.TryStack.Top;
  SavedArgCount := Self.ArgStack.Count;
  SavedDepth    := Self.RecursionDepth;
  SavedStart    := Self.ProgramStart;
  SavedPC       := Self.ProgramCounter;
  SavedIsThread := Self.IsThread;

  // An exception that ended the main run can leave StackPtr anywhere;
  // the function's frame must not overlap the globals.
  if (Self.GlobalTop <> nil) and (PtrUInt(Self.StackPtr) < PtrUInt(Self.GlobalTop)) then
    Self.StackPtr := Self.GlobalTop;

  Self.ProgramStart  := Location + 1;
  Self.IsThread      := True;  // makes RunSafe start at ProgramStart
  Self.HasCreatedJIT := True;  // XXX No JIT for now. Setup cost and mutates BC

  for i:=0 to High(Args) do Self.ArgStack.Push(Args[i]);
  Self.CallStack.Push(nil, Self.StackPtr, Self.BasePtr, Self.ProgramStart);

  // the call has no handler of its own: a try frame left from the main
  // run must not catch its exceptions
  Self.TryStack.Top := -1;

  Self.SoftStopPending := False;
  Self.RunCode := VM_RUNNING;
  try
    Self.RunSafe(BC, True);
    Result := Self.RunCode;
    if Self.UnhandledError then
      Result := VM_EXCEPTION;
  finally
    Self.StackPtr       := SavedStackPtr;
    Self.BasePtr        := SavedBasePtr;
    Self.MemBases[mpLocal] := SavedBasePtr;
    Self.CallStack.Top  := SavedCallTop;
    Self.TryStack.Top   := SavedTryTop;
    Self.ArgStack.Count := SavedArgCount;
    Self.RecursionDepth := SavedDepth;
    Self.ProgramStart   := SavedStart;
    Self.ProgramCounter := SavedPC;
    Self.IsThread       := SavedIsThread;
  end;
end;

procedure TInterpreter.RunSafe(var BC: TBytecode; ResetExceptions:Boolean=True);
// Callbacks come through here: no strings in its own body and none among its
// variables, which would cost every run a try block of the compiler's.
var
  TryFrame: TCallFrame;
  IsFatal, WasSoftStop, HasReport: Boolean;
  KeepError: Boolean; // not reported, but raised in the caller of the callback

  // For the host, which gets the first one when the run is over
  procedure KeepReport(const Msg: string);
  begin
    if HasReport then Exit;
    HasReport    := True;
    Report.Msg   := Msg;
    Report.Trace := ErrorTraceString(BC);
    if ErrorTraceCount > 0 then
      Report.Pos := BC.Docpos.Data[(PtrUInt(ErrorTrace[0]) - PtrUInt(@BC.Code.Data[0])) div SizeOf(TBytecodeInstruction)]
    else
      Report.Pos := BC.Docpos.Data[ProgramCounter];
  end;

  procedure SendReport();
  var R: TErrorReport;
  begin
    R := Report;
    Report := Default(TErrorReport); // the interpreter may be freed without it
    OnRuntimeError(R.Msg, R.Pos, R.Trace);
  end;

  function UnhandledException(): Boolean;
  var
    i: Int32;
  begin
    Result := False;
    if TryStack.Top < 0 then
    begin
      if Self.RunCode = VM_SOFT_STOP then
      begin
        Self.RunCode := VM_HALTED; // Clean stop achieved
        Exit(True);
      end;

      Self.UnhandledError := True;
      if KeepError then
      begin
        i := CallStack.Top;
        while (i >= 0) and (CallStack.Frames[i].ReturnAddress <> nil) do
        begin
          TraceCall(CallStack.Frames[i].ReturnAddress);
          Dec(i);
        end;
        Self.RunCode := VM_HALTED;
        Exit(True);
      end;

      if Assigned(OnRuntimeError) then
        KeepReport(Self.GetCurrentExceptionString())
      else
      begin
        WriteLn('Fatal: ', Self.GetCurrentExceptionString());
        Writeln('RuntimeError: ', BC.Docpos.Data[ProgramCounter].ToString() + ' - Code:', BC.Code.Data[ProgramCounter].Code, ', pc: ', ProgramCounter);
        Writeln();
        WriteLn(Self.BuildStackTraceString(BC));
      end;

      // release object
      Self.ReleaseException(Self.CurrentException);
      Self.CurrentException := nil;

      Self.RunCode := VM_HALTED; // Hard stop the VM cleanly
      Exit(True);
    end;

    TryFrame := TryStack.Pop();

    if TryStack.Top = -1 then
      IsFatal := True;

    // Unwind the callstack, pop all frames one by one, stop the script cleanly.
    if Self.RunCode = VM_SOFT_STOP then
    begin
      WasSoftStop := True;
      // Skip user-defined try..except blocks, keep popping until we find a function cleanup frame
      // (Halt also runs finally blocks)
      while (BC.Code.Data[PtrUInt(TryFrame.ReturnAddress)].Code = bcGET_EXCEPTION) and
            not (Self.HaltRequested and (TryFrame.FunctionHeaderPC = 1)) do
      begin
        if TryStack.Top < 0 then
        begin
          Self.RunCode := VM_HALTED;
          Exit(True);
        end;
        TryFrame := TryStack.Pop();
      end;
      Self.SoftStopPending := True;
    end;

    // Drop the frames of calls that had no try frame of their own (nothing
    // to clean up), keeping their call sites for the error trace.
    if (TryFrame.CallTop >= -1) and (TryFrame.CallTop < CallStack.Top) then
    begin
      for i := CallStack.Top downto TryFrame.CallTop + 1 do
        TraceCall(CallStack.Frames[i].ReturnAddress);
      Dec(RecursionDepth, CallStack.Top - TryFrame.CallTop);
      CallStack.Top := TryFrame.CallTop;
    end;

    StackPtr := TryFrame.StackPtr;
    BasePtr  := TryFrame.FrameBase;
    if TryFrame.ArgCount >= 0 then
      ArgStack.Count := TryFrame.ArgCount;
    ProgramCounter := PtrUInt(TryFrame.ReturnAddress);
  end;

  // Run raised it. True when that ends the script.
  function NativeException(E: Exception): Boolean;
  begin
    // Halt(): stop the script, unwinding like a soft stop
    if E is EXprHalt then
    begin
      Self.HaltRequested := True;
      Self.RunCode := VM_SOFT_STOP;
      Exit(UnhandledException());
    end;

    if Self.RunCode = VM_RUNNING then Self.RunCode := VM_EXCEPTION; // Native crash

    // A script `raise` never reaches here (bcRAISE sets RunCode and
    // returns), so this is always a native error. CurrentException may
    // still hold the exception of an enclosing except-block; replace it,
    // otherwise e.g. `1 div 0` inside a handler re-raises the old one.
    TranslateNativeException(E, Self.ProgramRawLocation);
    TraceRaise(Self.ProgramRawLocation);

    Result := UnhandledException();
    if Result and (Self.RunCode = VM_EXCEPTION) then
    begin
      Self.UnhandledError := True;
      if Assigned(OnRuntimeError) then
        KeepReport(E.ToString)
      else
      begin
        WriteLn('=== RunSafe Fatal Crashlog =================');
        Writeln('>> ', E.ToString);
        DumpExceptionBacktrace(Output);
        WriteLn('============================================');
      end;
    end;
  end;

  // All try-stacks are exhausted, shows unhandled failure
  procedure FatalError();
  begin
    Self.UnhandledError := True;
    if Assigned(OnRuntimeError) then
      KeepReport(Self.GetCurrentExceptionString())
    else
    begin
      Writeln('=== Fatal RuntimeError ====================');
      WriteLn(Self.GetCurrentExceptionString());
      WriteLn(ErrorTraceString(BC));
      Writeln('=== Stacktrace ============================');
      WriteLn(Self.BuildStackTraceString(BC));
    end;

    // -------------------------------------------------
    // Any leftover exception? release
    // This feels a little bit risky
    // NativeTemplates are borrowed pointers to the global templates (no ref held).
    // A callback may be called again, and needs them then.
    if not Self.IsCallback then
      FillChar(Self.NativeTemplates, SizeOf(Self.NativeTemplates), 0);

    if (Self.CurrentException <> nil) then
      Self.ReleaseException(Self.CurrentException);
    Self.CurrentException := nil;
  end;

const
  ALL_MASKED = [exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision];
var
  OldMask: TFPUExceptionMask;
  PrevCtxInterp, PrevCtxBC: Pointer;
  Caller: ^TInterpreter; // of the callback, when there is one
  SavedHostStack: PtrUInt;
  SavedAltStack: PByte;
  PrevRunning, SavedInNativeCall: Boolean;
  SavedCallbackError: PCallbackError;
begin
  XprEnterVM();
  SavedHostStack := Self.JitCtx.HostStack;
  SavedAltStack  := Self.JitCtx.AltStackTop;
  // A nested RunSafe (e.g. a callback run from native code) puts the outer
  // context back when it returns, so the outer script never creates
  // callbacks against the inner, short-lived interpreter.
  PrevCtxInterp := @Self;
  PrevCtxBC     := @BC;
  PrevRunning   := True;
  XprSwapCurrentContext(PrevCtxInterp, PrevCtxBC, PrevRunning);

  Caller := PrevCtxInterp;
  // (the exception of another script has a class that this one does not know)
  KeepError := Self.IsCallback and PrevRunning and (PrevCtxBC = Pointer(@BC)) and
               Caller^.InNativeCall;
  // it may be this same interpreter that is in a native call
  SavedInNativeCall  := Self.InNativeCall;
  SavedCallbackError := Self.CallbackError;
  Self.InNativeCall  := False;
  Self.CallbackError := nil;

  Self.UnhandledError := False;
  Self.ErrorTraceCount := 0;
  Self.ErrorTraceOf := nil;
  IsFatal := False;
  WasSoftStop := False;
  HasReport := False;
  Self.RunCode := VM_RUNNING;
  Self.SoftStopPending := False;
  Self.HaltRequested := False;
  Self.StopRequested := False;
  if not Self.IsThread then Self.Root := @Self;

  //as per IEEE 754 (in a callback they are masked already, and to set it is slow)
  OldMask := GetExceptionMask;
  if OldMask <> ALL_MASKED then
    SetExceptionMask(ALL_MASKED);

  Self.ProgramBase := @BC.Code.Data[0];
  if IsThread then
    Self.ProgramCounter := Self.ProgramStart
  else
    Self.ProgramCounter := 0;

  if ResetExceptions then
  begin
    Self.CurrentException := nil;
    // (a thread, or a function that the host calls, uses those of the program)
    if not Self.IsThread then
      FillChar(Self.NativeTemplates, SizeOf(Self.NativeTemplates), 0);
  end;

  // Run loop with exception catch wrappers
  repeat
    try
      Self.Run(BC);

      if Self.RunCode in [VM_RUNNING, VM_HALTED] then
        Break;
      TraceExit();
      if (Self.RunCode in [VM_EXCEPTION, VM_SOFT_STOP]) and UnhandledException() then
        Break;
    except
      on E: Exception do // Catches BOTH native FPC errors and our VM raise
      begin
        // it may have left compiled code
        Self.JitCtx.HostStack := SavedHostStack;
        if SavedAltStack <> nil then Self.JitCtx.AltStackTop := SavedAltStack;
        if NativeException(E) then Break;
      end;
    end;
  until False;

  if (not WasSoftStop) and (IsFatal and (ErrorTraceCount <> 0)) and not KeepError then
    FatalError();

  if OldMask <> ALL_MASKED then
    SetExceptionMask(OldMask);
  XprRestoreCurrentContext(PrevCtxInterp, PrevCtxBC, PrevRunning);

  if Self.CallbackError <> nil then Self.DropCallbackError(); // Halt left the native call
  Self.InNativeCall  := SavedInNativeCall;
  Self.CallbackError := SavedCallbackError;
  if KeepError and Self.UnhandledError then
    Caller^.KeepCallbackError(Self);
  XprLeaveVM();

  if HasReport then
    SendReport();
end;


(* =============================================================================
   Binary and complex instruction actually special path into
   > if dest = mpLocal then BasePtr + addr...
   > else                   MemBase[...] + addr

   Where-as the very small instructions always use the MemBases indirection,
   this is per design through experimentation, small instructions may fit
   better into a single instruction cacheline, that's my hypothesis.
   We cant beat that.

   While for large cases dest = mpLocal yields near fallthrough performance
   under decent branch predictors, no indirection, solving the dest reliably
   first so a location to write to exists. I suppose.
   ========================================================================== *)
procedure TInterpreter.HandleStringOp(pc: PBytecodeInstruction; var BC: TBytecode);
begin
  case pc^.Code of
    bcLOAD_STR:  PAnsiString(MEMBASE_0)^    := BC.StringTable[pc^.Args[1].Data.Addr];
    bcLOAD_USTR: PUnicodeString(MEMBASE_0)^ := UTF8Decode(BC.StringTable[pc^.Args[1].Data.Addr]);
    bcADD_STR:   PAnsiString(MEMBASE_2)^    := PAnsiString(MEMBASE_0)^ + PAnsiString(MEMBASE_1)^;
    bcADD_USTR:  PUnicodeString(MEMBASE_2)^ := PUnicodeString(MEMBASE_0)^ + PUnicodeString(MEMBASE_1)^;
    bcCh2Str:    PAnsiString(MEMBASE_0)^    := PAnsiChar(MEMBASE_1)^;
    bcCh2UStr:   PUnicodeString(MEMBASE_0)^ := PUnicodeChar(MEMBASE_1)^;
  end;
end;

procedure TInterpreter.HandlePrint(pc: PBytecodeInstruction);
begin
  if pc^.Args[1].Data.Addr <> 0 then
    WriteOutput(PAnsiString(MEMBASE_0)^, True)
  else
    WriteOutput('', True);
end;

procedure TInterpreter.WriteOutput(const Text: string; NewLine: Boolean);
begin
  if Assigned(OnOutput) then
    OnOutput(Text, NewLine)
  else if NewLine then
    WriteLn(Text)
  else
    Write(Text);
end;

// Not inlined into Run on purpose: inlining TryStack.Push there (twice, one
// per branch) is enough to make FPC keep pc and Self in memory for the whole
// of Run, costing ~25% on every interpreted op.
// One instruction for compiled code (see JitExec), as Run does it, except
// for those that only the JIT itself or Run can do: jumps, calls, frames.
// Returns 0, or JIT_RAISED with the exception and RunCode set.
function TInterpreter.ExecInstruction(pc: PBytecodeInstruction; var BC: TBytecode): PtrInt;
var
  Obj: Pointer;
begin
  Result := 0;
  case pc^.Code of
    bcNOOP: ;

    bcPUSH:         ArgStack.Push(MEMBASE_0);
    bcPUSHREF:      ArgStack.Push(PPointer(MEMBASE_0)^);
    bcPUSH_FP:      ArgStack.Push(BasePtr);
    bcPUSH_CLOSURE: Self.PushClosure(Pointer(MEMBASE_0));
    bcPOPH:         PPointer(MEMBASE_0)^ := ArgStack.Pop();
    bcPOP:          Move(ArgStack.Pop()^, Pointer(MEMBASE_1)^, pc^.Args[0].Data.Addr);
    bcRPOP:         Move(Pointer(MEMBASE_0)^, ArgStack.Pop()^, pc^.Args[1].Data.Addr);

    bcINVOKEX:
      CallExternal(Pointer(pc^.Args[0].Data.Addr), pc^.Args[1].Data.u16, pc^.Args[2].Data.i8 <> 0);
    bcFFICALL:
      XprCallImport(Self, PXprNativeImport(pc^.Args[0].Data.Addr)^);
    bcFFICALL_DYN:
      XprCallDynamicImport(Self, PXprNativeImport(pc^.Args[0].Data.Addr)^);
    bcCREATE_CALLBACK:
      PPointer(MEMBASE_2)^ := Self.CreateFFICallback(pc, Pointer(MEMBASE_0), Pointer(pc^.Args[1].Data.Addr));
    bcSPAWN: Self.RunThreadOpcode(pc, BC);
    bcPRINT: HandlePrint(pc);

    bcLOAD_GLOBAL: PPointer(MEMBASE_0)^ := Global(pc^.Args[1].Data.Addr);
    bcCOPY_GLOBAL: PPointer(MEMBASE_0)^ := PPointer(Global(pc^.Args[1].Data.Addr))^;
    bcFILL:        FillByte(Pointer(MEMBASE_0)^, pc^.Args[1].Data.Addr, pc^.Args[2].Data.u8);

    bcSET_ERRHANDLER:
      if pc^.Args[1].Data.Addr <= Ord(High(ENativeErrorKind)) then
        Self.NativeTemplates[ENativeErrorKind(pc^.Args[1].Data.Addr)] := PPointer(MEMBASE_0)^;

    bcBCHK:
      if Self.BoundsCheck(pc) = 1 then
      begin
        Self.RunCode := VM_EXCEPTION;
        Result := JIT_RAISED;
      end;

    bcRAISE:
      begin
        // see Run: the reference moves to CurrentException
        if PPointer(MEMBASE_0)^ <> Self.CurrentException then
        begin
          if Self.CurrentException <> nil then
            Self.ReleaseException(Self.CurrentException);
          Self.CurrentException := PPointer(MEMBASE_0)^;
        end
        else // raised again: it has that reference already
          Self.DropReference(Self.CurrentException);
        if Self.SoftStopPending then Self.RunCode := VM_SOFT_STOP
        else Self.RunCode := VM_EXCEPTION;
        Result := JIT_RAISED;
      end;

    bcGET_EXCEPTION:
      begin
      NoteHandled(Self.CurrentException);
      if PPointer(MEMBASE_0)^ <> Self.CurrentException then
      begin
        if PPointer(MEMBASE_0)^ <> nil then
          Self.ReleaseException(PPointer(MEMBASE_0)^);
        PPointer(MEMBASE_0)^ := Self.CurrentException;
        if Self.CurrentException <> nil then
          Self.IncRef(Self.CurrentException, xtClass);
      end;
      end;

    bcUNSET_EXCEPTION:
      begin
        NoteHandled(nil);
        Self.ReleaseException(Self.CurrentException);
        Self.CurrentException := nil;
      end;

    bcIncTry: Self.PushTryFrame(pc);
    bcDecTry: TryStack.Pop();

    bcNEW:     Self.NewClassOpcode(pc, BC);
    bcDYNCAST: Self.DynCastOpcode(BC.ClassVMTs, pc);
    bcCLASSREF: PPtrInt(MEMBASE_0)^ := PtrInt(pc^.Args[1].Data.i32) + 1;
    bcRELEASE:
      begin
        FreeMem(PPointer(MEMBASE_0)^ - SizeOf(Pointer)*3);
        PPointer(MEMBASE_0)^ := nil;
      end;
    bcIS:
      begin
        Obj := PPointer(MEMBASE_1)^;
        PBoolean(MEMBASE_0)^ := (Obj <> nil) and
          Self.IsA(BC.ClassVMTs, Self.ClassIDOf(BC.ClassVMTs, Obj), pc^.Args[2].Data.i32);
      end;

    bcINCLOCK: Self.IncRef(PPointer(MEMBASE_0)^, pc^.Args[0].BaseType);
    bcDECLOCK: Self.DecRef(PPointer(MEMBASE_0)^, pc^.Args[0].BaseType);
    bcREFCNT:
      Self.ArrayRefcount(PPointer(Pointer(MEMBASE_0)^)^, PPointer(MEMBASE_1)^, pc^.Args[0].BaseType);
    bcUNIQUE_LIT:
      if pc^.Args[1].Data.Arg = 0 then
        UniqueLiteralStr(MEMBASE_0)
      else
        UniqueLiteralStr(PPointer(MEMBASE_0)^);

    bcLOAD_STR, bcLOAD_USTR, bcADD_STR, bcADD_USTR, bcCh2Str, bcCh2UStr:
      HandleStringOp(pc, BC);

    bcDREF:       Move(Pointer(PPointer(MEMBASE_1)^)^, Pointer(MEMBASE_0)^, pc^.Args[2].Data.Addr);
    bcMOV:        HandleMOV(pc);
    bcSTORE:      HandleSTORE(pc);
    bcADD..bcSAR: HandleBinary(pc);

    bcDIV_i32: PInt32 (MEMBASE_2)^ := Div32(PInt32(MEMBASE_0)^, PInt32(MEMBASE_1)^);
    bcDIV_u32: PUInt32(MEMBASE_2)^ := PUInt32(MEMBASE_0)^ div PUInt32(MEMBASE_1)^;
    bcDIV_i64: PInt64 (MEMBASE_2)^ := PInt64 (MEMBASE_0)^ div PInt64 (MEMBASE_1)^;
    bcDIV_u64: PUInt64(MEMBASE_2)^ := PUInt64(MEMBASE_0)^ div PUInt64(MEMBASE_1)^;
    bcMOD_i32: PInt32 (MEMBASE_2)^ := Mod32(PInt32(MEMBASE_0)^, PInt32(MEMBASE_1)^);
    bcMOD_u32: PUInt32(MEMBASE_2)^ := PUInt32(MEMBASE_0)^ mod PUInt32(MEMBASE_1)^;
    bcMOD_i64: PInt64 (MEMBASE_2)^ := PInt64 (MEMBASE_0)^ mod PInt64 (MEMBASE_1)^;
    bcMOD_u64: PUInt64(MEMBASE_2)^ := PUInt64(MEMBASE_0)^ mod PUInt64(MEMBASE_1)^;
    bcMOD_f32: PFloat32(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ mod PFloat32(MEMBASE_1)^;
    bcMOD_f64: PFloat64(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ mod PFloat64(MEMBASE_1)^;
    bcPOW_i32: PInt32  (MEMBASE_2)^ := Power(PInt32  (MEMBASE_0)^, PInt32  (MEMBASE_1)^);
    bcPOW_u32: PUInt32 (MEMBASE_2)^ := Power(PUInt32 (MEMBASE_0)^, PUInt32 (MEMBASE_1)^);
    bcPOW_i64: PInt64  (MEMBASE_2)^ := Power(PInt64  (MEMBASE_0)^, PInt64  (MEMBASE_1)^);
    bcPOW_u64: PUInt64 (MEMBASE_2)^ := Power(PUInt64 (MEMBASE_0)^, PUInt64 (MEMBASE_1)^);
    bcPOW_f32: PFloat32(MEMBASE_2)^ := Power(PFloat32(MEMBASE_0)^, PFloat32(MEMBASE_1)^);
    bcPOW_f64: PFloat64(MEMBASE_2)^ := Power(PFloat64(MEMBASE_0)^, PFloat64(MEMBASE_1)^);
  else
    RaiseNotImplemented(pc);
  end;
end;

procedure TInterpreter.PushTryFrame(pc: PBytecodeInstruction);
begin
  // a finally handler is pushed with FuncHeaderPC = 1 (see XTree_TryFinally)
  if pc^.nArgs > 1 then
    TryStack.Push(Pointer(pc^.args[0].Data.Addr), StackPtr, BasePtr, PtrUInt(pc^.args[1].Data.Arg), CallStack.Top)
  else
    TryStack.Push(Pointer(pc^.args[0].Data.Addr), StackPtr, BasePtr, 0, CallStack.Top);
  TryStack.Frames[TryStack.Top].ArgCount := ArgStack.Count;
end;

{ bcCALL: does what INVOKE, NEWFRAME and the callee's POP/POPH prologue would
  do, without the ArgStack. Operand 0 is the function, operands 1..k the
  values the PUSHes would have pushed, in push order; the callee's pops take
  them last first. Returns the callee's last prologue instruction, so the
  main loop's Inc(pc) lands on the first instruction of its body. Returns nil
  when the callee, run natively, raised. }
function TInterpreter.EnterCall(pc: PBytecodeInstruction; var BC: TBytecode): PBytecodeInstruction;
var
  Entry: PtrInt;
  p: PBytecodeInstruction;
  Frame: PByte;
  Src: Pointer;
  FrameSize: SizeInt;
  i, k, r: Int32;
begin
  Entry := PPtrInt(MEMBASE_0)^;
  p := @BC.Code.Data[Entry + 1]; // bcNEWFRAME
  FrameSize := p^.Args[0].Data.Addr;

  if PtrUInt(StackPtr - @Data[0]) + PtrUInt(FrameSize) + SizeOf(Pointer) > PtrUInt(Length(Data)) then
    RaiseStackOverflow();

  Frame := StackPtr;
  InitFrame(Frame, p);

  k := pc^.nArgs - 1;
  for i := k downto 1 do
  begin
    Inc(p);
    Src := MemBases[pc^.Args[i].Pos] + pc^.Args[i].Data.Addr;
    if pc^.RefArgs and (1 shl i) <> 0 then
      Src := PPointer(Src)^; // pushed with PUSHREF: the operand holds the pointer
    if p^.Code = bcPOPH then
      PPointer(Frame + p^.Args[0].Data.Addr)^ := Src
    else
      case p^.Args[0].Data.Addr of
        8: PInt64(Frame + p^.Args[1].Data.Addr)^ := PInt64(Src)^;
        4: PInt32(Frame + p^.Args[1].Data.Addr)^ := PInt32(Src)^;
        1: PInt8 (Frame + p^.Args[1].Data.Addr)^ := PInt8(Src)^;
        else Move(Src^, (Frame + p^.Args[1].Data.Addr)^, p^.Args[0].Data.Addr);
      end;
  end;

  // Whole body JIT compiled (bcNEWFRAME tagged, the body is one bcJIT
  // right after the pops): run it natively in the new frame. A return needs
  // no call frame at all; StackPtr and BasePtr never moved. The trace exits
  // as 0 (fell through onto the final RET) or as a bail-out onto a bcRET.
  if (BC.Code.Data[Entry + 1].Args[1].Pos = mpImm) and ((p+1)^.Code = bcJIT) then
  begin
    JitCtx.StackTop := Frame + FrameSize;
    r := TJitMethod((p+1)^.Args[4].Data.Addr)(Frame, @JitCtx);
    if (r = 0) or ((r > 0) and ((p + r)^.Code = bcRET)) then
      Exit(pc);
    if r = JIT_STACK_OVERFLOW then
      RaiseJitStackOverflow();
    if r < 0 then
    begin
      TraceCall(pc);
      Exit(nil);
    end;

    // bailed out mid-body: set the call up as usual and let the
    // interpreter run the failing instruction (as bcJIT does)
    Inc(RecursionDepth);
    CallStack.Push(pc, StackPtr, BasePtr, PtrUInt(Entry));
    BasePtr  := Frame;
    StackPtr := Frame + FrameSize;
    MemBases[mpLocal] := Frame;
    Exit(p + r - 1);
  end;

  Inc(RecursionDepth);
  CallStack.Push(pc, StackPtr, BasePtr, PtrUInt(Entry));
  BasePtr  := Frame;
  StackPtr := Frame + FrameSize;
  MemBases[mpLocal] := Frame;
  Result := p;
end;

procedure TInterpreter.RaiseStackOverflow();
begin
  raise EXprStackOverflow.CreateFmt('Stack overflow (recursion depth %d, stack size %d KB)',
    [Self.RecursionDepth + 1, Length(Data) div 1024]);
end;

procedure TInterpreter.RaiseNilCall();
begin
  raise EXprNilCall.Create('Access violation: call of a nil routine');
end;

// What native calls between JIT bodies need (see TJitContext). A block
// that makes native calls switches to a stack of its own when it is entered
// (the thread's stack may be far smaller than the VM's: native calls must
// not run out before the VM stack does). That stack is made once per
// interpreter, so each thread has its own, and only once a block needs it.
const
  {$IFDEF WINDOWS}
  JIT_ALT_STACK_FACTOR = 4;   // a native frame is 128 bytes, a VM frame 32 or more
  {$ELSE}
  JIT_ALT_STACK_FACTOR = 2;   // a native frame is 64 bytes
  {$ENDIF}
  JIT_ALT_STACK_MARGIN = 64 * 1024; // left at the bottom, for signal handlers

procedure TInterpreter.PrepareJitContext(var BC: TBytecode);
var Size: SizeInt;
begin
  JitCtx.StackEnd := @Data[0] + Length(Data);
  JitCtx.Interp   := @Self;
  JitCtx.BC       := @BC;
  {$IF DEFINED(CPUX86_64) and not DEFINED(xpr_DisableJIT)}
  if JitHasCalls and (JitAltStack = nil) then
  begin
    Size := Length(Data) * JIT_ALT_STACK_FACTOR + JIT_ALT_STACK_MARGIN;
    JitAltStack := AllocateExecutableMemory(Size); // read/write, pages made on use
    if JitAltStack = nil then
      raise RuntimeError.Create('Out of memory for the JIT stack');
    JitCtx.AltStackTop := PByte((PtrUInt(JitAltStack) + PtrUInt(Size) - 64) and not PtrUInt(15));
    JitCtx.NativeLimit := PtrUInt(JitAltStack) + JIT_ALT_STACK_MARGIN;
  end;
  {$ENDIF}
end;

procedure TInterpreter.FreeJitStack();
begin
  {$IF DEFINED(CPUX86_64) and not DEFINED(xpr_DisableJIT)}
  if JitAltStack <> nil then
    FreeExecutableMemory(JitAltStack, 0);
  {$ENDIF}
  JitAltStack := nil;
  FillByte(JitCtx, SizeOf(JitCtx), 0);
end;

// A native call between JIT bodies ran out of stack (see EmitNativeCall):
// the calls it made have no interpreter frames, so no depth is known.
procedure TInterpreter.RaiseJitStackOverflow();
begin
  raise EXprStackOverflow.CreateFmt('Stack overflow in JIT compiled calls (stack size %d KB)',
    [Length(Data) div 1024]);
end;

procedure TInterpreter.RaiseNotImplemented(pc: PBytecodeInstruction);
begin
  raise RuntimeError.Create('Not implemented @ - ' + GetEnumName(TypeInfo(EBytecode), Ord(pc^.code)));
end;

procedure TInterpreter.Run(var BC: TBytecode);
var
  {WARNING: DONT ADD MORE GPR LOCAL VARIABLES}
  {         pc is kept in a register only while Run stays simple enough:}
  {         check the disassembly after adding inlined calls or anything}
  {         needing managed temporaries (strings, raise with a message).}
  {         FPC'S OPTIMIZER STRUGGLES}
  {         NOT EVEN A RETURN VALUE}
  pc: PBytecodeInstruction;
  left: Pointer;
  frame: TCallFrame;

{$IF not defined(xpr_DisableJIT) and not defined(xpr_DisableLowJIT)}
{$i interpreter.super.labels.inc}
{$ENDIF}
label WHILE_CASE_ENTER, WHILE_CASE_EXIT;
begin
  // Initialize MemBases shared across this TInterpreter instance
  // JIT needs this, solve before JIT builds

  // Constants cannot be empty - Will always have some data ARRAYLIST_MIN = 32
  ConstPtr := PByte(@BC.Constants.Data[0]);
  GActiveVMTs := @BC.ClassVMTs;
  MemBases[mpConst]  := ConstPtr;
  MemBases[mpGlobal] := GlobalBase;
  MemBases[mpLocal]  := BasePtr;
  MemBases[mpHeap]   := nil;

  {$IFNDEF xpr_DisableJIT}
  if (not Self.HasCreatedJIT) then
  begin
    BeginJIT();
    {$IFNDEF xpr_DisableLowJIT}
    {$i interpreter.super.bc2lb.inc}
    {$ENDIF}
    {$IFDEF CPUX86_64}
    ResolveAutoJIT(BC);
    x86_64_Compile(BC, True);  // capture loops
    x86_64_Compile(BC, False); // capture linear
    {$ENDIF}
    {$IFNDEF xpr_DisableLowJIT}
    Self.GenerateSuperInstructions(BC, JumpTable);
    {$ENDIF}
    SealCode();
    {$IFNDEF EXPRESS}
    PublishFaults();
    {$ENDIF}
    EndJIT();
    Self.HasCreatedJIT := True;
    {$IFDEF VERBOSE}
    WriteLn('JIT compilation successful');
    {$ENDIF}
  end;
  Self.PrepareJitContext(BC);
  {$ENDIF}

  // Set up the PC and start blasting
  pc := @BC.Code.Data[ProgramCounter];

  // from whatever state it was. After a soft stop RunSafe re-enters here to run
  // cleanup frames, and has set SoftStopPending: the stop resumes once they are
  // done (see bcRET_RAISE).
  Self.SetRunning();

  WHILE_CASE_ENTER:
  while pc <> nil do
  begin
    case pc^.Code of
      // all jumpcodes need to check if we can actually do continue
      // Backward absolute jump = potential infinite loop's.
      bcJMP:
        begin
          pc := @BC.Code.Data[pc^.Args[0].Data.i32];
          if (Self.RunCode <> VM_RUNNING) and (PtrUInt(pc) < PtrUInt(Self.ProgramRawLocation)) and Self.MustStop() then
          begin
            pc := nil;
            continue;
          end;
        end;

      bcRELJMP:
          if (pc^.Args[0].Data.i32 < 0) and (Self.RunCode <> VM_RUNNING) and Self.MustStop() then
          begin
            pc := nil;
            continue;
          end else
            Inc(pc, pc^.Args[0].Data.i32);

      bcJZ:
        if (not PBoolean(MEMBASE_0)^) then
          if (pc^.Args[1].Data.i32 < 0) and (Self.RunCode <> VM_RUNNING) and Self.MustStop() then
          begin
            pc := nil;
            continue;
          end else
            Inc(pc, pc^.Args[1].Data.i32);

      bcJNZ:
        if PBoolean(MEMBASE_0)^ then
          if (pc^.Args[1].Data.i32 < 0) and (Self.RunCode <> VM_RUNNING) and Self.MustStop() then
          begin
            pc := nil;
            continue;
          end else
            Inc(pc, pc^.Args[1].Data.i32);

      bcJNIL:
        if (PPointer(MEMBASE_0)^ = nil) then
          if (pc^.Args[1].Data.i32 < 0) and (Self.RunCode <> VM_RUNNING) and Self.MustStop() then
          begin
            pc := nil;
            continue;
          end else
            Inc(pc, pc^.Args[1].Data.i32);

      // case dispatch [subject, low, count]: step to the subject's slot of
      // the table that follows (out of range: the last slot, the default)
      // and take the RELJMP there, in this same dispatch
      bcJTABLE:
        begin
          PtrUInt(left) := PtrUInt(PInt64(MEMBASE_0)^) - PtrUInt(pc^.Args[1].Data.Arg);
          if PtrUInt(left) >= PtrUInt(pc^.Args[2].Data.Arg) then
            PtrUInt(left) := PtrUInt(pc^.Args[2].Data.Arg);
          Inc(pc, PtrInt(left) + 1);
          Inc(pc, pc^.Args[0].Data.i32);
        end;

      bcJTABLE32:
        begin
          PtrUInt(left) := PtrUInt(PtrInt(PInt32(MEMBASE_0)^)) - PtrUInt(pc^.Args[1].Data.Arg);
          if PtrUInt(left) >= PtrUInt(pc^.Args[2].Data.Arg) then
            PtrUInt(left) := PtrUInt(pc^.Args[2].Data.Arg);
          Inc(pc, PtrInt(left) + 1);
          Inc(pc, pc^.Args[0].Data.i32);
        end;

      bcINC_i32: Inc( PInt32(BASEPTR_0)^); // can only be local
      bcINC_u32: Inc(PUInt32(BASEPTR_0)^);
      bcINC_i64: Inc( PInt64(BASEPTR_0)^);
      bcINC_u64: Inc(PUInt64(BASEPTR_0)^);

      // --- FAST ADDRESSING OPERATIONS (FMA) ---
      // Dest = BaseAddr + ElementIndex * ItemSize
      bcFMAD64_64:
        if pc^.Args[3].Pos = mpLocal then PInt64(BASEPTR_3)^ := PUInt64(PtrInt(PPtrInt(MEMBASE_2)^ + PInt64(MEMBASE_0)^ * pc^.Args[1].Data.Addr))^
        else                              PInt64(MEMBASE_3)^ := PUInt64(PtrInt(PPtrInt(MEMBASE_2)^ + PInt64(MEMBASE_0)^ * pc^.Args[1].Data.Addr))^;
      bcFMAD64_32:
        if pc^.Args[3].Pos = mpLocal then PInt64(BASEPTR_3)^ := PUInt64(PPtrInt(MEMBASE_2)^ + PInt32(MEMBASE_0)^ * pc^.Args[1].Data.Addr)^
        else                              PInt64(MEMBASE_3)^ := PUInt64(PPtrInt(MEMBASE_2)^ + PInt32(MEMBASE_0)^ * pc^.Args[1].Data.Addr)^;
      bcFMAD32_64:
        if pc^.Args[3].Pos = mpLocal then PInt32(BASEPTR_3)^ := PUInt32(PtrInt(PPtrInt(MEMBASE_2)^ + PInt64(MEMBASE_0)^ * pc^.Args[1].Data.Addr))^
        else                              PInt32(MEMBASE_3)^ := PUInt32(PtrInt(PPtrInt(MEMBASE_2)^ + PInt64(MEMBASE_0)^ * pc^.Args[1].Data.Addr))^;
      bcFMAD32_32:
        if pc^.Args[3].Pos = mpLocal then PInt32(BASEPTR_3)^ := PUInt32(PPtrInt(MEMBASE_2)^ + PInt32(MEMBASE_0)^ * pc^.Args[1].Data.Addr)^
        else                              PInt32(MEMBASE_3)^ := PUInt32(PPtrInt(MEMBASE_2)^ + PInt32(MEMBASE_0)^ * pc^.Args[1].Data.Addr)^;

      // --- FMA (Fused Multiply-Add) ---
      bcFMA_i8:
        if pc^.Args[3].Pos = mpLocal then PPtrInt(BASEPTR_3)^ := PPtrInt(MEMBASE_2)^ + PInt8(MEMBASE_0)^ * pc^.Args[1].Data.Addr
        else                              PPtrInt(MEMBASE_3)^ := PPtrInt(MEMBASE_2)^ + PInt8(MEMBASE_0)^ * pc^.Args[1].Data.Addr;
      bcFMA_u8:
        if pc^.Args[3].Pos = mpLocal then PPtrInt(BASEPTR_3)^ := PPtrInt(MEMBASE_2)^ + PUInt8(MEMBASE_0)^ * pc^.Args[1].Data.Addr
        else                              PPtrInt(MEMBASE_3)^ := PPtrInt(MEMBASE_2)^ + PUInt8(MEMBASE_0)^ * pc^.Args[1].Data.Addr;
      bcFMA_i16:
        if pc^.Args[3].Pos = mpLocal then PPtrInt(BASEPTR_3)^ := PPtrInt(MEMBASE_2)^ + PInt16(MEMBASE_0)^ * pc^.Args[1].Data.Addr
        else                              PPtrInt(MEMBASE_3)^ := PPtrInt(MEMBASE_2)^ + PInt16(MEMBASE_0)^ * pc^.Args[1].Data.Addr;
      bcFMA_u16:
        if pc^.Args[3].Pos = mpLocal then PPtrInt(BASEPTR_3)^ := PPtrInt(MEMBASE_2)^ + PUInt16(MEMBASE_0)^ * pc^.Args[1].Data.Addr
        else                              PPtrInt(MEMBASE_3)^ := PPtrInt(MEMBASE_2)^ + PUInt16(MEMBASE_0)^ * pc^.Args[1].Data.Addr;
      bcFMA_i32:
        if pc^.Args[3].Pos = mpLocal then PPtrInt(BASEPTR_3)^ := PPtrInt(MEMBASE_2)^ + PInt32(MEMBASE_0)^ * pc^.Args[1].Data.Addr
        else                              PPtrInt(MEMBASE_3)^ := PPtrInt(MEMBASE_2)^ + PInt32(MEMBASE_0)^ * pc^.Args[1].Data.Addr;
      bcFMA_u32:
        if pc^.Args[3].Pos = mpLocal then PPtrInt(BASEPTR_3)^ := PPtrInt(MEMBASE_2)^ + PUInt32(MEMBASE_0)^ * pc^.Args[1].Data.Addr
        else                              PPtrInt(MEMBASE_3)^ := PPtrInt(MEMBASE_2)^ + PUInt32(MEMBASE_0)^ * pc^.Args[1].Data.Addr;
      bcFMA_i64:
        if pc^.Args[3].Pos = mpLocal then PPtrInt(BASEPTR_3)^ := PPtrInt(MEMBASE_2)^ + PInt64(MEMBASE_0)^ * pc^.Args[1].Data.Addr
        else                              PPtrInt(MEMBASE_3)^ := PPtrInt(MEMBASE_2)^ + PInt64(MEMBASE_0)^ * pc^.Args[1].Data.Addr;
      bcFMA_u64:
        if pc^.Args[3].Pos = mpLocal then PPtrInt(BASEPTR_3)^ := PPtrInt(MEMBASE_2)^ + PUInt64(MEMBASE_0)^ * pc^.Args[1].Data.Addr
        else                              PPtrInt(MEMBASE_3)^ := PPtrInt(MEMBASE_2)^ + PUInt64(MEMBASE_0)^ * pc^.Args[1].Data.Addr;

      // --- DEREFERENCES AND POINTERS ---
      bcADDR:   PPointer(MEMBASE_0)^ := MEMBASE_1;
      bcDREF:   Move(Pointer(PPointer(MEMBASE_1)^)^, Pointer(MEMBASE_0)^, pc^.Args[2].Data.Addr);
      bcDREF32: PUInt32(MEMBASE_0)^ := PUInt32(PPointer(MEMBASE_1)^)^;
      bcDREF64: PUInt64(MEMBASE_0)^ := PUInt64(PPointer(MEMBASE_1)^)^;

      // -----------------------------------------------------------------------
      // --- SPECIALIZED BINARY MATH (Dest is Local, Sources are Branchless) ---
      // -----------------------------------------------------------------------

      // --- ADD (+) ---
      bcADD_i32:
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := PInt32  (MEMBASE_0)^ + PInt32  (MEMBASE_1)^
        else                              PInt32  (MEMBASE_2)^ := PInt32  (MEMBASE_0)^ + PInt32  (MEMBASE_1)^;
      bcADD_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ + PUInt32 (MEMBASE_1)^
        else                              PUInt32 (MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ + PUInt32 (MEMBASE_1)^;
      bcADD_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := PInt64  (MEMBASE_0)^ + PInt64  (MEMBASE_1)^
        else                              PInt64  (MEMBASE_2)^ := PInt64  (MEMBASE_0)^ + PInt64  (MEMBASE_1)^;
      bcADD_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ + PUInt64 (MEMBASE_1)^
        else                              PUInt64 (MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ + PUInt64 (MEMBASE_1)^;
      bcADD_f32:
        if pc^.Args[2].Pos = mpLocal then PFloat32(BASEPTR_2)^ := PFloat32(MEMBASE_0)^ + PFloat32(MEMBASE_1)^
        else                              PFloat32(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ + PFloat32(MEMBASE_1)^;
      bcADD_f64:
        if pc^.Args[2].Pos = mpLocal then PFloat64(BASEPTR_2)^ := PFloat64(MEMBASE_0)^ + PFloat64(MEMBASE_1)^
        else                              PFloat64(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ + PFloat64(MEMBASE_1)^;

      // --- SUB (-) ---
      bcSUB_i32:
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := PInt32  (MEMBASE_0)^ - PInt32  (MEMBASE_1)^
        else                              PInt32  (MEMBASE_2)^ := PInt32  (MEMBASE_0)^ - PInt32  (MEMBASE_1)^;
      bcSUB_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ - PUInt32 (MEMBASE_1)^
        else                              PUInt32 (MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ - PUInt32 (MEMBASE_1)^;
      bcSUB_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := PInt64  (MEMBASE_0)^ - PInt64  (MEMBASE_1)^
        else                              PInt64  (MEMBASE_2)^ := PInt64  (MEMBASE_0)^ - PInt64  (MEMBASE_1)^;
      bcSUB_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ - PUInt64 (MEMBASE_1)^
        else                              PUInt64 (MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ - PUInt64 (MEMBASE_1)^;
      bcSUB_f32:
        if pc^.Args[2].Pos = mpLocal then PFloat32(BASEPTR_2)^ := PFloat32(MEMBASE_0)^ - PFloat32(MEMBASE_1)^
        else                              PFloat32(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ - PFloat32(MEMBASE_1)^;
      bcSUB_f64:
        if pc^.Args[2].Pos = mpLocal then PFloat64(BASEPTR_2)^ := PFloat64(MEMBASE_0)^ - PFloat64(MEMBASE_1)^
        else                              PFloat64(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ - PFloat64(MEMBASE_1)^;

      // --- MUL (*) ---
      bcMUL_i32:
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := PInt32  (MEMBASE_0)^ * PInt32  (MEMBASE_1)^
        else                              PInt32  (MEMBASE_2)^ := PInt32  (MEMBASE_0)^ * PInt32  (MEMBASE_1)^;
      bcMUL_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ * PUInt32 (MEMBASE_1)^
        else                              PUInt32 (MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ * PUInt32 (MEMBASE_1)^;
      bcMUL_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := PInt64  (MEMBASE_0)^ * PInt64  (MEMBASE_1)^
        else                              PInt64  (MEMBASE_2)^ := PInt64  (MEMBASE_0)^ * PInt64  (MEMBASE_1)^;
      bcMUL_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ * PUInt64 (MEMBASE_1)^
        else                              PUInt64 (MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ * PUInt64 (MEMBASE_1)^;
      bcMUL_f32:
        if pc^.Args[2].Pos = mpLocal then PFloat32(BASEPTR_2)^ := PFloat32(MEMBASE_0)^ * PFloat32(MEMBASE_1)^
        else                              PFloat32(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ * PFloat32(MEMBASE_1)^;
      bcMUL_f64:
        if pc^.Args[2].Pos = mpLocal then PFloat64(BASEPTR_2)^ := PFloat64(MEMBASE_0)^ * PFloat64(MEMBASE_1)^
        else                              PFloat64(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ * PFloat64(MEMBASE_1)^;

      // --- DIV (div / /) ---
      bcDIV_i32:
        {$IFDEF CPU32}
        PInt32(MEMBASE_2)^ := Div32(PInt32(MEMBASE_0)^, PInt32(MEMBASE_1)^);
        {$ELSE}
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := PInt32  (MEMBASE_0)^ div PInt32  (MEMBASE_1)^
        else                              PInt32  (MEMBASE_2)^ := PInt32  (MEMBASE_0)^ div PInt32  (MEMBASE_1)^;
        {$ENDIF}
      bcDIV_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ div PUInt32 (MEMBASE_1)^
        else                              PUInt32 (MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ div PUInt32 (MEMBASE_1)^;
      bcDIV_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := PInt64  (MEMBASE_0)^ div PInt64  (MEMBASE_1)^
        else                              PInt64  (MEMBASE_2)^ := PInt64  (MEMBASE_0)^ div PInt64  (MEMBASE_1)^;
      bcDIV_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ div PUInt64 (MEMBASE_1)^
        else                              PUInt64 (MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ div PUInt64 (MEMBASE_1)^;
      bcDIV_f32:
        if pc^.Args[2].Pos = mpLocal then PFloat32(BASEPTR_2)^ := PFloat32(MEMBASE_0)^  /  PFloat32(MEMBASE_1)^
        else                              PFloat32(MEMBASE_2)^ := PFloat32(MEMBASE_0)^  /  PFloat32(MEMBASE_1)^;
      bcDIV_f64:
        if pc^.Args[2].Pos = mpLocal then PFloat64(BASEPTR_2)^ := PFloat64(MEMBASE_0)^  /  PFloat64(MEMBASE_1)^
        else                              PFloat64(MEMBASE_2)^ := PFloat64(MEMBASE_0)^  /  PFloat64(MEMBASE_1)^;

      // --- MOD (mod) ---
      bcMOD_i32:
        {$IFDEF CPU32}
        PInt32(MEMBASE_2)^ := Mod32(PInt32(MEMBASE_0)^, PInt32(MEMBASE_1)^);
        {$ELSE}
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := PInt32  (MEMBASE_0)^ mod PInt32  (MEMBASE_1)^
        else                              PInt32  (MEMBASE_2)^ := PInt32  (MEMBASE_0)^ mod PInt32  (MEMBASE_1)^;
        {$ENDIF}
      bcMOD_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ mod PUInt32 (MEMBASE_1)^
        else                              PUInt32 (MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ mod PUInt32 (MEMBASE_1)^;
      bcMOD_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := PInt64  (MEMBASE_0)^ mod PInt64  (MEMBASE_1)^
        else                              PInt64  (MEMBASE_2)^ := PInt64  (MEMBASE_0)^ mod PInt64  (MEMBASE_1)^;
      bcMOD_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ mod PUInt64 (MEMBASE_1)^
        else                              PUInt64 (MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ mod PUInt64 (MEMBASE_1)^;
      bcMOD_f32:
        if pc^.Args[2].Pos = mpLocal then PFloat32(BASEPTR_2)^ := PFloat32(MEMBASE_0)^ mod PFloat32(MEMBASE_1)^
        else                              PFloat32(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ mod PFloat32(MEMBASE_1)^;
      bcMOD_f64:
        if pc^.Args[2].Pos = mpLocal then PFloat64(BASEPTR_2)^ := PFloat64(MEMBASE_0)^ mod PFloat64(MEMBASE_1)^
        else                              PFloat64(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ mod PFloat64(MEMBASE_1)^;

      // --- POW (Power) ---
      bcPOW_i32:
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := Power(PInt32  (MEMBASE_0)^, PInt32  (MEMBASE_1)^)
        else                              PInt32  (MEMBASE_2)^ := Power(PInt32  (MEMBASE_0)^, PInt32  (MEMBASE_1)^);
      bcPOW_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := Power(PUInt32 (MEMBASE_0)^, PUInt32 (MEMBASE_1)^)
        else                              PUInt32 (MEMBASE_2)^ := Power(PUInt32 (MEMBASE_0)^, PUInt32 (MEMBASE_1)^);
      bcPOW_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := Power(PInt64  (MEMBASE_0)^, PInt64  (MEMBASE_1)^)
        else                              PInt64  (MEMBASE_2)^ := Power(PInt64  (MEMBASE_0)^, PInt64  (MEMBASE_1)^);
      bcPOW_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := Power(PUInt64 (MEMBASE_0)^, PUInt64 (MEMBASE_1)^)
        else                              PUInt64 (MEMBASE_2)^ := Power(PUInt64 (MEMBASE_0)^, PUInt64 (MEMBASE_1)^);
      bcPOW_f32:
        if pc^.Args[2].Pos = mpLocal then PFloat32(BASEPTR_2)^ := Power(PFloat32(MEMBASE_0)^, PFloat32(MEMBASE_1)^)
        else                              PFloat32(MEMBASE_2)^ := Power(PFloat32(MEMBASE_0)^, PFloat32(MEMBASE_1)^);
      bcPOW_f64:
        if pc^.Args[2].Pos = mpLocal then PFloat64(BASEPTR_2)^ := Power(PFloat64(MEMBASE_0)^, PFloat64(MEMBASE_1)^)
        else                              PFloat64(MEMBASE_2)^ := Power(PFloat64(MEMBASE_0)^, PFloat64(MEMBASE_1)^);

      // -----------------------------------------------------------------------
      // --- COMPARISON OPERATORS (Returns Boolean)                          ---
      // -----------------------------------------------------------------------

      // --- EQ (=) ---
      bcEQ_i32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt32  (MEMBASE_0)^ = PInt32  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt32  (MEMBASE_0)^ = PInt32  (MEMBASE_1)^;
      bcEQ_u32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ = PUInt32 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ = PUInt32 (MEMBASE_1)^;
      bcEQ_i64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt64  (MEMBASE_0)^ = PInt64  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt64  (MEMBASE_0)^ = PInt64  (MEMBASE_1)^;
      bcEQ_u64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ = PUInt64 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ = PUInt64 (MEMBASE_1)^;
      bcEQ_f32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat32(MEMBASE_0)^ = PFloat32(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ = PFloat32(MEMBASE_1)^;
      bcEQ_f64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat64(MEMBASE_0)^ = PFloat64(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ = PFloat64(MEMBASE_1)^;

      // --- NE (<>) ---
      bcNE_i32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt32  (MEMBASE_0)^ <> PInt32  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt32  (MEMBASE_0)^ <> PInt32  (MEMBASE_1)^;
      bcNE_u32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ <> PUInt32 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ <> PUInt32 (MEMBASE_1)^;
      bcNE_i64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt64(MEMBASE_0)^ <> PInt64(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt64(MEMBASE_0)^ <> PInt64(MEMBASE_1)^;
      bcNE_u64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ <> PUInt64 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ <> PUInt64 (MEMBASE_1)^;
      bcNE_f32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat32(MEMBASE_0)^ <> PFloat32(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ <> PFloat32(MEMBASE_1)^;
      bcNE_f64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat64(MEMBASE_0)^ <> PFloat64(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ <> PFloat64(MEMBASE_1)^;

      // --- LT (<) ---
      bcLT_i32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt32  (MEMBASE_0)^ < PInt32  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt32  (MEMBASE_0)^ < PInt32  (MEMBASE_1)^;
      bcLT_u32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ < PUInt32 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ < PUInt32 (MEMBASE_1)^;
      bcLT_i64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt64  (MEMBASE_0)^ < PInt64  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt64  (MEMBASE_0)^ < PInt64  (MEMBASE_1)^;
      bcLT_u64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ < PUInt64 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ < PUInt64 (MEMBASE_1)^;
      bcLT_f32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat32(MEMBASE_0)^ < PFloat32(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ < PFloat32(MEMBASE_1)^;
      bcLT_f64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat64(MEMBASE_0)^ < PFloat64(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ < PFloat64(MEMBASE_1)^;

      // --- GT (>) ---
      bcGT_i32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt32  (MEMBASE_0)^ > PInt32  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt32  (MEMBASE_0)^ > PInt32  (MEMBASE_1)^;
      bcGT_u32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ > PUInt32 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ > PUInt32 (MEMBASE_1)^;
      bcGT_i64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt64  (MEMBASE_0)^ > PInt64  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt64  (MEMBASE_0)^ > PInt64  (MEMBASE_1)^;
      bcGT_u64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ > PUInt64 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ > PUInt64 (MEMBASE_1)^;
      bcGT_f32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat32(MEMBASE_0)^ > PFloat32(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ > PFloat32(MEMBASE_1)^;
      bcGT_f64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat64(MEMBASE_0)^ > PFloat64(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ > PFloat64(MEMBASE_1)^;

      // --- GTE (>=) ---
      bcGTE_i32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt32  (MEMBASE_0)^ >= PInt32  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt32  (MEMBASE_0)^ >= PInt32  (MEMBASE_1)^;
      bcGTE_u32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ >= PUInt32 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ >= PUInt32 (MEMBASE_1)^;
      bcGTE_i64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt64  (MEMBASE_0)^ >= PInt64  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt64  (MEMBASE_0)^ >= PInt64  (MEMBASE_1)^;
      bcGTE_u64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ >= PUInt64 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ >= PUInt64 (MEMBASE_1)^;
      bcGTE_f32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat32(MEMBASE_0)^ >= PFloat32(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ >= PFloat32(MEMBASE_1)^;
      bcGTE_f64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat64(MEMBASE_0)^ >= PFloat64(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ >= PFloat64(MEMBASE_1)^;

      // --- LTE (<=) ---
      bcLTE_i32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt32  (MEMBASE_0)^ <= PInt32  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt32  (MEMBASE_0)^ <= PInt32  (MEMBASE_1)^;
      bcLTE_u32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ <= PUInt32 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ <= PUInt32 (MEMBASE_1)^;
      bcLTE_i64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PInt64  (MEMBASE_0)^ <= PInt64  (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PInt64  (MEMBASE_0)^ <= PInt64  (MEMBASE_1)^;
      bcLTE_u64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ <= PUInt64 (MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ <= PUInt64 (MEMBASE_1)^;
      bcLTE_f32:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat32(MEMBASE_0)^ <= PFloat32(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat32(MEMBASE_0)^ <= PFloat32(MEMBASE_1)^;
      bcLTE_f64:
        if pc^.Args[2].Pos = mpLocal then PBoolean(BASEPTR_2)^ := PFloat64(MEMBASE_0)^ <= PFloat64(MEMBASE_1)^
        else                              PBoolean(MEMBASE_2)^ := PFloat64(MEMBASE_0)^ <= PFloat64(MEMBASE_1)^;

      // -----------------------------------------------------------------------
      // --- BITWISE OPERATORS (Integers Only)                               ---
      // -----------------------------------------------------------------------

      // --- BND (and) ---
      bcBND_i32:
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := PInt32  (MEMBASE_0)^ and PInt32  (MEMBASE_1)^
        else                              PInt32  (MEMBASE_2)^ := PInt32  (MEMBASE_0)^ and PInt32  (MEMBASE_1)^;
      bcBND_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ and PUInt32 (MEMBASE_1)^
        else                              PUInt32 (MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ and PUInt32 (MEMBASE_1)^;
      bcBND_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := PInt64  (MEMBASE_0)^ and PInt64  (MEMBASE_1)^
        else                              PInt64  (MEMBASE_2)^ := PInt64  (MEMBASE_0)^ and PInt64  (MEMBASE_1)^;
      bcBND_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ and PUInt64 (MEMBASE_1)^
        else                              PUInt64 (MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ and PUInt64 (MEMBASE_1)^;

      // --- SHL (shl) ---
      bcSHL_i32:
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := PInt32  (MEMBASE_0)^ shl PInt32  (MEMBASE_1)^
        else                              PInt32  (MEMBASE_2)^ := PInt32  (MEMBASE_0)^ shl PInt32  (MEMBASE_1)^;
      bcSHL_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ shl PUInt32 (MEMBASE_1)^
        else                              PUInt32 (MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ shl PUInt32 (MEMBASE_1)^;
      bcSHL_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := PInt64  (MEMBASE_0)^ shl PInt64  (MEMBASE_1)^
        else                              PInt64  (MEMBASE_2)^ := PInt64  (MEMBASE_0)^ shl PInt64  (MEMBASE_1)^;
      bcSHL_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ shl PUInt64 (MEMBASE_1)^
        else                              PUInt64 (MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ shl PUInt64 (MEMBASE_1)^;

      // --- SHR (shr) ---
      bcSHR_i32:
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := PInt32  (MEMBASE_0)^ shr PInt32  (MEMBASE_1)^
        else                              PInt32  (MEMBASE_2)^ := PInt32  (MEMBASE_0)^ shr PInt32  (MEMBASE_1)^;
      bcSHR_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ shr PUInt32 (MEMBASE_1)^
        else                              PUInt32 (MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ shr PUInt32 (MEMBASE_1)^;
      bcSHR_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := PInt64  (MEMBASE_0)^ shr PInt64  (MEMBASE_1)^
        else                              PInt64  (MEMBASE_2)^ := PInt64  (MEMBASE_0)^ shr PInt64  (MEMBASE_1)^;
      bcSHR_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ shr PUInt64 (MEMBASE_1)^
        else                              PUInt64 (MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ shr PUInt64 (MEMBASE_1)^;

      // --- XOR (xor) ---
      bcXOR_i32:
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := PInt32  (MEMBASE_0)^ xor PInt32  (MEMBASE_1)^
        else                              PInt32  (MEMBASE_2)^ := PInt32  (MEMBASE_0)^ xor PInt32  (MEMBASE_1)^;
      bcXOR_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ xor PUInt32 (MEMBASE_1)^
        else                              PUInt32 (MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ xor PUInt32 (MEMBASE_1)^;
      bcXOR_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := PInt64  (MEMBASE_0)^ xor PInt64  (MEMBASE_1)^
        else                              PInt64  (MEMBASE_2)^ := PInt64  (MEMBASE_0)^ xor PInt64  (MEMBASE_1)^;
      bcXOR_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ xor PUInt64 (MEMBASE_1)^
        else                              PUInt64 (MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ xor PUInt64 (MEMBASE_1)^;

      // --- BOR (or) ---
      bcBOR_i32:
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := PInt32  (MEMBASE_0)^ or PInt32  (MEMBASE_1)^
        else                              PInt32  (MEMBASE_2)^ := PInt32  (MEMBASE_0)^ or PInt32  (MEMBASE_1)^;
      bcBOR_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := PUInt32 (MEMBASE_0)^ or PUInt32 (MEMBASE_1)^
        else                              PUInt32 (MEMBASE_2)^ := PUInt32 (MEMBASE_0)^ or PUInt32 (MEMBASE_1)^;
      bcBOR_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := PInt64  (MEMBASE_0)^ or PInt64  (MEMBASE_1)^
        else                              PInt64  (MEMBASE_2)^ := PInt64  (MEMBASE_0)^ or PInt64  (MEMBASE_1)^;
      bcBOR_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := PUInt64 (MEMBASE_0)^ or PUInt64 (MEMBASE_1)^
        else                              PUInt64 (MEMBASE_2)^ := PUInt64 (MEMBASE_0)^ or PUInt64 (MEMBASE_1)^;

      // --- SAR (Arithmetic Shift Right) ---
      bcSAR_i32:
        if pc^.Args[2].Pos = mpLocal then PInt32  (BASEPTR_2)^ := Sar(PInt32  (MEMBASE_0)^, PInt32  (MEMBASE_1)^)
        else                              PInt32  (MEMBASE_2)^ := Sar(PInt32  (MEMBASE_0)^, PInt32  (MEMBASE_1)^);
      bcSAR_u32:
        if pc^.Args[2].Pos = mpLocal then PUInt32 (BASEPTR_2)^ := Sar(PUInt32 (MEMBASE_0)^, PUInt32 (MEMBASE_1)^)
        else                              PUInt32 (MEMBASE_2)^ := Sar(PUInt32 (MEMBASE_0)^, PUInt32 (MEMBASE_1)^);
      bcSAR_i64:
        if pc^.Args[2].Pos = mpLocal then PInt64  (BASEPTR_2)^ := Sar(PInt64  (MEMBASE_0)^, PInt64  (MEMBASE_1)^)
        else                              PInt64  (MEMBASE_2)^ := Sar(PInt64  (MEMBASE_0)^, PInt64  (MEMBASE_1)^);
      bcSAR_u64:
        if pc^.Args[2].Pos = mpLocal then PUInt64 (BASEPTR_2)^ := Sar(PUInt64 (MEMBASE_0)^, PUInt64 (MEMBASE_1)^)
        else                              PUInt64 (MEMBASE_2)^ := Sar(PUInt64 (MEMBASE_0)^, PUInt64 (MEMBASE_1)^);


      // -------------------------------------------------------------
      // --- MOV OPERATIONS (Dest is Local, Src is Branchless)     ---
      // -------------------------------------------------------------

      // --- Same-Size or Truncating ---
      bcMOV8:  PInt8 (MEMBASE_0)^ := PInt8 (MEMBASE_1)^;
      bcMOV16: PInt16(MEMBASE_0)^ := PInt16(MEMBASE_1)^;
      bcMOV32: PInt32(MEMBASE_0)^ := PInt32(MEMBASE_1)^;
      bcMOV64: PInt64(MEMBASE_0)^ := PInt64(MEMBASE_1)^;

      // --- Widening Signed (Sign Extension) ---
      bcMOVSX16_8:  PInt16(MEMBASE_0)^ := Int16(PInt8(MEMBASE_1)^);
      bcMOVSX32_8:  PInt32(MEMBASE_0)^ := Int32(PInt8(MEMBASE_1)^);
      bcMOVSX32_16: PInt32(MEMBASE_0)^ := Int32(PInt16(MEMBASE_1)^);
      bcMOVSX64_8:  PInt64(MEMBASE_0)^ := Int64(PInt8(MEMBASE_1)^);
      bcMOVSX64_16: PInt64(MEMBASE_0)^ := Int64(PInt16(MEMBASE_1)^);
      bcMOVSX64_32: PInt64(MEMBASE_0)^ := Int64(PInt32(MEMBASE_1)^);

      // --- Widening Unsigned (Zero Extension) ---
      bcMOVZX16_8:  PUInt16(MEMBASE_0)^ := UInt16(PUInt8(MEMBASE_1)^);
      bcMOVZX32_8:  PUInt32(MEMBASE_0)^ := UInt32(PUInt8(MEMBASE_1)^);
      bcMOVZX32_16: PUInt32(MEMBASE_0)^ := UInt32(PUInt16(MEMBASE_1)^);
      bcMOVZX64_8:  PUInt64(MEMBASE_0)^ := UInt64(PUInt8(MEMBASE_1)^);
      bcMOVZX64_16: PUInt64(MEMBASE_0)^ := UInt64(PUInt16(MEMBASE_1)^);
      bcMOVZX64_32: PUInt64(MEMBASE_0)^ := UInt64(PUInt32(MEMBASE_1)^);

      // --- Float Conversion ---
      bcMOVF32_i32: PFloat32(MEMBASE_0)^ := Float32(PInt32(MEMBASE_1)^);
      bcMOVF32_u32: PFloat32(MEMBASE_0)^ := Float32(PUInt32(MEMBASE_1)^);
      bcMOVF32_i64: PFloat32(MEMBASE_0)^ := Float32(PInt64(MEMBASE_1)^);
      bcMOVF32_u64: PFloat32(MEMBASE_0)^ := Float32(PUInt64(MEMBASE_1)^);
      bcMOVF32_f32: PFloat32(MEMBASE_0)^ := PFloat32(MEMBASE_1)^;
      bcMOVF32_f64: PFloat32(MEMBASE_0)^ := Float32(PFloat64(MEMBASE_1)^);

      bcMOVF64_i32: PFloat64(MEMBASE_0)^ := Float64(PInt32(MEMBASE_1)^);
      bcMOVF64_u32: PFloat64(MEMBASE_0)^ := Float64(PUInt32(MEMBASE_1)^);
      bcMOVF64_i64: PFloat64(MEMBASE_0)^ := Float64(PInt64(MEMBASE_1)^);
      bcMOVF64_u64: PFloat64(MEMBASE_0)^ := Float64(PUInt64(MEMBASE_1)^);
      bcMOVF64_f32: PFloat64(MEMBASE_0)^ := Float64(PFloat32(MEMBASE_1)^);
      bcMOVF64_f64: PFloat64(MEMBASE_0)^ := PFloat64(MEMBASE_1)^;


      // -------------------------------------------------------------
      // --- STORE OPERATIONS (Dest is Reference, Src is Branchless) -
      // -------------------------------------------------------------

      // --- Same-Size or Truncating ---
      bcSTORE8:  PInt8 (PPointer(MEMBASE_0)^)^ := PInt8 (MEMBASE_1)^;
      bcSTORE16: PInt16(PPointer(MEMBASE_0)^)^ := PInt16(MEMBASE_1)^;
      bcSTORE32: PInt32(PPointer(MEMBASE_0)^)^ := PInt32(MEMBASE_1)^;
      bcSTORE64: PInt64(PPointer(MEMBASE_0)^)^ := PInt64(MEMBASE_1)^;

      // --- Widening Signed (Sign Extension) ---
      bcSTORESX16_8:  PInt16(PPointer(MEMBASE_0)^)^ := Int16(PInt8(MEMBASE_1)^);
      bcSTORESX32_8:  PInt32(PPointer(MEMBASE_0)^)^ := Int32(PInt8(MEMBASE_1)^);
      bcSTORESX32_16: PInt32(PPointer(MEMBASE_0)^)^ := Int32(PInt16(MEMBASE_1)^);
      bcSTORESX64_8:  PInt64(PPointer(MEMBASE_0)^)^ := Int64(PInt8(MEMBASE_1)^);
      bcSTORESX64_16: PInt64(PPointer(MEMBASE_0)^)^ := Int64(PInt16(MEMBASE_1)^);
      bcSTORESX64_32: PInt64(PPointer(MEMBASE_0)^)^ := Int64(PInt32(MEMBASE_1)^);

      // --- Widening Unsigned (Zero Extension) ---
      bcSTOREZX16_8:  PUInt16(PPointer(MEMBASE_0)^)^ := UInt16(PUInt8(MEMBASE_1)^);
      bcSTOREZX32_8:  PUInt32(PPointer(MEMBASE_0)^)^ := UInt32(PUInt8(MEMBASE_1)^);
      bcSTOREZX32_16: PUInt32(PPointer(MEMBASE_0)^)^ := UInt32(PUInt16(MEMBASE_1)^);
      bcSTOREZX64_8:  PUInt64(PPointer(MEMBASE_0)^)^ := UInt64(PUInt8(MEMBASE_1)^);
      bcSTOREZX64_16: PUInt64(PPointer(MEMBASE_0)^)^ := UInt64(PUInt16(MEMBASE_1)^);
      bcSTOREZX64_32: PUInt64(PPointer(MEMBASE_0)^)^ := UInt64(PUInt32(MEMBASE_1)^);

      // --- Float Conversion ---
      bcSTOREF32_i32: PFloat32(PPointer(MEMBASE_0)^)^ := Float32(PInt32(MEMBASE_1)^);
      bcSTOREF32_u32: PFloat32(PPointer(MEMBASE_0)^)^ := Float32(PUInt32(MEMBASE_1)^);
      bcSTOREF32_i64: PFloat32(PPointer(MEMBASE_0)^)^ := Float32(PInt64(MEMBASE_1)^);
      bcSTOREF32_u64: PFloat32(PPointer(MEMBASE_0)^)^ := Float32(PUInt64(MEMBASE_1)^);
      bcSTOREF32_f32: PFloat32(PPointer(MEMBASE_0)^)^ := PFloat32(MEMBASE_1)^;
      bcSTOREF32_f64: PFloat32(PPointer(MEMBASE_0)^)^ := Float32(PFloat64(MEMBASE_1)^);

      bcSTOREF64_i32: PFloat64(PPointer(MEMBASE_0)^)^ := Float64(PInt32(MEMBASE_1)^);
      bcSTOREF64_u32: PFloat64(PPointer(MEMBASE_0)^)^ := Float64(PUInt32(MEMBASE_1)^);
      bcSTOREF64_i64: PFloat64(PPointer(MEMBASE_0)^)^ := Float64(PInt64(MEMBASE_1)^);
      bcSTOREF64_u64: PFloat64(PPointer(MEMBASE_0)^)^ := Float64(PUInt64(MEMBASE_1)^);
      bcSTOREF64_f32: PFloat64(PPointer(MEMBASE_0)^)^ := Float64(PFloat32(MEMBASE_1)^);
      bcSTOREF64_f64: PFloat64(PPointer(MEMBASE_0)^)^ := PFloat64(MEMBASE_1)^;

      // =======================================================================
      // JIT AND SUPERINSTRUCTION FASTPATHS
      // =======================================================================
      bcJIT:
        begin
          JitCtx.StackTop := StackPtr;
          PtrInt(Left) := TJITMethod(pc^.Args[4].Data.Addr)(BasePtr, @JitCtx);
          if PtrInt(Left) = 0 then
            Inc(pc, pc^.Args[3].Data.Addr-1) // the trace's length
          else if PtrInt(Left) < 0 then
          begin
            if PtrInt(Left) = JIT_STACK_OVERFLOW then Self.RaiseJitStackOverflow();
            pc := nil; // it raised, as bcRAISE does
            continue;
          end else
          begin
            Inc(pc, PtrInt(Left) - 1); // Increment towards failure point
            continue;
          end;
        end;

      bcSUPER:
        begin
          TSuperMethod(pc^.Args[4].Data.Addr)();

          // merge; leave the jump to the main loop when a stop is requested,
          // so its backward-jump check can end a loop made only of these
          while Self.RunCode = VM_RUNNING do
            case pc^.Code of
              bcJZ: if not PBoolean(MEMBASE_0)^ then Inc(pc, pc^.Args[1].Data.i32+1) else Inc(pc);
              bcJNZ:if     PBoolean(MEMBASE_0)^ then Inc(pc, pc^.Args[1].Data.i32+1) else Inc(pc);
              bcRELJMP: Inc(pc, pc^.Args[0].Data.i32+1);
              bcSUPER: TSuperMethod(pc^.Args[4].Data.Addr)();
              else Break;
            end;

          Dec(pc);
        end;



      // =======================================================================
      // GENERALIZED SLOWPATHS
      // =======================================================================
      bcADD..bcSAR:
        HandleBinary(pc);

      bcMOV:
        HandleMOV(pc);

      bcSTORE:
        HandleSTORE(pc);

      // =======================================================================
      // OTHER SYSTEM AND API CALLS
      // =======================================================================

      bcLOAD_GLOBAL: PPointer(MEMBASE_0)^ := Global(pc^.Args[1].Data.Addr);
      bcCOPY_GLOBAL: PPointer(MEMBASE_0)^ := PPointer(Global(pc^.Args[1].Data.Addr))^;

      bcFILL:
        FillByte(Pointer(MEMBASE_0)^, pc^.Args[1].Data.Addr, pc^.Args[2].Data.u8);

      // --- THIS SHOULD ONLY HAPPEN AT GLOBAL SCOPE - Leaving it as MEMBASE_0 just in case.
      bcSET_ERRHANDLER:
        if pc^.Args[1].Data.Addr <= Ord(High(ENativeErrorKind)) then
          Self.NativeTemplates[ENativeErrorKind(pc^.Args[1].Data.Addr)] := PPointer(MEMBASE_0)^;

      bcBCHK:
        if Self.BoundsCheck(pc) = 1 then
        begin
          Self.RunCode := VM_EXCEPTION;
          pc := nil;
          continue;
        end;

      bcRAISE:
        begin
          if PPointer(MEMBASE_0)^ <> Self.CurrentException then
          begin
            // Transfer ownership: The objects reference (either the constructor is rc=1,
            // or the compiler-emitted IncRef for existing vars) moves to CurrentException.
            // !! No incref.

            // However we might need to DecRef CurrentException since we are overwriting it.
            if (Self.CurrentException <> nil) then
              Self.ReleaseException(Self.CurrentException);

            Self.CurrentException := PPointer(MEMBASE_0)^;
          end
          else // raised again: it has that reference already
            Self.DropReference(Self.CurrentException);

          // the re-raise at the end of a finally run by Halt goes on stopping
          if Self.SoftStopPending then Self.RunCode := VM_SOFT_STOP
          else Self.RunCode := VM_EXCEPTION;
          pc := nil;
          continue;
        end;

      bcGET_EXCEPTION:
        begin
        NoteHandled(Self.CurrentException);
        // Equal objects? No entry here!
        if PPointer(MEMBASE_0)^ <> Self.CurrentException then
        begin
          // Decrement other object
          if PPointer(MEMBASE_0)^ <> nil then
            Self.ReleaseException(PPointer(MEMBASE_0)^);

          PPointer(MEMBASE_0)^ := Self.CurrentException;
          if Self.CurrentException <> nil then
            Self.IncRef(Self.CurrentException, xtClass);
        end;
        end;

      bcUNSET_EXCEPTION:
        begin
          NoteHandled(nil);
          Self.ReleaseException(Self.CurrentException); // release our reference
          Self.CurrentException := nil;
        end;

      bcNEW:     Self.NewClassOpcode(pc,bc);
      bcDYNCAST: Self.DynCastOpcode(BC.ClassVMTs,pc);
      bcCLASSREF: PPtrInt(MEMBASE_0)^ := PtrInt(pc^.Args[1].Data.i32) + 1;

      bcRELEASE:
        begin
          left := PPointer(MEMBASE_0)^;
          FreeMem(left - SizeOf(Pointer)*3);
          PPointer(MEMBASE_0)^ := nil;
        end;

      bcIS:
        begin
          left := PPointer(MEMBASE_1)^;
          if left = nil then
            PBoolean(MEMBASE_0)^ := False
          else
            PBoolean(MEMBASE_0)^ := Self.IsA(
              BC.ClassVMTs,
              Self.ClassIDOf(BC.ClassVMTs, left),
              pc^.Args[2].Data.i32
            );
        end;

      // try-except looses track of exactly what BC triggered exception
      // TODO XXX
      bcIncTry: Self.PushTryFrame(pc);
      bcDecTry: TryStack.Pop();

      bcINCLOCK: Self.IncRef(PPointer(MEMBASE_0)^, pc^.Args[0].BaseType);
      bcDECLOCK: Self.DecRef(PPointer(MEMBASE_0)^, pc^.Args[0].BaseType);

      bcUNIQUE_LIT:
        begin
          // Args[0] is the string's slot, or (Args[1]=1) a pointer to it
          if pc^.Args[1].Data.Arg = 0 then
            UniqueLiteralStr(MEMBASE_0)
          else
            UniqueLiteralStr(PPointer(MEMBASE_0)^);
        end;

      bcREFCNT:
        Self.ArrayRefcount(
          PPointer(Pointer(MEMBASE_0)^)^,
          PPointer(MEMBASE_1)^,
          pc^.Args[0].BaseType
        );

      // --- String operations
      bcLOAD_STR, bcLOAD_USTR, bcADD_STR, bcADD_USTR, bcCh2Str, bcCh2UStr:
        HandleStringOp(pc, BC);

      bcPUSH:         ArgStack.Push(MEMBASE_0);
      bcPUSHREF:      ArgStack.Push(Pointer(PPointer(MEMBASE_0)^));
      bcPUSH_FP:      ArgStack.Push(BasePtr);
      bcPUSH_CLOSURE: Self.PushClosure(Pointer(MEMBASE_0));

      bcPOP:  Move(ArgStack.Pop()^, Pointer(MEMBASE_1)^, pc^.Args[0].Data.Addr);
      bcRPOP: Move(Pointer(MEMBASE_0)^, ArgStack.Pop()^,  pc^.Args[1].Data.Addr);
      bcPOPH: PPointer(MEMBASE_0)^ := ArgStack.Pop();

      bcNEWFRAME:
        begin
          // Deep recursion used to run straight past the end of Data and
          // corrupt the heap. Raise before the frame exists, and first undo
          // the call (its arguments and the CallStack frame INVOKE pushed):
          // this function's try frame is not set up yet, so the handler that
          // runs is the caller's, which would otherwise pop the wrong frame.
          if PtrUInt(StackPtr - @Data[0]) + PtrUInt(pc^.Args[0].Data.Addr) + SizeOf(Pointer) > PtrUInt(Length(Data)) then
          begin
            left := pc + 1;
            while PBytecodeInstruction(left)^.Code in [bcPOP, bcPOPH] do
            begin
              if ArgStack.Count > 0 then ArgStack.Pop();
              Inc(PBytecodeInstruction(left));
            end;
            if CallStack.Top > -1 then
            begin
              frame := CallStack.Pop;
              Dec(RecursionDepth);
            end;
            RaiseStackOverflow();
          end;

          InitFrame(StackPtr, pc);
          BasePtr  := StackPtr;
          StackPtr += pc^.Args[0].Data.Addr;
          MemBases[mpLocal] := BasePtr; // Update the memory cache!
        end;

      bcINVOKE:
        begin
          PtrUInt(left) := PPtrInt(MEMBASE_0)^;
          if left = nil then RaiseNilCall(); // no function is at 0: the program starts there
          Inc(Self.RecursionDepth);
          CallStack.Push(pc, StackPtr, BasePtr, PtrUInt(left));
          pc := @BC.Code.Data[PtrUInt(left)];
        end;

      bcCALL:
        begin
          pc := Self.EnterCall(pc, BC);
          if pc = nil then continue;
        end;

      bcINVOKEX:
        CallExternal(Pointer(pc^.Args[0].Data.Addr), pc^.Args[1].Data.u16, pc^.Args[2].Data.i8 <> 0);

      bcINVOKE_VIRTUAL:
        begin
          Inc(Self.RecursionDepth);
          PtrUInt(left) := Self.GetVirtualMethod(
            BC.ClassVMTs,
            ArgStack.Data[(ArgStack.Count - pc^.Args[1].Data.i32) + pc^.Args[2].Data.i32],
            pc^.Args[0].Data.i32
          );
          CallStack.Push(pc, StackPtr, BasePtr, PtrUInt(left));
          pc := @BC.Code.Data[PtrUInt(left)];
        end;

      bcRET:
        begin
          if CallStack.Top > -1 then
          begin
            frame := CallStack.Pop;
            Dec(RecursionDepth);
            if frame.ReturnAddress = nil then
            begin
              Self.RunCode := VM_HALTED;
              Exit;
            end;
            StackPtr := Frame.StackPtr;
            BasePtr  := Frame.FrameBase;
            MemBases[mpLocal] := BasePtr; // Update the memory cache!
            pc := Pointer(frame.ReturnAddress);
          end else
          begin
            Self.RunCode := VM_HALTED;
            Exit;
          end;
        end;

      bcRET_RAISE:
        begin
          if CallStack.Top > -1 then
          begin
            frame := CallStack.Pop;
            StackPtr := Frame.StackPtr;
            BasePtr  := Frame.FrameBase;
            MemBases[mpLocal] := BasePtr; // Update the memory cache!
            Dec(RecursionDepth);

            // sentinel: execution with no caller
            if frame.ReturnAddress = nil then
            begin
              Self.UnhandledError := not Self.SoftStopPending;
              Self.RunCode := VM_HALTED;
              Exit;
            end;

            if Self.SoftStopPending then
              Self.RunCode := VM_SOFT_STOP
            else if Self.RunCode <> VM_SOFT_STOP then
              Self.RunCode := VM_EXCEPTION;

            pc := nil;
            Continue;
          end else
          begin
            Self.RunCode := VM_HALTED;
            Exit;
          end;
        end;

      // threading
      bcSPAWN:
        Self.RunThreadOpcode(pc,bc);

      // ffi
      bcFFICALL:
        XprCallImport(Self, PXprNativeImport(pc^.Args[0].Data.Addr)^);
      bcFFICALL_DYN:
        XprCallDynamicImport(Self, PXprNativeImport(pc^.Args[0].Data.Addr)^);
      bcCREATE_CALLBACK:
        PPointer(MEMBASE_2)^ := Self.CreateFFICallback(pc, Pointer(MEMBASE_0), Pointer(pc^.Args[1].Data.Addr));

      //
      bcPRINT:
        HandlePrint(pc);


      // --- THE END
      bcNOOP:
        (* nothing *);

      else
        RaiseNotImplemented(pc);
    end;

    Inc(pc);
    Self.ProgramRawLocation := pc;
  end;
  WHILE_CASE_EXIT:

  {$IF not defined(xpr_DisableJIT) and not defined(xpr_DisableLowJIT)}
  Exit;

  {$I interpreter.super.LL.inc}
  {$I interpreter.super.LC.inc}
  {$I interpreter.super.CL.inc}
  {$ENDIF}
end;

{$IFDEF xpr_JitFaultMap}
initialization
  InitCriticalSection(JitFaultLock);
{$ENDIF}

end.
