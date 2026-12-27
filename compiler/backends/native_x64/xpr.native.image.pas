unit xpr.Native.Image;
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
{
  What the x64 backend makes of a program, and how it is kept in the file.

  An executable is the runtime (xprstub.lpr, built once by FPC) with the image
  of a program behind it. The runtime finds the image at the end of its own
  file, loads it and calls its entry.

  The code can stand at any address: it jumps relative to itself, has its
  constants behind it, and gets to all that belongs to the runtime through the
  slots, a table of addresses that the runtime fills in.
}
{$I header.inc}

interface

uses
  Classes, SysUtils, xpr.Types;

const
  // What the last bytes of the file say: the size of the image, and this.
  // Another number here for every change of what the code and the runtime
  // expect of each other
  IMAGE_MAGIC = UInt64($0200343658525058); // 'XPRX64', 0, 2

type
  // Who calls whom how: the registers of the arguments
  ENativeABI = (abiSysV, abiWin64);

  // The runtime's routines that code calls. The arguments are listed at each
  // (xpr.native.runtime).
  ERuntimeCall = (
    // these return 0, or something else when they raised
    rcCallNative, rcRaise, rcRaiseError, rcRangeError, rcVirtualError, rcDynCast, rcIsClass, rcSpawn,
    // the rest can not raise
    rcTraceRaise, rcTraceCall, rcGetException, rcUnsetException,
    rcNewObject, rcRelease, rcIncRef, rcDecRef, rcArrayRefcount,
    rcAssignStr, rcAssignWide, rcAddStr, rcAddWide, rcCharToStr, rcCharToWide, rcUniqueLit,
    rcPrint, rcFill, rcMove, rcPushClosure,
    rcStepOut, rcStepIn, rcCallbackError, rcCreateCallback, rcEnterCallback, rcLeaveCallback,
    rcModDouble, rcModSingle, rcPowDouble, rcPowSingle, rcPowInt
  );

  // What the code of a program knows of the thread it runs on. r14 has its
  // address; the code goes by the offsets below.
  PNativeContext = ^TNativeContext;
  TNativeContext = record
    StackLimit:   PtrUInt;  // no frame goes below it
    ArgTop:       PPointer; // the end of the argument stack while a native runs
    MethodTables: PPointer; // of each class
    Stopping:     Int64;    // Halt: no except runs any more
    Failed:       Int64;    // an error has ended the program, which cleans up now
    InLibrary:    Int64;    // it is in a call of a library
    CallbackFailed: Int64;  // .. and that has called code that raised an error
    Globals:      Pointer;
    Templates:    array[ENativeErrorKind] of Pointer; // see ENativeErrorKind
  end;

const
  CTX_STACK_LIMIT   = 0;
  CTX_ARG_TOP       = 8;
  CTX_METHOD_TABLES = 16;
  CTX_STOPPING      = 24;
  CTX_FAILED        = 32;
  CTX_IN_LIBRARY    = 40;
  CTX_CALLBACK_FAILED = 48;
  CTX_GLOBALS       = 56;
  CTX_TEMPLATES     = 64;

  // What a library calls instead of a function of the program: small code
  // that has the address of a TNativeCallback in r10, and goes on in its
  // Adapter. That gets the arguments from where the library has put them.
  CB_CODE    = 0;
  CB_ADAPTER = 8;
  CB_CLOSURE = 16;
  // room in the frame of the adapter for what the runtime keeps meanwhile
  CALLBACK_STATE = 256;

  // The last argument of rcSpawn: how many arguments the thread gets, this
  // when it runs a lambda, and from bit 32 on a bit for each argument that is one
  SPAWN_LAMBDA = 1 shl 16;

type
  // What rcRaiseError raises
  ECodeError = (reDivByZero, reNilCall, reStackOverflow, reBadAddress);

  ESlotKind = (
    slRuntime,    // Index: an ERuntimeCall
    slNative,     // Text: the name of a native routine
    slNativeVar,  // .. of a variable of the runtime
    slString,     // the constant string Text
    slWideString, // the same as a UnicodeString, Text is UTF-8
    slArrayHead,  // what stands before the items of a static array that is
                  // passed as a dynamic one, Text: how many it has
    slConstObject, // the object that stands for the address Text (xpr.ConstObject)
    slLibrary     // a function of a library, Text: the library, #0, its name
  );

  TImageSlot = record
    Kind:  ESlotKind;
    Index: Int32;
    Text:  string;
  end;

  // A function that a variable holds: the script calls it through that, or
  // passes it on
  TImageFunction = record
    Address: Int64; // of the variable, from the start of the globals
    Code:    Int32;
  end;

  // How a function takes what it is passed, the last one first: what a thread
  // that starts with it has to make copies of
  TImageParam = record
    Size:     Int32; // -1: it takes the address
    BaseType: EExpressBaseType;
  end;
  TImageSignature = record
    Code:   Int32;
    Params: array of TImageParam;
  end;

  // A function that does nothing but call one of a library
  TImageImport = record
    Code, Slot: Int32;
  end;

  // Something in the source that an error can come from
  TImagePlace = record
    Func, Document: Int32; // in Names
    Line, Column:   Int32;
  end;

  // Code from First to before Last reads or writes at an address that may be
  // bad. Then it goes on at Target, with Place in rax. Sorted.
  TImageFault = record
    First, Last, Target, Place: Int32;
  end;

  TProgramImage = record
    ABI:         ENativeABI;
    GlobalsSize: Int64;
    Enter:       Int32;      // see TEnterCode in xpr.native.runtime
    Entry:       Int32;      // the top-level code
    Code:        TBytes;     // with the constants
    Slots:       array of TImageSlot;  // their addresses go right behind Code
    Functions:   array of TImageFunction;
    Signatures:  array of TImageSignature; // of all functions, if there are threads
    Imports:     array of TImageImport;
    Classes:     array of TVirtualMethodTable; // Methods and FreeAddr: where in Code, or -1
    Names:       TStringArray;
    Places:      array of TImagePlace;
    Faults:      array of TImageFault;

    procedure Save(Stream: TStream);
    procedure Load(Stream: TStream);
    procedure FreeClasses();
  end;

implementation

type
  EImageError = class(Exception);

  // The parts of the file, one after the other
  TImageStream = record
    Stream: TStream;
    procedure PutInt(Value: Int64);
    procedure PutStr(const Value: string);
    function GetInt(): Int64;
    function GetStr(): string;
  end;

procedure TImageStream.PutInt(Value: Int64);
begin
  // most are small: 7 bits in each byte, and the sign as the lowest
  Value := (Value shl 1) xor SarInt64(Value, 63);
  while UInt64(Value) >= $80 do
  begin
    Stream.WriteByte(Byte(Value) or $80);
    Value := Value shr 7;
  end;
  Stream.WriteByte(Byte(Value));
end;

procedure TImageStream.PutStr(const Value: string);
begin
  PutInt(Length(Value));
  if Value <> '' then Stream.WriteBuffer(Value[1], Length(Value));
end;

function TImageStream.GetInt(): Int64;
var
  b: Byte;
  Shift: Int32;
begin
  Result := 0;
  Shift  := 0;
  repeat
    b := Stream.ReadByte();
    Result := Result or (Int64(b and $7F) shl Shift);
    Inc(Shift, 7);
  until b < $80;
  Result := (Result shr 1) xor -(Result and 1);
end;

function TImageStream.GetStr(): string;
begin
  Result := '';
  SetLength(Result, GetInt());
  if Result <> '' then Stream.ReadBuffer(Result[1], Length(Result));
end;

procedure TProgramImage.Save(Stream: TStream);
var
  F: TImageStream;
  i, k, n: Int32;
begin
  F.Stream := Stream;
  F.PutInt(Ord(ABI));
  F.PutInt(GlobalsSize);
  F.PutInt(Enter);
  F.PutInt(Entry);
  F.PutInt(Length(Code));
  Stream.WriteBuffer(Code[0], Length(Code));

  F.PutInt(Length(Slots));
  for i := 0 to High(Slots) do
  begin
    F.PutInt(Ord(Slots[i].Kind));
    if Slots[i].Kind = slRuntime then F.PutInt(Slots[i].Index)
    else                              F.PutStr(Slots[i].Text);
  end;

  F.PutInt(Length(Functions));
  for i := 0 to High(Functions) do
  begin
    F.PutInt(Functions[i].Address);
    F.PutInt(Functions[i].Code);
  end;

  F.PutInt(Length(Signatures));
  for i := 0 to High(Signatures) do
  begin
    F.PutInt(Signatures[i].Code);
    F.PutInt(Length(Signatures[i].Params));
    for k := 0 to High(Signatures[i].Params) do
    begin
      F.PutInt(Signatures[i].Params[k].Size);
      F.PutInt(Ord(Signatures[i].Params[k].BaseType));
    end;
  end;

  F.PutInt(Length(Imports));
  for i := 0 to High(Imports) do
  begin
    F.PutInt(Imports[i].Code);
    F.PutInt(Imports[i].Slot);
  end;

  F.PutInt(Length(Classes));
  for i := 0 to High(Classes) do
    with Classes[i] do
    begin
      F.PutInt(SelfID);
      F.PutInt(ParentID);
      F.PutStr(Name);
      F.PutStr(GUID);
      F.PutInt(ObjectSize);
      F.PutInt(FreeAddr);
      F.PutInt(Ord(DestroyOnFree));
      F.PutInt(Ord(Cycles <> nil));
      F.PutInt(Length(Interfaces));
      for k := 0 to High(Interfaces) do F.PutInt(Interfaces[k]);

      F.PutInt(ManagedCount);
      F.PutInt(Length(ManagedFields));
      for k := 0 to High(ManagedFields) do
      begin
        F.PutInt(ManagedFields[k].Offset);
        F.PutInt(Ord(ManagedFields[k].BaseType));
        F.PutInt(ManagedFields[k].ClassID);
        F.PutInt(ManagedFields[k].Count);
        F.PutInt(ManagedFields[k].ItemSize);
        F.PutInt(ManagedFields[k].ItemFirst);
        F.PutInt(ManagedFields[k].ItemLast);
      end;

      n := 0;
      for k := 0 to High(Methods) do
        if Methods[k] <> -1 then Inc(n);
      F.PutInt(n);
      for k := 0 to High(Methods) do
        if Methods[k] <> -1 then
        begin
          F.PutInt(k);
          F.PutInt(Methods[k]);
        end;
    end;

  F.PutInt(Length(Names));
  for i := 0 to High(Names) do F.PutStr(Names[i]);

  F.PutInt(Length(Places));
  for i := 0 to High(Places) do
  begin
    F.PutInt(Places[i].Func);
    F.PutInt(Places[i].Document);
    F.PutInt(Places[i].Line);
    F.PutInt(Places[i].Column);
  end;

  F.PutInt(Length(Faults));
  for i := 0 to High(Faults) do
  begin
    F.PutInt(Faults[i].First);
    F.PutInt(Faults[i].Last);
    F.PutInt(Faults[i].Target);
    F.PutInt(Faults[i].Place);
  end;
end;

// Cycles of a class is Self as a mark that it needs a TCycleHeap: the runtime
// makes that
procedure TProgramImage.Load(Stream: TStream);
var
  F: TImageStream;
  i, k, n, SelfID: Int32;
begin
  F.Stream := Stream;
  ABI         := ENativeABI(F.GetInt());
  GlobalsSize := F.GetInt();
  Enter       := F.GetInt();
  Entry       := F.GetInt();
  SetLength(Code, F.GetInt());
  Stream.ReadBuffer(Code[0], Length(Code));

  SetLength(Slots, F.GetInt());
  for i := 0 to High(Slots) do
  begin
    Slots[i].Kind := ESlotKind(F.GetInt());
    if Slots[i].Kind = slRuntime then Slots[i].Index := F.GetInt()
    else                              Slots[i].Text  := F.GetStr();
  end;

  SetLength(Functions, F.GetInt());
  for i := 0 to High(Functions) do
  begin
    Functions[i].Address := F.GetInt();
    Functions[i].Code    := F.GetInt();
  end;

  SetLength(Signatures, F.GetInt());
  for i := 0 to High(Signatures) do
  begin
    Signatures[i].Code := F.GetInt();
    SetLength(Signatures[i].Params, F.GetInt());
    for k := 0 to High(Signatures[i].Params) do
    begin
      Signatures[i].Params[k].Size     := F.GetInt();
      Signatures[i].Params[k].BaseType := EExpressBaseType(F.GetInt());
    end;
  end;

  SetLength(Imports, F.GetInt());
  for i := 0 to High(Imports) do
  begin
    Imports[i].Code := F.GetInt();
    Imports[i].Slot := F.GetInt();
  end;

  SetLength(Classes, F.GetInt());
  for i := 0 to High(Classes) do
  begin
    SelfID     := F.GetInt();
    Classes[i] := TVirtualMethodTable.Create(SelfID, F.GetInt());
    with Classes[i] do
    begin
      Name          := F.GetStr();
      GUID          := F.GetStr();
      ObjectSize    := F.GetInt();
      FreeAddr      := F.GetInt();
      DestroyOnFree := F.GetInt() <> 0;
      if F.GetInt() <> 0 then Cycles := Classes[i];
      SetLength(Interfaces, F.GetInt());
      for k := 0 to High(Interfaces) do Interfaces[k] := F.GetInt();

      ManagedCount := F.GetInt();
      SetLength(ManagedFields, F.GetInt());
      for k := 0 to High(ManagedFields) do
      begin
        ManagedFields[k].Offset    := F.GetInt();
        ManagedFields[k].BaseType  := EExpressBaseType(F.GetInt());
        ManagedFields[k].ClassID   := F.GetInt();
        ManagedFields[k].Count     := F.GetInt();
        ManagedFields[k].ItemSize  := F.GetInt();
        ManagedFields[k].ItemFirst := F.GetInt();
        ManagedFields[k].ItemLast  := F.GetInt();
      end;

      for k := 1 to F.GetInt() do
      begin
        n := F.GetInt();
        if (n < 0) or (n > High(Methods)) then
          raise EImageError.Create('The program in this file is damaged');
        Methods[n] := F.GetInt();
      end;
    end;
  end;

  SetLength(Names, F.GetInt());
  for i := 0 to High(Names) do Names[i] := F.GetStr();

  SetLength(Places, F.GetInt());
  for i := 0 to High(Places) do
  begin
    Places[i].Func     := F.GetInt();
    Places[i].Document := F.GetInt();
    Places[i].Line     := F.GetInt();
    Places[i].Column   := F.GetInt();
  end;

  SetLength(Faults, F.GetInt());
  for i := 0 to High(Faults) do
  begin
    Faults[i].First  := F.GetInt();
    Faults[i].Last   := F.GetInt();
    Faults[i].Target := F.GetInt();
    Faults[i].Place  := F.GetInt();
  end;
end;

procedure TProgramImage.FreeClasses();
var i: Int32;
begin
  for i := 0 to High(Classes) do Classes[i].Free();
  Classes := nil;
end;

end.
