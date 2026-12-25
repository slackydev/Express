unit xpr.Native;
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
  What the compiler knows of C: the functions of a library that a script calls, and
  what C passes to a function of the script. Neither is called from here: LLVM makes
  the calls, by the type of the function (EmitCCall in xpr.llvm).
}
{$I header.inc}
{$hints off}

interface

uses
  SysUtils, xpr.Types, xpr.Vartypes;

type
  // The calling conventions. On x64 there is one, whatever a function names.
  TFFIABI = (
    FFI_UNKNOWN_ABI = 0,
    FFI_WIN64       = 1,
    FFI_UNIX64      = 2,
    FFI_LAST_ABI
  );

const
  FFI_DEFAULT_ABI = {$IFDEF WINDOWS}FFI_WIN64{$ELSE}FFI_UNIX64{$ENDIF};
  FFI_CDECL       = FFI_DEFAULT_ABI;

type
  // A C function that a script calls. What it is made from is in the context's
  // NativeCalls, this is only what stands for it in the code.
  TXprNativeImport = record
    Func: Pointer;       // of the host. nil: found by its name
    ConstArgs: UInt64;   // a bit for each parameter that the host has as const
  end;
  PXprNativeImport = ^TXprNativeImport;

  // What C passes to an Express function
  TXprCallbackTypeInfo = packed record
    ArgCount:  Int32;
    RetSize:   Int32;
    HasReturn: Boolean;
    RetType:   EExpressBaseType;
    ArgSizes:  array[0..63] of Int32;
    ArgTypes:  array[0..63] of EExpressBaseType;
    ArgIsRef:  array[0..63] of Boolean; // C gives the address of the variable
    ABI:       TFFIABI;
    Shared:    Boolean;  // of a function with a calling convention: it has one
  end;
  PXprCallbackTypeInfo = ^TXprCallbackTypeInfo;

function ConventionName(const Name: string): string;
function StrToABI(const Name: string): TFFIABI;
function ABIToStr(ABI: TFFIABI): string;

// Func: of the host. A character of Consts is 1 where a parameter is const
procedure XprHostImport(out Import: TXprNativeImport; Func: Pointer; const Consts: string);

implementation

// The convention's name in lower case without 'ffi_', or '' when Name is not
// one that is known on any platform (StrToABI takes those as the default).
function ConventionName(const Name: string): string;
begin
  Result := LowerCase(Name);
  if Copy(Result, 1, 4) = 'ffi_' then Delete(Result, 1, 4);
  case Result of
    'cdecl', 'stdcall', 'sysv', 'thiscall', 'fastcall', 'pascal', 'register',
    'ms_cdecl', 'mscdecl', 'win64', 'unix64', 'vfp', 'default': ;
  else
    Result := '';
  end;
end;

function StrToABI(const Name: string): TFFIABI;
begin
  Result := FFI_DEFAULT_ABI;
end;

function ABIToStr(ABI: TFFIABI): string;
begin
  case ABI of
    FFI_WIN64:  Result := 'win64';
    FFI_UNIX64: Result := 'unix64';
  else
    Result := '';
  end;
end;

procedure XprHostImport(out Import: TXprNativeImport; Func: Pointer; const Consts: string);
var i: Int32;
begin
  Import.Func      := Func;
  Import.ConstArgs := 0;
  for i := 1 to Length(Consts) do
    if Consts[i] = '1' then Import.ConstArgs := Import.ConstArgs or (UInt64(1) shl (i - 1));
end;

end.
