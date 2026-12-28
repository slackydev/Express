# Express

Express is an fresh new scripting language designed as a companion for Free Pascal. 
It takes a lot of syntactic inspiration from Pascal but drops a lot of the verbosity. 
It's indentation-based, statically typed, and aims to be fast enough for real workloads.

Still a work in progress. Things are moving quickly.

---

## Syntax

Express uses indentation to define blocks, similar to Python. 
No `begin`/`end` required, no semicolons. If you know Pascal the structure will feel familiar, just cleaner.

```pascal
func Greet(name: String)
  var msg := 'Hello, ' + name
  print msg
```

As a bonus an experimental Pascal parser exist, capable of parsing a subset of object-pascal.

---

## Performance

The interpreter is reasonably fast on its own, and there are two JIT tiers available via annotations. 
The first tier copies native machine code to avoid dispatch overhead for x86 and x86-64

The second is an experimental x86-64 JIT that can produce faster native machinecode.

In practice, tight numeric loops with JIT enables run up to several times faster than many alternative scripting engines. 

However, even without JIT, the runtime is still comparable to for example JVM interpreted mode.

You can control JIT behavior per-function, and per-loop `max`, `low`, `off`:

```pascal
@jit('max')
func HeavyWork(n: Int)
  // ...
```

---

## Features

- Static typing with integers, floats, strings, booleans, enums, sets, arrays, records and classes
- Single-inheritance classes with virtual dispatch and `inherited` calls, all rooted in `TObject`
- `if/elif/else`, `for`, `while`, `repeat..until`, `break`, `continue`
- Typed exceptions via `try/except on E: SomeType do`, bare `raise` to re-raise, and runtime errors raised as their own classes (`EDivByZero`, `EAccessViolation`, `ERangeError`, ...)
- Extension methods - attach new methods to any type including built-in arrays
- Reference counting for strings, arrays and class instances
- Module imports with `import 'path' as Alias` or `import Name`, and units with `interface`, `implementation`, `initialization` and `finalization` sections
- Pointers, `addr()`, pointer indexing and dereferencing
- Destructuring assignment from records: `(x, y) := myPoint`
- Anonymous functions and closures
- Operator overloading `operator := (x: Int; y:TMyClass)`
- Familiar generics `func Swap<T>(ref x,y: T)`
- Foreign function interface (FFI)
- Windows and drawing on Windows, Linux and macOS: `system/ui.xpr`, a [toolkit](docs/ui.md) with an editor, lists, tables, docking, images and charts
- `{$ifdef WINDOWS}`, `{$ifndef ..}`, `{$else}` and `{$endif}`, with FPC's names for the platforms
- Simple embedding API for FPC host applications
- And much more that you are used to from Pascal.


---

## Examples

### Classes and inheritance

Methods default to being type methods, annotations are used to describe intent.

```pascal
type TAnimal = class
  var name: String

  constructor Create(aName: String)
    self.name := aName

  @virtual
  func Speak()
    print self.name + ' makes a sound.'

type TCat = class(TAnimal)
  @override
  func Speak()
    print self.name + ' says Meow!'

var pet: TAnimal := new TCat('Misty')
pet.Speak() // Misty says Meow!
```

Objects are reference counted. `x.Free()` gives up the reference `x` holds, and
sets `x` to nil; other references keep the object alive. A class can declare
`func Free()`, which runs once, when the last reference goes. (It does not run
for objects that only kept each other alive, which are collected.)

### Exception handling

```pascal
type EMyError = class(Exception)

try
  raise EMyError('Something went wrong!')
except on E: EMyError do
  print 'Caught: ' + E.Message
except
  print 'Something else happened'
```

Runtime errors arrive as classes of their own, all of them an `ENativeError`:
`EDivByZero`, `EAccessViolation`, `EInvalidCast`, `EStackOverflow`, `EIntOverflow`,
`EOutOfMemory`, `EConvertError` and `EAbstractError`; index errors are `ERangeError`.
A bare `raise` in a handler re-raises the exception it caught, and every object
knows its class through `ClassName()`:

```pascal
try
  print 10 div zero
except on E: EDivByZero do
  print E.ClassName() + ': ' + E.Message  // EDivByZero: Division by zero
  raise
```

### Units

A file that starts with `unit Name` is a unit. What its `interface` declares is
public; what the `implementation` declares is private to the unit. The
`initialization` runs where the unit is first imported, and the `finalization`
runs once when the program ends (also after an unhandled error or `Halt`), the
last imported unit first. Every section is optional.

```pascal
unit Shapes

interface
func Area(r: Double): Double      // a header, its body is below

implementation
var calls: Int                    // only Shapes sees this

func Area(r: Double): Double
  ref calls
  calls += 1
  Result := PI * r * r

initialization
print 'Shapes loaded'

finalization
print 'Shapes done after ' + calls.ToStr() + ' calls'
```

```pascal
import 'shapes.xpr' as S
print S::Area(2)
```

An import names a file by its path, or a unit by its name. The name is that of the file
without its extension (`import Shapes` finds `Shapes.xpr` or `shapes.xpr`), not what the `unit`
line in it says, so give both the same name:

```pascal
{$unitpath lib/;../shared/}       // more folders to look in, before the imports

import Shapes                     // Shapes::Area(2)
import Shapes as S                // S::Area(2)
import Shapes as *                // Area(2)
import 'lib/shapes.xpr' as S      // the same file by its path
```

Both are looked for beside the file that imports, then in the folders of its `{$unitpath}`, then
in those of the host. A folder in `{$unitpath}` is from the folder of the file it is written in,
or else from one of the host's. It counts for that file only, not for what the file imports.

A file is one unit, however many files import it and whatever each calls it. Its types are the
same types under every name, its variables are shared, and what it runs at the start runs once.

`uses Shapes, Colors` is short for `import Shapes as *` and `import Colors as *`, with the
names `Shapes::Area` as well. It is the same unit that `import` gives.

An imported file, a unit or not, sees what it imports itself (and what that
imports), never the names of the file that imports it.

Sections are written flat, as in Pascal; indenting the declarations under the
section words is allowed too. Pascal units (`unit X; interface ... end.`) work the same way through
`uses X`, which finds `X.xpr`, `X.pas` or `X.pp`, so Pascal and Express units
can use each other. As in Pascal, a used unit's names can be written both
bare and qualified (`Shapes.Area`, also with dotted unit names). The
program's own names hide bare ones, and a unit later in `uses` hides an
earlier one, while the qualified name always reaches the unit's own. A unit
used by several others is compiled and initialized once.

#### The `system` namespace

All that Express itself provides has a name in `system`: routines, constants,
types, and what the compiler makes for a type, such as `SetLen` and `ToStr`.
The plain name is enough until a script or its host declares the same one, and
`system::` still reaches Express's own then:

```pascal
func FormatFloat(fmt: String; v: Double): String
  Result := 'mine'

print FormatFloat('%.2f', 1.5)          // mine
print system::FormatFloat('%.2f', 1.5)  // 1.50
print arr.system::Len(), system::Len(arr)
```

In Pascal it is `System.FormatFloat(..)`. A module imported `as system` adds
names, and takes none away. The compiler's own code uses these names too, so
what a script declares does not change how `Format`, `Sort` or `+=` work.

#### A unit for every file

A host can have one unit that all source files a program imports see without asking, in either
language, as if their first line was `uses mylib`:

```pascal
Script.Context.LibrarySearchPaths.Add('mylib/');
Script.Context.ImplicitUnit := 'mylib';
```

The program itself does not get it: it has to say `uses mylib` (Express has `uses` too). That is
the one in the host's folders, also where a file `mylib.xpr` lies beside the program. Of a unit in
Pascal an `import 'mylib.pas'` there would be a second copy. The unit, all that it imports, and
Express's own units do not get it either.

#### Compiled units

`main --unit-cache=<dir> script.xpr`, or `UnitCacheDir` of `TExpress` in a host,
keeps each imported unit compiled in a file of its own (`.xpu`). The next compile
that imports the unit reads that instead of parsing and compiling its source. A
unit is compiled again when its source changes, when what an import of it
declares changes, or when the host does. The folder can be deleted at any time.

Pascal units that use each other are compiled together. Each still gets a file of
its own, and a change in one compiles all of them again.

A unit that can't be kept in a file is compiled from source each time, and so are
the units that import it. `UnitCache.Problems` lists them.

#### Executables

`main --build=hello hello.xpr` makes an executable of a script, for 64-bit Linux or
Windows: the one it runs on. It is native code all through, with no interpreter in
it, and needs no other file. Compile `compiler/backends/native_x64/xprstub.lpi` once
before; that is the runtime each executable starts with.

It can do what the script can in the VM: threads, libraries, callbacks and windows.
`main --build=simba examples/simba.xpr` makes a small IDE. It can not compile Express
itself, so that one runs scripts with the `main` beside it. `{$ifdef EXECUTABLE}` is for
such differences. Routines and types that a host adds to the VM are not in it.

On Windows a program that uses `system/ui.xpr` opens no console. `{$apptype console}` at
its top gives it one, and `{$apptype gui}` takes it from any other. What such a program
prints goes to the terminal or the pipe it was started from, and else nowhere. An error
nobody handles is shown in a message box then.

`{$appicon simba.ico}`, or `--icon=simba.ico` when it is built, gives the executable an
icon on Windows, which its windows have as well. The path in the script is from the
folder of the script.

#### Exported units

`main --export=<dir> mylib.xpr`, or `ExportUnit` of `TExpress` in a host, writes
`mylib.xpu`: one file with the unit and all it imports, to import without the
source. `import 'mylib.xpr' as L` and `uses mylib` take it from the same places
as the source, and only where that is not there.

- It works with the same version of Express, on the same platform, in a host that
  adds the same names. Anything else is an error that says so.
- An Express program can `import` it, and a Pascal program can name it in `uses`.
  What it uses itself can come after it in the same `uses`.
- It is compiled with the default directives, not those of who imports it.
- A program has one of each unit that is named in `uses`. If the file and the
  program have different ones of the same name, name the exported unit first.
- Generics are in the file as their tokens, and so are the declarations of a
  Pascal unit that has any. Other code is not, nor are comments or the folders it
  was made in.
- A unit that imports an exported one cannot be exported itself.


### Field visibility

`public` (the default), `protected` and `private` go in front of the field they
apply to. A private field is for the methods of its own type, a protected one
also for those of descendant classes:

```pascal
type TAccount = class
  var Owner: String
  private var balance: Int
  protected var limit: Int

type TPoint = record
  x, y: Int
  private tag: Int
```

Pascal code uses its usual sections (`private`, `protected`, `public`,
`published`, `strict private`, `strict protected`). As in Delphi, a field that
is not `strict` is also open to the rest of the file that declares it.

### Extension methods

You can add methods to any type, including built-in arrays.

```pascal
type TIntArray = array of Int64

@jit
func TIntArray.Sum(): Int64
  for ref item in self do
    Result += item

var nums: TIntArray
nums.SetLen(3)
nums[0] := 10
nums[1] := 20
nums[2] := 70

print nums.Sum().ToStr() // 100
```

### Distinct types

`type TPolygon = TPointArray` is another name for the same type. With `type` in front it is a
type of its own, as in Pascal:

```pascal
type TPointArray = array of TPoint
type TPolygon = type TPointArray

func TPolygon.Area(): Double
  ...

func Draw(points: TPointArray)
func Draw(shape: TPolygon)
```

- `TPolygon` has the methods of `TPointArray`. `TPointArray` does not have `Area`.
- A method that both have is the one of the type the variable was declared with, and overloads
  and generics tell the two apart.
- One can be assigned to the other, and given for a parameter of it, without a cast.

It can be made of a number, a character, a string, a pointer, an array or a record. Pascal code has it
in every mode. There a static array stays another name.

### Lambdas

A lambda shares the variables it uses with the function around it, and owns them: it can be
stored, returned or given to a thread.

```pascal
type TCounter = lambda(): Int

func Counter(): TCounter
  var n := 0
  return lambda(): Int
    n += 1
    return n

var next := Counter()
print next(), next() // 1 2
```

Each call has its own `n`, and each round of a loop its own variables. A `ref` parameter belongs to
the caller, so a lambda that uses one must not outlive the call. The same goes for `self` in a
method of a record.

### FFI

FFI allows you to load libraries and get system callbacks.
 
```pascal
@native('kernel32.dll::GetTickCount')
func TickCount(): Int32; stdcall;

print TickCount();

// Enum windows
@native('user32.dll::EnumWindows')
func EnumWindows(lpEnumFunc: Int64; lParam: Int64): Int32

var count := 0
var cb := create_callback(
  lambda(hwnd: Int64; lParam: Int64): Int32
    count += 1
    return 1
)

EnumWindows(cb, 0)
free_callback(cb) // manually managed instance for now

print 'EnumWindows found {$count} windows'
```

A function with a calling convention needs no `create_callback`: its name is a native pointer wherever a `Pointer`, or a function type with a convention, is wanted. In Pascal that is `@Cmp`.

```pascal
type PInt32 = ^Int32

@native('msvcrt.dll::qsort')
func qsort(base: Pointer; count, size: Int; cmp: func(PInt32, PInt32): Int32; cdecl); cdecl

func Cmp(a, b: PInt32): Int32; cdecl => a^ - b^

var list: array of Int32 = [5, 3, 9]
qsort(addr(list[0]), list.Len(), SizeOf(Int32), Cmp)
```

`addr(Cmp)` is that pointer itself, with the function's own type. A call through it is a native call, as it is for a function from a library:

```pascal
func Twice(x: Int32): Int32; cdecl => x * 2

var temp := addr(Twice)  // func(Int32): Int32; cdecl. In Pascal: @Twice
print temp(21)           // 42, through FFI
print Twice(21)          // 42, an ordinary call
```

`@waits` below `@native` is for a function that sleeps, such as `MsgWaitForMultipleObjects`. Other
threads then collect cycles of objects while it does.

A `UnicodeString` is UTF-16, which Windows takes, and a `String` is UTF-8. Assigning one to the other
converts. So do `s.ToUTF16()`, `u.ToUTF8()`, and `UTF16ToStr(p, count)` for a pointer from native code
(a count of -1 stops at the zero).

Each such function has one pointer, made at its first use and freed with the script. A function without a convention, or with another one than the type has, is a compile error there, but not where a plain `Pointer` is wanted: that takes any address. A function that uses variables of the one around it still needs `create_callback`.

An exception that a callback does not handle can't leave through the C function that called it. C gets a zero result and goes on, and may call back again. Once the C function returns, the first such exception is raised where the script called it:

```pascal
func Fails(a, b: PInt32): Int32; cdecl
  raise Exception('cannot compare')

try
  qsort(addr(list[0]), list.Len(), SizeOf(Int32), Fails)
except on E: Exception do
  print E.Message        // cannot compare
```

A callback that no script is waiting for, such as one on a thread that C started, reports the exception instead.


### Records and destructuring

```pascal
func GetPoint(): (x, y: Int)
  Result := [100, 200]

var (px, py) := GetPoint()
print px.ToStr() + ', ' + py.ToStr() // 100, 200
```

### Pointers

```pascal
var x: Int32 := 42
var p: ^Int32 := addr(x)

p^ := 100
print x.ToStr() // 100
```

`Inc` and `Dec` step a typed pointer by whole items, and an untyped `Pointer` by bytes.
`p + n` and `p += n` always count bytes.

```pascal
Inc(p)     // the next Int32: 4 bytes on
Dec(p, 2)  // two Int32 back: 8 bytes
p += 4     // 4 bytes on
```

### Threads and atomics

`ThreadSpawn(f, ..)` runs a function in a thread of its own, and `ThreadJoin` waits
for it. `x += 1` from two threads loses some of the additions. These do not:

```pascal
var hits: Int32

func Work(id: Int)
  ref hits
  for (var i := 0; i < 1000; i += 1) do
    AtomicAdd(hits, 1)

var a := ThreadSpawn(Work, 1)
var b := ThreadSpawn(Work, 2)
ThreadJoin(a)
ThreadJoin(b)
print hits // 2000
```

- `AtomicLoad(x)`, `AtomicStore(x, v)`. Use these for a variable that another thread
  waits for: compiled code may keep a plain `x` in a register.
- `AtomicExchange(x, v)` stores `v` and gives the old value.
- `AtomicCAS(x, old, v)` stores `v` only if `x` holds `old`, and gives True if it did.
- `AtomicAdd`, `AtomicSub`, `AtomicMin`, `AtomicMax`, `AtomicAnd`, `AtomicOr` and
  `AtomicXor` give the new value.
- Free Pascal's `InterlockedIncrement`, `InterlockedDecrement`, `InterlockedExchange`,
  `InterlockedExchangeAdd` and `InterlockedCompareExchange` are there for Pascal code, and
  their `64` versions, on 32-bit CPUs too.

They work on numbers, `Bool`, enums and pointers. Strings, arrays and objects need a lock
(`TCriticalSection`). On a 32-bit CPU the 64-bit ones share a lock, so read such a variable
with `AtomicLoad` too.

`TAtomic<T>` in `system/threading.xpr` holds a value that can only be reached that way:

```pascal
import 'system/threading.xpr' as *
var ready := new TAtomic<Bool>(False)
ready.Store(True)
```

A thread waits for another with a `TSignal`. It uses no CPU while it waits, and `Script.Stop()`
of a host wakes it.

```pascal
import 'system/threading.xpr' as *

var found := new TSignal()
var answer := 0
var t := ThreadSpawn(lambda()
  answer := 42
  found.Signal())

if found.Wait(1000) then print answer // False after a second. Wait() has no limit
ThreadJoin(t)
```

One `Signal` lets one `Wait` through. `new TSignal(True)` lets all through until `Reset()`.
`RunOnMainThread(lambda() ...)` has the main thread of the program do something, which macOS
wants for everything with windows.

### Windows

```pascal
import 'system/ui.xpr' as *

var win := Window('Hello', 400, 300)
win.OnPaint(lambda(c: TCanvas)
  c.RoundRect(20, 20, 160, 60, 8, $4C8DFF)
  c.Text(40, 40, 'Hello', $FFFFFF, Font(16, 700)))
win.Run()     // until it is closed. win.Start() lets the script go on beside it
```

[The guide](docs/ui.md) goes through the controls, styles, threads and drawing. Larger programs are
`examples/simba.xpr`, `paint.xpr` and `chat.xpr`. It needs nothing on Windows and macOS (ARM64), and X11,
cairo and Pango on Linux. The part for macOS has not run on a Mac yet.

![An editor for scripts](docs/pictures/simba.png)

---

## Embedding in FPC

`TExpress` wraps everything up. You can pass variables in from FPC, read them back after the script runs, and register native FPC functions the script can call.

```pascal
uses xpr.Express;

var
  Script: TExpress;
  MyVar: Int32 = 10;
begin
  Script := TExpress.Create;
  try
    Script.Bind.AddVar('SharedVar', @MyVar, Script.Context.GetType(xtInt32));
    Script.RunCode('SharedVar := SharedVar + 5');
    WriteLn(MyVar); // 15
  finally
    Script.Free;
  end;
end.
```

Global variables written by the script can be read back with `Script.GetVar('name')`. 
Keep in mind arrays and strings are freed when the script context is destroyed, but this can be delayed.

A host can take over what a script writes and what it fails with. Without these, both go to the console.

```pascal
Script.OnOutput       := @Form.ScriptOutput;  // procedure(const Text: string; NewLine: Boolean) of object
Script.OnRuntimeError := @Form.ScriptError;   // procedure(const Msg: string; const DocPos: TDocPos; const Trace: string) of object
```

`Script.Stop()`, called from another thread, ends a running script. `Script.Pause()` holds it until `Script.Resume()`, and `Script.Call` works meanwhile. A script sees them at the next round of a loop, so not inside a native function that takes long, and not in a loop under `{$jit max}` that makes no calls. `Stop` also ends a `Sleep` and the `Wait` of a `TSignal`.

On macOS only the main thread can have windows. A program without a loop of its own there starts its script with `RunBesideMainThread` (unit `xpr.MainThread`), and the main thread does what the script gives to `RunOnMainThread`. A program with one sets `OnMainThread`.

### Hosts written for Lape

`compiler/extra/xpr.lape.pas` has a `TExpressCompiler` with the calls that a host such as [Simba](https://github.com/Villavu/Simba) makes to Lape: `addGlobalFunc`, `addGlobalType`, `addProperty`, `addClassConstructor` and so on. Natives keep Lape's calling convention. An `object` type of the host becomes a class, which scripts create with `new TImage(...)` or `TImage.Create(...)`. Scripts run in `{$mode lape}`: strings count from 1, `operator +=` and its like can be declared, `raise 'text'` raises an `Exception`, and a `var` or `constref` parameter needs no type. Values are written as Lape writes them, `[a, b]` and `{X = 1, Y = 2}`, and a `function ToString(const v: T): string; override` says it for its type. `tests/runtests/testlape.pas` is a small host that shows all of it.

What is Lape's `TLapeX` is `TExpressX` here, `lpException` is `xpException` and `ltInt32` is `xtInt32`. The calls are the same, so a program can have both compilers and take either.

The host has its say in the directives too, as in Lape. `OnFindFile` finds includes, `addPreprocessorMacro` and `addPreprocessorFunc` give `{$macro Name(x)}` and `{$if Name(x)}`, and `OnHandleDirective` gets every other directive. What the host adds to the compiler during that call is declared where the directive stands, which is how `{$loadlib x}` works. `addGlobalFunc` with a calling convention is for a plugin's plain functions. The directive has to stand where declarations can, and not in the middle of a `var` or `const` section. In an `{$ifdecl}`, or an `{$if}` that depends on declarations, the calls are made for all branches: only the parser knows which one counts.

Simba's `TMap<K, V>`, `TStringMap<V>`, `THeap<V>` and `TArrayBuffer<V>` are in `system/containers.pas`. `{$mode lape}` has them without asking, and a script can use the names for its own types. Express code imports the file, as it does `system/collections.xpr`:

```pascal
import 'system/containers.pas' as *
type TScores = specialize TMap<String, Int32>
var scores: TScores   // a record: nothing to create
scores.Value['ann'] := 3
```

```pascal
uses xpr.Lape;

procedure _Add(const Params: PParamArray; const Result: Pointer); cdecl;
begin
  PInt32(Result)^ := PInt32(Params^[0])^ + PInt32(Params^[1])^;
end;

...
Compiler := TExpressCompiler.Create('begin WriteLn(Add(2, 3)); end.');
Compiler.addGlobalFunc('function Add(a, b: Int32): Int32', @_Add);
Compiler.OnWrite := @Form.ScriptOutput;
if Compiler.Compile() then
  Compiler.Run();
```

---

## What's missing

- Tested and reviewed unicode strings
- Memory managment may still have edge cases
- JIT for x86-64 may have edgecases
