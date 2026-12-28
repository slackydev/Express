unit testunitcache;
// Precompiled units (compiler/xpr.unitfile.pas): when is a unit read from its
// file, and when is it compiled again?

{$i header.inc}

interface

// How many checks failed
function RunUnitCacheTests(): Int32;

implementation

uses
  SysUtils, Classes, Variants, xpr.Utils, xpr.Types, xpr.Express;

var
  Folder, CacheDir, Shipped: string;
  Failed: Int32;
  Implicit: string = ''; // the ImplicitUnit of the programs

procedure Write(const FileName: string; const Lines: array of string);
var
  List: TStringList;
  i: Int32;
begin
  List := TStringList.Create();
  try
    for i := 0 to High(Lines) do
      List.Add(Lines[i]);
    List.SaveToFile(Folder + FileName);
  finally
    List.Free();
  end;
end;

procedure Check(OK: Boolean; const What: string);
begin
  if OK then
    WriteLn('passed: ' + What)
  else
  begin
    WriteLn('FAIL: ' + What);
    Inc(Failed);
  end;
end;

// Runs a program with the cache: its Result is Expected, and that many units
// were compiled and read
procedure Run(const What: string; const Lines: array of string; const Expected: string;
              Built, Loaded: Int32; Limit: Int32 = 0; Language: EExpressLanguage = xlExpress);
var
  Script: TExpress;
  Code, Got: string;
  i: Int32;
  Limit64: Int64;
  OK: Boolean;
begin
  Code := '';
  for i := 0 to High(Lines) do
    Code += Lines[i] + LineEnding;

  Script := TExpress.Create();
  try
    try
      if Limit > 0 then
      begin
        Limit64 := Limit;
        Script.Bind.AddVar('HostLimit', @Limit64, Script.GetType(xtInt64));
      end;
      Script.Context.LibrarySearchPaths.Add('../../');
      Script.Context.LibrarySearchPaths.Add(Shipped);
      Script.Context.ImplicitUnit := Implicit;
      Script.UnitCacheDir := CacheDir;
      Script.Compile(Code, Folder + 'program.xpr', Language);
      Script.Run();
      Got := VarToStr(Script.GetVar('Result'));
    except
      on E: Exception do Got := E.Message;
    end;
    if Got <> Expected then
      WriteLn('  got `', Got, '`, not `', Expected, '`');
    if (Script.UnitCache.Built <> Built) or (Script.UnitCache.Loaded <> Loaded) then
      WriteLn('  compiled ', Script.UnitCache.Built, ' and read ', Script.UnitCache.Loaded,
              ' units, not ', Built, ' and ', Loaded);
    OK := (Got = Expected) and (Script.UnitCache.Built = Built) and (Script.UnitCache.Loaded = Loaded);
    Check(OK, What);
    if not OK then
      for i := 0 to High(Script.UnitCache.Problems) do
        WriteLn('  ', Script.UnitCache.Problems[i]);
  finally
    Script.Free();
  end;
end;

procedure Clear(const Dir: string);
var Info: TSearchRec;
begin
  if FindFirst(Dir + '*', faAnyFile, Info) = 0 then
  begin
    repeat
      if (Info.Attr and faDirectory) = 0 then DeleteFile(Dir + Info.Name);
    until FindNext(Info) <> 0;
    FindClose(Info);
  end;
end;

// Changes every file in the cache with Change
type
  TChange = procedure(Bytes: TMemoryStream);

procedure CutShort(Bytes: TMemoryStream);
begin
  Bytes.Size := Bytes.Size div 2;
end;

procedure FlipOne(Bytes: TMemoryStream);
begin
  PByte(Bytes.Memory)[Bytes.Size div 3] := PByte(Bytes.Memory)[Bytes.Size div 3] xor 16;
end;

procedure Empty(Bytes: TMemoryStream);
begin
  Bytes.Size := 0;
end;

procedure ChangeFiles(const Dir: string; Change: TChange);
var
  Info: TSearchRec;
  Bytes: TMemoryStream;
begin
  if FindFirst(Dir + '*.xpu', faAnyFile, Info) <> 0 then Exit;
  repeat
    Bytes := TMemoryStream.Create();
    Bytes.LoadFromFile(Dir + Info.Name);
    Change(Bytes);
    Bytes.SaveToFile(Dir + Info.Name);
    Bytes.Free();
  until FindNext(Info) <> 0;
  FindClose(Info);
end;

procedure WriteInner(const Factor, Field: string);
begin
  Write('inner.xpr', [
    'unit Inner',
    'interface',
    'type TPair = record',
    '  ' + Field,
    'type TItem<T> = record',
    '  value: T',
    'func Twice(x: Int): Int',
    'func Keep<T>(x: T): T',
    '  Result := x',
    'implementation',
    'func Twice(x: Int): Int',
    '  Result := x * ' + Factor
  ]);
end;

procedure WriteOuter();
begin
  Write('outer.xpr', [
    'import ''inner.xpr'' as I',
    'var Pair: I::TPair',
    'Pair.b := 5',
    'func Sum(): Int',
    '  ref Pair',
    '  Result := I::Twice(10) + Pair.b'
  ]);
end;

procedure TestChanges();
const
  MAIN: array[0..1] of string = (
    'import ''outer.xpr'' as O',
    'var Result := O::Sum() * 100 + O::Pair.b'
  );
begin
  WriteInner('2', 'a, b: Int');
  WriteOuter();
  Run('both units are compiled the first time', MAIN, '2505', 2, 2);
  Run('both are read the next time',            MAIN, '2505', 0, 2);

  WriteInner('3', 'a, b: Int');
  Run('a body changed: only that unit is compiled', MAIN, '3505', 1, 2);
  Run('and is read after that',                     MAIN, '3505', 0, 2);

  WriteInner('3', 'a, c, b: Int');
  Run('a type changed: its importer is compiled too', MAIN, '3505', 2, 2);

  WriteInner('2', 'a, b: Int');
  Run('back to the first source', MAIN, '2505', 2, 2);

  ChangeFiles(CacheDir, @CutShort);
  Run('files cut short are made again', MAIN, '2505', 2, 2);
  ChangeFiles(CacheDir, @FlipOne);
  Run('damaged files are made again',   MAIN, '2505', 2, 2);
  ChangeFiles(CacheDir, @Empty);
  Run('empty files are made again',     MAIN, '2505', 2, 2);

  Run('another program with one of them', [
    'import ''inner.xpr'' as *',
    'type TIntItem = specialize TItem<Int>',
    'var k: TIntItem',
    'k.value := Keep(4)',
    'var Result := Twice(k.value) + Keep(1)'], '9', 0, 1);
end;

// Two files that need the same generic for the same type
procedure TestShared();
const
  MAIN: array[0..5] of string = (
    'import ''left.xpr'' as L',
    'import ''right.xpr'' as R',
    'import ''inner.xpr'' as *',
    'var a := L::Make()',
    'a := R::Next(a)',
    'var Result := a.value'
  );
begin
  Write('left.xpr', [
    'import ''inner.xpr'' as *',
    'type TIntItem = specialize TItem<Int>',
    'func Make(): TIntItem',
    '  Result.value := Keep(1)']);
  Write('right.xpr', [
    'import ''inner.xpr'' as *',
    'type TIntItem = specialize TItem<Int>',
    'func Next(x: TIntItem): TIntItem',
    '  Result.value := Keep(x.value) + 1']);
  Run('one generic type in several units',     MAIN, '2', 2, 3);
  Run('one generic type in several units (2)', MAIN, '2', 0, 3);
end;

// An error is reported as it is without files, and leaves none
procedure TestErrors();
begin
  Write('wrong.xpr', ['func F(): Int', '  Result := Missing']);
  Run('an error in a unit is reported', ['import ''wrong.xpr'' as W', 'var Result := W::F()'],
      Folder + 'wrong.xpr:2:13: error: Identifier `Missing` is not defined' + LineEnding +
      '  2 |   Result := Missing' + LineEnding +
      '    |             ^~~~~~~', 0, 0);
  Write('wrong.xpr', ['func F(): Int', '  Result := 7']);
  Run('and gone when it is corrected', ['import ''wrong.xpr'' as W', 'var Result := W::F()'], '7', 1, 1);
end;

// The host's names, and the settings of the importer
procedure TestHost();
const
  MAIN: array[0..1] of string = ('import ''host.xpr'' as H', 'var Result := H::Half()');
begin
  Write('host.xpr', ['func Half(): Int', '  Result := HostLimit div 2']);
  Run('a variable of the host',             MAIN, '50', 1, 1, 100);
  Run('has the address it has in each run', MAIN, '30', 0, 1, 60);
end;

procedure TestPascal();
const
  MAIN: array[0..4] of string = (
    'program p;',
    'uses shapes;',
    'var Result: Integer;',
    'begin',
    '  Result := Area(3) + SCALE; end.');
begin
  Write('shapes.pas', [
    'unit shapes;', 'interface', 'const SCALE = 10;', 'function Area(r: Integer): Integer;',
    'implementation', '{$I factor.inc}', 'function Area(r: Integer): Integer;',
    'begin Result := r * FACTOR; end;', 'end.']);
  Write('factor.inc', ['const FACTOR = 5;']);
  Run('a Pascal unit is compiled', MAIN, '25', 1, 1, 0, xlPascal);
  Run('and read the next time',    MAIN, '25', 0, 1, 0, xlPascal);
  Write('factor.inc', ['const FACTOR = 6;']);
  Run('a file it includes changed', MAIN, '28', 1, 1, 0, xlPascal);
end;

// TOp(Pointer(-1)) in a unit is the same object as in the program, also when the
// unit is read from its file
procedure TestConstantAddress();
const
  MAIN: array[0..8] of string = (
    'program p;',
    'uses marks;',
    'var Result: Integer; x: TOp;',
    'begin',
    '  x := Mark();',
    '  if x = TOp(Paren) then Result := 1;',
    '  if x = TOp(Pointer(-1)) then Result := Result + 10;',
    '  if x <> TOp(Pointer(-2)) then Result := Result + 100;',
    'end.');
begin
  Write('marks.pas', [
    'unit marks;', 'interface', 'type TOp = class N: Integer; end;', 'const Paren = Pointer(-1);',
    'function Mark(): TOp;', 'implementation', 'function Mark(): TOp;',
    'begin Result := TOp(Paren); end;', 'end.']);
  Run('an address used as an object',         MAIN, '111', 1, 1, 0, xlPascal);
  Run('is the same in a unit read from file', MAIN, '111', 0, 1, 0, xlPascal);
end;

// Units that use each other. What one calls of the other can be seen, and in what
// order they start: each adds its digit to Order.
procedure WriteCircle(const Step, Extra: string);
begin
  Write('order.pas', ['unit order;', 'interface', 'var Order: Integer = 0;', 'implementation', 'end.']);
  Write('nodes.pas', [
    'unit nodes;',
    'interface',
    'type',
    '  TKind = (kPlain, kLeaf);',
    '  TNode = class',
    '    Value: Integer;',
    '    Kind: TKind;',
    '    constructor Create(v: Integer);',
    '    function Weight(): Integer; virtual;',
    '  end;',
    'function Even(n: Integer): Boolean;',
    'implementation',
    'uses leaves, order;',
    'constructor TNode.Create(v: Integer);',
    'begin Value := v; end;',
    'function TNode.Weight(): Integer;',
    'begin Result := Value * ' + Step + '; end;',
    'function Even(n: Integer): Boolean;',
    'begin if n = 0 then Exit(True); Result := Odd2(n - 1); end;',
    'initialization',
    '  Order := Order * 10 + 1;',
    'end.']);
  Write('leaves.pas', [
    'unit leaves;',
    'interface',
    'uses nodes;',
    'type',
    '  TLeaf = class(TNode)',
    '    Peer: TNode;',
    '    function Weight(): Integer; override;',
    '  end;',
    'function Odd2(n: Integer): Boolean;',
    'function Grow(v: Integer): TLeaf;',
    'implementation',
    'uses crowns, order;', Extra,
    'function TLeaf.Weight(): Integer;',
    'begin Result := 100 + inherited Weight() + Peer.Weight(); end;',
    'function Odd2(n: Integer): Boolean;',
    'begin if n = 0 then Exit(False); Result := Even(n - 1); end;',
    'function Grow(v: Integer): TLeaf;',
    'begin Result := TLeaf.Create(v); Result.Kind := kLeaf; Result.Peer := TNode.Create(v + 1); end;',
    'initialization',
    '  Order := Order * 10 + 2;',
    'end.']);
  Write('crowns.pas', [
    'unit crowns;',
    'interface',
    'uses leaves;',
    'type TCrown = class(TLeaf) function Weight(): Integer; override; end;',
    'implementation',
    'uses nodes, order;',
    'function TCrown.Weight(): Integer;',
    'begin Result := 1000 + inherited Weight(); end;',
    'initialization',
    '  Order := Order * 10 + 3;',
    'end.']);
end;

procedure TestCircle();
const
  MAIN: array[0..10] of string = (
    'program p;',
    'uses leaves, crowns, nodes;',
    'var Result: Integer; n: TNode; c: TCrown;',
    'begin',
    '  c := TCrown.Create(5);',
    '  c.Peer := Grow(2);',      // 100 + 2 + 3
    '  n := c;',
    '  Result := n.Weight();',   // 1000 + 100 + 5 + 105
    '  if Even(10) and not Odd2(10) then Result := Result + 10000;',
    '  if c.Peer.Kind = kLeaf then Result := Result + 20000;',
    'end.');
  ORDER_MAIN: array[0..4] of string = (
    'program p;', 'uses %s, order;', 'var Result: Integer;', 'begin', '  Result := Order; end.');
  FIRST: array[0..3] of string = ('nodes', 'leaves', 'crowns', 'crowns, nodes');
  ORDERS: array[0..3] of string = ('321', '132', '123', '123');
var
  i, k: Int32;
  Lines: array of string;
begin
  WriteCircle('1', '');
  Run('units that use each other', MAIN, '31210', 4, 4, 0, xlPascal);
  Run('and are read the next time', MAIN, '31210', 0, 4, 0, xlPascal);

  // it depends on which of them the program uses first, as it does from source
  for i := 0 to High(FIRST) do
  begin
    SetLength(Lines, Length(ORDER_MAIN));
    for k := 0 to High(Lines) do
      Lines[k] := StringReplace(ORDER_MAIN[k], '%s', FIRST[i], []);
    Run('the order they start in: ' + FIRST[i], Lines, ORDERS[i], 0, 4, 0, xlPascal);
  end;

  WriteCircle('2', '');
  Run('a change in one compiles all of them', MAIN, '31220', 3, 4, 0, xlPascal);
  WriteCircle('2', 'var Hidden: Integer = 3;');
  Run('also where it does not show',           MAIN, '31220', 3, 4, 0, xlPascal);
  Run('they are read after that',              MAIN, '31220', 0, 4, 0, xlPascal);
end;

// The same units, once they do not use each other any more
procedure TestCircleEnds();
const
  MAIN: array[0..3] of string = ('program p;', 'uses ping;', 'var Result: Integer;', 'begin Result := A(4); end.');
begin
  Write('ping.pas', ['unit ping;', 'interface', 'function A(n: Integer): Integer;', 'implementation',
    'uses pong;', 'function A(n: Integer): Integer;', 'begin if n = 0 then Exit(1); Result := B(n - 1) + 1; end;', 'end.']);
  Write('pong.pas', ['unit pong;', 'interface', 'function B(n: Integer): Integer;', 'implementation',
    'uses ping;', 'function B(n: Integer): Integer;', 'begin Result := A(n); end;', 'end.']);
  Run('two that use each other', MAIN, '5', 2, 2, 0, xlPascal);
  Write('pong.pas', ['unit pong;', 'interface', 'function B(n: Integer): Integer;', 'implementation',
    'function B(n: Integer): Integer;', 'begin Result := n; end;', 'end.']);
  Run('and no longer do', MAIN, '4', 2, 2, 0, xlPascal);
end;

// A Pascal unit with generics: their methods are apart from them, and need what
// the unit declares in between
procedure WriteBoxes(const Extra, Step: string);
begin
  Write('boxes.pas', [
    'unit boxes;',
    'interface',
    'const FIRST = 2;',
    'type',
    '  TKind = (kNone, kSmall, kLarge);',
    '  TGrid = array[FIRST..4] of Integer;',
    '  generic TBag<T> = record',
    '  public type',
    '    TItems = array of T;',
    '    TPlace = record a, b: Integer; end;',
    '  var',
    '    Items: TItems;',
    '    Grid: TGrid;',
    '    Last: TPlace;',
    '    procedure Add(const x: T);',
    '    function Sum(): Integer;',
    '  end;',
    '  generic TBox<K, V> = class',
    '  private',
    '    FKey: K;',
    '    FKind: TKind;',
    '  public',
    '    Value: V;',
    '    constructor Create(AKey: K);',
    '    function Describe(): string;',
    '    property Key: K read FKey;',
    '  end;',
    '  TIntBag = specialize TBag<Integer>;',
    'function Larger<T>(const a, b: T): T;',
    'function Calls: Integer;',
    'implementation',
    'var Count: Integer = 0;',
    'function Calls: Integer;',
    '  function Next: Integer; begin Result := Count + ' + Step + '; end;',
    'begin Count := Next; Result := Count; end;',
    'function Larger<T>(const a, b: T): T;',
    'begin if a > b then Result := a else Result := b; end;',
    'procedure TBag.Add(const x: T);',
    'var p: TPlace;',
    'begin',
    '  SetLength(Items, Length(Items) + 1);',
    '  Items[High(Items)] := x;',
    '  Grid[FIRST] := Grid[FIRST] + ' + Extra + ';',
    '  p.a := Length(Items); p.b := Calls;',
    '  Last := p;',
    'end;',
    'function TBag.Sum(): Integer;',
    'begin Result := Grid[FIRST] + Last.a; end;',
    'constructor TBox<K, V>.Create(AKey: K);',
    'begin FKey := AKey; FKind := kSmall; end;',
    '{$zerobasedstrings off}',
    'function TBox.Describe(): string;',
    'begin',
    '  Result := Copy(''abcdef'', 2, 3);',
    '  if FKind in [kSmall, kLarge] then Result := Result + ''!'';',
    'end;',
    '{$zerobasedstrings on}',
    'initialization',
    '  Count := 100;',
    'end.']);
end;

// A record that refers to itself
procedure TestRecursive();
const
  MAIN: array[0..7] of string = (
    'import ''trees.xpr'' as *',
    'var t := Leaf(1)',
    't.kids += Leaf(2)',
    't.kids[0].kids += Leaf(3)',
    'var u: TTree',
    'u := t.kids[0]',
    'var n: TNode',
    'var Result := Sum(t) * 100 + Sum(u) * 10 + (if (n.next = nil) 1 else 0)');
begin
  Write('trees.xpr', [
    'type TTree = record',
    '  kids: array of TTree',
    '  v: Int',
    'type PNode = ^TNode',
    'type TNode = record',
    '  next: PNode',
    'func Leaf(v: Int): TTree',
    '  Result.v := v',
    'func Sum(t: TTree): Int',
    '  Result := t.v',
    '  for var k in t.kids do Result += Sum(k)']);
  Run('a unit with a record that refers to itself', MAIN, '651', 1, 1);
  Run('and read the next time',                     MAIN, '651', 0, 1);
end;

procedure TestPascalGenerics();
const
  MAIN: array[0..9] of string = (
    'program p;',
    'uses boxes, crates;',
    'type TReal = specialize TBag<Double>;',
    'var d: TReal; b: TIntBox; Result: Int64;',
    'begin',
    '  d.Add(1.5); d.Add(2.5);',
    '  b := Crate(7);',
    '  Result := ((b.Value * 100 + d.Sum()) * 100 + Larger(3, 9)) * 1000 + Calls;',
    '  Result := Result + 100 * Length(b.Describe() + b.Key);',
    'end.');
begin
  Write('crates.pas', [
    'unit crates;', 'interface', 'uses boxes;',
    'type TIntBox = specialize TBox<string, Integer>;',
    'function Crate(n: Integer): TIntBox;',
    'implementation',
    'function Crate(n: Integer): TIntBox;',
    'var c: TIntBag;',
    'begin',
    '  c.Add(n); c.Add(n);',
    '  Result := TIntBox.Create(''k'');',
    '  Result.Value := c.Sum();',
    'end;',
    'end.']);
  WriteBoxes('3', '1');
  Run('generics in a Pascal unit are compiled', MAIN, '80809605', 2, 2, 0, xlPascal);
  Run('and read the next time',                 MAIN, '80809605', 0, 2, 0, xlPascal);
  WriteBoxes('3', '2');
  Run('another routine of the unit changed: only that unit', MAIN, '80809610', 1, 2, 0, xlPascal);
  WriteBoxes('4', '2');
  Run('a method of a generic changed: its importer too',     MAIN, '101009610', 2, 2, 0, xlPascal);
end;

// The bytecode is the same as from the source, down to each operand
procedure TestSameCode();
var
  Scripts: array[0..1] of TExpress;
  i, k: Int32;
  Same: Boolean;
begin
  Write('code.xpr', [
    'func Fib(n: Int): Int',
    '  var s: String',
    '  if n < 2 then return n',
    '  s := ''x''',
    '  Result := Fib(n - 1) + Fib(n - 2)']);
  for i := 0 to 1 do
  begin
    Scripts[i] := TExpress.Create();
    Scripts[i].Context.LibrarySearchPaths.Add('../../');
    if i = 1 then Scripts[i].UnitCacheDir := CacheDir;
    Scripts[i].Compile('import ''code.xpr'' as C' + LineEnding + 'var Result := C::Fib(9)', Folder + 'program.xpr');
  end;

  Same := (Scripts[1].UnitCache.Loaded = 1) and (Scripts[0].BC.Code.Size = Scripts[1].BC.Code.Size);
  if Same then
    for i := 0 to Scripts[0].BC.Code.High do
    begin
      Same := Same and (Scripts[0].BC.Code.Data[i].Code = Scripts[1].BC.Code.Data[i].Code);
      for k := 0 to High(Scripts[0].BC.Code.Data[i].Args) do
        Same := Same and (Scripts[0].BC.Code.Data[i].Args[k].Data.Arg = Scripts[1].BC.Code.Data[i].Args[k].Data.Arg);
    end;
  Check(Same, 'the same bytecode as from the source');
  Scripts[0].Free();
  Scripts[1].Free();
end;

// Exports a unit and deletes these sources. The result is what went wrong.
function Export(const FileName: string; const Sources: array of string; Limit: Int32 = 0): string;
var
  Script: TExpress;
  Limit64: Int64;
  i: Int32;
begin
  Result := '';
  Script := TExpress.Create();
  try
    if Limit > 0 then
    begin
      Limit64 := Limit;
      Script.Bind.AddVar('HostLimit', @Limit64, Script.GetType(xtInt64));
    end;
    Script.Context.LibrarySearchPaths.Add('../../');
    Script.Context.LibrarySearchPaths.Add(Shipped);
    try
      Script.ExportUnit(Folder + FileName, Shipped);
    except
      on E: Exception do Result := E.Message;
    end;
  finally
    Script.Free();
  end;
  for i := 0 to High(Sources) do
    DeleteFile(Folder + Sources[i]);
end;

procedure CheckNone(const Error, What: string);
begin
  if Error <> '' then WriteLn('  ', Error);
  Check(Error = '', What);
end;

// Units that spell each other's names in different ways. Where a file is found
// by either (Windows), it is one file.
procedure TestSpelling();
const
  MAIN: array[0..3] of string = ('program p;', 'uses LEFTY, Righty;', 'var Result: Integer;',
    'begin Result := A(4) + B(1); end.');
begin
  Write('lefty.pas', ['unit Lefty;', 'interface', 'function A(n: Integer): Integer;', 'implementation',
    'uses RIGHTY;', 'function A(n: Integer): Integer;', 'begin if n = 0 then Exit(1); Result := B(n - 1) + 1; end;', 'end.']);
  Write('middle.pas', ['unit Middle;', 'interface', 'uses righty;', 'implementation', 'end.']);
  Write('righty.pas', ['unit Righty;', 'interface', 'function B(n: Integer): Integer;', 'implementation',
    'uses Middle, lefty;', 'function B(n: Integer): Integer;', 'begin Result := A(n); end;', 'end.']);
  Run('names of units in other letter case',      MAIN, '7', 3, 3, 0, xlPascal);
  Run('and they are read the next time', MAIN, '7', 0, 3, 0, xlPascal);
  CheckNone(Export('lefty.pas', []), 'they are exported');
end;

function Holds(const FileName, Text: string): Boolean;
var
  Bytes: TMemoryStream;
  S: string;
begin
  if not FileExists(FileName) then Exit(True);
  Bytes := TMemoryStream.Create();
  Bytes.LoadFromFile(FileName);
  SetLength(S, Bytes.Size);
  Bytes.ReadBuffer(S[1], Bytes.Size);
  Bytes.Free();
  Result := Pos(Text, S) > 0;
end;

procedure WriteShapes(const Scale: string);
begin
  Write('shapes.xpr', [
    'import ''inner.xpr'' as I',
    'type TAnimal = class',
    '  var Pair: I::TPair',
    '  func Name(): String',
    '    Result := ''animal''',
    'type TPart<T> = record',
    '  value: T',
    'var Count: Int = 10',
    'func Size(x: Int): Int',
    '  ref Count',
    '  Count += 1',
    '  Result := I::Twice(x) * ' + Scale,
    'func Keep<T>(x: T): T',
    '  Result := x',
    'func Nameless<T>(x: T): T',
    '  Result := Missing',
    'func Pick(i: Int): Int',
    '  var a: array of Int = [1, 2, 3]',
    '  Result := a[i]']);
end;

procedure TestExport();
const
  MAIN: array[0..8] of string = (
    'import ''shapes.xpr'' as S',
    'import ''shapes.xpr'' as *',
    'type TIntPart = specialize TPart<Int>',
    'var part: TIntPart',
    'part.value := Keep(5)',
    'var cat := new S::TAnimal()',
    'cat.Pair.b := S::Size(4)',
    'var Result := cat.Pair.b * 10000 + part.value * 1000 + S::Count * 10 + Count - 10',
    'if cat.Name() != ''animal'' then Result := 0');
begin
  WriteInner('2', 'a, b: Int');
  WriteShapes('3');
  CheckNone(Export('shapes.xpr', ['inner.xpr', 'shapes.xpr']), 'a unit is exported');
  Check(not Holds(Shipped + 'shapes.xpu', Folder), 'its file does not say where it was made');
  Run('and imported without its source, by two names', MAIN, '245110', 0, 4);
  Run('it is read again', MAIN, '245110', 0, 4);

  Write('zoo.xpr', ['import ''shapes.xpr'' as Z', 'func Total(): Int', '  Result := Z::Size(1)']);
  Run('a unit that imports it has a file', ['import ''zoo.xpr'' as O', 'var Result := O::Total()'], '6', 1, 3);
  Run('that is read the next time',        ['import ''zoo.xpr'' as O', 'var Result := O::Total()'], '6', 0, 3);
  Check(Pos('which has no source', Export('zoo.xpr', [])) > 0, 'but cannot be exported');

  WriteInner('2', 'a, b: Int');
  WriteShapes('4');
  Run('where the source is there, that is used', ['import ''zoo.xpr'' as O', 'var Result := O::Total()'], '8', 3, 3);
  CheckNone(Export('shapes.xpr', ['inner.xpr', 'shapes.xpr']), 'it is exported again');
  Run('and what imports it compiled again',      ['import ''zoo.xpr'' as O', 'var Result := O::Total()'], '8', 1, 3);

  Run('an error in it says where', ['import ''shapes.xpr'' as *', 'var Result := Nameless(1)'],
      Shipped + 'shapes.xpu:16:13: error: Identifier `Missing` is not defined', 0, 2);
end;

procedure TestExportPascal();
const
  MAIN: array[0..5] of string = (
    'program p;',
    'uses crowns, order;',
    'var Result: Integer; c: TCrown;',
    'begin',
    '  c := TCrown.Create(5);',
    '  Result := Order + c.Value; end.');
  CIRCLE: array[0..3] of string = ('nodes.pas', 'leaves.pas', 'crowns.pas', 'order.pas');
begin
  WriteCircle('1', '');
  CheckNone(Export('crowns.pas', CIRCLE), 'units that use each other are exported');
  Run('and used, with a unit that they use', MAIN, '128', 0, 4, 0, xlPascal);
  Write('order.pas', ['unit order;', 'interface', 'var Order: Int64 = 5;', 'implementation', 'end.']);
  Run('which cannot be another one', ['program p;', 'uses order, crowns;', 'begin end.'],
      Folder + 'program.xpr:2:19: error: cannot import `' + Shipped + 'crowns.xpu`: it was exported with a `order` ' +
      'of its own, and there is another one here. Import it before that.' + LineEnding +
      '  2 | uses order, crowns;' + LineEnding +
      '    |                   ^', 1, 1, 0, xlPascal);

  WriteBoxes('3', '1');
  CheckNone(Export('boxes.pas', ['boxes.pas']), 'a Pascal unit with generics is exported');
  Run('and used', ['program p;', 'uses boxes;', 'type TReal = specialize TBag<Double>;',
      'var d: TReal; Result: Integer;', 'begin d.Add(1.5); d.Add(2.5); Result := d.Sum(); end.'], '8', 0, 1, 0, xlPascal);
end;

// Importing Name (or in Pascal, using it) says that it cannot be, and Why
procedure Refused(const What, Name, Why: string);
var
  Script: TExpress;
  Got: string;
begin
  Got := '';
  Script := TExpress.Create();
  Script.Context.LibrarySearchPaths.Add('../../');
  Script.Context.LibrarySearchPaths.Add(Shipped);
  try
    if ExtractFileExt(Name) = '.xpr' then
      Script.Compile('import ''' + Name + ''' as X', Folder + 'program.xpr')
    else
      Script.Compile('uses ' + Name + '; begin end.', Folder + 'program.pas', xlPascal);
  except
    on E: Exception do Got := E.Message;
  end;
  Script.Free();
  if Pos('cannot import `' + Shipped + ChangeFileExt(Name, '.xpu') + '`: ' + Why, Got) = 0 then
  begin
    WriteLn('  ', Got);
    Got := '';
  end;
  Check(Got <> '', What);
end;

procedure TestExportErrors();
const
  MAIN: array[0..1] of string = ('import ''host.xpr'' as H', 'var Result := H::Half()');
begin
  Write('host.xpr', ['func Half(): Int', '  Result := HostLimit div 2']);
  Check(Export('host.xpr', []) <> '', 'a unit with an error is not exported');
  CheckNone(Export('host.xpr', ['host.xpr'], 50), 'one that needs the host is, by that host');
  Run('it runs with the names of the host', MAIN, '30', 0, 1, 60);
  Refused('and not without', 'host.xpr', 'it was exported by another version of Express, on another platform, by a host that has other names');

  RenameFile(Shipped + 'crowns.xpu', Shipped + 'tops.xpu');
  Refused('not under another name', 'tops', 'its name is `crowns`');
  ChangeFiles(Shipped, @FlipOne);
  Refused('not when it is damaged', 'shapes.xpr', 'the file is damaged');
  ChangeFiles(Shipped, @CutShort);
  Refused('nor when it is cut short', 'shapes.xpr', 'the file is damaged');
end;

// a/one.xpr and b/two.xpr import 'util.xpr', each the one next to it
procedure TestSameName();
const
  MAIN: array[0..3] of string = (
    'import ''a/one.xpr'' as *',
    'import ''b/two.xpr'' as *',
    'BumpTwo()',
    'var Result := One() * 1000 + Two()');
  REVERSED: array[0..3] of string = (
    'import ''b/two.xpr'' as *',
    'import ''a/one.xpr'' as *',
    'BumpTwo()',
    'var Result := One() * 1000 + Two()');

  procedure WriteUtil(const Dir, Pad, Step: string);
  begin
    Write(Dir + '/util.xpr', [
      'var Count := ' + Step,
      'type TThing = class',
      '  var ' + Dir + ': ' + Pad,
      '  var step: Int',
      '  func Value(): Int',
      '    ref Count',
      '    Result := Self.step * 10 + Count',
      'func Bump()',
      '  ref Count',
      '  Count += 100',
      'func Make(): TThing',
      '  Result := new TThing()',
      '  Result.step := ' + Step]);
  end;

  procedure WriteUser(const Dir, FileName, Func: string);
  begin
    Write(Dir + '/' + FileName, [
      'import ''util.xpr'' as U',
      'func ' + Func + '(): Int',
      '  var t: U::TThing := U::Make()',
      '  Result := t.Value()',
      'func Bump' + Func + '()',
      '  U::Bump()']);
  end;

begin
  ForceDirectories(Folder + 'a');
  ForceDirectories(Folder + 'b');
  WriteUtil('a', 'Int8', '1');
  WriteUtil('b', 'String', '3');
  WriteUser('a', 'one.xpr', 'One');
  WriteUser('b', 'two.xpr', 'Two');
  Run('two units with one name, in two folders', MAIN, '11133', 4, 4);
  Run('each is read from its own file',          MAIN, '11133', 0, 4);
  Run('and in the other order',                  REVERSED, '11133', 0, 4);
  WriteUtil('b', 'String', '4');
  Run('one of them changed',                     MAIN, '11144', 1, 4);

  Write('both.xpr', ['import ''a/one.xpr'' as *', 'import ''b/two.xpr'' as *']);
  Check(Pos('two units named util.xpr', Export('both.xpr', [])) > 0, 'a unit cannot be exported with both');
  Clear(Folder + 'a' + PathDelim);
  Clear(Folder + 'b' + PathDelim);
  RemoveDir(Folder + 'a');
  RemoveDir(Folder + 'b');
end;

// One file whose path is spelled in two ways: from the program's folder, and
// from the folder it is in. It is one unit, with one file.
// type TPolygon = type TPoints: still two types when they are read from a file
procedure TestDistinct();
const
  MAIN: array[0..9] of string = (
    'import ''shapes.xpr'' as *',
    'type TMine = type TPolygon',
    'func TMine.Own(): Int => 5',
    'var a: TPoints := [1, 2]',
    'var b: TPolygon := a',
    'var c: TMine := a',
    'var Result := a.Who() * 10000 + b.Who() * 1000',
    'Result += Take(a) * 100 + Take(b) * 10 + Take(c)',
    'Result := Result * 10 + c.Who()',
    'Result := Result * 10 + c.Own()');
begin
  Write('shapes.xpr', [
    'unit Shapes',
    'interface',
    'type TPoints = array of Int',
    'type TPolygon = type TPoints',
    'func TPoints.Who(): Int',
    'func TPolygon.Who(): Int',
    'func Take(p: TPoints): Int',
    'func Take(p: TPolygon): Int',
    'implementation',
    'func TPolygon.Who(): Int => 2',
    'func TPoints.Who(): Int => 1',
    'func Take(p: TPolygon): Int => 4',
    'func Take(p: TPoints): Int => 3']);
  Run('distinct types of a unit',           MAIN, '1234425', 1, 1);
  Run('and read from its file',             MAIN, '1234425', 0, 1);
  DeleteFile(Folder + 'shapes.xpr');
end;

// A unit of the host's that all imported files use without asking
procedure TestImplicit();
const
  MAIN: array[0..5] of string = (
    'uses hostlib',
    'import ''helper.pas'' as *',
    'import ''helperunit.pas'' as H',
    'import ''helper2.xpr'' as X',
    'var a: TPoints := [Pt(1), Pt(5)]',
    'var Result := Middle(a) * 1000 + H::First(a) * 100 + X::Last(a) * 10 + Started');
  NAMELESS: array[0..1] of string = (
    'import ''helper3.xpr'' as *',
    'var Result := Three()');
begin
  Write('hostlib.pas', [
    'unit hostlib;',
    'interface',
    'uses hostpart;', // which does not get the unit that uses it
    'type TPt = record X: Integer; end; TPoints = array of TPt;',
    'var Started: Integer;',
    'function Pt(x: Integer): TPt;',
    'implementation',
    'function Pt(x: Integer): TPt; begin Result.X := x * One(); end;',
    'initialization',
    '  Started := Started + 1;',
    'end.']);
  Write('hostpart.pas', [
    'unit hostpart;',
    'interface',
    'function One: Integer;',
    'implementation',
    'function One: Integer; begin Result := 1; end;',
    'end.']);
  Write('helper.pas', [
    'function Middle(p: TPoints): Integer;',
    'begin',
    '  Result := (p[0].X + hostlib.Pt(p[1].X).X) div 2;',
    'end;']);
  Write('helperunit.pas', [
    'unit helperunit;',
    'interface',
    'uses SysUtils;',
    'function First(p: TPoints): Integer;',
    'implementation',
    'function First(p: TPoints): Integer; begin Result := p[0].X; end;',
    'end.']);
  Write('helper2.xpr', [
    'func Last(p: TPoints): Int => p[p.High()].X']);
  Write('helper3.xpr', [
    'func Three(): Int => Pt(3).X']);
  Implicit := 'hostlib';
  Run('files that use a unit of the host''s',  MAIN, '3151', 11, 11);
  Run('and are read from their files',         MAIN, '3151', 0, 11);
  Run('one that no program names',             NAMELESS, '3', 1, 8);
  Implicit := '';
  Run('and without it they do not have it',    NAMELESS,
      Folder + 'helper3.xpr:1:22: error: Function `Pt` is not defined' + LineEnding +
      '  1 | func Three(): Int => Pt(3).X' + LineEnding +
      '    |                      ^~', 0, 0);
  Implicit := 'nothere';
  Run('one that is not there',                 NAMELESS,
      Folder + 'helper3.xpr:1:1: error: Cannot find unit file: `nothere`' + LineEnding +
      '  1 | func Three(): Int => Pt(3).X' + LineEnding +
      '    | ^~~~', 0, 0);
  Implicit := '';
  Clear(Folder);
  Clear(CacheDir);
end;

// The host's unit is not a file of that name beside the script
procedure TestImplicitBeside();
const
  MAIN: array[0..2] of string = (
    'uses toolkit',
    'import ''part.xpr'' as *',
    'var Result := Tool() * 10 + Part()');
begin
  Write(ExtractRelativePath(Folder, Shipped) + 'toolkit.xpr', ['func Tool(): Int => 4']);
  Write('toolkit.xpr', ['func Other(): Int => 1']);
  Write('part.xpr',    ['func Part(): Int => Tool() + 1']);
  Implicit := 'toolkit';
  Run('the unit of the host''s, not a file beside the program', MAIN, '45', 2, 2);
  Implicit := '';
  Run('and that one when the host has none', ['uses toolkit', 'var Result := Other()'], '1', 1, 1);
  Clear(Folder);
  Clear(Shipped);
  Clear(CacheDir);
end;

// What a generic makes of a class is one type for all that have the class, also
// where one names its file in `uses` and another imports it
procedure TestGenericTwice();
const
  FIRST: array[0..2] of string = (
    'uses one',
    'import ''look.xpr'' as *',
    'var Result := One() * 100 + new TBook().Twice() * 10 + new TBook().Direct()');
  LAST: array[0..2] of string = (
    'import ''look.xpr'' as *',
    'uses one',
    'var Result := One() * 100 + new TBook().Twice() * 10 + new TBook().Direct()');
  SHARED: array[0..3] of string = (
    'import ''look.xpr'' as *',
    'import ''fill.xpr'' as *',
    'import ''fill2.xpr'' as *',
    'var Result := Take(Fill()) * 10 + Take(Fill2())');
begin
  Write('look.xpr', [
    'import ''system/collections.xpr'' as *',
    'type',
    '  TLook = class',
    '    var n: Int',
    '  TTab = specialize TDictionary<String, TLook>',
    '  TBook = class',
    '    var t: TTab',
    '    constructor Create()',
    '      self.t := new TTab()',
    '    func Get(k: String): Int',
    '      var known: TLook',
    '      if self.t.TryGetValue(k, known) then return known.n + 3',
    '      self.t.Add(k, new TLook())',
    '      return 1',
    '    func Twice(): Int => self.Get("a") + self.Get("a")',
    '    func Direct(): Int',
    '      var known: TLook',
    '      var d := new TDictionary<Int, TLook>()',
    '      d.Add(5, new TLook())',
    '      if d.TryGetValue(5, known) then return known.n + 6',
    '      return 0']);
  Write('one.xpr', [
    'uses look',
    'func One(): Int => new TBook().Twice() + new TBook().Direct()']);
  // one TLook, so all that is made of it is of one type
  Write('fill.xpr', [
    'import ''look.xpr'' as *',
    'type TLooks = specialize TList<TLook>',
    'func Fill(): TLooks',
    '  Result := new TLooks()',
    '  Result.Add(new TLook())']);
  Write('fill2.xpr', [
    'import ''look.xpr'' as *',
    'type TLooks = specialize TList<TLook>',
    'func Fill2(): TLooks',
    '  Result := new TLooks()',
    '  Result.Add(new TLook())',
    'func Take(l: TLooks): Int => l[0].n + 7']);
  Run('a unit that is used and imported, and its generic types', FIRST, '1046', 3, 3);
  Run('and read from their files',              FIRST,  '1046', 0, 3);
  Run('the other way around',                   LAST,   '1046', 3, 3); // (with other settings)
  Clear(CacheDir);
  Run('and all compiled that way',                  LAST,   '1046', 5, 3);
  Run('one type for all who import its class',  SHARED, '77', 2, 4);
  Run('and read',                               SHARED, '77', 0, 4);
  Clear(Folder);
  Clear(CacheDir);
end;

// A file is one unit whatever it is imported as, and in any order: its classes
// are the same, its globals are there once, and its names are where they are
// asked for only
procedure TestNamed();
const
  RESULT_ = 'var Result := new R::TReader().Read(';
begin
  Write('pic.xpr', [
    'unit Pic',
    'interface',
    'type TPic = class',
    '  var W: Int',
    '  constructor Create(w: Int)',
    '    self.W := w',
    'type TSize = record X, Y: Int',
    'const SIDE := 3',
    'var Started: Int',
    'func Bump(): Int',
    'func Twice<T>(x: T): T => x + x',
    'implementation',
    'func Bump(): Int',
    '  Started += 1',
    '  return Started',
    'initialization',
    'Started += 1']);
  Write('reader.xpr', [
    'import ''pic.xpr'' as *',
    'type TReader = class',
    '  func Read(p: TPic): Int => p.W * 10 + Bump()',
    'func Own(): Int => Twice(SIDE)']);
  Run('a class of a file that is imported by name and with *', [
    'import ''pic.xpr'' as *', 'import ''reader.xpr'' as R',
    RESULT_ + 'new TPic(4)) * 10 + Bump()'], '423', 2, 2);
  Run('the other way around', [
    'import ''reader.xpr'' as R', 'import ''pic.xpr'' as *',
    RESULT_ + 'new TPic(4)) * 10 + Bump()'], '423', 0, 2);
  Run('by two names', [
    'import ''reader.xpr'' as R', 'import ''pic.xpr'' as P',
    RESULT_ + 'new P::TPic(4)) * 10 + P::Bump()'], '423', 0, 2);
  Run('by the name of what imports it', [
    'import ''reader.xpr'' as R',
    RESULT_ + 'new R::TPic(R::SIDE)) * 10 + R::Bump()'], '323', 0, 2);
  Run('by the names of the units', [
    'import Reader as R', 'import Pic',
    RESULT_ + 'new Pic::TPic(4)) * 10 + Pic::Bump()'], '423', 0, 2);
  Run('its names are not in the way of the program''s', [
    'import ''reader.xpr'' as R',
    'type TPic = record A: Int',
    'type TSize = String',
    'const SIDE := 5',
    'func Bump(): Int => 7',
    'func Twice(x: Int): Int => x',
    'var t: TPic', 't.A := Twice(SIDE)',
    'var s: TSize := ''ab''',
    'var Result := t.A * 1000 + Bump() * 100 + R::Own() * 10 + s.Len()'], '5762', 0, 2);
  Run('nor are they there without the name', [
    'import ''reader.xpr'' as R',
    'var Result := Bump()'],
    Folder + 'program.xpr:2:15: error: Function `Bump` is not defined: it is `R::Bump` here' +
    LineEnding + '  2 | var Result := Bump()' + LineEnding + '    |               ^~~~', 0, 2);
  Clear(Folder);
  Clear(CacheDir);
end;

// {$unitpath folder}: where the units that a file names are looked for
// `uses` in Express is `import .. as *`, with the name of the unit in front as
// well. The same file is then one unit, also for a Pascal unit that uses it.
procedure TestUses();
const
  MAIN: array[0..5] of string = (
    'uses Pic, view',
    'import ''pic.xpr'' as P',
    'import ''old.pas'' as O',
    'var a := new TPic(4)',
    'var Result := View(a) * 1000 + Wide(new pic::TPic(2)) * 100 + O::Old(new P::TPic(3)) * 10',
    'Result += Started + P::Started + pic::Started');
begin
  Write('pic.xpr', [
    'unit Pic',
    'interface',
    'type TPic = class',
    '  var W: Int',
    '  constructor Create(w: Int)',
    '    self.W := w',
    'var Started: Int',
    'func Wide(p: TPic): Int',
    'implementation',
    'func Wide(p: TPic): Int => p.W',
    'initialization',
    'Started += 1']);
  Write('view.xpr', ['uses pic', 'func View(p: TPic): Int => Wide(p) + 1']);
  Write('old.pas', [
    'unit old;', 'interface', 'uses pic;',
    'function Old(p: TPic): Integer;',
    'implementation',
    'function Old(p: TPic): Integer; begin Result := p.W * Started + pic.Wide(p); end;',
    'end.']);
  Run('one unit, used and imported',      MAIN, '5263', 8, 8);
  Run('and read from its file',           MAIN, '5263', 0, 8);
  Run('it comes with what uses it',       ['uses view', 'var Result := View(new TPic(6))'], '7', 0, 2);
  Run('the names of the program come first', [
    'uses pic', 'func Wide(p: TPic): Int => 9',
    'var Result := Wide(new TPic(1)) * 10 + pic::Wide(new TPic(1))'], '91', 0, 1);
  Run('but not with a Pascal unit that does', [
    'import ''old.pas'' as *', 'var Result := Started'],
    Folder + 'program.xpr:2:15: error: Identifier `Started` is not defined: ' +
    '`pic.xpr` declares it, but this file does not import that' + LineEnding +
    '  2 | var Result := Started' + LineEnding + '    |               ^~~~~~~', 0, 7);
  Clear(Folder);
  Clear(CacheDir);
end;

procedure TestUnitPath();
const
  MISSING = 'error: Cannot find the folder `nowhere`';
begin
  ForceDirectories(Folder + 'lib');
  ForceDirectories(Shipped + 'more');
  Write('lib/depth.xpr', ['func Deep(): Int => 6']);
  Write('lib/user.xpr',  ['import Depth as *', 'func Used(): Int => Deep() + 1']);
  Write('stray.xpr',     ['import Depth as *', 'func Stray(): Int => Deep()']);
  Write('shipped/more/wide.xpr', ['func Broad(): Int => 8']);
  Run('folders of the file, and one of those of the host', [
    '{$unitpath lib/;more}', 'import User', 'import Depth as D', 'import wide',
    'var Result := User::Used() * 100 + D::Deep() * 10 + wide::Broad()'], '768', 3, 3);
  Run('a name with a space', [
    '{$unitpath ''lib/''}', 'import User', 'var Result := User::Used()'], '7', 0, 2);
  Write('via.xpr', ['{$unitpath lib}', 'import User', 'func Via(): Int => User::Used()']);
  Run('a file that has one', ['import Via as *', 'var Result := Via()'], '7', 1, 3);
  Run('and is read from its file', ['import Via as *', 'var Result := Via()'], '7', 0, 3);
  Run('they are not those of what it imports', [
    '{$unitpath lib/}', 'import Stray', 'var Result := 1'],
    Folder + 'stray.xpr:1:8: error: Cannot find unit file: `Depth`' + LineEnding +
    '  1 | import Depth as *' + LineEnding + '    |        ^~~~~', 0, 0);
  Run('a folder that is not there', [
    '{$unitpath nowhere}', 'var Result := 1'],
    Folder + 'program.xpr:1:1: ' + MISSING + LineEnding +
    '  1 | {$unitpath nowhere}' + LineEnding + '    | ^', 0, 0);
  Clear(Folder + 'lib' + PathDelim);
  RemoveDir(Folder + 'lib');
  Clear(Shipped + 'more' + PathDelim);
  RemoveDir(Shipped + 'more');
  Clear(Folder);
  Clear(CacheDir);
end;

procedure TestSamePath();
const
  MAIN: array[0..3] of string = (
    'import ''a/kinds.xpr'' as *',
    'import ''a/user.xpr'' as *',
    'var Result := Use(TKind.Y)',
    'Result := Result * 100 + Started * 10 + Peek(new TBox(4))');
  REVERSED: array[0..3] of string = (
    'import ''a/user.xpr'' as *',
    'import ''a/../a/kinds.xpr'' as *',
    'var Result := Use(TKind.Y)',
    'Result := Result * 100 + Started * 10 + Peek(new TBox(4))');
begin
  ForceDirectories(Folder + 'a');
  Write('a/kinds.xpr', [
    'unit Kinds',
    'interface',
    'type TKind = enum(X, Y)',
    'type TBox = class',
    '  var N: Int',
    '  constructor Create(n: Int)',
    '    self.N := n',
    'var Started: Int',
    'implementation',
    'initialization',
    'Started += 1']);
  Write('a/user.xpr', [
    'unit User',
    'interface',
    'import ''kinds.xpr'' as *',
    'func Use(k: TKind): Int',
    'func Peek(b: TBox): Int',
    'implementation',
    'func Use(k: TKind): Int',
    '  Result := Int(k)',
    'func Peek(b: TBox): Int',
    '  Result := b.N']);
  Run('a file is one unit, however its path is spelled', MAIN, '114', 2, 2);
  Run('and is read from its file',                       MAIN, '114', 0, 2);
  Run('and in the other order',                          REVERSED, '114', 0, 2);
  Clear(CacheDir);
  Run('and made in the other order',                     REVERSED, '114', 2, 2);
  Clear(Folder + 'a' + PathDelim);
  RemoveDir(Folder + 'a');
end;

// An Express program that imports what stands on the names of Pascal's System
// unit: those have files too
procedure TestNeedsPascal();
const
  MAIN: array[0..1] of string = (
    'import ''doubled.xpr'' as D',
    'var Result := Round(D::Doubled(2)) * 10 + system::Copy(''1234'', 1, 2).Len()');
var
  Script: TExpress;
  i, Pass: Int32;
begin
  Clear(CacheDir);
  Write('doubled.xpr', [
    'unit Doubled',
    'interface',
    'import ''system/rtl/math.xpr'' as *',
    'func Doubled(x: Double): Double',
    'implementation',
    'func Doubled(x: Double): Double',
    '  Result := Max(x, x - 1) * 2']);
  for Pass := 1 to 2 do
  begin
    Script := TExpress.Create();
    try
      Script.Context.LibrarySearchPaths.Add('../../');
      Script.UnitCacheDir := CacheDir;
      Script.Compile(MAIN[0] + LineEnding + MAIN[1], Folder + 'program.xpr', xlExpress);
      Script.Run();
      Check(Script.GetVar('Result') = 42, 'a unit that needs Pascal''s names');
      Check((Script.UnitCache.Built = 0) = (Pass = 2), 'its file, and those of the names, are made once');
      Check(Length(Script.UnitCache.Problems) = 0, 'each of them has one');
      for i := 0 to High(Script.UnitCache.Problems) do
        WriteLn('  ', Script.UnitCache.Problems[i]);
    finally
      Script.Free();
    end;
  end;
end;

// Imported functions, which a call by name goes straight to. A script may
// put another function in the place of one, and calls that one then.
procedure TestImports();
const
  LIBC = {$IFDEF WINDOWS}'msvcrt.dll'{$ELSE}{$IFDEF DARWIN}'libSystem.B.dylib'{$ELSE}'libc.so.6'{$ENDIF}{$ENDIF};
  MAIN: array[0..5] of string = (
    'import ''native.xpr'' as *',
    'var d := Divided(17, 5)', // it returns a record
    'func Less(x: Int32): Int32; cdecl => x - 1',
    'var a := CAbs(-3) * 1000 + Swapped(-4) * 100 + Twice(-2) * 10',
    'Swapped := Less',
    'var Result := a + addr(CAbs)(-1) - Swapped(-5) - ViaUnit(-6) + d.quot * 10000 + d.rem * 100000'
  );
begin
  Clear(CacheDir);
  Write('native.xpr', [
    '@native(''' + LIBC + '::abs'')',
    'func CAbs(x: Int32): Int32; cdecl',
    '@native(''' + LIBC + '::abs'')',
    'func Swapped(x: Int32): Int32; cdecl',
    'type TDiv = record',
    '  quot, rem: Int32',
    '@native(''' + LIBC + '::div'')',
    'func Divided(a, b: Int32): TDiv; cdecl',
    'func Twice(x: Int32): Int32 => CAbs(CAbs(x) * -2)',
    'func ViaUnit(x: Int32): Int32 => Swapped(x)'
  ]);
  Run('imported functions',              MAIN, '233454', 1, 1);
  Run('imported functions, from a file', MAIN, '233454', 0, 1);
end;

function RunUnitCacheTests(): Int32;
begin
  Failed   := 0;
  Folder   := IncludeTrailingPathDelimiter(GetTempDir()) + 'express-units-' + IntToStr(GetProcessID()) + PathDelim;
  CacheDir := Folder + 'cache' + PathDelim;
  Shipped  := Folder + 'shipped' + PathDelim;
  ForceDirectories(CacheDir);
  ForceDirectories(Shipped);
  try
    TestChanges();
    TestShared();
    TestErrors();
    TestHost();
    TestPascal();
    TestConstantAddress();
    TestCircle();
    TestCircleEnds();
    TestSpelling();
    TestRecursive();
    TestPascalGenerics();
    TestSameCode();
    TestSameName();
    TestSamePath();
    TestNamed();
    TestUses();
    TestUnitPath();
    TestImplicit();
    TestImplicitBeside();
    TestGenericTwice();
    TestDistinct();
    TestNeedsPascal();
    TestImports();

    Clear(CacheDir);
    Clear(Folder);
    WriteCircle('1', '');
    TestExport();
    TestExportPascal();
    TestExportErrors();
  finally
    Clear(Shipped);
    RemoveDir(Shipped);
    Clear(CacheDir);
    RemoveDir(CacheDir);
    Clear(Folder);
    RemoveDir(Folder);
  end;
  Result := Failed;
end;

end.
