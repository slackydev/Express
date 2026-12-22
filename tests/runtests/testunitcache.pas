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
  Folder, CacheDir: string;
  Failed: Int32;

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

procedure ChangeFiles(Change: TChange);
var
  Info: TSearchRec;
  Bytes: TMemoryStream;
begin
  if FindFirst(CacheDir + '*.xpu', faAnyFile, Info) <> 0 then Exit;
  repeat
    Bytes := TMemoryStream.Create();
    Bytes.LoadFromFile(CacheDir + Info.Name);
    Change(Bytes);
    Bytes.SaveToFile(CacheDir + Info.Name);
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

  ChangeFiles(@CutShort);
  Run('files cut short are made again', MAIN, '2505', 2, 2);
  ChangeFiles(@FlipOne);
  Run('damaged files are made again',   MAIN, '2505', 2, 2);
  ChangeFiles(@Empty);
  Run('empty files are made again',     MAIN, '2505', 2, 2);

  Run('another program with one of them', [
    'import ''inner.xpr'' as *',
    'type TIntItem = specialize TItem<Int>',
    'var k: TIntItem',
    'k.value := Keep(4)',
    'var Result := Twice(k.value) + Keep(1)'], '9', 1, 1);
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
  Run('one generic type in several units',     MAIN, '2', 4, 5);
  Run('one generic type in several units (2)', MAIN, '2', 0, 5);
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

function RunUnitCacheTests(): Int32;
begin
  Failed   := 0;
  Folder   := IncludeTrailingPathDelimiter(GetTempDir()) + 'express-units-' + IntToStr(GetProcessID()) + PathDelim;
  CacheDir := Folder + 'cache' + PathDelim;
  ForceDirectories(CacheDir);
  try
    TestChanges();
    TestShared();
    TestErrors();
    TestHost();
    TestPascal();
    TestCircle();
    TestCircleEnds();
    TestPascalGenerics();
    TestSameCode();
  finally
    Clear(CacheDir);
    RemoveDir(CacheDir);
    Clear(Folder);
    RemoveDir(Folder);
  end;
  Result := Failed;
end;

end.
