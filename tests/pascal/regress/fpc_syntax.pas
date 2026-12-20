// FPC syntax the compiler's own sources use: advanced records, variant
// records, `generic`/inline `specialize`, (X as T).F, typed constants,
// {$IF defined()} deciding its {$DEFINE}s, textual {$I}, threadvar,
// resourcestring, `overload` as a name, FPC switches.
{$mode objfpc}{$H+}
{$modeswitch advancedrecords}
{$packenum 1}
{$codealign jump=16}

{$IF defined(NOT_DEFINED_ANYWHERE)}
  {$DEFINE WRONG_BRANCH}
{$ELSEIF defined(EXPRESS)}
  {$DEFINE RIGHT_BRANCH}
{$ENDIF}

{$I fpc_syntax_part.inc}

type
  // advanced record: methods declared in the body, bodies below
  TCounter = record
  private
    FCount: Int32;
  public
    procedure Init();
    function Next(): Int32; inline;
    class function Start: Int32; static;
    class operator = (a, b: TCounter): Boolean;
  end;

  // variant record: the arms share their storage
  TValue = record
    Kind: Byte;
    case Byte of
      0: (i: Int64);
      1: (d: Double);
      2: (b: array[0..7] of Byte);
  end;

  generic TBox<T> = record
    Items: array of T;
  end;

  THolder = class
    Box: specialize TBox<Int32>;
  end;

  TAnimal = class
    Name: string;
  end;
  TCat = class(TAnimal)
  end;

  TOpDef = record
    Op: string;
    Prec: Int8;
  end;

const
  Plus: TOpDef = (Op: '+'; Prec: 4);
  Defs: array[0..1] of TOpDef = ((Op: '*'; Prec: 5), (Op: '-'; Prec: 4));

resourcestring
  Greeting = 'resourcestring ok';

threadvar
  PerThread: Int32;

procedure TCounter.Init();
begin
  FCount := TCounter.Start;
end;

function TCounter.Next(): Int32;
begin
  Inc(FCount);
  Result := FCount;
end;

class function TCounter.Start: Int32;
begin
  Result := 10;
end;

class operator TCounter.=(a, b: TCounter): Boolean;
begin
  Result := a.FCount = b.FCount;
end;

var
  c1, c2: TCounter;
  v: TValue;
  h: THolder;
  pet: TObject;
  overload: Int32;
begin
  c1.Init();
  c2.Init();
  WriteLn(c1.Next(), ' ', c1 = c2);

  v.Kind := 1;
  v.d := 1.0;
  WriteLn(SizeOf(TValue), ' ', v.i = $3FF0000000000000, ' ', v.b[7]);

  h := THolder.Create;
  SetLength(h.Box.Items, 1);
  h.Box.Items[0] := 7;
  WriteLn(h.Box.Items[0]);

  pet := TCat.Create;
  (pet as TAnimal).Name := 'Misty';
  WriteLn((pet as TAnimal).Name);

  WriteLn(Plus.Op, Plus.Prec, ' ', Defs[1].Op, Defs[1].Prec);

  {$IFDEF RIGHT_BRANCH} WriteLn('right branch'); {$ENDIF}
  {$IFDEF WRONG_BRANCH} WriteLn('wrong branch'); {$ENDIF}
  WriteLn(FromInclude);

  WriteLn(Greeting);
  PerThread := 3;
  overload := PerThread + 1;
  WriteLn(overload);
end.
