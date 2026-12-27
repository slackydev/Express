{
  What Pascal programs with interfaces have without asking: TGUID, IInterface,
  TInterfacedObject and Supports. Used by the Pascal parser where a source
  names one of them (TPascalParser.ParseProgram).

  An interface is a reference to the object itself, and objects are counted in
  Express, so an object lives for as long as a variable of either kind refers
  to it. _AddRef and _Release are there to be called and overridden, and have
  nothing to count.
}
unit interfaces;

interface

type
  TGUID = packed record
    D1: UInt32;
    D2, D3: UInt16;
    D4: array[0..7] of UInt8;
  end;
  PGUID = ^TGUID;

  IInterface = interface
    ['{00000000-0000-0000-C000-000000000046}']
    function QueryInterface(constref IID: TGUID; out Obj): Int32; stdcall;
    function _AddRef: Int32; stdcall;
    function _Release: Int32; stdcall;
  end;
  IUnknown = IInterface;
  TInterfaceRef = class of IInterface;

  TInterfacedObject = class(TObject, IInterface)
    function QueryInterface(constref IID: TGUID; out Obj): Int32; stdcall;
    function _AddRef: Int32; stdcall;
    function _Release: Int32; stdcall;
  end;
  TInterfacedClass = class of TInterfacedObject;

const
  S_OK          = 0;
  E_NOINTERFACE = Int32($80004002);

operator = (const a, b: TGUID): Boolean;
operator := (Intf: TInterfaceRef): TGUID;

function StringToGUID(const S: string): TGUID;
function TryStringToGUID(const S: string; out GUID: TGUID): Boolean;
function GUIDToString(const GUID: TGUID): string;
function IsEqualGUID(const a, b: TGUID): Boolean;

function TObject.GetInterface(constref IID: TGUID; out Obj): Boolean;

function Supports(const Instance: TObject; const IID: TGUID; out Intf): Boolean; overload;
function Supports(const Instance: TObject; const IID: TGUID): Boolean; overload;

implementation

function TryStringToGUID(const S: string; out GUID: TGUID): Boolean;

var
  Bad: Boolean;

  // Digits hex digits from the 1-based position At on
  function Hex(At, Digits: Int32): UInt32;
  var
    i: Int32;
    c: Char;
  begin
    Result := 0;
    for i := At - 1 to At + Digits - 2 do
    begin
      c := S[i];
      case c of
        '0'..'9': Result := Result * 16 + UInt32(Ord(c) - Ord('0'));
        'a'..'f': Result := Result * 16 + UInt32(Ord(c) - Ord('a') + 10);
        'A'..'F': Result := Result * 16 + UInt32(Ord(c) - Ord('A') + 10);
      else
        Bad := True;
      end;
    end;
  end;

var
  i: Int32;
begin
  Bad := False;
  Result := (Length(S) = 38) and (S[0] = '{') and (S[37] = '}') and
            (S[9] = '-') and (S[14] = '-') and (S[19] = '-') and (S[24] = '-');
  if not Result then Exit;
  GUID.D1 := Hex(2, 8);
  GUID.D2 := UInt16(Hex(11, 4));
  GUID.D3 := UInt16(Hex(16, 4));
  for i := 0 to 1 do GUID.D4[i] := UInt8(Hex(21 + 2*i, 2));
  for i := 2 to 7 do GUID.D4[i] := UInt8(Hex(22 + 2*i, 2));
  Result := not Bad;
end;

function StringToGUID(const S: string): TGUID;
begin
  if not TryStringToGUID(S, Result) then
    raise Exception.Create('"' + S + '" is not a valid GUID value');
end;

function GUIDToString(const GUID: TGUID): string;

  function Hex(V: UInt32; Digits: Int32): string;
  var i: Int32;
  begin
    Result := '';
    for i := Digits - 1 downto 0 do
      Result := Result + '0123456789ABCDEF'[(V shr (4*i)) and 15];
  end;

var
  i: Int32;
begin
  Result := '{' + Hex(GUID.D1, 8) + '-' + Hex(GUID.D2, 4) + '-' + Hex(GUID.D3, 4) + '-';
  for i := 0 to 7 do
  begin
    if i = 2 then Result := Result + '-';
    Result := Result + Hex(GUID.D4[i], 2);
  end;
  Result := Result + '}';
end;

function IsEqualGUID(const a, b: TGUID): Boolean;
var i: Int32;
begin
  Result := (a.D1 = b.D1) and (a.D2 = b.D2) and (a.D3 = b.D3);
  for i := 0 to 7 do
    if a.D4[i] <> b.D4[i] then Result := False;
end;

operator = (const a, b: TGUID): Boolean;
begin
  Result := IsEqualGUID(a, b);
end;

// the name of an interface, where a GUID is asked for: its own
operator := (Intf: TInterfaceRef): TGUID;
begin
  if not TryStringToGUID(__class_ref_guid(Pointer(Intf)), Result) then
    raise Exception.Create('Interface ' + Intf.ClassName + ' has no GUID');
end;

function TObject.GetInterface(constref IID: TGUID; out Obj): Boolean;
begin
  TObject(Obj) := nil;
  Result := __class_has_guid(Pointer(Self), GUIDToString(IID));
  if Result then TObject(Obj) := Self;
end;

function Supports(const Instance: TObject; const IID: TGUID; out Intf): Boolean;
begin
  TObject(Intf) := nil;
  Result := (Instance <> nil) and Instance.GetInterface(IID, Intf);
end;

function Supports(const Instance: TObject; const IID: TGUID): Boolean;
begin
  Result := (Instance <> nil) and __class_has_guid(Pointer(Instance), GUIDToString(IID));
end;

function TInterfacedObject.QueryInterface(constref IID: TGUID; out Obj): Int32; stdcall;
begin
  if GetInterface(IID, Obj) then Result := S_OK
  else Result := E_NOINTERFACE;
end;

function TInterfacedObject._AddRef: Int32; stdcall;
begin
  Result := -1;
end;

function TInterfacedObject._Release: Int32; stdcall;
begin
  Result := -1;
end;

end.
