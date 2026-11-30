{---------------------------------------------------------------------------------------------
 Copyright (c) Microsoft Corporation. All rights reserved.
 --------------------------------------------------------------------------------------------}

unit Copilot.JsonCompat;

{ JSON support shared by Delphi and Free Pascal.

  Delphi builds use System.JSON. Free Pascal has no System.JSON, so this unit
  provides, for FPC only, a small JSON DOM with the same class names and the
  subset of the System.JSON API the SDK uses: TJSONValue, TJSONString,
  TJSONNumber (a TJSONString, as in Delphi), TJSONBool (with TJSONTrue and
  TJSONFalse), TJSONNull, TJSONPair, TJSONObject (AddPair, GetValue, Count,
  Pairs, RemovePair, for..in over pairs, ParseJSONValue) and TJSONArray (Add,
  AddElement, Count, Items, for..in over values), plus Value, ToJSON and
  Clone. Objects own their pairs, pairs and arrays own their values.

  The Json* helper functions below work with both compilers; the SDK reads
  JSON only through them, so the same source compiles everywhere. }

{$IFDEF FPC}
  {$MODE DELPHIUNICODE}
  {$H+}
{$ENDIF}

interface

uses
{$IFDEF FPC}
  SysUtils, Generics.Collections;
{$ELSE}
  System.SysUtils, System.JSON;
{$ENDIF}

{$IFDEF FPC}
type
  TJSONValue = class;
  TJSONString = class;

  TJSONAncestor = class
  public
    function ToJSON: string; virtual; abstract;
  end;

  TJSONValue = class(TJSONAncestor)
  protected
    function GetValueText: string; virtual;
  public
    function Clone: TJSONValue; virtual; abstract;
    // Text of the value: the string, the number text, 'true'/'false',
    // 'null'; '' for objects and arrays (as in Delphi).
    property Value: string read GetValueText;
  end;

  TJSONString = class(TJSONValue)
  protected
    FValue: string;
    function GetValueText: string; override;
  public
    constructor Create(const AValue: string); overload;
    function Clone: TJSONValue; override;
    function ToJSON: string; override;
  end;

  // As in Delphi, a JSON number is a TJSONString whose Value is its text.
  TJSONNumber = class(TJSONString)
  public
    constructor Create(const ANumber: Integer); overload;
    constructor Create(const ANumber: Int64); overload;
    constructor Create(const ANumber: Double); overload;
    constructor CreateText(const AText: string);
    function Clone: TJSONValue; override;
    function ToJSON: string; override;
    function AsInt: Integer;
    function AsInt64: Int64;
    function AsDouble: Double;
  end;

  TJSONBool = class(TJSONValue)
  protected
    FValue: Boolean;
    function GetValueText: string; override;
  public
    constructor Create(AValue: Boolean); overload;
    function Clone: TJSONValue; override;
    function ToJSON: string; override;
    function AsBoolean: Boolean;
  end;

  TJSONTrue = class(TJSONBool)
  public
    constructor Create; overload;
  end;

  TJSONFalse = class(TJSONBool)
  public
    constructor Create; overload;
  end;

  TJSONNull = class(TJSONValue)
  protected
    function GetValueText: string; override;
  public
    function Clone: TJSONValue; override;
    function ToJSON: string; override;
  end;

  TJSONPair = class(TJSONAncestor)
  private
    FJsonString: TJSONString;
    FJsonValue: TJSONValue;
  public
    constructor Create(const AName: string; AValue: TJSONValue);
    destructor Destroy; override;
    function ToJSON: string; override;
    property JsonString: TJSONString read FJsonString;
    property JsonValue: TJSONValue read FJsonValue;
  end;

  TJSONObject = class(TJSONValue)
  public type
    TEnumerator = class
    private
      FObject: TJSONObject;
      FIndex: Integer;
      function GetCurrent: TJSONPair;
    public
      constructor Create(AObject: TJSONObject);
      function MoveNext: Boolean;
      property Current: TJSONPair read GetCurrent;
    end;
  private
    FPairs: TObjectList<TJSONPair>;
    function GetCount: Integer;
    function GetPair(Index: Integer): TJSONPair;
  public
    constructor Create;
    destructor Destroy; override;
    function Clone: TJSONValue; override;
    function ToJSON: string; override;
    // Adds a member; the object takes ownership of AValue.
    function AddPair(const AName: string; AValue: TJSONValue): TJSONObject; overload;
    function AddPair(const AName: string; const AValue: string): TJSONObject; overload;
    function AddPair(APair: TJSONPair): TJSONObject; overload;
    // The member value, or nil when absent.
    function GetValue(const AName: string): TJSONValue;
    // Removes a member and returns it (the caller frees it), or nil.
    function RemovePair(const AName: string): TJSONPair;
    function GetEnumerator: TEnumerator;
    // Parses JSON text; returns nil when the text is not valid JSON.
    class function ParseJSONValue(const AData: string): TJSONValue;
    property Count: Integer read GetCount;
    property Pairs[Index: Integer]: TJSONPair read GetPair;
  end;

  TJSONArray = class(TJSONValue)
  public type
    TEnumerator = class
    private
      FArray: TJSONArray;
      FIndex: Integer;
      function GetCurrent: TJSONValue;
    public
      constructor Create(AArray: TJSONArray);
      function MoveNext: Boolean;
      property Current: TJSONValue read GetCurrent;
    end;
  private
    FItems: TObjectList<TJSONValue>;
    function GetCount: Integer;
    function GetItem(Index: Integer): TJSONValue;
  public
    constructor Create;
    destructor Destroy; override;
    function Clone: TJSONValue; override;
    function ToJSON: string; override;
    function Add(const AElement: string): TJSONArray; overload;
    // Appends a value; the array takes ownership of it.
    function AddElement(AElement: TJSONValue): TJSONArray;
    function GetEnumerator: TEnumerator;
    property Count: Integer read GetCount;
    property Items[Index: Integer]: TJSONValue read GetItem;
  end;
{$ENDIF}

// --- Helpers for both compilers ---

// Parse JSON text; nil when it is not valid JSON.
function JsonParse(const Text: string): TJSONValue;
// The member Key of a JSON object, or nil (also when Obj is not an object).
function JsonMember(Obj: TJSONValue; const Key: string): TJSONValue;
// Member Key as an object / array, or nil.
function JsonObj(Obj: TJSONValue; const Key: string): TJSONObject;
function JsonArr(Obj: TJSONValue; const Key: string): TJSONArray;
// Member Key as a string (a number gives its text), or Default.
function JsonStr(Obj: TJSONValue; const Key: string;
  const Default: string = ''): string;
// Member Key as a Boolean, or Default when absent or not a Boolean.
function JsonBool(Obj: TJSONValue; const Key: string;
  Default: Boolean = False): Boolean;
// True when member Key is present and is the literal true / false.
function JsonIsTrue(Obj: TJSONValue; const Key: string): Boolean;
function JsonIsFalse(Obj: TJSONValue; const Key: string): Boolean;
// Member Key as an integer, or Default when absent or not a number.
function JsonInt(Obj: TJSONValue; const Key: string;
  Default: Integer = 0): Integer;
function JsonInt64(Obj: TJSONValue; const Key: string;
  Default: Int64 = 0): Int64;
// JSON text of Value ('' for nil).
function JsonText(Value: TJSONValue): string;
// JSON text of member Key ('' when absent).
function JsonMemberText(Obj: TJSONValue; const Key: string): string;
// A deep copy of Value (nil for nil).
function JsonClone(Value: TJSONValue): TJSONValue;
// The string items of a JSON array (empty when Value is not an array).
function JsonStrings(Value: TJSONValue): TArray<string>;
// JSON string literal (with quotes) for S.
function JsonQuote(const S: string): string;

implementation

type
  // Growable text buffer (TStringBuilder differs between the compilers).
  TTextBuffer = record
    Data: string;
    Len: Integer;
    procedure Append(const S: string); overload;
    procedure Append(C: Char); overload;
    function Text: string;
  end;

procedure TTextBuffer.Append(const S: string);
var
  N: Integer;
begin
  N := Length(S);
  if N = 0 then
    Exit;
  if Len + N > Length(Data) then
    SetLength(Data, (Len + N) * 2 + 16);
  Move(S[1], Data[Len + 1], N * SizeOf(Char));
  Inc(Len, N);
end;

procedure TTextBuffer.Append(C: Char);
begin
  if Len + 1 > Length(Data) then
    SetLength(Data, (Len + 1) * 2 + 16);
  Inc(Len);
  Data[Len] := C;
end;

function TTextBuffer.Text: string;
begin
  Result := Copy(Data, 1, Len);
end;

{$IFDEF FPC}

var
  JsonFormat: TFormatSettings;

{ TJSONValue }

function TJSONValue.GetValueText: string;
begin
  Result := '';
end;


{ TJSONString }

constructor TJSONString.Create(const AValue: string);
begin
  inherited Create;
  FValue := AValue;
end;

function TJSONString.GetValueText: string;
begin
  Result := FValue;
end;

function TJSONString.Clone: TJSONValue;
begin
  Result := TJSONString.Create(FValue);
end;

function TJSONString.ToJSON: string;
begin
  Result := JsonQuote(FValue);
end;

{ TJSONNumber }

constructor TJSONNumber.Create(const ANumber: Integer);
begin
  inherited Create(IntToStr(ANumber));
end;

constructor TJSONNumber.Create(const ANumber: Int64);
begin
  inherited Create(IntToStr(ANumber));
end;

constructor TJSONNumber.Create(const ANumber: Double);
begin
  inherited Create(FloatToStr(ANumber, JsonFormat));
end;

constructor TJSONNumber.CreateText(const AText: string);
begin
  inherited Create(AText);
end;

function TJSONNumber.Clone: TJSONValue;
begin
  Result := TJSONNumber.CreateText(FValue);
end;

function TJSONNumber.ToJSON: string;
begin
  Result := FValue;
end;

function TJSONNumber.AsInt64: Int64;
var
  D: Double;
begin
  if not TryStrToInt64(FValue, Result) then
  begin
    D := StrToFloatDef(FValue, 0, JsonFormat);
    Result := Trunc(D);
  end;
end;

function TJSONNumber.AsInt: Integer;
begin
  Result := Integer(AsInt64);
end;

function TJSONNumber.AsDouble: Double;
begin
  Result := StrToFloatDef(FValue, 0, JsonFormat);
end;

{ TJSONBool }

constructor TJSONBool.Create(AValue: Boolean);
begin
  inherited Create;
  FValue := AValue;
end;

function TJSONBool.GetValueText: string;
begin
  if FValue then
    Result := 'true'
  else
    Result := 'false';
end;

function TJSONBool.Clone: TJSONValue;
begin
  if FValue then
    Result := TJSONTrue.Create
  else
    Result := TJSONFalse.Create;
end;

function TJSONBool.ToJSON: string;
begin
  Result := GetValueText;
end;

function TJSONBool.AsBoolean: Boolean;
begin
  Result := FValue;
end;

constructor TJSONTrue.Create;
begin
  inherited Create(True);
end;

constructor TJSONFalse.Create;
begin
  inherited Create(False);
end;

{ TJSONNull }

function TJSONNull.GetValueText: string;
begin
  Result := 'null';
end;

function TJSONNull.Clone: TJSONValue;
begin
  Result := TJSONNull.Create;
end;

function TJSONNull.ToJSON: string;
begin
  Result := 'null';
end;

{ TJSONPair }

constructor TJSONPair.Create(const AName: string; AValue: TJSONValue);
begin
  inherited Create;
  FJsonString := TJSONString.Create(AName);
  if Assigned(AValue) then
    FJsonValue := AValue
  else
    FJsonValue := TJSONNull.Create;
end;

destructor TJSONPair.Destroy;
begin
  FJsonString.Free;
  FJsonValue.Free;
  inherited;
end;

function TJSONPair.ToJSON: string;
begin
  Result := FJsonString.ToJSON + ':' + FJsonValue.ToJSON;
end;

{ TJSONObject.TEnumerator }

constructor TJSONObject.TEnumerator.Create(AObject: TJSONObject);
begin
  inherited Create;
  FObject := AObject;
  FIndex := -1;
end;

function TJSONObject.TEnumerator.GetCurrent: TJSONPair;
begin
  Result := FObject.FPairs[FIndex];
end;

function TJSONObject.TEnumerator.MoveNext: Boolean;
begin
  Inc(FIndex);
  Result := FIndex < FObject.FPairs.Count;
end;

{ TJSONObject }

constructor TJSONObject.Create;
begin
  inherited Create;
  FPairs := TObjectList<TJSONPair>.Create(True);
end;

destructor TJSONObject.Destroy;
begin
  FPairs.Free;
  inherited;
end;

function TJSONObject.GetCount: Integer;
begin
  Result := FPairs.Count;
end;

function TJSONObject.GetPair(Index: Integer): TJSONPair;
begin
  Result := FPairs[Index];
end;

function TJSONObject.Clone: TJSONValue;
var
  Copy: TJSONObject;
  Pair: TJSONPair;
begin
  Copy := TJSONObject.Create;
  for Pair in FPairs do
    Copy.AddPair(Pair.JsonString.Value, Pair.JsonValue.Clone);
  Result := Copy;
end;

function TJSONObject.ToJSON: string;
var
  Buffer: TTextBuffer;
  I: Integer;
begin
  Buffer := Default(TTextBuffer);
  Buffer.Append('{');
  for I := 0 to FPairs.Count - 1 do
  begin
    if I > 0 then
      Buffer.Append(',');
    Buffer.Append(FPairs[I].ToJSON);
  end;
  Buffer.Append('}');
  Result := Buffer.Text;
end;

function TJSONObject.AddPair(const AName: string; AValue: TJSONValue): TJSONObject;
begin
  FPairs.Add(TJSONPair.Create(AName, AValue));
  Result := Self;
end;

function TJSONObject.AddPair(const AName: string; const AValue: string): TJSONObject;
begin
  Result := AddPair(AName, TJSONString.Create(AValue));
end;

function TJSONObject.AddPair(APair: TJSONPair): TJSONObject;
begin
  if Assigned(APair) then
    FPairs.Add(APair);
  Result := Self;
end;

function TJSONObject.GetValue(const AName: string): TJSONValue;
var
  Pair: TJSONPair;
begin
  for Pair in FPairs do
    if Pair.JsonString.Value = AName then
      Exit(Pair.JsonValue);
  Result := nil;
end;

function TJSONObject.RemovePair(const AName: string): TJSONPair;
var
  I: Integer;
begin
  for I := 0 to FPairs.Count - 1 do
    if FPairs[I].JsonString.Value = AName then
      Exit(FPairs.Extract(FPairs[I]));
  Result := nil;
end;

function TJSONObject.GetEnumerator: TEnumerator;
begin
  Result := TEnumerator.Create(Self);
end;

{ TJSONArray.TEnumerator }

constructor TJSONArray.TEnumerator.Create(AArray: TJSONArray);
begin
  inherited Create;
  FArray := AArray;
  FIndex := -1;
end;

function TJSONArray.TEnumerator.GetCurrent: TJSONValue;
begin
  Result := FArray.FItems[FIndex];
end;

function TJSONArray.TEnumerator.MoveNext: Boolean;
begin
  Inc(FIndex);
  Result := FIndex < FArray.FItems.Count;
end;

{ TJSONArray }

constructor TJSONArray.Create;
begin
  inherited Create;
  FItems := TObjectList<TJSONValue>.Create(True);
end;

destructor TJSONArray.Destroy;
begin
  FItems.Free;
  inherited;
end;

function TJSONArray.GetCount: Integer;
begin
  Result := FItems.Count;
end;

function TJSONArray.GetItem(Index: Integer): TJSONValue;
begin
  Result := FItems[Index];
end;

function TJSONArray.Clone: TJSONValue;
var
  Copy: TJSONArray;
  Item: TJSONValue;
begin
  Copy := TJSONArray.Create;
  for Item in FItems do
    Copy.AddElement(Item.Clone);
  Result := Copy;
end;

function TJSONArray.ToJSON: string;
var
  Buffer: TTextBuffer;
  I: Integer;
begin
  Buffer := Default(TTextBuffer);
  Buffer.Append('[');
  for I := 0 to FItems.Count - 1 do
  begin
    if I > 0 then
      Buffer.Append(',');
    Buffer.Append(FItems[I].ToJSON);
  end;
  Buffer.Append(']');
  Result := Buffer.Text;
end;

function TJSONArray.Add(const AElement: string): TJSONArray;
begin
  Result := AddElement(TJSONString.Create(AElement));
end;

function TJSONArray.AddElement(AElement: TJSONValue): TJSONArray;
begin
  if Assigned(AElement) then
    FItems.Add(AElement)
  else
    FItems.Add(TJSONNull.Create);
  Result := Self;
end;

function TJSONArray.GetEnumerator: TEnumerator;
begin
  Result := TEnumerator.Create(Self);
end;

{ Parser }

type
  EJsonParse = class(Exception);

  TJsonParser = record
    Text: string;
    Pos: Integer;
    procedure SkipBlanks;
    function Peek: Char;
    procedure Expect(C: Char);
    function ParseValue: TJSONValue;
    function ParseString: string;
    function ParseNumber: TJSONValue;
    function ParseObject: TJSONObject;
    function ParseArray: TJSONArray;
    procedure ExpectWord(const W: string);
  end;

procedure TJsonParser.SkipBlanks;
begin
  while (Pos <= Length(Text)) and
    ((Text[Pos] = ' ') or (Text[Pos] = #9) or (Text[Pos] = #10) or
     (Text[Pos] = #13)) do
    Inc(Pos);
end;

function TJsonParser.Peek: Char;
begin
  SkipBlanks;
  if Pos > Length(Text) then
    raise EJsonParse.Create('Unexpected end of JSON');
  Result := Text[Pos];
end;

procedure TJsonParser.Expect(C: Char);
begin
  if Peek <> C then
    raise EJsonParse.CreateFmt('Expected "%s" at %d', [C, Pos]);
  Inc(Pos);
end;

procedure TJsonParser.ExpectWord(const W: string);
begin
  if Copy(Text, Pos, Length(W)) <> W then
    raise EJsonParse.CreateFmt('Invalid literal at %d', [Pos]);
  Inc(Pos, Length(W));
end;

function TJsonParser.ParseString: string;
var
  Builder: TTextBuffer;
  C: Char;
  Code, I: Integer;
begin
  Expect('"');
  Builder := Default(TTextBuffer);
  begin
    while True do
    begin
      if Pos > Length(Text) then
        raise EJsonParse.Create('Unterminated string');
      C := Text[Pos];
      Inc(Pos);
      if C = '"' then
        Break;
      if C <> '\' then
      begin
        Builder.Append(C);
        Continue;
      end;
      if Pos > Length(Text) then
        raise EJsonParse.Create('Unterminated escape');
      C := Text[Pos];
      Inc(Pos);
      case C of
        '"', '\', '/': Builder.Append(C);
        'b': Builder.Append(#8);
        'f': Builder.Append(#12);
        'n': Builder.Append(#10);
        'r': Builder.Append(#13);
        't': Builder.Append(#9);
        'u':
          begin
            if Pos + 3 > Length(Text) then
              raise EJsonParse.Create('Invalid \u escape');
            Code := 0;
            for I := 0 to 3 do
            begin
              C := Text[Pos + I];
              case C of
                '0'..'9': Code := Code * 16 + Ord(C) - Ord('0');
                'a'..'f': Code := Code * 16 + Ord(C) - Ord('a') + 10;
                'A'..'F': Code := Code * 16 + Ord(C) - Ord('A') + 10;
              else
                raise EJsonParse.Create('Invalid \u escape');
              end;
            end;
            Inc(Pos, 4);
            // UTF-16 code unit (surrogate pairs arrive as two escapes).
            Builder.Append(WideChar(Code));
          end;
      else
        raise EJsonParse.Create('Invalid escape');
      end;
    end;
    Result := Builder.Text;
  end;
end;

function TJsonParser.ParseNumber: TJSONValue;
var
  Start: Integer;
  D: Double;
begin
  SkipBlanks;
  Start := Pos;
  if (Pos <= Length(Text)) and (Text[Pos] = '-') then
    Inc(Pos);
  while (Pos <= Length(Text)) and
    CharInSet(Text[Pos], ['0'..'9', '.', 'e', 'E', '+', '-']) do
    Inc(Pos);
  if (Pos = Start) or not TryStrToFloat(Copy(Text, Start, Pos - Start), D,
    JsonFormat) then
    raise EJsonParse.CreateFmt('Invalid number at %d', [Start]);
  Result := TJSONNumber.CreateText(Copy(Text, Start, Pos - Start));
end;

function TJsonParser.ParseObject: TJSONObject;
var
  Name: string;
begin
  Expect('{');
  Result := TJSONObject.Create;
  try
    if Peek = '}' then
    begin
      Inc(Pos);
      Exit;
    end;
    while True do
    begin
      if Peek <> '"' then
        raise EJsonParse.CreateFmt('Expected a member name at %d', [Pos]);
      Name := ParseString;
      Expect(':');
      Result.AddPair(Name, ParseValue);
      if Peek = ',' then
        Inc(Pos)
      else
      begin
        Expect('}');
        Break;
      end;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TJsonParser.ParseArray: TJSONArray;
begin
  Expect('[');
  Result := TJSONArray.Create;
  try
    if Peek = ']' then
    begin
      Inc(Pos);
      Exit;
    end;
    while True do
    begin
      Result.AddElement(ParseValue);
      if Peek = ',' then
        Inc(Pos)
      else
      begin
        Expect(']');
        Break;
      end;
    end;
  except
    Result.Free;
    raise;
  end;
end;

function TJsonParser.ParseValue: TJSONValue;
begin
  case Peek of
    '{': Result := ParseObject;
    '[': Result := ParseArray;
    '"': Result := TJSONString.Create(ParseString);
    't':
      begin
        ExpectWord('true');
        Result := TJSONTrue.Create;
      end;
    'f':
      begin
        ExpectWord('false');
        Result := TJSONFalse.Create;
      end;
    'n':
      begin
        ExpectWord('null');
        Result := TJSONNull.Create;
      end;
  else
    Result := ParseNumber;
  end;
end;

class function TJSONObject.ParseJSONValue(const AData: string): TJSONValue;
var
  Parser: TJsonParser;
begin
  Parser.Text := AData;
  Parser.Pos := 1;
  Result := nil;
  try
    Result := Parser.ParseValue;
    Parser.SkipBlanks;
    if Parser.Pos <= Length(Parser.Text) then
      FreeAndNil(Result);
  except
    on EJsonParse do
      FreeAndNil(Result);
  end;
end;

{$ENDIF}

{ Helpers }

function JsonQuote(const S: string): string;
var
  Builder: TTextBuffer;
  C: Char;
begin
  Builder := Default(TTextBuffer);
  begin
    Builder.Append('"');
    for C in S do
      case C of
        '"': Builder.Append('\"');
        '\': Builder.Append('\\');
        #8: Builder.Append('\b');
        #9: Builder.Append('\t');
        #10: Builder.Append('\n');
        #12: Builder.Append('\f');
        #13: Builder.Append('\r');
      else
        if Ord(C) < 32 then
          Builder.Append('\u00' + IntToHex(Ord(C), 2))
        else
          Builder.Append(C);
      end;
    Builder.Append('"');
    Result := Builder.Text;
  end;
end;

function JsonParse(const Text: string): TJSONValue;
begin
  Result := TJSONObject.ParseJSONValue(Text);
end;

function JsonMember(Obj: TJSONValue; const Key: string): TJSONValue;
begin
  if Obj is TJSONObject then
    Result := TJSONObject(Obj).GetValue(Key)
  else
    Result := nil;
end;

function JsonObj(Obj: TJSONValue; const Key: string): TJSONObject;
var
  V: TJSONValue;
begin
  V := JsonMember(Obj, Key);
  if V is TJSONObject then
    Result := TJSONObject(V)
  else
    Result := nil;
end;

function JsonArr(Obj: TJSONValue; const Key: string): TJSONArray;
var
  V: TJSONValue;
begin
  V := JsonMember(Obj, Key);
  if V is TJSONArray then
    Result := TJSONArray(V)
  else
    Result := nil;
end;

function JsonStr(Obj: TJSONValue; const Key: string;
  const Default: string): string;
var
  V: TJSONValue;
begin
  V := JsonMember(Obj, Key);
  if V is TJSONString then
    Result := TJSONString(V).Value
  else if V is TJSONBool then
    Result := V.Value
  else
    Result := Default;
end;

function JsonBool(Obj: TJSONValue; const Key: string;
  Default: Boolean): Boolean;
var
  V: TJSONValue;
begin
  V := JsonMember(Obj, Key);
  if V is TJSONBool then
    Result := TJSONBool(V).AsBoolean
  else
    Result := Default;
end;

function JsonIsTrue(Obj: TJSONValue; const Key: string): Boolean;
var
  V: TJSONValue;
begin
  V := JsonMember(Obj, Key);
  Result := (V is TJSONBool) and TJSONBool(V).AsBoolean;
end;

function JsonIsFalse(Obj: TJSONValue; const Key: string): Boolean;
var
  V: TJSONValue;
begin
  V := JsonMember(Obj, Key);
  Result := (V is TJSONBool) and not TJSONBool(V).AsBoolean;
end;

function JsonInt64(Obj: TJSONValue; const Key: string; Default: Int64): Int64;
var
  V: TJSONValue;
begin
  V := JsonMember(Obj, Key);
  if V is TJSONNumber then
    Result := TJSONNumber(V).AsInt64
  else
    Result := Default;
end;

function JsonInt(Obj: TJSONValue; const Key: string; Default: Integer): Integer;
begin
  Result := Integer(JsonInt64(Obj, Key, Default));
end;

function JsonText(Value: TJSONValue): string;
begin
  if Assigned(Value) then
    Result := Value.ToJSON
  else
    Result := '';
end;

function JsonMemberText(Obj: TJSONValue; const Key: string): string;
begin
  Result := JsonText(JsonMember(Obj, Key));
end;

function JsonClone(Value: TJSONValue): TJSONValue;
begin
  if Assigned(Value) then
    Result := Value.Clone as TJSONValue
  else
    Result := nil;
end;

function JsonStrings(Value: TJSONValue): TArray<string>;
var
  Item: TJSONValue;
begin
  Result := nil;
  if Value is TJSONArray then
    for Item in TJSONArray(Value) do
    begin
      SetLength(Result, Length(Result) + 1);
      Result[High(Result)] := Item.Value;
    end;
end;

{$IFDEF FPC}
initialization
  JsonFormat := DefaultFormatSettings;
  JsonFormat.DecimalSeparator := '.';
  JsonFormat.ThousandSeparator := #0;
{$ENDIF}

end.
