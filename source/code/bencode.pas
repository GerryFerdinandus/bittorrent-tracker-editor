// SPDX-License-Identifier: CC0-1.0
{
public domain code?
Source code from:
http://www.torry.net/quicksearchd.php?String=bencode&Title=Yes

With some minor modification made by Gerry Ferdinandus
}

{
Decode and encode the Bencode format used in torrent files
}

{
  Bug fix 2014-10-09
  'i' integer now accept negative number
      if not ((X in ['0'..'9' , '-']) or (X = 'e')) then
        raise Exception.Create('');

}

unit BEncode;
{$mode objfpc}{$H+}
interface


uses
  Classes, Contnrs, SysUtils;

type
  TBEncodedFormat = (befEmpty, befString, befInteger, befList, befDictionary);

  TBEncoded = class;

  TBEncodedData = class
  public
    Header: UTF8String;
    Data: TBEncoded;
    destructor Destroy; override;
  public
    constructor Create(Data_: TBEncoded);
  end;

  { TBEncodedDataList }

  TBEncodedDataList = class(TObjectList)
  protected
    function GetItems(Index: Integer): TBEncodedData;
    procedure SetItems(Index: Integer; AClass: TBEncodedData);
  public
    //The key is compared as raw bytes: case sensitive, like the bencode format.
    function FindElement(const Header: UTF8String): TBEncoded;
    function Add(AClass: TBEncodedData): Integer;
    function Extract(Item: TBEncodedData): TBEncodedData;
    function Remove(AClass: TBEncodedData): Integer;
    function IndexOf(AClass: TBEncodedData): Integer;

    function RemoveElement(const Header: UTF8String): integer;//2011-1030

    function First: TBEncodedData;
    function Last: TBEncodedData;
    procedure Insert(Index: Integer; AClass: TBEncodedData);
    property Items[Index: Integer]: TBEncodedData read GetItems write SetItems;
      default;
  end;

  TBEncoded = class(TObject)
  private
    FFormat: TBEncodedFormat;
    procedure SetFormat(Format: TBEncodedFormat);
  public
    StringData: UTF8String;
    IntegerData: int64;
    ListData: TBEncodedDataList;
    property Format: TBEncodedFormat read FFormat write SetFormat;
    class procedure Encode(Encoded: TBEncoded; var Output: UTF8String);
    destructor Destroy; override;
    constructor Create(Stream: TStream);
    constructor Create;
    //Used by Create(Stream) for the nested values. Depth is the nesting level.
    constructor CreateNested(Stream: TStream; Depth: integer);
  end;

implementation

const
  //Every level is a recursive call. A real torrent is only a few levels deep.
  MAX_NESTING_DEPTH = 256;

destructor TBEncodedData.Destroy;
begin
  Data.Free;
  inherited Destroy;
end;

constructor TBEncodedData.Create(Data_: TBEncoded);
begin
  inherited Create;
  Self.Data := Data_;
end;

destructor TBEncoded.Destroy;
begin
  ListData.Free;
  inherited Destroy;
end;

constructor TBEncoded.Create(Stream: TStream);
begin
  CreateNested(Stream, 0);
end;

constructor TBEncoded.CreateNested(Stream: TStream; Depth: integer);

  //BEP 3: no leading zeros, no '-0', '-' only as the first character.
  function IsValidInteger(const Digits: string): boolean;
  var
    Start, i: integer;
  begin
    Start := 1;
    if (Digits <> '') and (Digits[1] = '-') then
      Start := 2;

    Result := Start <= Length(Digits);
    if not Result then
      Exit;

    for i := Start to Length(Digits) do
      if not (Digits[i] in ['0'..'9']) then
        Exit(False);

    if Digits[Start] = '0' then
      Result := (Start = 1) and (Length(Digits) = 1);
  end;

  function GetString(Buffer: string): string;
  var
    X: char;
    StringLength: int64;
  begin
    Result := '';
    // loop until we come across it
    X := ' ';
    repeat
      if Stream.Read(X, 1) <> 1 then
        raise Exception.Create('Unexpected end of stream while reading string length');
      if not ((X in ['0'..'9']) or (x = ':')) then
        raise Exception.Create('Invalid character in bencode string length');
      if X = ':' then
      begin
        if Buffer = '' then
          raise Exception.Create('Missing bencode string length');
        //10 digits always fit in an int64.
        if Length(Buffer) > 10 then
          raise Exception.Create('Bencode string length is too large');
        StringLength := StrToInt64(Buffer);
        if StringLength > High(longint) then
          raise Exception.Create('Bencode string length is too large');
        //Check before SetLength: a wrong length must not allocate a huge string.
        if StringLength > Stream.Size - Stream.Position then
          raise Exception.Create('Unexpected end of stream while reading string data');
        SetLength(Result, StringLength);
        if Length(Result) > 0 then
        begin
          if Stream.Read(Result[1], Length(Result)) <> Length(Result) then
            raise Exception.Create('Unexpected end of stream while reading string data');
        end;
        Break;
      end
      else
        Buffer := Buffer + X;
    until False;
  end;

var
  X: char;
  Buffer: string;
  Data: TBEncodedData;
  Encoded: TBEncoded;
begin
  inherited Create;

  if Depth > MAX_NESTING_DEPTH then
    raise Exception.Create('Bencode is nested too deep');

  X := ' ';

  // get first character to determine the format of the following data
  if Stream.Read(X, 1) <> 1 then
    raise Exception.Create('Unexpected end of stream while reading bencode value');

  // is it an integer?
  if X = 'i' then
  begin
    // yes it is, let's read until we come across e
    Buffer := '';
    repeat
      //must be able to read the stream
      if Stream.Read(X, 1) <> 1 then
        raise Exception.Create('Unexpected end of stream while reading integer');

      //Must be a integer value or 'e'
      if not ((X in ['0'..'9', '-']) or (X = 'e')) then
        raise Exception.Create('Invalid character in bencode integer');

      //if found the 'end' then decode it.
      if X = 'e' then
      begin
        if Buffer = '' then
          raise Exception.Create('Missing bencode integer value')
        else
        begin
          if not IsValidInteger(Buffer) then
            raise Exception.Create('Invalid bencode integer value');
          Format := befInteger;
          IntegerData := StrToInt64(Buffer);
          Break;
        end;
      end
      else
        Buffer := Buffer + X;
    until False;
  end
  // is it a list?
  else if X = 'l' then
  begin
    // its a list
    Format := befList;

    // loop until we come across e
    repeat
      // have a peek around and see if theres an e
      if Stream.Read(X, 1) <> 1 then
        raise Exception.Create('Unexpected end of stream while reading bencode list');
      // is it an e?
      if X = 'e' then
        Break;
      // otherwise move the cursor back
      Stream.Seek(-1, soFromCurrent);
      // create the element
      Encoded := TBEncoded.CreateNested(Stream, Depth + 1);
      // add it to the list
      ListData.Add(TBEncodedData.Create(Encoded));
    until False;
  end
  // is it a dictionary?
  else if X = 'd' then
  begin
    // its a dictionary :>
    Format := befDictionary;

    // loop until we come across e
    repeat
      // have a peek around and see if theres an e
      if Stream.Read(X, 1) <> 1 then
        raise Exception.Create(
          'Unexpected end of stream while reading bencode dictionary');
      // is it an e?
      if X = 'e' then
        Break;
      // if it isnt an e it has to be numerical!
      if not (X in ['0'..'9']) then
        raise Exception.Create('Bencode dictionary key must start with a string length');
      // now read the string data
      Buffer := GetString(string(X));
      // create the element
      Encoded := TBEncoded.CreateNested(Stream, Depth + 1);
      // create the data element
      Data := TBEncodedData.Create(Encoded);
      Data.Header := Buffer;
      // add it to the list
      ListData.Add(Data);
    until False;
  end
  // is it a string?
  else if X in ['0'..'9'] then
  begin
    StringData := GetString(string(X));
    Format := befString;
  end
  else
    raise Exception.Create('Unknown bencode value prefix');
end;

constructor TBEncoded.Create;
begin
  inherited Create;
end;

class procedure TBEncoded.Encode(Encoded: TBEncoded; var Output: UTF8String);

  //Recurse into a growing stream buffer instead of "Output := Output + ..."
  //which reallocates and copies the whole accumulated string on every node (O(n^2)).
  procedure EncodeToStream(Encoded: TBEncoded; Stream: TStringStream);
  var
    i: integer;
  begin
    with Encoded do
    begin
      // what type of member is it?
      case Format of
        befString: Stream.WriteString(IntToStr(Length(StringData)) + ':' +
            StringData);
        befInteger: Stream.WriteString('i' + IntToStr(IntegerData) + 'e');
        befList:
        begin
          Stream.WriteString('l');
          for i := 0 to ListData.Count - 1 do
            EncodeToStream(TBEncoded(ListData[i].Data), Stream);
          Stream.WriteString('e');
        end;
        befDictionary:
        begin
          Stream.WriteString('d');
          for i := 0 to ListData.Count - 1 do
          begin
            Stream.WriteString(IntToStr(Length(ListData[i].Header)) + ':' +
              ListData[i].Header);
            EncodeToStream(TBEncoded(ListData[i].Data), Stream);
          end;
          Stream.WriteString('e');
        end;
      end;
    end;
  end;

var
  Stream: TStringStream;
begin
  Stream := TStringStream.Create('');
  try
    EncodeToStream(Encoded, Stream);
    Output := Output + Stream.DataString;
  finally
    Stream.Free;
  end;
end;

procedure TBEncoded.SetFormat(Format: TBEncodedFormat);
begin
  if Format in [befList, befDictionary] then
  begin
    ListData.Free;
    ListData := TBEncodedDataList.Create;
  end;
  FFormat := Format;
end;

function TBEncodedDataList.FindElement(const Header: UTF8String): TBEncoded;
var
  i: integer;
begin
  //Bencode keys are raw bytes: 'Name' and 'name' are two different keys.
  for i := 0 to Count - 1 do
    if Items[i].Header = Header then
    begin
      Result := Items[i].Data;
      Exit;
    end;

  Result := nil;
end;

function TBEncodedDataList.Add(AClass: TBEncodedData): Integer;
begin
  Result := inherited Add(AClass);
end;

function TBEncodedDataList.Extract(Item: TBEncodedData): TBEncodedData;
begin
  Result := TBEncodedData(inherited Extract(Item));
end;

function TBEncodedDataList.First: TBEncodedData;
begin
  Result := TBEncodedData(inherited First);
end;

function TBEncodedDataList.GetItems(Index: Integer): TBEncodedData;
begin
  Result := TBEncodedData(inherited Items[Index]);
end;

function TBEncodedDataList.IndexOf(AClass: TBEncodedData): Integer;
begin
  Result := inherited IndexOf(AClass);
end;

function TBEncodedDataList.RemoveElement(const Header: UTF8String): Integer;
var
  i: integer;
begin
  for i := 0 to Count - 1 do
    if Items[i].Header = Header then
    begin
      Result := i;
      Remove(Items[i]);//memory will be released.
      Exit;
    end;
  Result := -1;
end;

procedure TBEncodedDataList.Insert(Index: Integer; AClass: TBEncodedData);
begin
  inherited Insert(Index, AClass);
end;

function TBEncodedDataList.Last: TBEncodedData;
begin
  Result := TBEncodedData(inherited Last);
end;

function TBEncodedDataList.Remove(AClass: TBEncodedData): Integer;
begin
  Result := inherited Remove(AClass);
end;

procedure TBEncodedDataList.SetItems(Index: Integer; AClass: TBEncodedData);
begin
  inherited Items[Index] := AClass;
end;

end.
