// SPDX-License-Identifier: MIT
unit DecodeTorrent;

{$mode objfpc}{$H+}
{
 Get all the tracker list inside the torrent file.
 And place it in TrackerList: TStringList

 Modify public/private flag

 Modify announce List

 Design choice: 'announce-list' tiers are flattened to one tracker per tier.
 BEP 12 allows more then one tracker inside a tier, and a client picks one of
 them at random. This program treats every tracker as equal, so only the first
 tracker of each tier is read (GetAnnounceList) and every tracker is written
 back as its own tier (ChangeAnnounceList).

 You can use bencode editor and utorrent to verify the output of this program.
 https://sites.google.com/site/ultimasites/bencode-editor
  }
interface

uses
  Classes, SysUtils, contnrs, BEncode;

type

  TTorrentVersion = (
    tv_V1,            //< V1 version
    tv_V2,            //< V2 version
    tv_Hybrid,        //< V1 + V2 hybrid
    tv_unknown        //< Can not decode it
    );

  TDecodeTorrentFileNameAndLength = class
    Filename: utf8string;
    FileLength: int64;
  end;


  { TDecodeTorrent }
  TDecodeTorrent = class
  private
    FFilenameTorrent: utf8string;
    FMemoryStream: TMemoryStream;
    FBEncoded: TBEncoded;
    FObjectListFileNameAndLength: TObjectList;
    FTotalFileSize: int64;
    FTorrentVersion: TTorrentVersion;

    //Torrent file must have 'info' item.
    FBEncoded_Info: TBEncoded;
    FBEncoded_Comment: TBEncoded;

    FInfoHash_V1: utf8string;
    FInfoHash_V2: utf8string;
    //'info' was changed after the hashes were calculated
    FInfoHashDirty: boolean;
    FCreatedBy: utf8string;
    FCreatedDate: TDateTime;
    FComment: utf8string;
    FInfoSource: utf8string;
    FName: utf8string;
    FPieceLength: int64;
    FMetaVersion: int64;
    FPrivateTorrent: boolean;
    FPaddingPresent_V1: boolean;
    FPaddingPresent_V2: boolean;
    FInfoFilesVersion: integer;

    function DecodeTorrent: boolean; overload;
    procedure ResetDecodedState;

    function isPresentInfoPieces_V1(const EncodedInfo: utf8string): boolean;
    function isPresentInfoFileTree_V2(const EncodedInfo: utf8string): boolean;

    function GetSha256(const Source: utf8string): utf8string;
    function GetInfoHash_V1: utf8string;
    function GetInfoHash_V2: utf8string;
    procedure RefreshInfoHashes;
    function GetMetaVersion: int64;
    function GetAnnounceList: boolean;
    function GetFileList_V1: boolean;
    function GetFileList_V2: boolean;
    function GetOneFileTorrent: boolean;
    function GetCreatedBy: utf8string;
    function GetCreatedDate: TDateTime;
    function GetComment: utf8string;
    function GetName: utf8string;
    function GetPieceLength: int64;
    function GetPrivateTorrent: boolean;
    function GetInfoSource: utf8string;
    procedure SetComment(const AValue: utf8string);
  public
    //All the trackers inside this torrent file
    TrackerList: TStringList;

    property MetaVersion: int64 read FMetaVersion;
    property TorrentVersion: TTorrentVersion read FTorrentVersion;
    property PaddingPresent_V1: boolean read FPaddingPresent_V1;
    property PaddingPresent_V2: boolean read FPaddingPresent_V2;

    property FilenameTorrent: utf8string read FFilenameTorrent;

    property TotalFileSize: int64 read FTotalFileSize;

    //Info hash
    property InfoHash_V1: utf8string read GetInfoHash_V1;
    property InfoHash_V2: utf8string read GetInfoHash_V2;

    //Created by
    property CreatedBy: utf8string read FCreatedBy;

    //Create Date
    property CreatedDate: TDateTime read FCreatedDate;

    //Comment
    property Comment: utf8string read FComment write SetComment;

    //info.name
    property Name: utf8string read FName;

    //info.piecelength
    property PieceLength: int64 read FPieceLength;

    //public/private flag
    property PrivateTorrent: boolean read FPrivateTorrent;
    function RemovePrivateTorrentFlag: boolean;
    function AddPrivateTorrentFlag: boolean;

    //info.source
    property InfoSource: utf8string read FInfoSource;
    function InfoSourceRemove: boolean;
    function InfoSourceAdd(const Value: utf8string): boolean;

    //info.files and info. file tree
    property InfoFilesVersion: integer read FInfoFilesVersion;
    function InfoFilesCount: integer;
    function InfoFilesNameIndex(index: integer): utf8string;
    function InfoFilesLengthIndex(index: integer): int64;

    //Announce list
    function RemoveAnnounce: boolean;
    function RemoveAnnounceList: boolean;
    function ChangeAnnounce(const TrackerURL: utf8string): boolean;
    function ChangeAnnounceList(StringList: TStringList): boolean;

    function TorrentVersionToString: utf8string;
    function PaddingToString: utf8string;

    //Load torrent file
    function DecodeTorrent(const Filename: utf8string): boolean; overload;
    function DecodeTorrent(Stream: TStream): boolean; overload;

    //save torrent file
    function SaveTorrent(const Filename: utf8string): boolean;

    //create/destroy class object
    constructor Create;
    destructor Destroy; override;
  end;

implementation

uses dateutils, SHA1, DCPsha256, FileUtil, LazUTF8, LazFileUtils
  {$IFDEF WINDOWS}, Windows{$ENDIF}
  {$IFDEF UNIX}, BaseUnix{$ENDIF};

//The replacement file must keep the owner, group and permissions of the original.
procedure CopyFileOwnerAndMode(const Source, Dest: utf8string);
{$IFDEF UNIX}
var
  Info: Stat;
begin
  if FpStat(Source, Info) = 0 then
  begin
    //chown can fail for a non-root user, ignore it. It must run before chmod: chown clears setuid/setgid.
    FpChown(Dest, Info.st_uid, Info.st_gid);
    FpChmod(Dest, Info.st_mode and &7777);
  end;
{$ELSE}
begin
{$ENDIF}
end;
//Atomically replace Dest with Source. RenameFileUTF8 will not overwrite an existing file on Windows.
{$IFDEF WINDOWS}
const
  MOVEFILE_WRITE_THROUGH = $8;

//Not declared in the Windows unit of FPC 3.2.2.
function ReplaceFileW(lpReplacedFileName, lpReplacementFileName, lpBackupFileName: PWideChar;
  dwReplaceFlags: DWORD; lpExclude, lpReserved: Pointer): BOOL; stdcall;
  external 'kernel32' name 'ReplaceFileW';

function ReplaceFile(const Source, Dest: utf8string): boolean;
var
  SourceW, DestW: UnicodeString;
begin
  SourceW := UTF8ToUTF16(Source);
  DestW := UTF8ToUTF16(Dest);
  //ReplaceFileW keeps the attributes, ACL, creation time and alternate streams of Dest.
  Result := FileExistsUTF8(Dest) and ReplaceFileW(PWideChar(DestW), PWideChar(SourceW), nil,
    REPLACEFILE_IGNORE_MERGE_ERRORS or REPLACEFILE_IGNORE_ACL_ERRORS, nil, nil);
  //No Dest yet, or ReplaceFileW is not supported here (e.g. some network shares). Source is then
  //still present: replace Dest without keeping its metadata.
  if not Result and FileExistsUTF8(Source) then
    Result := MoveFileExW(PWideChar(SourceW), PWideChar(DestW),
      MOVEFILE_REPLACE_EXISTING or MOVEFILE_WRITE_THROUGH);
end;
{$ELSE}
function ReplaceFile(const Source, Dest: utf8string): boolean;
begin
  Result := RenameFileUTF8(Source, Dest);
end;
{$ENDIF}

//A rename over a symlink replaces the link by a regular file. Write to the file behind the link
//instead, so the link stays and the temp file is on the same volume as the real torrent.
function ResolveSymlinks(const Filename: utf8string): utf8string;
begin
  Result := Filename;
  {$IFDEF UNIX}
  //Empty when the link can not be resolved. Then keep the name.
  Result := ReadAllLinks(Filename, False);
  if Result = '' then
    Result := Filename;
  {$ENDIF}
end;

const
  // Root-level bencode dictionary keys
  BK_ANNOUNCE = 'announce';
  BK_ANNOUNCE_LIST = 'announce-list';
  BK_INFO = 'info';
  BK_COMMENT = 'comment';
  BK_CREATED_BY = 'created by';
  BK_CREATION_DATE = 'creation date';

  // Info-level bencode dictionary keys
  BK_FILES = 'files';
  BK_FILE_TREE = 'file tree';
  BK_LENGTH = 'length';
  BK_NAME = 'name';
  BK_PRIVATE = 'private';
  BK_SOURCE = 'source';
  BK_META_VERSION = 'meta version';
  BK_PIECE_LENGTH = 'piece length';
  BK_PIECES = 'pieces';

  // File entry bencode dictionary keys
  BK_PATH = 'path';
  BK_ATTR = 'attr';

function SortFileName(Item1, Item2: Pointer): integer;
begin
  Result := UTF8CompareText(TDecodeTorrentFileNameAndLength(Item1).Filename,
    TDecodeTorrentFileNameAndLength(Item2).Filename);
end;


function Sort_(Item1, Item2: Pointer): integer;
begin
  //Bencode requires raw byte order. A case-insensitive or locale compare would change the order of the keys.
  Result := CompareStr(TBEncodedData(Item1).Header, TBEncodedData(Item2).Header);
end;

{ TDecodeTorrent }
constructor TDecodeTorrent.Create;
begin
  inherited;
  //Every torrent have file list
  FObjectListFileNameAndLength := TObjectList.Create;

  //List for all the trackers.
  TrackerList := TStringList.Create;
  TrackerList.Duplicates := dupIgnore;
  //Must keep the original order.
  TrackerList.Sorted := False;

  FMemoryStream := TMemoryStream.Create;

  //Nothing is decoded yet. TorrentVersion must be tv_unknown, not the first enum value.
  ResetDecodedState;
end;

destructor TDecodeTorrent.Destroy;
begin
  //Free all the memory we have create.
  FObjectListFileNameAndLength.Free;
  TrackerList.Free;
  FMemoryStream.Free;

  //FBEncoded may or may not be created.
  if assigned(FBEncoded) then
    FBEncoded.Free;
  inherited;
end;

procedure TDecodeTorrent.ResetDecodedState;
begin
  //A failed decode must not leave the data of the previous torrent, or pointers into its freed tree.
  FreeAndNil(FBEncoded);
  FBEncoded_Info := nil;
  FBEncoded_Comment := nil;

  TrackerList.Clear;
  FObjectListFileNameAndLength.Clear;

  FFilenameTorrent := '';
  FTotalFileSize := 0;
  FTorrentVersion := tv_unknown;
  FInfoHash_V1 := '';
  FInfoHash_V2 := '';
  FInfoHashDirty := False;
  FCreatedBy := '';
  FCreatedDate := 0;
  FComment := '';
  FInfoSource := '';
  FName := '';
  FPieceLength := 0;
  FMetaVersion := 0;
  FPrivateTorrent := False;
  FPaddingPresent_V1 := False;
  FPaddingPresent_V2 := False;
  FInfoFilesVersion := 0;
end;

function TDecodeTorrent.DecodeTorrent(const Filename: utf8string): boolean;
var
  S: TFileStream;
begin
  ResetDecodedState;
  FFilenameTorrent := Filename;
  //Load torrent file in FMemoryStream. This will be process by DecodeTorrent();
  try
    //Support FilenameTorrent with unicode.
    S := TFileStream.Create(FilenameTorrent, fmOpenRead or fmShareDenyWrite);
    try
      FMemoryStream.LoadFromStream(S);
    finally
      S.Free;
    end;
    Result := DecodeTorrent();
  except
    Result := False;
  end;
  //Nothing of a torrent that failed to decode may be used or saved.
  if not Result then
    ResetDecodedState;
end;

function TDecodeTorrent.DecodeTorrent(Stream: TStream): boolean;
begin
  ResetDecodedState;
  //copy Stream -> FMemoryStream
  try
    FMemoryStream.Clear;
    Stream.Seek(0, soBeginning);
    FMemoryStream.LoadFromStream(Stream);
    Result := DecodeTorrent();
  except;
    Result := False;
  end;
  if not Result then
    ResetDecodedState;
end;

function TDecodeTorrent.GetAnnounceList: boolean;
var
  TempBEncoded, TierBEncoded: TBEncoded;
  i, Count: integer;
  TrackerStr: utf8string;
begin
  //return false, if crash at decoding. Announce is optional in torrent file.
  TrackerList.Clear;
  Result := True;
  try
    {find 'announce-list' and copy the list content to TrackerList}
    //process 'announce'
    TempBEncoded := FBEncoded.ListData.FindElement(BK_ANNOUNCE);
    //An empty 'announce' is used by torrents without a tracker. It is not a tracker.
    if assigned(TempBEncoded) and (TempBEncoded.Format = befString) and
      (TempBEncoded.StringData <> '') then
    begin
      TrackerList.Add(TempBEncoded.StringData);
    end;

    //process 'announce-list'
    TempBEncoded := FBEncoded.ListData.FindElement(BK_ANNOUNCE_LIST);
    if assigned(TempBEncoded) then
    begin
      Count := TempBEncoded.ListData.Count;
      if Count > 0 then
      begin
        for i := 0 to Count - 1 do
        begin
          //there is a list in side a list!
          //By design only the first tracker of each tier is read. See unit header.
          //An empty tier has no tracker. Skip it, it must not make the whole torrent fail.
          TierBEncoded := TempBEncoded.ListData.Items[i].Data;
          if (TierBEncoded.Format <> befList) or (TierBEncoded.ListData.Count = 0) then
            Continue;
          //The first item must be a non empty string. Else it is no tracker.
          if TierBEncoded.ListData.First.Data.Format <> befString then
            Continue;
          TrackerStr := TierBEncoded.ListData.First.Data.StringData;
          if TrackerStr = '' then
            Continue;

          // TrackerList is not sorted. Must use IndexOf to ignore duplicated entries.
          if TrackerList.IndexOf(TrackerStr) < 0 then
          begin
            TrackerList.Add(TrackerStr);
          end;

        end;
      end;
    end;

  except
    Result := False;
  end;
end;

function TDecodeTorrent.GetFileList_V1: boolean;
var
  P_File: Pointer;
  P_Item: Pointer;
  P_Path: Pointer;
  FileLength: int64;
  InfoFiles: TBEncoded;
  NodeData: TBEncodedData;
  ThisIsFileWithPadding: boolean;
  FilenameWithPathStr: utf8string;
  DecodeTorrentFileName: TDecodeTorrentFileNameAndLength;
begin
  // return false if there is no file at all. This must not be possible.
  // info/files/path -> all the files names
  FInfoFilesVersion := 1;
  FObjectListFileNameAndLength.Clear;
  FTotalFileSize := 0;

  try
    {find 'info.files' }
    InfoFiles := FBEncoded_Info.ListData.FindElement(BK_FILES);

    if assigned(InfoFiles) then
    begin //'info.files' found

      for P_File in InfoFiles.ListData do
      begin // Every file need to be process one by one

        ThisIsFileWithPadding := False;
        //Reset per file entry: a malformed entry missing 'path' or 'length'
        //must not silently inherit the values of the previous entry.
        FilenameWithPathStr := '';
        FileLength := -1;
        for P_Item in TBEncodedData(P_File).Data.ListData do
        begin // Every item inside the file must be process one by one
          NodeData := TBEncodedData(P_Item);

          // Get the file name with path
          if NodeData.Header = BK_PATH then
          begin
            FilenameWithPathStr := '';
            for P_Path in NodeData.Data.ListData do
            begin
              FilenameWithPathStr :=
                FilenameWithPathStr + DirectorySeparator + TBEncodedData(
                P_Path).Data.StringData;
            end;
            Continue;
          end;

          // Get the file length
          if NodeData.Header = BK_LENGTH then
          begin
            FileLength := NodeData.Data.IntegerData;
            Continue;
          end;

          // check if this is padding
          if NodeData.Header = BK_ATTR then
          begin
            ThisIsFileWithPadding := UTF8Pos('p', NodeData.Data.StringData) > 0;
            if ThisIsFileWithPadding and not FPaddingPresent_V1 then
            begin
              FPaddingPresent_V1 := True;
            end;
          end;
        end; // Every item inside the file

        //An entry without 'path' or without 'length' is malformed, skip it.
        if (FilenameWithPathStr = '') or (FileLength < 0) then
          Continue;

        // one file is decoded. Now add it to the list
        DecodeTorrentFileName := TDecodeTorrentFileNameAndLength.Create;
        DecodeTorrentFileName.Filename := FilenameWithPathStr;
        DecodeTorrentFileName.FileLength := FileLength;
        FObjectListFileNameAndLength.Add(DecodeTorrentFileName);

        //add FileLength to the total sum of all files inside the torrent.
        if not ThisIsFileWithPadding then
        begin
          Inc(FTotalFileSize, FileLength);
        end;

      end; // Every file need to be process one by one
    end; //'info.files' found

    //There is file found inside the torrent?
    Result := FObjectListFileNameAndLength.Count > 0;

  except
    //Can not found items that should be present.
    Result := False;
  end;

end;

function TDecodeTorrent.GetFileList_V2: boolean;
var
  BEncodedFileTree: TBEncoded;

  procedure ProcessPathOrFile(const Node: TBEncoded; const path: string);
  var
    P_Item: Pointer;
    FileLength: int64;
    NodeData: TBEncodedData;
    ThisIsFileWithPadding: boolean;
    DecodeTorrentFileName: TDecodeTorrentFileNameAndLength;
  begin
    // Everything in the tree is befDictionary
    ThisIsFileWithPadding := False;
    FileLength := -1; // -1 is no file length found yet.


    for P_Item in node.ListData do
    begin // read all the befDictionary list items one by one
      NodeData := TBEncodedData(P_Item);

      // Found a new path node
      if NodeData.Data.Format = befDictionary then
      begin
        ProcessPathOrFile(NodeData.Data, path + DirectorySeparator + NodeData.Header);
        Continue;
      end;

      // check if this present dictionary is a padding node
      if (NodeData.Data.Format = befString) and (NodeData.Header = BK_ATTR) then
      begin
        ThisIsFileWithPadding := (UTF8Pos('p', NodeData.Data.StringData) > 0);
        if ThisIsFileWithPadding and not FPaddingPresent_V2 then
        begin
          FPaddingPresent_V2 := True;
        end;
        Continue;
      end;

      // Found a file node? This is at the end of the tree node.
      if (NodeData.Data.Format = befInteger) and (NodeData.Header = BK_LENGTH) then
      begin
        FileLength := NodeData.Data.IntegerData;
      end;

    end; // read all the befDictionary list items one by one

    // One dictionary list have been process
    // Is this a dictionary list with a file inside?
    if FileLength >= 0 then
    begin
      DecodeTorrentFileName := TDecodeTorrentFileNameAndLength.Create;
      DecodeTorrentFileName.Filename := ExtractFileDir(path);
      DecodeTorrentFileName.FileLength := FileLength;
      FObjectListFileNameAndLength.Add(DecodeTorrentFileName);

      //add FileLength to the total sum of all files inside the torrent.
      if not ThisIsFileWithPadding then
      begin
        Inc(FTotalFileSize, DecodeTorrentFileName.FileLength);
      end;
    end;

  end;

begin
  Result := False;
  FInfoFilesVersion := 2;
  FObjectListFileNameAndLength.Clear;
  FTotalFileSize := 0;
  try
    {find 'info.file tree' }
    BEncodedFileTree := FBEncoded_Info.ListData.FindElement(BK_FILE_TREE);

    if assigned(BEncodedFileTree) then
    begin //'info.file tree' found
      ProcessPathOrFile(BEncodedFileTree, '');
    end;

    //There is file found inside the torrent?
    Result := FObjectListFileNameAndLength.Count > 0;

  except
    //Can not found items that should be present.
    Result := False;
  end;

end;

function TDecodeTorrent.GetOneFileTorrent: boolean;
var
  Filename: utf8string;
  DecodeTorrentFileName: TDecodeTorrentFileNameAndLength;
  TempBEncoded: TBEncoded;
begin
  try
    // This is a torrent without file list/tree
    TempBEncoded := FBEncoded_Info.ListData.FindElement(BK_LENGTH);
    Result := assigned(TempBEncoded);
    if Result then
    begin
      FInfoFilesVersion := 1;
      FObjectListFileNameAndLength.Clear;
      Filename := FBEncoded_Info.ListData.FindElement(BK_NAME).StringData;
      DecodeTorrentFileName := TDecodeTorrentFileNameAndLength.Create;
      DecodeTorrentFileName.Filename := Filename;
      DecodeTorrentFileName.FileLength := TempBEncoded.IntegerData;
      FObjectListFileNameAndLength.Add(DecodeTorrentFileName);
      FTotalFileSize := TempBEncoded.IntegerData;
    end;
  except
    Result := False;
  end;
end;

function TDecodeTorrent.DecodeTorrent: boolean;
var
  EncodedInfo: utf8string;
begin
  Result := False;
  try
    //the torrent file inside FMemoryStream -> BEnencode it
    FMemoryStream.Position := 0;
    FBEncoded := TBEncoded.Create(FMemoryStream);

    //torrent file MUST begin with befDictionary.
    if FBEncoded.Format <> befDictionary then
      exit; //error

    //torrent MUST have 'info'
    FBEncoded_Info := FBEncoded.ListData.FindElement(BK_INFO);
    if not assigned(FBEncoded_Info) then
      exit; //error

    // Is this V1,V2 or hybrid torrent type?
    // Encode 'info' once and reuse it for both hashes: a hybrid torrent's
    // 'pieces' data can be huge, so encoding it twice just to hash it is wasteful.
    EncodedInfo := '';
    TBEncoded.Encode(FBEncoded_Info, EncodedInfo);
    if isPresentInfoPieces_V1(EncodedInfo) then FTorrentVersion := tv_V1;
    if isPresentInfoFileTree_V2(EncodedInfo) then
    begin
      if FTorrentVersion = tv_V1 then
        FTorrentVersion := tv_Hybrid
      else
        FTorrentVersion := tv_V2;
    end;

    //Accept torrent only when there is no issue in reading AnnounceList and file list
    if GetAnnounceList then
    begin
      case FTorrentVersion of
        tv_V1: Result := GetFileList_V1;
        tv_V2: Result := GetFileList_V2;
        tv_Hybrid:
        begin // Only V2 is actually used. V1 need to be read to look for padding.
          Result := GetFileList_V1;
          if Result then Result := GetFileList_V2;
        end;
      end;
    end;

    if not Result then
    begin // There is nothing found in tree list. Maybe this is a Torrent with one file?
      Result := GetOneFileTorrent;
      // A V2 torrent always has a 'file tree', so only V1 can have no file list.
      if Result and (FTorrentVersion = tv_unknown) then
        FTorrentVersion := tv_V1;
    end;

    //    FInfoHash_V1 := GetInfoHash;
    FCreatedBy := GetCreatedBy;
    FCreatedDate := GetCreatedDate;
    FComment := GetComment;
    FName := GetName;
    FPieceLength := GetPieceLength;
    FPrivateTorrent := GetPrivateTorrent;
    FInfoSource := GetInfoSource;
    FMetaVersion := GetMetaVersion;
  except
    Result := False;
  end;
end;

function TDecodeTorrent.isPresentInfoPieces_V1(const EncodedInfo: utf8string): boolean;
var
  Info: TBEncoded;
begin
  try
    // 'info.pieces' is present in every V1 torrent, single file and multi file.
    Info := FBEncoded_Info.ListData.FindElement(BK_PIECES);
    Result := assigned(info);
    if Result then
    begin
      FInfoHash_V1 := UpperCase(SHA1Print(SHA1String(EncodedInfo)));
    end
    else
    begin
      FInfoHash_V1 := 'N/A';
    end;
  except
    Result := False;
  end;
end;

function TDecodeTorrent.isPresentInfoFileTree_V2(const EncodedInfo: utf8string): boolean;
var
  Info: TBEncoded;
begin
  try
    {find 'info.file tree' }
    Info := FBEncoded_Info.ListData.FindElement(BK_FILE_TREE);
    Result := assigned(info);
    if Result then
    begin
      FInfoHash_V2 := UpperCase(GetSha256(EncodedInfo));
    end
    else
    begin
      FInfoHash_V2 := 'N/A';
    end;
  except
    Result := False;
  end;
end;

function TDecodeTorrent.GetSha256(const Source: utf8string): utf8string;
var
  Hash: TDCP_sha256;
  Digest: array[0..31] of byte;
  i: integer;
begin
  Digest[0] := 0; // suppress compiler warning.
  Hash := TDCP_sha256.Create(nil);
  try
    Hash.Init;
    Hash.UpdateStr(Source);
    Hash.Final(Digest);
    Result := '';
    for i := Low(Digest) to High(Digest) do
    begin
      Result := Result + IntToHex(Digest[i], 2);
    end;
  finally
    Hash.Free;
  end;
end;

procedure TDecodeTorrent.RefreshInfoHashes;
var
  EncodedInfo: utf8string;
begin
  //'info' was changed (private flag, source). Calculate the hashes again, only when they are read.
  if not FInfoHashDirty then
    Exit;
  FInfoHashDirty := False;
  if not assigned(FBEncoded_Info) then
    Exit;
  EncodedInfo := '';
  TBEncoded.Encode(FBEncoded_Info, EncodedInfo);
  isPresentInfoPieces_V1(EncodedInfo);
  isPresentInfoFileTree_V2(EncodedInfo);
end;

function TDecodeTorrent.GetInfoHash_V1: utf8string;
begin
  RefreshInfoHashes;
  Result := FInfoHash_V1;
end;

function TDecodeTorrent.GetInfoHash_V2: utf8string;
begin
  RefreshInfoHashes;
  Result := FInfoHash_V2;
end;

function TDecodeTorrent.GetMetaVersion: int64;
var
  TempBEncoded: TBEncoded;
begin
  Result := 0;
  try
    {find 'meta version' }
    TempBEncoded := FBEncoded_Info.ListData.FindElement(BK_META_VERSION);
    if assigned(TempBEncoded) then
      Result := TempBEncoded.IntegerData;
  except
    Result := 0;
  end;
end;

function TDecodeTorrent.InfoFilesCount: integer;
begin
  Result := FObjectListFileNameAndLength.Count;
end;

function TDecodeTorrent.InfoFilesNameIndex(index: integer): utf8string;
begin
  Result := TDecodeTorrentFileNameAndLength(
    FObjectListFileNameAndLength[index]).Filename;
end;

function TDecodeTorrent.InfoFilesLengthIndex(index: integer): int64;
begin
  Result := TDecodeTorrentFileNameAndLength(FObjectListFileNameAndLength[index]).FileLength;
end;

function TDecodeTorrent.GetPrivateTorrent: boolean;
var
  TempBEncoded: TBEncoded;
begin
  Result := False;
  try
    {find 'private' }
    TempBEncoded := FBEncoded_Info.ListData.FindElement(BK_PRIVATE);
    if assigned(TempBEncoded) then
      Result := TempBEncoded.IntegerData = 1;
  except
    Result := False;
  end;
end;

function TDecodeTorrent.GetInfoSource: utf8string;
var
  TempBEncoded: TBEncoded;
begin
  Result := '';
  try
    {find 'source' }
    TempBEncoded := FBEncoded_Info.ListData.FindElement(BK_SOURCE);
    if assigned(TempBEncoded) then
      Result := TempBEncoded.StringData;
  except
    Result := '';
  end;
end;

procedure TDecodeTorrent.SetComment(const AValue: utf8string);
var
  Data: TBEncodedData;
begin
  //No torrent is decoded.
  if not assigned(FBEncoded) then
    Exit;
  if FComment = AValue then
    Exit;
  FComment := AValue;
  try
    //if empty comment then remove the element.
    if FComment = '' then
    begin
      FBEncoded.ListData.RemoveElement(BK_COMMENT);
      FBEncoded_Comment := nil; //RemoveElement already freed it
      exit;
    end;

    //if there is no comment element, then make new one
    if not assigned(FBEncoded_Comment) then
    begin
      FBEncoded_Comment := TBEncoded.Create;
      FBEncoded_Comment.Format := befString;
      FBEncoded_Comment.StringData := FComment;
      Data := TBEncodedData.Create(FBEncoded_Comment);
      Data.Header := BK_COMMENT;
      FBEncoded.ListData.Add(Data);
      FBEncoded.ListData.Sort(@sort_);//keys must be in alphabetical order.
    end
    else
    begin
      FBEncoded_Comment.StringData := FComment;
    end;

  except
    //Bencode update failed, so the comment was not actually stored.
    FComment := '';
  end;

end;

function TDecodeTorrent.RemovePrivateTorrentFlag: boolean;
begin
  FInfoHashDirty := True;
  try
    FBEncoded_Info.ListData.RemoveElement(BK_PRIVATE);
    Result := True;
  except
    Result := False;
  end;
  //read databack again
  FPrivateTorrent := GetPrivateTorrent;
end;

function TDecodeTorrent.AddPrivateTorrentFlag: boolean;
var
  Encoded: TBEncoded;
  Data: TBEncodedData;
begin//remove the old one and create a new one
  //No torrent is decoded.
  if not assigned(FBEncoded_Info) then
  begin
    Result := False;
    Exit;
  end;
  //Already private: do not touch 'info', re-sorting it could change the info hash.
  if GetPrivateTorrent then
  begin
    FPrivateTorrent := True;
    Result := True;
    Exit;
  end;
  RemovePrivateTorrentFlag;
  try
    Encoded := TBEncoded.Create;
    Encoded.Format := befInteger;
    Encoded.IntegerData := 1;
    Data := TBEncodedData.Create(Encoded);
    Data.Header := BK_PRIVATE;
    FBEncoded_Info.ListData.Add(Data);
    FBEncoded_Info.ListData.Sort(@sort_);//text must be in alphabetical order.
    Result := True;
  except
    Result := False;
  end;
  //read databack again
  FPrivateTorrent := GetPrivateTorrent;
end;

function TDecodeTorrent.InfoSourceRemove: boolean;
begin
  FInfoHashDirty := True;
  try
    FBEncoded_Info.ListData.RemoveElement(BK_SOURCE);
    Result := True;
  except
    Result := False;
  end;
  //read databack again
  FInfoSource := GetInfoSource;
end;

function TDecodeTorrent.InfoSourceAdd(const Value: utf8string): boolean;
var
  Encoded: TBEncoded;
  Data: TBEncodedData;
begin//remove the old one and create a new one
  //No torrent is decoded.
  if not assigned(FBEncoded_Info) then
  begin
    Result := False;
    Exit;
  end;
  //Same source already present: do not touch 'info', re-sorting it could change the info hash.
  Encoded := FBEncoded_Info.ListData.FindElement(BK_SOURCE);
  if assigned(Encoded) and (Encoded.Format = befString) and
    (Encoded.StringData = Value) then
  begin
    Result := True;
    Exit;
  end;
  InfoSourceRemove;
  try
    Encoded := TBEncoded.Create;
    Encoded.Format := befString;
    Encoded.StringData := Value;
    Data := TBEncodedData.Create(Encoded);
    Data.Header := BK_SOURCE;
    FBEncoded_Info.ListData.Add(Data);
    FBEncoded_Info.ListData.Sort(@sort_);//text must be in alphabetical order.
    Result := True;
  except
    Result := False;
  end;
  FInfoSource := GetInfoSource;
end;

function TDecodeTorrent.RemoveAnnounce: boolean;
begin
  try
    FBEncoded.ListData.RemoveElement(BK_ANNOUNCE);
    Result := True;
  except
    Result := False;
  end;
end;

function TDecodeTorrent.RemoveAnnounceList: boolean;
begin
  try
    FBEncoded.ListData.RemoveElement(BK_ANNOUNCE_LIST);
    Result := True;
  except
    Result := False;
  end;
end;

function TDecodeTorrent.SaveTorrent(const Filename: utf8string): boolean;
var
  str: utf8string;
  S: TFileStream;
  TargetFilename, TempFilename: utf8string;
begin
  Result := False;
  TargetFilename := ResolveSymlinks(Filename);
  TempFilename := TargetFilename + '.tmp';
  try
    //Encode it to string format
    str := '';
    TBEncoded.Encode(FBEncoded, str);
    //Write to a temp file first, so a failed write can never damage the original torrent.
    S := TFileStream.Create(TempFilename, fmCreate);
    try
      Result := s.Write(Str[1], length(Str)) = length(Str);
      //The data must be on the disk before the rename. Else a power loss can leave an empty torrent.
      if Result then
        Result := FileFlush(S.Handle);
    finally
      S.Free;
    end;
    if Result then
    begin
      CopyFileOwnerAndMode(TargetFilename, TempFilename);
      Result := ReplaceFile(TempFilename, TargetFilename);
    end;
  except
    Result := False;
  end;
  if not Result then
    DeleteFileUTF8(TempFilename);
end;



function TDecodeTorrent.ChangeAnnounce(const TrackerURL: utf8string): boolean;
var
  Encoded: TBEncoded;
  Data: TBEncodedData;
begin//remove the old one and create a new one
  //No torrent is decoded.
  if not assigned(FBEncoded) then
  begin
    Result := False;
    Exit;
  end;
  RemoveAnnounce;
  try
    Encoded := TBEncoded.Create;
    Encoded.Format := befString;
    Encoded.StringData := TrackerURL;
    Data := TBEncodedData.Create(Encoded);
    Data.Header := BK_ANNOUNCE;
    FBEncoded.ListData.Add(Data);
    FBEncoded.ListData.Sort(@sort_);//text must be in alphabetical order.
    Result := True;
  except
    Result := False;
  end;
end;

function TDecodeTorrent.ChangeAnnounceList(StringList: TStringList): boolean;
var
  EncodedListRoot, EncodedList, EncodedString: TBEncoded;
  DataRootBEncodedData: TBEncodedData;
  i: integer;
begin
  //No torrent is decoded.
  if not assigned(FBEncoded) then
  begin
    Result := False;
    Exit;
  end;
  Result := True;
  //remove the present one.
  RemoveAnnounceList;
  //if there is nothing in the list then exit.
  if StringList.Count = 0 then
    Exit;

  //create a new anounce list
  try
    //Create the 'announce-list'
    EncodedListRoot := TBEncoded.Create;
    EncodedListRoot.Format := befList;
    DataRootBEncodedData := TBEncodedData.Create(EncodedListRoot);
    DataRootBEncodedData.Header := BK_ANNOUNCE_LIST;
    FBEncoded.ListData.Add(DataRootBEncodedData); //root

    //Create list inside 'announce-list'
    //            Str := TempBEncoded.ListData.Items[i].Data.ListData.First.Data.StringData;

    for i := 0 to StringList.Count - 1 do
    begin
      //create a list with string element
      EncodedList := TBEncoded.Create;
      EncodedList.Format := befList;
      // add list to the list via TBEncodedData
      EncodedListRoot.ListData.Add(TBEncodedData.Create(EncodedList));

      //String element inside the list
      EncodedString := TBEncoded.Create;
      EncodedString.Format := befString;
      EncodedString.StringData := StringList[i];
      // add string to the list via TBEncodedData
      EncodedList.ListData.Add(TBEncodedData.Create(EncodedString));
    end;

    FBEncoded.ListData.Sort(@sort_);//text must be in alphabetical order.
  except
    Result := False;
  end;
end;

function TDecodeTorrent.TorrentVersionToString: utf8string;
begin
  case FTorrentVersion of
    tv_V1: Result := 'V1';
    tv_V2: Result := 'V2';
    tv_Hybrid: Result := 'Hybrid (V1&V2)';
    tv_unknown: Result := 'unknown';
    else
      Result := 'TorrentVersionToString: unknown value';
  end;
end;

function TDecodeTorrent.PaddingToString: utf8string;
begin
  case FTorrentVersion of
    tv_V1:
    begin
      Result := BoolToStr(FPaddingPresent_V1, 'Yes', 'No');
    end;
    tv_V2:
    begin
      Result := BoolToStr(FPaddingPresent_V2, 'Yes', 'No');
    end;
    tv_Hybrid:
    begin // Show only V2 hash. No space for both V1 and V2
      Result := 'V1:' + BoolToStr(FPaddingPresent_V1, 'Yes', 'No') +
        ' V2:' + BoolToStr(FPaddingPresent_V2, 'Yes', 'No');
    end;
    else
      Result := 'N/A'
  end;
end;

function TDecodeTorrent.GetCreatedBy: utf8string;
var
  TempBEncoded: TBEncoded;
begin
  Result := '';
  try
    TempBEncoded := FBEncoded.ListData.FindElement(BK_CREATED_BY);
    if assigned(TempBEncoded) then
      Result := TempBEncoded.StringData;
  except
    Result := '';
  end;
end;

function TDecodeTorrent.GetCreatedDate: TDateTime;
var
  TempBEncoded: TBEncoded;
begin
  Result := 0; //Some torrent have no creation date
  try
    TempBEncoded := FBEncoded.ListData.FindElement(BK_CREATION_DATE);
    if assigned(TempBEncoded) then
      Result := UnixToDateTime(TempBEncoded.IntegerData);
  except
    Result := 0;
  end;
end;

function TDecodeTorrent.GetComment: utf8string;
begin
  Result := '';
  try
    FBEncoded_Comment := FBEncoded.ListData.FindElement(BK_COMMENT);
    if assigned(FBEncoded_Comment) then
      Result := UTF8Trim(FBEncoded_Comment.StringData);
  except
    Result := '';
  end;
end;

function TDecodeTorrent.GetName: utf8string;
var
  TempBEncoded: TBEncoded;
begin
  Result := '';
  try
    {find 'name' }
    TempBEncoded := FBEncoded_Info.ListData.FindElement(BK_NAME);
    if assigned(TempBEncoded) then
      Result := TempBEncoded.StringData;
  except
    Result := '';
  end;
end;

function TDecodeTorrent.GetPieceLength: int64;
var
  TempBEncoded: TBEncoded;
begin
  Result := 0;
  try
    {find 'piece length' }
    TempBEncoded := FBEncoded_Info.ListData.FindElement(BK_PIECE_LENGTH);
    if assigned(TempBEncoded) then
      Result := TempBEncoded.IntegerData;
  except
    Result := 0;
  end;
end;

end.
