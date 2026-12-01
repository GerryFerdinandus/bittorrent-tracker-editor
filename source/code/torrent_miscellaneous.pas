// SPDX-License-Identifier: MIT
unit torrent_miscellaneous;

{
 Some generic routine

}
{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils;

type
  //Updated torrent file trackers list order.
  //Do not change the order of TTrackerListOrder.
  TTrackerListOrder = (

    // Console parameter: -U0
    // Insert new trackers list BEFORE, the original trackers list inside the torrent file.
    // And remove possible duplicated trackers from the ORIGINAL trackers list.
    tloInsertNewBeforeAndKeepNewIntact = 0,

    // Console parameter: -U1
    // Insert new trackers list BEFORE, the original trackers list inside the torrent file.
    // And remove possible duplicated trackers from the NEW trackers list.
    tloInsertNewBeforeAndKeepOriginalIntact,

    // Console parameter: -U2
    // Append new trackers list AFTER, the original trackers list inside the torrent file.
    // And remove possible duplicated trackers from the ORIGINAL trackers list.
    tloAppendNewAfterAndKeepNewIntact,

    // Console parameter: -U3
    // Append new trackers list AFTER, the original trackers list inside the torrent file.
    // And remove possible duplicated trackers from the NEW trackers list.
    tloAppendNewAfterAndKeepOriginalIntact,

    // Console parameter: -U4
    // Sort the trackers list by name.
    tloSort,

    // Console parameter: -U5
    // Insert new trackers list BEFORE, the original trackers list inside the torrent file.
    // Keep original tracker list 'of each individual torrent' unchanged and remove nothing.
    // Every torrent may have different tracker list!
    tloInsertNewBeforeAndKeepOriginalIntactAndRemoveNothing,

    // Console parameter: -U6
    // Append new trackers list AFTER, the original trackers list inside the torrent file.
    // Keep original tracker list 'of each individual torrent' unchanged and remove nothing.
    // Every torrent may have different tracker list!
    tloAppendNewAfterAndKeepOriginalIntactAndRemoveNothing,

    // Console parameter: -U7
    // Randomize the trackers list.
    tloRandomize

    );


  TTrackerList = record
    //The new trackers list order
    TrackerListOrderForUpdatedTorrent: TTrackerListOrder;

    //Trackers that must be put inside the torrent.
    TrackerFinalList,

    //Trackers that we want too add.
    TrackerAddedByUserList,

    //trackers that must not be present inside torrent.
    TrackerBanByUserList,

    //Trackers that are already inside the torrent.
    TrackerFromInsideTorrentFilesList,

    //The trackers of TrackerFromInsideTorrentFilesList that are inside a private torrent.
    //A private tracker URL can have a passkey: it must never be sent to an online service.
    TrackerFromPrivateTorrentsList,

    //trackers that must not be present inside torrent.
    TrackerManuallyDeselectedByUserList,

    // All the torrent files that must be updated
    TorrentFileNameList,

    //Log string text output
    LogStringList: TStringList;

    // No announce check needed for some private trackers
    SkipAnnounceCheck: boolean;

    // Private tracker may need extra 'info:source' variable
    SourceTag: UTF8String;

    // This is needed if someone want to convert private torrent to public torrent
    // Source tag is not used in public tracker.
    RemoveAllSourceTag: Boolean;

  end;


procedure RemoveTrackersFromList(RemoveList, UpdatedList: TStringList);

procedure SanitizeTrackerList(StringList: TStringList);

procedure RandomizeTrackerList(StringList: TStringList);

procedure AddButIgnoreDuplicates(StringList: TStringList; const Str: UTF8String);

//Adds the trackers of one decoded torrent file to TrackerList.TrackerFromInsideTorrentFilesList.
//The trackers of a private torrent are also added to TrackerList.TrackerFromPrivateTorrentsList.
procedure AddTorrentFileTrackers(DecodedTrackers: TStrings; PrivateTorrent: boolean;
  var TrackerList: TTrackerList);

//The trackers inside the torrent files that may be sent to an online service, in SubmitList.
//A tracker that is inside a private torrent is never in it, also not when a public torrent
//has the same tracker: its URL can have a passkey.
procedure GetTrackersForOnlineSubmit(const TrackerList: TTrackerList;
  SubmitList: TStringList);

function ByteSizeToBiggerSizeFormatStr(ByteSize: int64): string;

function LoadTorrentViaDir(const Dir: UTF8String;
  TorrentFilesNameStringList: TStringList): boolean;

//True for a folder that holds torrent files. A folder name may contain a dot.
function PathIsTorrentFolder(const Path: UTF8String): boolean;

//True when the file name has the extension '.torrent', in any letter case.
function PathIsTorrentFile(const Path: UTF8String): boolean;

//True when the file name has the extension '.txt', in any letter case.
function PathIsTrackerListFile(const Path: UTF8String): boolean;

function ValidTrackerURL(const TrackerURL: UTF8String): boolean;

//Error text for a tracker URL that fails ValidTrackerURL(). Lists every VALID_TRACKERS_URL prefix.
function InvalidTrackerURLMessage: UTF8String;

function WebTorrentTrackerURL(const TrackerURL: UTF8String): boolean;

//Validates every line of TrackerLines and rebuilds AddedTrackerList from it. WebTorrent URLs never
//need /announce. On failure ErrorStr is the message and FailedTracker the line that was rejected.
function ValidateNewTrackerLines(TrackerLines: TStrings; SkipAnnounceCheck: boolean;
  AddedTrackerList: TStringList; out ErrorStr, FailedTracker: UTF8String): boolean;

procedure CombineFiveTrackerListToOne(TrackerListOrder: TTrackerListOrder;
  var TrackerList: TTrackerList; PresentTorrentTrackerList: TStringList);

function ConsoleModeDecodeParameter(out FileNameOrDirStr: UTF8String;
  var TrackerList: TTrackerList): boolean;

//Same as ConsoleModeDecodeParameter, for an explicit argument list. Arguments[0] is the first
//parameter, so without the program name.
function ConsoleModeDecodeArguments(Arguments: TStrings;
  out FileNameOrDirStr: UTF8String; var TrackerList: TTrackerList): boolean;

function DecodeConsoleUpdateParameter(const ConsoleUpdateParameter: UTF8String;
  var TrackerList: TTrackerList): boolean;

function TrackerURLWithAnnounce(const TrackerURL: UTF8String): boolean;

//True for a valid tracker URL that is only accepted when the announce check is skipped (-SAC):
//no /announce at the end, and not a WebTorrent URL.
function TrackerDependsOnSkipAnnounceCheck(const TrackerURL: UTF8String): boolean;

const
  //Index [3] and [4] must stay the WebTorrent ws:// and wss:// prefixes, in this order.
  //WebTorrentTrackerURL() relies on this fixed layout - do not reorder.
  VALID_TRACKERS_URL: array[0..4] of UTF8String =
    (
    'udp://',
    'http://',
    'https://',
    'ws://',
    'wss://'
    );


  //'add trackers' text file must be place in the same directory as the program.
  FILE_NAME_ADD_TRACKERS: string = 'add_trackers.txt';

  //'remove trackers' text file must be place in the same directory as the program.
  FILE_NAME_REMOVE_TRACKERS: string = 'remove_trackers.txt';

  //'export trackers' text file will be created in the same directory as the program.
  FILE_NAME_EXPORT_TRACKERS: string = 'export_trackers.txt';

  //'log' text file will be saved in the same directory as the program
  // only in the console mode.
  FILE_NAME_CONSOLE_LOG: string = 'console_log.txt';

  CONSOLE_SUCCESS_STATUS: string = 'OK';

implementation

uses LazUTF8, LazFileUtils;

type
  //Appends to a list that is not sorted and ignores duplicates, like AddButIgnoreDuplicates.
  //The sorted index makes the duplicate check a binary search instead of an IndexOf scan.
  TUniqueListAppender = class
  private
    FList, FIndex: TStringList;
  public
    constructor Create(List: TStringList);
    destructor Destroy; override;
    procedure Add(const Str: UTF8String);
    procedure AddStrings(Source: TStrings);
    //Must be called after FList is changed without Add.
    procedure Rebuild;
  end;

//A sorted list that compares the same way as List: same text means same tracker.
function CreateSortedLookupList(List: TStringList;
  Duplicates: TDuplicates): TStringList;
begin
  Result := TStringList.Create;
  Result.CaseSensitive := List.CaseSensitive;
  Result.UseLocale := List.UseLocale;
  Result.Duplicates := Duplicates;
  Result.Sorted := True;
end;

constructor TUniqueListAppender.Create(List: TStringList);
begin
  inherited Create;
  FList := List;
  FIndex := CreateSortedLookupList(List, dupIgnore);
  Rebuild;
end;

destructor TUniqueListAppender.Destroy;
begin
  FIndex.Free;
  inherited Destroy;
end;

procedure TUniqueListAppender.Add(const Str: UTF8String);
var
  CountBefore: integer;
begin
  if FList.Sorted then
  begin
    AddButIgnoreDuplicates(FList, Str);
    Exit;
  end;
  //dupIgnore: the index only grows when Str is new.
  CountBefore := FIndex.Count;
  FIndex.Add(Str);
  if FIndex.Count > CountBefore then
    FList.Add(Str);
end;

procedure TUniqueListAppender.AddStrings(Source: TStrings);
var
  Str: UTF8String;
begin
  for Str in Source do
    Add(Str);
end;

procedure TUniqueListAppender.Rebuild;
begin
  FIndex.Clear;
  FIndex.AddStrings(FList);
end;

procedure RemoveTrackersFromList(RemoveList, UpdatedList: TStringList);
var
  Pending: TStringList;
  TrackerStr: UTF8String;
  MustDelete: array of boolean;
  i, PendingIndex: integer;
begin
  if (RemoveList.Count = 0) or (UpdatedList.Count = 0) then
    Exit;

  //Same result as an IndexOf + Delete for every tracker of RemoveList: every item of Pending
  //deletes the first equal tracker that is still present. One pass, no O(N*M) IndexOf scans.
  MustDelete := nil;
  Pending := CreateSortedLookupList(UpdatedList, dupAccept);
  try
    for TrackerStr in RemoveList do
      Pending.Add(UTF8Trim(TrackerStr));

    SetLength(MustDelete, UpdatedList.Count);
    for i := 0 to UpdatedList.Count - 1 do
    begin
      MustDelete[i] := Pending.Find(UpdatedList[i], PendingIndex);
      if MustDelete[i] then
        Pending.Delete(PendingIndex);
    end;
  finally
    Pending.Free;
  end;

  UpdatedList.BeginUpdate;
  try
    for i := UpdatedList.Count - 1 downto 0 do
      if MustDelete[i] then
        UpdatedList.Delete(i);
  finally
    UpdatedList.EndUpdate;
  end;
end;

procedure SanitizeTrackerList(StringList: TStringList);
var
  TrackerStr: UTF8String;
  i, p: integer;
begin
  //remove all empty space and comment after the URL

  if StringList.Count > 0 then
  begin
    for i := 0 to StringList.Count - 1 do
    begin
      //process every line one by one
      TrackerStr := StringList[i];

      //remove empty spaces at the begin/end of line
      TrackerStr := UTF8Trim(TrackerStr);

      //Remove everything after the first space or tab. A URL has none, so this is a comment.
      //Both are single byte characters, so a byte search is safe for UTF8.
      for p := 1 to Length(TrackerStr) do
      begin
        if TrackerStr[p] in [' ', #9] then
        begin
          SetLength(TrackerStr, p - 1);
          Break;
        end;
      end;

      //write the modified string back
      StringList[i] := TrackerStr;
    end;
  end;
end;

procedure RandomizeTrackerList(StringList: TStringList);
var
  i: integer;
begin
  //The order of the string list must be randomize
  //Fisher-Yates shuffle, so every permutation is equally likely
  if StringList.Count > 1 then
  begin
    for i := StringList.Count - 1 downto 1 do
    begin
      StringList.Exchange(i, Random(i + 1));
    end;
  end;
end;

procedure AddButIgnoreDuplicates(StringList: TStringList; const Str: UTF8String);
begin
  //Stringlist that are not sorted must use IndexOf to ignore Duplicates.
  if not StringList.Sorted then
  begin
    //not sorted version
    if StringList.IndexOf(Str) < 0 then
    begin
      StringList.add(Str);
    end;
  end
  else
  begin
    //sorted version
    StringList.add(Str);
  end;

end;

procedure AddTorrentFileTrackers(DecodedTrackers: TStrings; PrivateTorrent: boolean;
  var TrackerList: TTrackerList);
var
  TrackerStr: UTF8String;
begin
  for TrackerStr in DecodedTrackers do
  begin
    AddButIgnoreDuplicates(TrackerList.TrackerFromInsideTorrentFilesList, TrackerStr);
    if PrivateTorrent then
      AddButIgnoreDuplicates(TrackerList.TrackerFromPrivateTorrentsList, TrackerStr);
  end;
end;

procedure GetTrackersForOnlineSubmit(const TrackerList: TTrackerList;
  SubmitList: TStringList);
begin
  SubmitList.Assign(TrackerList.TrackerFromInsideTorrentFilesList);
  RemoveTrackersFromList(TrackerList.TrackerFromPrivateTorrentsList, SubmitList);
end;

function ByteSizeToBiggerSizeFormatStr(ByteSize: int64): string;
begin
  if ByteSize >= (1024 * 1024 * 1024) then
    Result := Format('%0.2f GiB', [ByteSize / (1024 * 1024 * 1024)])
  else
  if ByteSize >= (1024 * 1024) then
    Result := Format('%0.2f MiB', [ByteSize / (1024 * 1024)])
  else
  if ByteSize >= (1024) then
    Result := Format('%0.2f KiB', [ByteSize / 1024])
  else
    Result := '';

  Result := Result + Format(' (%d Bytes)', [ByteSize]);
end;


function LoadTorrentViaDir(const Dir: UTF8String;
  TorrentFilesNameStringList: TStringList): boolean;
var
  Info: TSearchRec;
begin
  //place all the torrent file name in TorrentFilesNameStringList
  //  TorrentFilesNameStringList := TStringList.Create;

  if FindFirstUTF8(dir + PathDelim + '*', faAnyFile, Info) = 0 then
  begin
    //Read all the torrent files inside this dir.
    //The extension is checked here: a '*.torrent' mask is case sensitive on Linux.
    repeat
      if ((Info.Attr and faDirectory) = 0) and PathIsTorrentFile(Info.Name) then
        TorrentFilesNameStringList.Add(UTF8Trim(dir + PathDelim + Info.Name));
    until FindNextUTF8(info) <> 0;
  end;
  FindCloseUTF8(Info);

  Result := TorrentFilesNameStringList.Count > 0;

end;

function PathIsTorrentFolder(const Path: UTF8String): boolean;
begin
  //A path without extension that does not exist is still treated as a folder,
  //so the caller reports 'can not load torrent via folder'.
  Result := DirectoryExistsUTF8(Path) or (ExtractFileExt(Path) = '');
end;

function PathIsTorrentFile(const Path: UTF8String): boolean;
begin
  Result := UTF8LowerCase(ExtractFileExt(Path)) = '.torrent';
end;

function PathIsTrackerListFile(const Path: UTF8String): boolean;
begin
  Result := UTF8LowerCase(ExtractFileExt(Path)) = '.txt';
end;



function ValidTrackerURL(const TrackerURL: UTF8String): boolean;
var
  i: integer;
begin
  //TrackerURL should be cleanup with UTF8trim()
  Result := False;
  for i := low(VALID_TRACKERS_URL) to high(VALID_TRACKERS_URL) do
  begin
    if Pos(VALID_TRACKERS_URL[i], TrackerURL) = 1 then
    begin
      Result := True;
      exit;
    end;
  end;
end;

function InvalidTrackerURLMessage: UTF8String;
var
  i: integer;
begin
  Result := 'ERROR: Tracker URL must begin with ';
  for i := low(VALID_TRACKERS_URL) to high(VALID_TRACKERS_URL) do
  begin
    if i = high(VALID_TRACKERS_URL) then
      Result := Result + ' or '
    else if i > low(VALID_TRACKERS_URL) then
      Result := Result + ', ';
    Result := Result + VALID_TRACKERS_URL[i];
  end;
end;

function WebTorrentTrackerURL(const TrackerURL: UTF8String): boolean;
var
  i: integer;
begin
  //VALID_TRACKERS_URL[3] and [4] are the WebTorrent ws:// and wss:// prefixes
  Result := False;
  for i := 3 to 4 do
  begin
    if Pos(VALID_TRACKERS_URL[i], TrackerURL) = 1 then
    begin
      Result := True;
      exit;
    end;
  end;
end;

function ValidateNewTrackerLines(TrackerLines: TStrings; SkipAnnounceCheck: boolean;
  AddedTrackerList: TStringList; out ErrorStr, FailedTracker: UTF8String): boolean;
var
  TrackerStrLoop, TrackerStr: UTF8String;
begin
  AddedTrackerList.Clear;
  Result := True;
  ErrorStr := '';
  FailedTracker := '';

  for TrackerStrLoop in TrackerLines do
  begin
    TrackerStr := UTF8Trim(TrackerStrLoop);
    if TrackerStr = '' then
      continue;

    if not ValidTrackerURL(TrackerStr) then
    begin
      ErrorStr := InvalidTrackerURLMessage;
      FailedTracker := TrackerStr;
      Exit(False);
    end;

    if (not SkipAnnounceCheck) and (not WebTorrentTrackerURL(TrackerStr)) and
      (not TrackerURLWithAnnounce(TrackerStr)) then
    begin
      ErrorStr := 'ERROR: Tracker URL must end with /announce or /announce.php';
      FailedTracker := TrackerStr;
      Exit(False);
    end;

    AddButIgnoreDuplicates(AddedTrackerList, TrackerStr);
  end;
end;

procedure CombineFiveTrackerListToOne(TrackerListOrder: TTrackerListOrder;
  var TrackerList: TTrackerList; PresentTorrentTrackerList: TStringList);
var
  TrackerDeselectTempList, TrackerFromInsideOneTorrentFile: TStringList;
  FinalList, OneTorrentList: TUniqueListAppender;

begin
  //The new trackers can be added at the begin or at the end of the list.

  // FTrackerFinalList =
  //                   (TrackerFromInsideOneTorrentFile
  //                   + TrackerList.TrackerAddedByUserList
  //                   + TrackerList.TrackerFromInsideTorrentFilesList)
  //                   - TrackerList.TrackerBanByUserList
  //                   - TrackerList.TrackerManuallyDeselectedByUserList

  //This runs once for every torrent file. The appenders keep it O(N log N) per call.
  TrackerFromInsideOneTorrentFile := TStringList.Create;
  OneTorrentList := nil;
  FinalList := nil;

  try
    //Begin with an empty list
    TrackerList.TrackerFinalList.Clear;
    OneTorrentList := TUniqueListAppender.Create(TrackerFromInsideOneTorrentFile);
    FinalList := TUniqueListAppender.Create(TrackerList.TrackerFinalList);

    if TrackerListOrder <> tloSort then
    begin
      //Copy the trackers found in one torrent file to TrackerFromInsideOneTorrentFile
      OneTorrentList.AddStrings(PresentTorrentTrackerList);
    end;

    //Add the new tracker list before of after the original trackers list inside the torrent file.
    case TrackerListOrder of

      tloInsertNewBeforeAndKeepOriginalIntact:
      begin
        //Before

        //Must be place as first TrackerList.TrackerAddedByUserList (Not intact when duplicated)
        FinalList.AddStrings(TrackerList.TrackerAddedByUserList);

        //original tracker list is second place (Keep original intact)
        RemoveTrackersFromList(TrackerFromInsideOneTorrentFile,
          TrackerList.TrackerFinalList);
        FinalList.Rebuild;
        FinalList.AddStrings(TrackerFromInsideOneTorrentFile);

        //'Others' trackers added as last. (Not intact when duplicated)
        FinalList.AddStrings(TrackerList.TrackerFromInsideTorrentFilesList);
      end;


      tloInsertNewBeforeAndKeepNewIntact:
      begin
        //Before

        //Must be place as first TrackerList.TrackerAddedByUserList (keep new intact)
        FinalList.AddStrings(TrackerList.TrackerAddedByUserList);

        //original tracker list is second place (Not intact when duplicated)
        FinalList.AddStrings(TrackerFromInsideOneTorrentFile);

        //'Others' trackers added as last. (Not intact when duplicated)
        FinalList.AddStrings(TrackerList.TrackerFromInsideTorrentFilesList);
      end;


      tloAppendNewAfterAndKeepOriginalIntact:
      begin
        //After

        //original tracker list must be place first. (keep original intact)
        FinalList.AddStrings(TrackerFromInsideOneTorrentFile);

        //Must be place after TrackerFromInsideOneTorrentFile (Not intact when duplicated)
        FinalList.AddStrings(TrackerList.TrackerAddedByUserList);

        //'Others' trackers added as last.  (Not intact when duplicated)
        FinalList.AddStrings(TrackerList.TrackerFromInsideTorrentFilesList);
      end;

      tloAppendNewAfterAndKeepNewIntact:
      begin
        //After

        //original tracker list must be place first. (Not intact when duplicated)
        FinalList.AddStrings(TrackerFromInsideOneTorrentFile);

        //Must be place after TrackerFromInsideOneTorrentFile (keep new intact)
        RemoveTrackersFromList(TrackerList.TrackerAddedByUserList,
          TrackerList.TrackerFinalList);
        FinalList.Rebuild;
        FinalList.AddStrings(TrackerList.TrackerAddedByUserList);

        //'Others' trackers added as last. (Not intact when duplicated)
        FinalList.AddStrings(TrackerList.TrackerFromInsideTorrentFilesList);
      end;

      tloSort:
      begin
        //Sort
        FinalList.AddStrings(TrackerList.TrackerAddedByUserList);
        FinalList.AddStrings(TrackerList.TrackerFromInsideTorrentFilesList);
        TrackerList.TrackerFinalList.Sort;
      end;

      tloInsertNewBeforeAndKeepOriginalIntactAndRemoveNothing:
      begin
        //Before

        //Must be place as first TrackerList.TrackerAddedByUserList.
        FinalList.AddStrings(TrackerList.TrackerAddedByUserList);

        //remove duplicate from the list.
        RemoveTrackersFromList(TrackerFromInsideOneTorrentFile,
          TrackerList.TrackerFinalList);
        FinalList.Rebuild;

        //original tracker list is second place (Keep original intact)
        FinalList.AddStrings(TrackerFromInsideOneTorrentFile);
      end;


      tloAppendNewAfterAndKeepOriginalIntactAndRemoveNothing:
      begin
        //After

        //original tracker list is first place (Keep original intact)
        FinalList.AddStrings(TrackerFromInsideOneTorrentFile);

        //Must be place as second TrackerList.TrackerAddedByUserList.
        FinalList.AddStrings(TrackerList.TrackerAddedByUserList);
      end;

      tloRandomize:
      begin
        //Randomize
        FinalList.AddStrings(TrackerList.TrackerAddedByUserList);
        FinalList.AddStrings(TrackerList.TrackerFromInsideTorrentFilesList);
        RandomizeTrackerList(TrackerList.TrackerFinalList);
      end;


      else
      begin
        Assert(False, 'case else: Should never been called. CombineFiveTrackerListToOne');
      end;
    end;

    //'Remove nothing' modes must not remove anything. The caller's lists stay untouched.
    if TrackerListOrder in [tloInsertNewBeforeAndKeepOriginalIntactAndRemoveNothing,
      tloAppendNewAfterAndKeepOriginalIntactAndRemoveNothing] then
      Exit;

    //Trackers from TrackerList.TrackerAddedByUserList overrule the one from TrackerList.TrackerManuallyDeselectedByUserList
    //This is when there is a conflict between 'add' and 'remove manual selection'

    //Must keep TrackerList.TrackerManuallyDeselectedByUserList intact. Copy it to TrackerDeselectTempList
    TrackerDeselectTempList := TStringList.Create;
    try
      TrackerDeselectTempList.Text :=
        TrackerList.TrackerManuallyDeselectedByUserList.Text;
      RemoveTrackersFromList(TrackerList.TrackerAddedByUserList,
        TrackerDeselectTempList);

      //Remove the trackers that we do not want in FTrackerFinalList must be the last step.
      RemoveTrackersFromList(TrackerList.TrackerBanByUserList,
        TrackerList.TrackerFinalList);
      RemoveTrackersFromList(TrackerDeselectTempList, TrackerList.TrackerFinalList);
    finally
      //No longer needed
      TrackerDeselectTempList.Free;
    end;

  finally
    //No longer needed
    FinalList.Free;
    OneTorrentList.Free;
    TrackerFromInsideOneTorrentFile.Free;
  end;
end;



function ConsoleModeDecodeParameter(out FileNameOrDirStr: UTF8String;
  var TrackerList: TTrackerList): boolean;
var
  Arguments: TStringList;
  i: integer;
begin
  Arguments := TStringList.Create;
  try
    for i := 1 to ParamCount do
      Arguments.Add(ParamStr(i));
    Result := ConsoleModeDecodeArguments(Arguments, FileNameOrDirStr, TrackerList);
  finally
    Arguments.Free;
  end;
end;

function ConsoleModeDecodeArguments(Arguments: TStrings;
  out FileNameOrDirStr: UTF8String; var TrackerList: TTrackerList): boolean;
var
  i: integer;
begin
  {
   Console mode can be started with example 2 parameter
      Update method: -U0 , -U1, -U2, -U3, -U4 etc.
      String with a link to folder or to torrent file. 'C:\dir'

   Must keep backward compatible with the first and previous release.
   First or second parameter must be related to -Ux

   other parameter after are optional -SAC and -SOURCE "value". Any other parameter is an error.

   example:
   "path_to_folder" -U3 -SAC -SOURCE "ABC"
   -U3 "path_to_folder" -SAC -SOURCE "ABC"
  }

  Result := False;
  FileNameOrDirStr := '';
  case Arguments.Count of
    0:
    begin
      TrackerList.LogStringList.Add('ERROR: There are no parameter detected.');
      exit;
    end;
    1:
    begin
      //one parameter. Must be a link.
      FileNameOrDirStr := UTF8Trim(Arguments[0]);
      //Keep the same behaviour as the previous software version.
      TrackerList.TrackerListOrderForUpdatedTorrent := tloSort;
      Result := True;
    end;
    else
    begin
      //Two parameters. The user can select the update method.
      //Check for '-U' construction as first parameter
      if (Pos('-U', Arguments[0]) = 1) then
      begin
        //Update parameter is the first parameter
        Result := DecodeConsoleUpdateParameter(Arguments[0], TrackerList);
        // second parameter is the file/folder
        FileNameOrDirStr := UTF8Trim(Arguments[1]);
      end
      else
      //Check for '-U' construction as second parameter
      if (Pos('-U', Arguments[1]) = 1) then
      begin
        // Update parameter is the second parameter
        Result := DecodeConsoleUpdateParameter(Arguments[1], TrackerList);
        // first parameter MUST be the file/folder
        FileNameOrDirStr := UTF8Trim(Arguments[0]);
      end
      else
      begin
        //Neither parameter starts with '-U': parameters can not be decoded.
        FileNameOrDirStr := '';
        TrackerList.LogStringList.Add(
          'ERROR: Can not find update parameter -U in the given parameters.');
        Result := False;
        exit;
      end;

      //The first two parameters are the file/folder and -Ux. A wrong -Ux is already logged.
      if not Result then
        exit;

      //The other parameters are -SAC and -SOURCE "value". Must be done for both '-Ux' positions.
      //Every other text is a mistake, e.g. '-sac' or '-SORUCE'. Ignoring it would update the
      //torrent files without what the user wanted.
      i := 2;
      while i < Arguments.Count do
      begin
        if Arguments[i] = '-SAC' then
        begin
          TrackerList.SkipAnnounceCheck := True;
        end
        else
        if Arguments[i] = '-SOURCE' then
        begin
          //The parameter after -SOURCE is its value. It is never an option, so '-SOURCE -SAC'
          //is a missing value and not a source tag '-SAC'.
          if (Arguments.Count < i + 2) or (Arguments[i + 1] = '-SAC') or
            (Arguments[i + 1] = '-SOURCE') then
          begin
            TrackerList.LogStringList.Add(
              'ERROR: There is no value after -SOURCE');
            Result := False;
            exit;
          end;

          TrackerList.SourceTag := Arguments[i + 1];
          // Empty '' -> remove all source tag
          TrackerList.RemoveAllSourceTag := TrackerList.SourceTag = '';

          //The value is done.
          Inc(i);
        end
        else
        begin
          TrackerList.LogStringList.Add('ERROR: Unknown parameter: ' + Arguments[i]);
          Result := False;
          exit;
        end;

        Inc(i);
      end;

    end;
  end;
end;

function DecodeConsoleUpdateParameter(const ConsoleUpdateParameter: UTF8String;
  var TrackerList: TTrackerList): boolean;
var
  i: integer;
begin
  //Decode the '-Ux' x is number [0..4]

  //verify string content.
  Result := (Pos('-U', ConsoleUpdateParameter) = 1) and
    (length(ConsoleUpdateParameter) = 3);

  if Result then
  begin
    //get the number
    Result := TryStrToInt(ConsoleUpdateParameter[3], i);
    if Result then
    begin

      //check if it is within range
      Result := (i >= Ord(low(TTrackerListOrder))) and
        (i <= Ord(high(TTrackerListOrder)));

      if Result then
        TrackerList.TrackerListOrderForUpdatedTorrent := TTrackerListOrder(i);

    end;
  end;

  if not Result then
  begin
    TrackerList.LogStringList.Add('ERROR: can not decode update parameter -U : ' +
      ConsoleUpdateParameter);
  end;
end;

function TrackerURLWithAnnounce(const TrackerURL: UTF8String): boolean;
const
  ANNOUNCE_STRING: string = '/announce';
  ANNOUNCE_PHP_STRING: string = '/announce.php';
begin
  //TrackerURL must end with ANNOUNCE_STRING
  Result := (RightStr(TrackerURL, length(ANNOUNCE_STRING)) = ANNOUNCE_STRING) or
    (RightStr(TrackerURL, length(ANNOUNCE_PHP_STRING)) = ANNOUNCE_PHP_STRING);

end;

function TrackerDependsOnSkipAnnounceCheck(const TrackerURL: UTF8String): boolean;
begin
  Result := ValidTrackerURL(TrackerURL) and (not WebTorrentTrackerURL(TrackerURL)) and
    (not TrackerURLWithAnnounce(TrackerURL));
end;

end.
