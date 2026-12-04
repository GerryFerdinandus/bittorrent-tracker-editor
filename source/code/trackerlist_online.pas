// SPDX-License-Identifier: MIT
unit trackerlist_online;

{
  Get the status of the TrackerURL by comparing with the 'online trackers database'
  These data are comming from https://newtrackon.com/
}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils;

type
  //What is the status of this tracker
  TTrackerListOnlineStatus = (
    tos_stable,            //< Most of the time present online
    tos_live_but_unstable, //< Is present online but unstable
    tos_dead,              //< Was alive but now is dead
    tos_unknown            //< not in the database present
    );

  { TTrackerListOnline }

  TTrackerListOnline = class
  private
    FTrackerList_Live, FTrackerList_Stable, FTrackerList_Dead: TStringList;

    //Sorted copy of the three lists with the status in Objects[], so a lookup is a binary
    //search and not three scans. The lists themselves are never changed or sorted.
    FIndex: TStringList;
    FIndexDirty: boolean;
    //Count of the three lists when the index was built. A safety net for a tracker that is
    //added or deleted without RebuildIndex.
    FIndexedLiveCount, FIndexedStableCount, FIndexedDeadCount: integer;

    procedure SetTrackerList_Live(AValue: TStringList);
    procedure SetTrackerList_Stable(AValue: TStringList);
    procedure SetTrackerList_Dead(AValue: TStringList);
    function IndexIsCurrent: boolean;
  public
    // currently active and responding trackers.
    property TrackerList_Live: TStringList read FTrackerList_Live
      write SetTrackerList_Live;

    // trackers that have an uptime of equal or more than 95%.
    property TrackerList_Stable: TStringList read FTrackerList_Stable
      write SetTrackerList_Stable;

    // trackers that no longer present in 'live' list
    property TrackerList_Dead: TStringList read FTrackerList_Dead
      write SetTrackerList_Dead;

    //Must be called after the content of one of the three lists was replaced (e.g. a new
    //download). Assigning a list does not need it.
    procedure RebuildIndex;

    //return the status of the TrackerURL
    function TrackerStatus(const TrackerURL: UTF8String): TTrackerListOnlineStatus;
    function TrackerListOnlineStatusToString(Value: TTrackerListOnlineStatus): string;

    constructor Create;
    destructor Destroy; override;
  end;


implementation

function ListCount(List: TStringList): integer;
begin
  if Assigned(List) then
    Result := List.Count
  else
    Result := 0;
end;

{ TTrackerListOnline }

constructor TTrackerListOnline.Create;
begin
  inherited Create;
  FIndex := TStringList.Create;
  //Tracker URLs are ASCII, so no locale compare is needed (it is slow).
  //Not case sensitive, like the default of the lists that are looked up.
  FIndex.CaseSensitive := False;
  FIndex.UseLocale := False;
  FIndex.Sorted := True;
  FIndexDirty := True;
end;

destructor TTrackerListOnline.Destroy;
begin
  FIndex.Free;
  inherited Destroy;
end;

procedure TTrackerListOnline.SetTrackerList_Live(AValue: TStringList);
begin
  FTrackerList_Live := AValue;
  FIndexDirty := True;
end;

procedure TTrackerListOnline.SetTrackerList_Stable(AValue: TStringList);
begin
  FTrackerList_Stable := AValue;
  FIndexDirty := True;
end;

procedure TTrackerListOnline.SetTrackerList_Dead(AValue: TStringList);
begin
  FTrackerList_Dead := AValue;
  FIndexDirty := True;
end;

function TTrackerListOnline.IndexIsCurrent: boolean;
begin
  Result := (not FIndexDirty) and (FIndexedLiveCount = ListCount(FTrackerList_Live)) and
    (FIndexedStableCount = ListCount(FTrackerList_Stable)) and
    (FIndexedDeadCount = ListCount(FTrackerList_Dead));
end;

procedure TTrackerListOnline.RebuildIndex;

  procedure AddList(List: TStringList; Status: TTrackerListOnlineStatus);
  var
    TrackerURL: UTF8String;
    Position: integer;
  begin
    if not Assigned(List) then
      Exit;
    for TrackerURL in List do
    begin
      //Not AddObject + dupIgnore: AddObject sets the object of the item that is already
      //there, so the last list would win.
      if not FIndex.Find(TrackerURL, Position) then
        FIndex.AddObject(TrackerURL, TObject(PtrInt(Ord(Status))));
    end;
  end;

begin
  FIndex.Clear;

  //A URL that is in more than one list keeps the status of the first list that is added,
  //so the order is the priority: stable, then dead, then live.
  AddList(FTrackerList_Stable, tos_stable);
  AddList(FTrackerList_Dead, tos_dead);
  //A tracker that is online but not in the stable list is marked as unstable.
  AddList(FTrackerList_Live, tos_live_but_unstable);

  FIndexedLiveCount := ListCount(FTrackerList_Live);
  FIndexedStableCount := ListCount(FTrackerList_Stable);
  FIndexedDeadCount := ListCount(FTrackerList_Dead);
  FIndexDirty := False;
end;

function TTrackerListOnline.TrackerStatus(
  const TrackerURL: UTF8String): TTrackerListOnlineStatus;
var
  i: integer;
begin
  if not IndexIsCurrent then
    RebuildIndex;

  if FIndex.Find(TrackerURL, i) then
    Result := TTrackerListOnlineStatus(PtrInt(FIndex.Objects[i]))
  else
    Result := tos_unknown;
end;

function TTrackerListOnline.TrackerListOnlineStatusToString(
  Value: TTrackerListOnlineStatus): string;
begin
  case Value of
    tos_stable: Result := 'Stable';
    tos_live_but_unstable: Result := 'Unstable';
    tos_dead: Result := 'Dead';
    tos_unknown: Result := 'Unknown';
    else
      begin
        Result := '';
        assert(False, 'Unknown TTrackerListOnlineStatus')
      end;
  end;
end;

end.
