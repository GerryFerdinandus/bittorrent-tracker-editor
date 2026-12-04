// SPDX-License-Identifier: MIT
unit test_trackerlist_online;

{
  The classification of a tracker URL against the online tracker lists. No internet is needed.
}

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, trackerlist_online;

type

  { TTestTrackerListOnline }

  TTestTrackerListOnline = class(TTestCase)
  private
    FTrackerListOnline: TTrackerListOnline;
    FLive, FStable, FDead: TStringList;

    procedure CheckStatus(Expected: TTrackerListOnlineStatus; const TrackerURL: UTF8String);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure Test_Stable_Tracker;
    procedure Test_Live_Tracker_That_Is_Not_Stable_Is_Unstable;
    procedure Test_Dead_Tracker;
    procedure Test_Tracker_In_No_List_Is_Unknown;
    procedure Test_Stable_Has_Priority_Over_Live_And_Dead;
    procedure Test_Dead_Has_Priority_Over_Live;
    procedure Test_Empty_Lists_Give_Unknown;
    procedure Test_Missing_Lists_Give_Unknown_And_Do_Not_Crash;
    procedure Test_Only_A_Complete_URL_Matches;
    procedure Test_Status_To_String;
    procedure Test_Match_Is_Not_Case_Sensitive;
    procedure Test_Lookup_Does_Not_Sort_Or_Change_The_Lists;
    procedure Test_Tracker_Added_After_A_Lookup_Is_Found;
    procedure Test_Replaced_Content_Is_Seen_After_RebuildIndex;
    procedure Test_Many_Trackers_Keep_Their_Priority;
  end;

implementation

const
  URL_STABLE = 'udp://stable.test:6969/announce';
  URL_LIVE = 'udp://live.test:6969/announce';
  URL_DEAD = 'udp://dead.test:6969/announce';
  URL_UNKNOWN = 'udp://unknown.test:6969/announce';

procedure TTestTrackerListOnline.SetUp;
begin
  FLive := TStringList.Create;
  FStable := TStringList.Create;
  FDead := TStringList.Create;

  //The live list has all the trackers that are online, the stable ones too.
  FLive.Add(URL_STABLE);
  FLive.Add(URL_LIVE);
  FStable.Add(URL_STABLE);
  FDead.Add(URL_DEAD);

  FTrackerListOnline := TTrackerListOnline.Create;
  FTrackerListOnline.TrackerList_Live := FLive;
  FTrackerListOnline.TrackerList_Stable := FStable;
  FTrackerListOnline.TrackerList_Dead := FDead;
end;

procedure TTestTrackerListOnline.TearDown;
begin
  FTrackerListOnline.Free;
  FDead.Free;
  FStable.Free;
  FLive.Free;
end;

procedure TTestTrackerListOnline.CheckStatus(Expected: TTrackerListOnlineStatus;
  const TrackerURL: UTF8String);
begin
  CheckEquals(Ord(Expected), Ord(FTrackerListOnline.TrackerStatus(TrackerURL)),
    'Wrong status for ''' + TrackerURL + ''', expected ' +
    FTrackerListOnline.TrackerListOnlineStatusToString(Expected));
end;

procedure TTestTrackerListOnline.Test_Stable_Tracker;
begin
  CheckStatus(tos_stable, URL_STABLE);
end;

procedure TTestTrackerListOnline.Test_Live_Tracker_That_Is_Not_Stable_Is_Unstable;
begin
  CheckStatus(tos_live_but_unstable, URL_LIVE);
end;

procedure TTestTrackerListOnline.Test_Dead_Tracker;
begin
  CheckStatus(tos_dead, URL_DEAD);
end;

procedure TTestTrackerListOnline.Test_Tracker_In_No_List_Is_Unknown;
begin
  CheckStatus(tos_unknown, URL_UNKNOWN);
  CheckStatus(tos_unknown, '');
end;

procedure TTestTrackerListOnline.Test_Stable_Has_Priority_Over_Live_And_Dead;
begin
  //A stable tracker is also in the live list, and in this case also in the dead list
  FDead.Add(URL_STABLE);
  CheckStatus(tos_stable, URL_STABLE);
end;

procedure TTestTrackerListOnline.Test_Dead_Has_Priority_Over_Live;
begin
  FLive.Add(URL_DEAD);
  CheckStatus(tos_dead, URL_DEAD);
end;

procedure TTestTrackerListOnline.Test_Empty_Lists_Give_Unknown;
begin
  FLive.Clear;
  FStable.Clear;
  FDead.Clear;

  CheckStatus(tos_unknown, URL_STABLE);
  CheckStatus(tos_unknown, URL_LIVE);
  CheckStatus(tos_unknown, URL_DEAD);
end;

procedure TTestTrackerListOnline.Test_Missing_Lists_Give_Unknown_And_Do_Not_Crash;
begin
  //Before the first download the lists are not assigned
  FTrackerListOnline.TrackerList_Live := nil;
  FTrackerListOnline.TrackerList_Stable := nil;
  FTrackerListOnline.TrackerList_Dead := nil;
  CheckStatus(tos_unknown, URL_STABLE);

  //Only one list is assigned
  FTrackerListOnline.TrackerList_Dead := FDead;
  CheckStatus(tos_dead, URL_DEAD);
  CheckStatus(tos_unknown, URL_LIVE);
end;

procedure TTestTrackerListOnline.Test_Only_A_Complete_URL_Matches;
begin
  CheckStatus(tos_unknown, 'udp://stable.test:6969');
  CheckStatus(tos_unknown, URL_STABLE + '/');
  CheckStatus(tos_unknown, 'stable.test:6969/announce');
end;

procedure TTestTrackerListOnline.Test_Status_To_String;
begin
  CheckEquals('Stable', FTrackerListOnline.TrackerListOnlineStatusToString(tos_stable),
    'tos_stable');
  CheckEquals('Unstable',
    FTrackerListOnline.TrackerListOnlineStatusToString(tos_live_but_unstable),
    'tos_live_but_unstable');
  CheckEquals('Dead', FTrackerListOnline.TrackerListOnlineStatusToString(tos_dead),
    'tos_dead');
  CheckEquals('Unknown', FTrackerListOnline.TrackerListOnlineStatusToString(tos_unknown),
    'tos_unknown');
end;

procedure TTestTrackerListOnline.Test_Match_Is_Not_Case_Sensitive;
begin
  //The lists of TNewTrackon are not case sensitive, so the status is not either.
  CheckStatus(tos_stable, UpperCase(URL_STABLE));
  CheckStatus(tos_live_but_unstable, UpperCase(URL_LIVE));
  CheckStatus(tos_dead, UpperCase(URL_DEAD));
  CheckStatus(tos_unknown, UpperCase(URL_UNKNOWN));
end;

procedure TTestTrackerListOnline.Test_Lookup_Does_Not_Sort_Or_Change_The_Lists;
begin
  //StableTrackers is appended to the memo in the order of the download.
  FStable.Clear;
  FStable.Add('udp://z.test:6969/announce');
  FStable.Add('udp://a.test:6969/announce');
  FStable.Add('udp://m.test:6969/announce');

  CheckStatus(tos_stable, 'udp://m.test:6969/announce');
  CheckStatus(tos_unknown, URL_UNKNOWN);

  CheckEquals(3, FStable.Count, 'Stable count');
  CheckEquals('udp://z.test:6969/announce', FStable[0], 'Stable item 0');
  CheckEquals('udp://a.test:6969/announce', FStable[1], 'Stable item 1');
  CheckEquals('udp://m.test:6969/announce', FStable[2], 'Stable item 2');
  Check(not FStable.Sorted, 'The stable list must stay unsorted');
  CheckEquals(2, FLive.Count, 'Live count');
  CheckEquals(1, FDead.Count, 'Dead count');
end;

procedure TTestTrackerListOnline.Test_Tracker_Added_After_A_Lookup_Is_Found;
begin
  CheckStatus(tos_unknown, URL_UNKNOWN);

  FDead.Add(URL_UNKNOWN);
  CheckStatus(tos_dead, URL_UNKNOWN);

  FDead.Delete(FDead.IndexOf(URL_UNKNOWN));
  CheckStatus(tos_unknown, URL_UNKNOWN);
end;

procedure TTestTrackerListOnline.Test_Replaced_Content_Is_Seen_After_RebuildIndex;
begin
  CheckStatus(tos_stable, URL_STABLE);

  //Same count, other content: what a new download does.
  FStable.Clear;
  FStable.Add(URL_UNKNOWN);
  FTrackerListOnline.RebuildIndex;

  CheckStatus(tos_stable, URL_UNKNOWN);
  CheckStatus(tos_live_but_unstable, URL_STABLE);
end;

procedure TTestTrackerListOnline.Test_Many_Trackers_Keep_Their_Priority;
const
  COUNT = 2000;
var
  i: integer;
begin
  FLive.Clear;
  FStable.Clear;
  FDead.Clear;

  //Tracker i is in the lists as the table says. Every stable tracker is also live.
  //i mod 4 = 0: stable and live. 1: live only. 2: dead only. 3: dead and live.
  for i := 0 to COUNT - 1 do
  begin
    case i mod 4 of
      0:
      begin
        FStable.Add('udp://t' + IntToStr(i) + '.test:6969/announce');
        FLive.Add('udp://t' + IntToStr(i) + '.test:6969/announce');
      end;
      1: FLive.Add('udp://t' + IntToStr(i) + '.test:6969/announce');
      2: FDead.Add('udp://t' + IntToStr(i) + '.test:6969/announce');
      3:
      begin
        FDead.Add('udp://t' + IntToStr(i) + '.test:6969/announce');
        FLive.Add('udp://t' + IntToStr(i) + '.test:6969/announce');
      end;
    end;
  end;

  for i := 0 to COUNT - 1 do
  begin
    case i mod 4 of
      0: CheckStatus(tos_stable, 'udp://t' + IntToStr(i) + '.test:6969/announce');
      1: CheckStatus(tos_live_but_unstable, 'udp://t' + IntToStr(i) + '.test:6969/announce');
      else
        CheckStatus(tos_dead, 'udp://t' + IntToStr(i) + '.test:6969/announce');
    end;
  end;
  CheckStatus(tos_unknown, 'udp://t' + IntToStr(COUNT) + '.test:6969/announce');
end;

initialization
  RegisterTest(TTestTrackerListOnline);
end.
