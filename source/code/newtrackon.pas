// SPDX-License-Identifier: MIT
unit newtrackon;

{
Use api from newtrackon to get tracker list that are working or not.
see: https://newtrackon.com/
}
{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils;

type


  { TNewTrackon }

  //All the type of tracker list.
  TNewTrackon_List = (
    ntl_URL_All,//< Download from internet
    ntl_URL_Live,//< Download from internet
    ntl_URL_Stable,//< Download from internet
    ntl_URL_UDP,//< Download from internet
    ntl_URL_HTTP,//< Download from internet
    ntl_CREATE_DEAD//< ntl_CREATE_DEAD is NOT download but created by comparing between tracker list
    );

  TNewTrackon = class
  private
    FTRackerList: array [TNewTrackon_List] of TStringList;
    FBaseURL: string;

    procedure ClearTrackerLists;
    function DownloadTracker(NewTrackon_List: TNewTrackon_List): boolean;
  public
    //Folder URL of the API. Only changed to test a failing download.
    property BaseURL: string read FBaseURL write FBaseURL;

    //TrackerList_Dead = TrackerList_All - TrackerList_Live. Called after every download.
    procedure CreateTrackerList_Dead;

    // all known trackers, dead or alive
    property TrackerList_All: TStringList read FTRackerList[ntl_URL_All];

    // currently active and responding trackers.
    property TrackerList_Live: TStringList read FTrackerList[ntl_URL_Live];

    // trackers that have an uptime of equal or more than 95%.
    property TrackerList_Stable: TStringList read FTrackerList[ntl_URL_Stable];

    // stable UDP trackers.
    property TrackerList_Udp: TStringList read FTrackerList[ntl_URL_UDP];

    // stable HTTP/HTTPS trackers.
    property TrackerList_Http: TStringList read FTrackerList[ntl_URL_HTTP];

    // trackers that no longer present in 'live' list
    property TrackerList_Dead: TStringList read FTrackerList[ntl_CREATE_DEAD];

    //Download all the types the trackers via API
    function DownloadEverything: boolean;

    //Download only three types of the trackers via API
    function Download_All_Live_Stable: boolean;

    //Submit tracker to newTrackon via http POST
    function SubmitTrackers(TrackerList: TStringList;
      out TrackersSendCount: integer): boolean;

    //create/destroy class object
    constructor Create;
    destructor Destroy; override;
  end;



implementation

uses fphttpclient, LazUTF8, torrent_miscellaneous, httpdefs;

const
  //Prevent the UI from freezing indefinitely on a stalled/unresponsive server
  HTTP_CONNECT_TIMEOUT_MS = 10000;
  HTTP_IO_TIMEOUT_MS = 15000;

  BASE_URL = 'https://newtrackon.com/api/';

  API_NAME: array [TNewTrackon_List] of string =
    (//Warning: the API names must be in the same order as TNewTrackon_List
    'all',
    'live',
    'stable',
    'udp',
    'http',
    ''//there is no dead tracker list api
    );

{ TNewTrackon }

procedure TNewTrackon.ClearTrackerLists;
var
  i: TNewTrackon_List;
begin
  for i in TNewTrackon_List do
    FTrackerList[i].Clear;
end;

procedure TNewTrackon.CreateTrackerList_Dead;
begin
  //FTrackerList_Dead = FTrackerList_All - FTrackerList_Live;
  TrackerList_Dead.Assign(TrackerList_All);
  RemoveTrackersFromList(TrackerList_Live, TrackerList_Dead);
end;

function TNewTrackon.DownloadTracker(NewTrackon_List: TNewTrackon_List): boolean;
var
  HTTPClient: TFPHTTPClient;
begin

  try
    //there is no Dead tracker list to be downloaded. so it can be skip
    if NewTrackon_List <> ntl_CREATE_DEAD then
    begin
      HTTPClient := TFPHTTPClient.Create(nil);
      try
        HTTPClient.ConnectTimeout := HTTP_CONNECT_TIMEOUT_MS;
        HTTPClient.IOTimeout := HTTP_IO_TIMEOUT_MS;

        //download via URL and put the data in the TrackerList
        //will create exception if something is wrong
        FTRackerList[NewTrackon_List].Text :=
          HTTPClient.Get(FBaseURL + API_NAME[NewTrackon_List]);
      finally
        HTTPClient.Free;
      end;
    end;

    Result := True;
  except
    //No OpenSSL or web server is down
    FTrackerList[NewTrackon_List].Clear;
    Result := False;
  end;

  //Clean up the tracker list just downloaded
  SanitizeTrackerList(FTRackerList[NewTrackon_List]);
end;

function TNewTrackon.DownloadEverything: boolean;
var
  i: TNewTrackon_List;
begin
  //download all the list one by one
  for i in TNewTrackon_List do
  begin
    Result := DownloadTracker(i);
    if not Result then
    begin
      ClearTrackerLists;
      Exit;
    end;
  end;

  CreateTrackerList_Dead;
end;

function TNewTrackon.Download_All_Live_Stable: boolean;
begin
  Result := DownloadTracker(ntl_URL_All);
  if Result then
  begin
    Result := DownloadTracker(ntl_URL_Stable);
    if Result then
    begin
      Result := DownloadTracker(ntl_URL_Live);
    end;
  end;

  if Result then
    CreateTrackerList_Dead
  else
    ClearTrackerLists;
end;

function TNewTrackon.SubmitTrackers(TrackerList: TStringList;
  out TrackersSendCount: integer): boolean;
var
  TrackerListToBeSend: TStringList;
  FormData: string;
  Trackers: string;
  HTTPS: TFPHTTPClient;
  Separator: string;

begin
  TrackersSendCount := 0;

  //Must always first download the ALL tracker list if not already downloaded.
  //To make sure it is always checking agains the most recent list
  Result := DownloadTracker(ntl_URL_All);

  if Result then
  begin
    HTTPS := TFPHTTPClient.Create(nil);
    HTTPS.ConnectTimeout := HTTP_CONNECT_TIMEOUT_MS;
    HTTPS.IOTimeout := HTTP_IO_TIMEOUT_MS;
    TrackerListToBeSend := TStringList.Create;
    try
      TrackerListToBeSend.Assign(TrackerList);

      //remove all duplicate trackers before sending,
      RemoveTrackersFromList(TrackerList_All, TrackerListToBeSend);

      //Give information back about how many unique tracker URL is send.
      TrackersSendCount := TrackerListToBeSend.Count;

      if TrackersSendCount > 0 then
      begin

        //this is the 'key'
        FormData := 'new_trackers=';

        //This is the 'values' all separated with one space '+'
        Separator := '';
        for Trackers in TrackerListToBeSend do
        begin
          FormData := FormData + Separator + HTTPEncode(Trackers);
          if Separator = '' then
            Separator := '+';
        end;

        try
          HTTPS.FormPost(FBaseURL + 'add', FormData);

          //Check the response must be 204
          Result := HTTPS.ResponseStatusCode = 204;
        except
          //No OpenSSL or web server is down
          Result := False;
        end;
      end;

    finally
      TrackerListToBeSend.Free;
      HTTPS.Free;
    end;
  end;
end;

constructor TNewTrackon.Create;
var
  i: TNewTrackon_List;
begin
  FBaseURL := BASE_URL;

  //Create all the TStringList
  for i in TNewTrackon_List do
  begin
    FTrackerList[i] := TStringList.Create;
    FTrackerList[i].Duplicates := dupIgnore;
  end;
end;

destructor TNewTrackon.Destroy;
var
  i: TNewTrackon_List;
begin
  //Release all the TStringList
  for i in TNewTrackon_List do
  begin
    FTrackerList[i].Free;
  end;

  inherited Destroy;
end;


end.
