unit WebsiteModulesSettings;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, httpsendthread;

type
    TProxyType = (ptDefault, ptDirect, ptHTTP, ptSOCKS4, ptSOCKS5);

  { TProxySettings }

  TProxySettings = class
  private
    FProxyHost: String;
    FProxyPassword: String;
    FProxyPort: String;
    FProxyType: TProxyType;
    FProxyUsername: String;
  published
    property ProxyType: TProxyType read FProxyType write FProxyType default ptDefault;
    property ProxyHost: String read FProxyHost write FProxyHost;
    property ProxyPort: String read FProxyPort write FProxyPort;
    property ProxyUsername: String read FProxyUsername write FProxyUsername;
    property ProxyPassword: String read FProxyPassword write FProxyPassword;
  end;

  { THTTPSettings }

  THTTPSettings = class
  private
    FCookies: String;
    FProxy: TProxySettings;
    FUserAgent: String;
  public
    constructor Create;
    destructor Destroy; override;
  published
    property Cookies: String read FCookies write FCookies;
    property UserAgent: String read FUserAgent write FUserAgent;
    property Proxy: TProxySettings read FProxy write FProxy;
  end;
  
  { TOverrideSettings }
  
  TOverrideSettings = class
  private
    FSaveToPath: String;
    FCustomDomain: String;
  public
    constructor Create;
    destructor Destroy; override;
  published
    property SaveToPath: String read FSaveToPath write FSaveToPath;
    property CustomDomain: String read FCustomDomain write FCustomDomain;
  end;

  { TWebsiteModuleSettings }

  TWebsiteModuleSettings = class
  private
    FEnabled: Boolean;
    FHTTP: THTTPSettings;
    FOverrideSettings: TOverrideSettings;
    FMaxConnectionLimit: Integer;
    FMaxTaskLimit: Integer;
    FMaxThreadPerTaskLimit: Integer;
    FUpdateListDirectoryPageNumber: Integer;
    FUpdateListNumberOfThread: Integer;
    FDefaultMaxConnectionsLimit: Integer;
    FDefaultStored: Boolean;
    procedure StoreDefault;
    procedure SetEnabled(AValue: Boolean);
    procedure SetMaxConnectionLimit(AValue: Integer);
  public
    ConnectionsQueue: THTTPQueue;
    constructor Create;
    destructor Destroy; override;
  published
    property Enabled: Boolean read FEnabled write SetEnabled default False;
    property MaxTaskLimit: Integer read FMaxTaskLimit write FMaxTaskLimit default 0;
    property MaxThreadPerTaskLimit: Integer read FMaxThreadPerTaskLimit write FMaxThreadPerTaskLimit default 0;
    property MaxConnectionLimit: Integer read FMaxConnectionLimit write SetMaxConnectionLimit default 0;
    property UpdateListNumberOfThread: Integer read FUpdateListNumberOfThread write FUpdateListNumberOfThread default 0;
    property UpdateListDirectoryPageNumber: Integer read FUpdateListDirectoryPageNumber write FUpdateListDirectoryPageNumber default 0;
    property HTTP: THTTPSettings read FHTTP write FHTTP;
    property OverrideSettings: TOverrideSettings read FOverrideSettings write FOverrideSettings;
  end;

function CloneWebsiteModuleSettings(const ASettings: TWebsiteModuleSettings): TWebsiteModuleSettings;
procedure AssignWebsiteModuleSettings(const ASource, ADest: TWebsiteModuleSettings);

implementation

uses fpjson, fpjsonrtti;

{ deep copy of the whole settings object, used by the deferred (Apply gated)
  editing of the website settings in the options dialog }
function CloneWebsiteModuleSettings(const ASettings: TWebsiteModuleSettings): TWebsiteModuleSettings;
begin
  Result := TWebsiteModuleSettings.Create;
  AssignWebsiteModuleSettings(ASettings, Result);
end;

{ copies all published properties from ASource into ADest, the same way they
  are streamed to/from the settings file }
procedure AssignWebsiteModuleSettings(const ASource, ADest: TWebsiteModuleSettings);
var
  js: TJSONStreamer;
  jd: TJSONDeStreamer;
  jo: TJSONObject;
begin
  if (ASource = nil) or (ADest = nil) then Exit;
  js := TJSONStreamer.Create(nil);
  try
    jo := js.ObjectToJSON(ASource);
    try
      jd := TJSONDeStreamer.Create(nil);
      try
        jd.Options := jd.Options + [jdoIgnorePropertyErrors];
        jd.JSONToObject(jo, ADest);
      finally
        jd.Free;
      end;
    finally
      jo.Free;
    end;
  finally
    js.Free;
  end;
end;

{ THTTPSettings }

constructor THTTPSettings.Create;
begin
  Proxy:=TProxySettings.Create;
end;

destructor THTTPSettings.Destroy;
begin
  Proxy.Free;
  inherited Destroy;
end;

{ TOverrideSettings }

constructor TOverrideSettings.Create;
begin
  
end;

destructor TOverrideSettings.Destroy;
begin
  inherited Destroy;
end;

{ TWebsiteModuleSettings }

procedure TWebsiteModuleSettings.StoreDefault;
begin
  if FDefaultStored then Exit;
  if ConnectionsQueue = nil then Exit; // edit copies have no queue of their own
  FDefaultMaxConnectionsLimit := ConnectionsQueue.MaxConnections;
  FDefaultStored := True;
end;

procedure TWebsiteModuleSettings.SetEnabled(AValue: Boolean);
begin
  if FEnabled = AValue then Exit;
  FEnabled := AValue;
  if ConnectionsQueue = nil then Exit; // edit copies have no queue of their own
  if FEnabled then
  begin
    StoreDefault;
    if ConnectionsQueue.MaxConnections <> MaxConnectionLimit then
      ConnectionsQueue.MaxConnections := MaxConnectionLimit;
  end
  else
  begin
    if ConnectionsQueue.MaxConnections <> FDefaultMaxConnectionsLimit then
      ConnectionsQueue.MaxConnections := FDefaultMaxConnectionsLimit;
  end;
end;

procedure TWebsiteModuleSettings.SetMaxConnectionLimit(AValue: Integer);
begin
  if FMaxConnectionLimit = AValue then Exit;
  FMaxConnectionLimit := AValue;
  if FEnabled and (ConnectionsQueue <> nil) then
  begin
    StoreDefault;
    if ConnectionsQueue.MaxConnections <> MaxConnectionLimit then
      ConnectionsQueue.MaxConnections := MaxConnectionLimit;
  end;
end;

constructor TWebsiteModuleSettings.Create;
begin
  HTTP:=THTTPSettings.Create;
  OverrideSettings:=TOverrideSettings.Create;
  FEnabled := False;
  FDefaultStored := False;
end;

destructor TWebsiteModuleSettings.Destroy;
begin
  HTTP.Free;
  OverrideSettings.Free;
  inherited Destroy;
end;

end.

