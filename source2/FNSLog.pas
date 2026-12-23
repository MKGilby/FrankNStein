{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSLog;

{$mode delphi}{$H+}

interface

uses
  SysUtils, EventLog;

type
  TFNSLogLevel = (llAll, llDebug, llStatus, llWarning, llError, llNone);

  { TFNSLogger }

  TFNSLogger = class
  private
    fEventLog: TEventLog;
    fMinLevel: TFNSLogLevel;
    fConsoleOutput: Boolean;
    procedure WriteEntry(ALevel: TFNSLogLevel; AEventType: TEventType;
      const AMsg, ALocation: string);
  public
    constructor Create(const AFileName: string = '');
    destructor Destroy; override;

    procedure LogDebug(const AMsg: string; const ALocation: string = '');
    procedure LogStatus(const AMsg: string; const ALocation: string = '');
    procedure LogWarning(const AMsg: string; const ALocation: string = '');
    procedure LogError(const AMsg: string; const ALocation: string = '');

    property MinLevel: TFNSLogLevel read fMinLevel write fMinLevel;
    property ConsoleOutput: Boolean read fConsoleOutput write fConsoleOutput;
  end;

var
  Log: TFNSLogger;

implementation

uses
  Classes;

{ TFNSLogger }

constructor TFNSLogger.Create(const AFileName: string);
var
  LogPath: string;
begin
  inherited Create;
  fMinLevel := llAll;
  fConsoleOutput := False;

  if AFileName <> '' then
    LogPath := AFileName
  else
    LogPath := ChangeFileExt(ParamStr(0), '.log');

  fEventLog := TEventLog.Create(nil);
  try
    fEventLog.LogType := ltFile;
    fEventLog.FileName := LogPath;
    fEventLog.AppendContent := False;
    fEventLog.TimeStampFormat := 'yyyy-mm-dd hh:nn:ss';
    fEventLog.Active := True;
  except
    // If log file cannot be opened (e.g., read-only directory), disable file logging gracefully.
    FreeAndNil(fEventLog);
  end;
end;

destructor TFNSLogger.Destroy;
begin
  if Assigned(fEventLog) then
  begin
    fEventLog.Active := False;
    FreeAndNil(fEventLog);
  end;
  inherited Destroy;
end;

procedure TFNSLogger.WriteEntry(ALevel: TFNSLogLevel; AEventType: TEventType;
  const AMsg, ALocation: string);
var
  Line: string;
begin
  if ALevel < fMinLevel then
    Exit;

  if ALocation <> '' then
    Line := Format('[%s] %s', [ALocation, AMsg])
  else
    Line := AMsg;

  if Assigned(fEventLog) and fEventLog.Active then
    fEventLog.Log(AEventType, Line);

  if fConsoleOutput then
    WriteLn(Line);
end;

procedure TFNSLogger.LogDebug(const AMsg: string; const ALocation: string);
begin
  WriteEntry(llDebug, etDebug, AMsg, ALocation);
end;

procedure TFNSLogger.LogStatus(const AMsg: string; const ALocation: string);
begin
  WriteEntry(llStatus, etInfo, AMsg, ALocation);
end;

procedure TFNSLogger.LogWarning(const AMsg: string; const ALocation: string);
begin
  WriteEntry(llWarning, etWarning, AMsg, ALocation);
end;

procedure TFNSLogger.LogError(const AMsg: string; const ALocation: string);
begin
  WriteEntry(llError, etError, AMsg, ALocation);
end;

initialization
  Log := TFNSLogger.Create;
  Log.LogStatus('Starting Frank N Stein Refurbished (ray4laz)', 'FNSLog');

finalization
  if Assigned(Log) then
  begin
    Log.LogStatus('Terminating application', 'FNSLog');
    FreeAndNil(Log);
  end;

end.
