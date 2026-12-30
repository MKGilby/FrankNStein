{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSLog;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes;

type
  TFNSLogLevel = (llAll, llDebug, llStatus, llWarning, llError, llNone);

  { TFNSLogger }

  TFNSLogger = class
  private
    fStream: TFileStream;
    fMinLevel: TFNSLogLevel;
    fConsoleOutput: Boolean;
    procedure WriteEntry(ALevel: TFNSLogLevel; const ALevelTag, AMsg: string);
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

{ TFNSLogger }

constructor TFNSLogger.Create(const AFileName: string);
var
  LogPath: string;
begin
  inherited Create;
  fStream := nil;
  fMinLevel := llAll;
  fConsoleOutput := False;

  if AFileName <> '' then
    LogPath := AFileName
  else
    LogPath := ChangeFileExt(ParamStr(0), '.log');

  try
    fStream := TFileStream.Create(LogPath, fmCreate or fmShareDenyWrite);
  except
    // If log file cannot be opened (e.g., read-only directory), disable file logging gracefully.
    FreeAndNil(fStream);
  end;
end;

destructor TFNSLogger.Destroy;
begin
  FreeAndNil(fStream);
  inherited Destroy;
end;

procedure TFNSLogger.WriteEntry(ALevel: TFNSLogLevel; const ALevelTag, AMsg: string);
var
  Line: UTF8String;
begin
  if ALevel < fMinLevel then
    Exit;

  Line := UTF8String(Format('%s %-5s %s%s', [
    FormatDateTime('yyyy-mm-dd hh:nn:ss', Now),
    ALevelTag,
    AMsg,
    LineEnding
  ]));

  if Assigned(fStream) then
    fStream.WriteBuffer(Line[1], Length(Line));

  if fConsoleOutput then
    System.Write(Line);
end;

procedure TFNSLogger.LogDebug(const AMsg: string; const ALocation: string);
begin
  WriteEntry(llDebug, 'DEBUG', AMsg);
end;

procedure TFNSLogger.LogStatus(const AMsg: string; const ALocation: string);
begin
  WriteEntry(llStatus, 'INFO', AMsg);
end;

procedure TFNSLogger.LogWarning(const AMsg: string; const ALocation: string);
begin
  WriteEntry(llWarning, 'WARN', AMsg);
end;

procedure TFNSLogger.LogError(const AMsg: string; const ALocation: string);
begin
  WriteEntry(llError, 'ERROR', AMsg);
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
