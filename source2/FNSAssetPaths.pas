{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSAssetPaths;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes;

type
  { TAssetLocator }

  TAssetLocator = class
  private
    fSearchDirs: TStringList;
    function NormalizeRelPath(const ARelPath: string): string;
  public
    constructor Create;
    destructor Destroy; override;

    procedure AddDirectory(const ADir: string);
    function ResolvePath(const ARelPath: string): string;
    function AssetExists(const ARelPath: string): Boolean;
    function OpenStream(const ARelPath: string): TStream;
  end;

var
  Assets: TAssetLocator;

implementation

uses
  FNSLog;

{ TAssetLocator }

constructor TAssetLocator.Create;
begin
  inherited Create;
  fSearchDirs := TStringList.Create;
end;

destructor TAssetLocator.Destroy;
begin
  FreeAndNil(fSearchDirs);
  inherited Destroy;
end;

function TAssetLocator.NormalizeRelPath(const ARelPath: string): string;
begin
  Result := StringReplace(ARelPath, '\', PathDelim, [rfReplaceAll]);
  Result := StringReplace(Result, '/', PathDelim, [rfReplaceAll]);
end;

procedure TAssetLocator.AddDirectory(const ADir: string);
var
  FullDir: string;
begin
  if ADir = '' then
    Exit;
  if IsPathDelimiter(ADir, 1) or ((Length(ADir) >= 2) and (ADir[2] = ':')) then
    FullDir := ExpandFileName(ADir)
  else
    FullDir := ExpandFileName(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + NormalizeRelPath(ADir));

  FullDir := IncludeTrailingPathDelimiter(FullDir);
  if fSearchDirs.IndexOf(FullDir) < 0 then
  begin
    fSearchDirs.Add(FullDir);
    Log.LogStatus('Added asset directory: ' + FullDir, 'FNSAssetPaths');
  end;
end;

function TAssetLocator.ResolvePath(const ARelPath: string): string;
var
  I: Integer;
  Rel, Candidate: string;
begin
  Rel := NormalizeRelPath(ARelPath);
  for I := 0 to fSearchDirs.Count - 1 do
  begin
    Candidate := fSearchDirs[I] + Rel;
    if FileExists(Candidate) then
      Exit(Candidate);
  end;
  Result := '';
end;

function TAssetLocator.AssetExists(const ARelPath: string): Boolean;
begin
  Result := ResolvePath(ARelPath) <> '';
end;

function TAssetLocator.OpenStream(const ARelPath: string): TStream;
var
  FullPath: string;
begin
  FullPath := ResolvePath(ARelPath);
  if FullPath = '' then
  begin
    Log.LogError('Asset not found: ' + ARelPath, 'FNSAssetPaths');
    raise Exception.CreateFmt('Asset not found: %s', [ARelPath]);
  end;
  Result := TFileStream.Create(FullPath, fmOpenRead or fmShareDenyNone);
end;

initialization
  Assets := TAssetLocator.Create;

finalization
  FreeAndNil(Assets);

end.
