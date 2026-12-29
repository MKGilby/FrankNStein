{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSAssetPaths;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Generics.Collections, zipper;

type
  { TAssetSource }

  TAssetSource = class abstract
  public
    function AssetExists(const ANormRelPath: string): Boolean; virtual; abstract;
    function OpenStream(const ANormRelPath: string): TStream; virtual; abstract;
    function ResolveDiskPath(const ANormRelPath: string): string; virtual;
  end;

  { TDirectoryAssetSource }

  TDirectoryAssetSource = class(TAssetSource)
  private
    fBaseDir: string;
  public
    constructor Create(const ABaseDir: string);
    function AssetExists(const ANormRelPath: string): Boolean; override;
    function OpenStream(const ANormRelPath: string): TStream; override;
    function ResolveDiskPath(const ANormRelPath: string): string; override;
  end;

  { TZipPakAssetSource }

  TZipPakAssetSource = class(TAssetSource)
  private
    fPakPath: string;
    fEntries: TDictionary<string, string>; // lowercase normalized '/' key -> exact zip entry name
    fActiveStream: TMemoryStream;
    procedure IndexEntries;
    procedure OnCreateOutStream(Sender: TObject; var AStream: TStream; AItem: TFullZipFileEntry);
    procedure OnDoneOutStream(Sender: TObject; var AStream: TStream; AItem: TFullZipFileEntry);
  public
    constructor Create(const APakPath: string);
    destructor Destroy; override;

    function AssetExists(const ANormRelPath: string): Boolean; override;
    function OpenStream(const ANormRelPath: string): TStream; override;

    property PakPath: string read fPakPath;
  end;

  { TAssetLocator }

  TAssetLocator = class
  private
    fSources: TObjectList<TAssetSource>;
    function NormalizeKey(const ARelPath: string): string;
    function ExpandRelativeToExe(const APath: string): string;
  public
    constructor Create;
    destructor Destroy; override;

    procedure AddDirectory(const ADir: string);
    function AddArchive(const APakFileName: string): Boolean;

    function ResolvePath(const ARelPath: string): string;
    function AssetExists(const ARelPath: string): Boolean;
    function OpenStream(const ARelPath: string): TStream;
    function LoadBytes(const ARelPath: string): TBytes;
  end;

var
  Assets: TAssetLocator;

implementation

uses
  FNSLog;

function NormalizeZipKey(const APath: string): string;
begin
  Result := LowerCase(StringReplace(APath, '\', '/', [rfReplaceAll]));
  while (Length(Result) > 0) and (Result[1] = '/') do
    Delete(Result, 1, 1);
end;

function ToPlatformPath(const ANormSlashPath: string): string;
begin
  Result := StringReplace(ANormSlashPath, '/', PathDelim, [rfReplaceAll]);
end;

{ TAssetSource }

function TAssetSource.ResolveDiskPath(const ANormRelPath: string): string;
begin
  Result := '';
end;

{ TDirectoryAssetSource }

constructor TDirectoryAssetSource.Create(const ABaseDir: string);
begin
  inherited Create;
  fBaseDir := IncludeTrailingPathDelimiter(ABaseDir);
end;

function TDirectoryAssetSource.ResolveDiskPath(const ANormRelPath: string): string;
var
  Candidate: string;
begin
  Candidate := fBaseDir + ToPlatformPath(ANormRelPath);
  if FileExists(Candidate) then
    Result := Candidate
  else
    Result := '';
end;

function TDirectoryAssetSource.AssetExists(const ANormRelPath: string): Boolean;
begin
  Result := ResolveDiskPath(ANormRelPath) <> '';
end;

function TDirectoryAssetSource.OpenStream(const ANormRelPath: string): TStream;
var
  FullPath: string;
begin
  FullPath := ResolveDiskPath(ANormRelPath);
  if FullPath <> '' then
    Result := TFileStream.Create(FullPath, fmOpenRead or fmShareDenyNone)
  else
    Result := nil;
end;

{ TZipPakAssetSource }

constructor TZipPakAssetSource.Create(const APakPath: string);
begin
  inherited Create;
  fPakPath := APakPath;
  fEntries := TDictionary<string, string>.Create;
  fActiveStream := nil;
  IndexEntries;
end;

destructor TZipPakAssetSource.Destroy;
begin
  FreeAndNil(fEntries);
  inherited Destroy;
end;

procedure TZipPakAssetSource.IndexEntries;
var
  Unzipper: TUnZipper;
  I: Integer;
  EntryName, Key: string;
begin
  fEntries.Clear;
  if not FileExists(fPakPath) then
    Exit;

  Unzipper := TUnZipper.Create;
  try
    Unzipper.FileName := fPakPath;
    Unzipper.Examine;
    for I := 0 to Unzipper.Entries.Count - 1 do
    begin
      if not Unzipper.Entries[I].IsDirectory then
      begin
        EntryName := Unzipper.Entries[I].ArchiveFileName;
        Key := NormalizeZipKey(EntryName);
        fEntries.AddOrSetValue(Key, EntryName);
      end;
    end;
    Log.LogStatus(Format('Mounted PAK archive "%s" (%d files)', [fPakPath, fEntries.Count]), 'FNSAssetPaths');
  finally
    Unzipper.Free;
  end;
end;

procedure TZipPakAssetSource.OnCreateOutStream(Sender: TObject; var AStream: TStream; AItem: TFullZipFileEntry);
begin
  AStream := fActiveStream;
end;

procedure TZipPakAssetSource.OnDoneOutStream(Sender: TObject; var AStream: TStream; AItem: TFullZipFileEntry);
begin
  // Caller owns fActiveStream; do not free it here.
  AStream := nil;
end;

function TZipPakAssetSource.AssetExists(const ANormRelPath: string): Boolean;
begin
  Result := fEntries.ContainsKey(NormalizeZipKey(ANormRelPath));
end;

function TZipPakAssetSource.OpenStream(const ANormRelPath: string): TStream;
var
  ExactEntry: string;
  Unzipper: TUnZipper;
  FilesToExtract: TStringList;
begin
  Result := nil;
  if not fEntries.TryGetValue(NormalizeZipKey(ANormRelPath), ExactEntry) then
    Exit;

  fActiveStream := TMemoryStream.Create;
  Unzipper := TUnZipper.Create;
  FilesToExtract := TStringList.Create;
  try
    try
      Unzipper.FileName := fPakPath;
      Unzipper.OnCreateStream := OnCreateOutStream;
      Unzipper.OnDoneStream := OnDoneOutStream;
      FilesToExtract.Add(ExactEntry);
      Unzipper.UnZipFiles(FilesToExtract);
      fActiveStream.Position := 0;
      Result := fActiveStream;
      fActiveStream := nil;
    except
      FreeAndNil(fActiveStream);
      raise;
    end;
  finally
    FilesToExtract.Free;
    Unzipper.Free;
  end;
end;

{ TAssetLocator }

constructor TAssetLocator.Create;
begin
  inherited Create;
  fSources := TObjectList<TAssetSource>.Create(True);
end;

destructor TAssetLocator.Destroy;
begin
  FreeAndNil(fSources);
  inherited Destroy;
end;

function TAssetLocator.NormalizeKey(const ARelPath: string): string;
begin
  Result := StringReplace(ARelPath, '\', '/', [rfReplaceAll]);
  while (Length(Result) > 0) and (Result[1] = '/') do
    Delete(Result, 1, 1);
end;

function TAssetLocator.ExpandRelativeToExe(const APath: string): string;
var
  CleanPath: string;
begin
  CleanPath := StringReplace(APath, '\', PathDelim, [rfReplaceAll]);
  CleanPath := StringReplace(CleanPath, '/', PathDelim, [rfReplaceAll]);
  if IsPathDelimiter(CleanPath, 1) or ((Length(CleanPath) >= 2) and (CleanPath[2] = ':')) then
    Result := ExpandFileName(CleanPath)
  else
    Result := ExpandFileName(IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + CleanPath);
end;

procedure TAssetLocator.AddDirectory(const ADir: string);
var
  FullDir: string;
begin
  if ADir = '' then
    Exit;
  FullDir := IncludeTrailingPathDelimiter(ExpandRelativeToExe(ADir));
  if DirectoryExists(FullDir) then
  begin
    fSources.Add(TDirectoryAssetSource.Create(FullDir));
    Log.LogStatus('Added asset directory: ' + FullDir, 'FNSAssetPaths');
  end;
end;

function TAssetLocator.AddArchive(const APakFileName: string): Boolean;
var
  FullPath: string;
begin
  Result := False;
  if APakFileName = '' then
    Exit;
  FullPath := ExpandRelativeToExe(APakFileName);
  if FileExists(FullPath) then
  begin
    fSources.Add(TZipPakAssetSource.Create(FullPath));
    Result := True;
  end
  else
    Log.LogDebug('PAK archive not present (skipped): ' + FullPath, 'FNSAssetPaths');
end;

function TAssetLocator.ResolvePath(const ARelPath: string): string;
var
  Norm: string;
  I: Integer;
begin
  Norm := NormalizeKey(ARelPath);
  for I := 0 to fSources.Count - 1 do
  begin
    Result := fSources[I].ResolveDiskPath(Norm);
    if Result <> '' then
      Exit;
  end;
  Result := '';
end;

function TAssetLocator.AssetExists(const ARelPath: string): Boolean;
var
  Norm: string;
  I: Integer;
begin
  Norm := NormalizeKey(ARelPath);
  for I := 0 to fSources.Count - 1 do
    if fSources[I].AssetExists(Norm) then
      Exit(True);
  Result := False;
end;

function TAssetLocator.OpenStream(const ARelPath: string): TStream;
var
  Norm: string;
  I: Integer;
begin
  Norm := NormalizeKey(ARelPath);
  for I := 0 to fSources.Count - 1 do
  begin
    Result := fSources[I].OpenStream(Norm);
    if Assigned(Result) then
      Exit;
  end;
  Log.LogError('Asset not found: ' + ARelPath, 'FNSAssetPaths');
  raise Exception.CreateFmt('Asset not found: %s', [ARelPath]);
end;

function TAssetLocator.LoadBytes(const ARelPath: string): TBytes;
var
  Stream: TStream;
begin
  Result := nil;
  Stream := OpenStream(ARelPath);
  try
    SetLength(Result, Stream.Size);
    if Stream.Size > 0 then
      Stream.ReadBuffer(Result[0], Stream.Size);
  finally
    Stream.Free;
  end;
end;

initialization
  Assets := TAssetLocator.Create;

finalization
  FreeAndNil(Assets);

end.
