{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSVMU;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes;

const
  VMU_FILENAME = 'FrankNStein.sav';
  MAX_SLOTS = 3;

type
  { TConfiguration }

  TConfiguration = class
  private
    fSoundVolume: Single;
    fMusicVolume: Single;
    fScalingQuality: Integer;
    fLastUsedSlot: Integer;
    procedure SetSoundVolume(AValue: Single);
    procedure SetMusicVolume(AValue: Single);
    procedure SetScalingQuality(AValue: Integer);
    procedure SetLastUsedSlot(AValue: Integer);
  public
    FullScreen: Boolean;

    constructor Create;

    property SoundVolume: Single read fSoundVolume write SetSoundVolume;
    property MusicVolume: Single read fMusicVolume write SetMusicVolume;
    property ScalingQuality: Integer read fScalingQuality write SetScalingQuality;
    property LastUsedSlot: Integer read fLastUsedSlot write SetLastUsedSlot;
  end;

  { TSaveSlot }

  TSaveSlot = class
  private
    fLastUsed: TDateTime;
    fLastPlayedMap: Integer;
    fMapCompleted: array of Boolean;
    function GetMapCompleted(AIndex: Integer): Boolean;
    procedure SetMapCompleted(AIndex: Integer; AValue: Boolean);
    function GetMapCount: Integer;
    procedure SetMapCount(AValue: Integer);
    function GetCompletedMapCount: Integer;
    procedure SetLastPlayedMap(AValue: Integer);
  public
    IsUsed: Boolean;

    constructor Create;
    procedure Clear;
    procedure UpdateLastUsed;

    property LastUsed: TDateTime read fLastUsed write fLastUsed;
    property LastPlayedMap: Integer read fLastPlayedMap write SetLastPlayedMap;
    property MapCompleted[AIndex: Integer]: Boolean read GetMapCompleted write SetMapCompleted;
    property MapCount: Integer read GetMapCount write SetMapCount;
    property CompletedMapCount: Integer read GetCompletedMapCount;
  end;

  { TVMU }

  TVMU = class
  private
    fFilePath: string;
    fConfig: TConfiguration;
    fSlots: array[0..MAX_SLOTS - 1] of TSaveSlot;
    function GetSlot(AIndex: Integer): TSaveSlot;
    procedure SetMapCount(AValue: Integer);
    function SerializeToJSON: UTF8String;
    procedure DeserializeFromJSON(const AJsonText: UTF8String);
    procedure ResetDefaults;
  public
    constructor Create(const AFilePath: string = '');
    destructor Destroy; override;

    procedure Save;
    function Load: Boolean;

    property Config: TConfiguration read fConfig;
    property Slots[AIndex: Integer]: TSaveSlot read GetSlot;
    property MapCount: Integer write SetMapCount;
    property FilePath: string read fFilePath;
  end;

implementation

uses
  fpjson, jsonparser, ZStream, BlowFish, sha1, FNSLog;

const
  SAVE_MAGIC: array[0..3] of AnsiChar = ('F', 'N', 'S', 'S');
  SAVE_FORMAT_VERSION: Byte = 1;
  SALT_SIZE = 16;
  // Application-specific key material (combined with per-save random salt)
  KEY_SECRET = 'FNS#Refurbished!2025-Raylib-VMU-Key#v1';
  MAC_SECRET = 'FNS#Refurbished!2025-Integrity-MAC#v1';

type
  TSaltBytes = array[0..SALT_SIZE - 1] of Byte;

function DeriveBlowfishKey(const ASalt: TSaltBytes): TSHA1Digest;
var
  Ctx: TSHA1Context;
  SecretAnsi: AnsiString;
begin
  SecretAnsi := KEY_SECRET;
  SHA1Init(Ctx);
  SHA1Update(Ctx, SecretAnsi[1], Length(SecretAnsi));
  SHA1Update(Ctx, ASalt[0], SizeOf(ASalt));
  SHA1Final(Ctx, Result);
end;

function ComputeSaveMAC(const AVersion: Byte; const ASalt: TSaltBytes;
  ACipherBuf: Pointer; ACipherLen: SizeInt): TSHA1Digest;
var
  Ctx: TSHA1Context;
  SecretAnsi: AnsiString;
begin
  SecretAnsi := MAC_SECRET;
  SHA1Init(Ctx);
  SHA1Update(Ctx, SecretAnsi[1], Length(SecretAnsi));
  SHA1Update(Ctx, SAVE_MAGIC[0], SizeOf(SAVE_MAGIC));
  SHA1Update(Ctx, AVersion, SizeOf(AVersion));
  SHA1Update(Ctx, ASalt[0], SizeOf(ASalt));
  if (ACipherBuf <> nil) and (ACipherLen > 0) then
    SHA1Update(Ctx, ACipherBuf^, ACipherLen);
  SHA1Final(Ctx, Result);
end;

procedure GenerateRandomSalt(out ASalt: TSaltBytes);
var
  I: Integer;
  Seed: QWord;
begin
  {$PUSH}{$Q-}{$R-}
  Seed := QWord(GetTickCount64) xor QWord(Round(Now * 86400000.0));
  for I := 0 to SALT_SIZE - 1 do
  begin
    Seed := Seed * QWord(6364136223846793005) + QWord(1442695040888963407);
    ASalt[I] := Byte((Seed shr 33) xor QWord(Random(256)));
  end;
  {$POP}
end;

{ TConfiguration }

constructor TConfiguration.Create;
begin
  inherited Create;
  fSoundVolume := 0.5;
  fMusicVolume := 0.5;
  FullScreen := False;
  fScalingQuality := 0;
  fLastUsedSlot := 0;
end;

procedure TConfiguration.SetSoundVolume(AValue: Single);
begin
  if (AValue >= 0.0) and (AValue <= 1.0) then
    fSoundVolume := AValue;
end;

procedure TConfiguration.SetMusicVolume(AValue: Single);
begin
  if (AValue >= 0.0) and (AValue <= 1.0) then
    fMusicVolume := AValue;
end;

procedure TConfiguration.SetScalingQuality(AValue: Integer);
begin
  if (AValue >= 0) and (AValue < 4) then
    fScalingQuality := AValue
  else
    fScalingQuality := 0;
end;

procedure TConfiguration.SetLastUsedSlot(AValue: Integer);
begin
  if (AValue >= 0) and (AValue < MAX_SLOTS) then
    fLastUsedSlot := AValue
  else
    fLastUsedSlot := 0;
end;

{ TSaveSlot }

constructor TSaveSlot.Create;
begin
  inherited Create;
  Clear;
end;

procedure TSaveSlot.Clear;
var
  I: Integer;
begin
  IsUsed := False;
  fLastUsed := Now;
  fLastPlayedMap := 0;
  for I := 0 to High(fMapCompleted) do
    fMapCompleted[I] := False;
end;

procedure TSaveSlot.UpdateLastUsed;
begin
  fLastUsed := Now;
end;

function TSaveSlot.GetMapCompleted(AIndex: Integer): Boolean;
begin
  if (AIndex >= 0) and (AIndex < Length(fMapCompleted)) then
    Result := fMapCompleted[AIndex]
  else
    Result := False;
end;

procedure TSaveSlot.SetMapCompleted(AIndex: Integer; AValue: Boolean);
begin
  if (AIndex >= 0) and (AIndex < Length(fMapCompleted)) then
    fMapCompleted[AIndex] := AValue;
end;

function TSaveSlot.GetMapCount: Integer;
begin
  Result := Length(fMapCompleted);
end;

procedure TSaveSlot.SetMapCount(AValue: Integer);
var
  OldLen, I: Integer;
begin
  if AValue < 0 then
    AValue := 0;
  OldLen := Length(fMapCompleted);
  if AValue <> OldLen then
  begin
    SetLength(fMapCompleted, AValue);
    for I := OldLen to AValue - 1 do
      fMapCompleted[I] := False;
  end;
  if (fLastPlayedMap >= AValue) and (AValue > 0) then
    fLastPlayedMap := AValue - 1
  else if AValue = 0 then
    fLastPlayedMap := 0;
end;

function TSaveSlot.GetCompletedMapCount: Integer;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to High(fMapCompleted) do
    if fMapCompleted[I] then
      Inc(Result);
end;

procedure TSaveSlot.SetLastPlayedMap(AValue: Integer);
begin
  if (AValue >= 0) and ((Length(fMapCompleted) = 0) or (AValue < Length(fMapCompleted))) then
    fLastPlayedMap := AValue
  else
    fLastPlayedMap := 0;
end;

{ TVMU }

constructor TVMU.Create(const AFilePath: string);
var
  I: Integer;
begin
  inherited Create;
  if AFilePath <> '' then
    fFilePath := AFilePath
  else
    fFilePath := IncludeTrailingPathDelimiter(ExtractFilePath(ParamStr(0))) + VMU_FILENAME;

  fConfig := TConfiguration.Create;
  for I := 0 to MAX_SLOTS - 1 do
    fSlots[I] := TSaveSlot.Create;

  if FileExists(fFilePath) then
  begin
    if not Load then
    begin
      Log.LogWarning('Save file could not be verified or loaded; using default state.', 'FNSVMU');
      ResetDefaults;
    end;
  end
  else
    Log.LogStatus('No existing save file found; starting fresh (' + fFilePath + ')', 'FNSVMU');
end;

destructor TVMU.Destroy;
var
  I: Integer;
begin
  try
    Save;
  except
    on E: Exception do
      Log.LogError('Failed to save VMU on shutdown: ' + E.Message, 'FNSVMU');
  end;

  for I := 0 to MAX_SLOTS - 1 do
    FreeAndNil(fSlots[I]);
  FreeAndNil(fConfig);
  inherited Destroy;
end;

procedure TVMU.ResetDefaults;
var
  I: Integer;
begin
  FreeAndNil(fConfig);
  fConfig := TConfiguration.Create;
  for I := 0 to MAX_SLOTS - 1 do
    fSlots[I].Clear;
end;

function TVMU.GetSlot(AIndex: Integer): TSaveSlot;
begin
  if (AIndex >= 0) and (AIndex < MAX_SLOTS) then
    Result := fSlots[AIndex]
  else
    raise Exception.CreateFmt('Invalid save slot index: %d', [AIndex]);
end;

procedure TVMU.SetMapCount(AValue: Integer);
var
  I: Integer;
begin
  for I := 0 to MAX_SLOTS - 1 do
    fSlots[I].MapCount := AValue;
end;

function TVMU.SerializeToJSON: UTF8String;
var
  Root, CfgObj, SlotObj: TJSONObject;
  SlotsArr, CompletedArr: TJSONArray;
  I, J: Integer;
begin
  Root := TJSONObject.Create;
  try
    Root.Add('Version', 1);

    CfgObj := TJSONObject.Create;
    CfgObj.Add('SoundVolume', fConfig.SoundVolume);
    CfgObj.Add('MusicVolume', fConfig.MusicVolume);
    CfgObj.Add('FullScreen', fConfig.FullScreen);
    CfgObj.Add('ScalingQuality', fConfig.ScalingQuality);
    CfgObj.Add('LastUsedSlot', fConfig.LastUsedSlot);
    Root.Add('Config', CfgObj);

    SlotsArr := TJSONArray.Create;
    for I := 0 to MAX_SLOTS - 1 do
    begin
      SlotObj := TJSONObject.Create;
      SlotObj.Add('IsUsed', fSlots[I].IsUsed);
      SlotObj.Add('LastUsed', Double(fSlots[I].LastUsed));
      SlotObj.Add('LastPlayedMap', fSlots[I].LastPlayedMap);

      CompletedArr := TJSONArray.Create;
      for J := 0 to fSlots[I].MapCount - 1 do
        CompletedArr.Add(fSlots[I].MapCompleted[J]);
      SlotObj.Add('MapCompleted', CompletedArr);

      SlotsArr.Add(SlotObj);
    end;
    Root.Add('Slots', SlotsArr);

    Result := UTF8String(Root.AsJSON);
  finally
    Root.Free;
  end;
end;

procedure TVMU.DeserializeFromJSON(const AJsonText: UTF8String);
var
  RootData, Node: TJSONData;
  RootObj, CfgObj, SlotObj: TJSONObject;
  SlotsArr, CompletedArr: TJSONArray;
  I, J: Integer;
begin
  RootData := GetJSON(string(AJsonText));
  try
    if not (RootData is TJSONObject) then
      raise Exception.Create('Invalid save payload structure.');
    RootObj := TJSONObject(RootData);

    Node := RootObj.Find('Config');
    if Node is TJSONObject then
    begin
      CfgObj := TJSONObject(Node);
      fConfig.SoundVolume := CfgObj.Get('SoundVolume', 0.5);
      fConfig.MusicVolume := CfgObj.Get('MusicVolume', 0.5);
      fConfig.FullScreen := CfgObj.Get('FullScreen', False);
      fConfig.ScalingQuality := CfgObj.Get('ScalingQuality', 0);
      fConfig.LastUsedSlot := CfgObj.Get('LastUsedSlot', 0);
    end;

    Node := RootObj.Find('Slots');
    if Node is TJSONArray then
    begin
      SlotsArr := TJSONArray(Node);
      for I := 0 to MAX_SLOTS - 1 do
      begin
        fSlots[I].Clear;
        if (I < SlotsArr.Count) and (SlotsArr.Items[I] is TJSONObject) then
        begin
          SlotObj := TJSONObject(SlotsArr.Items[I]);
          fSlots[I].IsUsed := SlotObj.Get('IsUsed', False);
          fSlots[I].LastUsed := TDateTime(SlotObj.Get('LastUsed', Double(Now)));

          Node := SlotObj.Find('MapCompleted');
          if Node is TJSONArray then
          begin
            CompletedArr := TJSONArray(Node);
            fSlots[I].MapCount := CompletedArr.Count;
            for J := 0 to CompletedArr.Count - 1 do
              fSlots[I].MapCompleted[J] := CompletedArr.Booleans[J];
          end;

          fSlots[I].LastPlayedMap := SlotObj.Get('LastPlayedMap', 0);
        end;
      end;
    end;
  finally
    RootData.Free;
  end;
end;

procedure TVMU.Save;
var
  JsonPayload: UTF8String;
  CompressedStream, EncryptedStream: TMemoryStream;
  CompStream: TCompressionStream;
  EncStream: TBlowFishEncryptStream;
  OutFile: TFileStream;
  Salt: TSaltBytes;
  KeyDigest, MacDigest: TSHA1Digest;
  BFKey: TBlowFishKey;
  PayloadLen: UInt32;
  TempPath: string;
begin
  JsonPayload := SerializeToJSON;
  FillChar(Salt, SizeOf(Salt), 0);
  GenerateRandomSalt(Salt);
  KeyDigest := DeriveBlowfishKey(Salt);
  FillChar(BFKey, SizeOf(BFKey), 0);
  Move(KeyDigest[0], BFKey[0], SizeOf(KeyDigest));

  CompressedStream := TMemoryStream.Create;
  EncryptedStream := TMemoryStream.Create;
  try
    // 1. Compress UTF-8 JSON payload using standard FPC ZStream
    CompStream := TCompressionStream.Create(clDefault, CompressedStream, False);
    try
      if Length(JsonPayload) > 0 then
        CompStream.WriteBuffer(JsonPayload[1], Length(JsonPayload));
    finally
      CompStream.Free;
    end;

    // 2. Encrypt length-prefixed compressed data using FPC BlowFish
    PayloadLen := UInt32(CompressedStream.Size);
    EncStream := TBlowFishEncryptStream.Create(BFKey, SizeOf(KeyDigest), EncryptedStream);
    try
      EncStream.WriteBuffer(PayloadLen, SizeOf(PayloadLen));
      if CompressedStream.Size > 0 then
      begin
        CompressedStream.Position := 0;
        EncStream.CopyFrom(CompressedStream, CompressedStream.Size);
      end;
      EncStream.Flush;
    finally
      EncStream.Free;
    end;

    // 3. Compute salted SHA-1 integrity MAC over header + salt + ciphertext
    MacDigest := ComputeSaveMAC(SAVE_FORMAT_VERSION, Salt,
      EncryptedStream.Memory, EncryptedStream.Size);

    // 4. Write atomically via temp file
    TempPath := fFilePath + '.tmp';
    OutFile := TFileStream.Create(TempPath, fmCreate);
    try
      OutFile.WriteBuffer(SAVE_MAGIC[0], SizeOf(SAVE_MAGIC));
      OutFile.WriteBuffer(SAVE_FORMAT_VERSION, SizeOf(SAVE_FORMAT_VERSION));
      OutFile.WriteBuffer(Salt[0], SizeOf(Salt));
      OutFile.WriteBuffer(MacDigest, SizeOf(MacDigest));
      if EncryptedStream.Size > 0 then
      begin
        EncryptedStream.Position := 0;
        OutFile.CopyFrom(EncryptedStream, EncryptedStream.Size);
      end;
    finally
      OutFile.Free;
    end;

    if FileExists(fFilePath) then
      DeleteFile(fFilePath);
    RenameFile(TempPath, fFilePath);
    Log.LogStatus('Saved protected VMU file: ' + fFilePath, 'FNSVMU');
  finally
    EncryptedStream.Free;
    CompressedStream.Free;
  end;
end;

function TVMU.Load: Boolean;
const
  HEADER_SIZE = SizeOf(SAVE_MAGIC) + SizeOf(Byte) + SizeOf(TSaltBytes) + SizeOf(TSHA1Digest);
var
  InFile: TFileStream;
  Magic: array[0..3] of AnsiChar;
  Ver: Byte;
  Salt: TSaltBytes;
  StoredMac, ExpectedMac, KeyDigest: TSHA1Digest;
  BFKey: TBlowFishKey;
  CipherStream, CompressedStream, PlainStream: TMemoryStream;
  DecStream: TBlowFishDecryptStream;
  DecompStream: TDecompressionStream;
  PayloadLen: UInt32;
  Buf: array[0..4095] of Byte;
  BytesRead: LongInt;
  JsonText: UTF8String;
begin
  Result := False;
  if not FileExists(fFilePath) then
    Exit;

  FillChar(Magic, SizeOf(Magic), 0);
  Ver := 0;
  FillChar(Salt, SizeOf(Salt), 0);
  FillChar(StoredMac, SizeOf(StoredMac), 0);
  PayloadLen := 0;
  FillChar(Buf, SizeOf(Buf), 0);
  JsonText := '';

  CipherStream := TMemoryStream.Create;
  CompressedStream := TMemoryStream.Create;
  PlainStream := TMemoryStream.Create;
  try
    try
      InFile := TFileStream.Create(fFilePath, fmOpenRead or fmShareDenyWrite);
      try
        if InFile.Size <= HEADER_SIZE then
        begin
          Log.LogWarning('Save file too small: ' + fFilePath, 'FNSVMU');
          Exit;
        end;

        InFile.ReadBuffer(Magic[0], SizeOf(Magic));
        if (Magic[0] <> SAVE_MAGIC[0]) or (Magic[1] <> SAVE_MAGIC[1]) or
           (Magic[2] <> SAVE_MAGIC[2]) or (Magic[3] <> SAVE_MAGIC[3]) then
        begin
          Log.LogWarning('Invalid save file header magic.', 'FNSVMU');
          Exit;
        end;

        InFile.ReadBuffer(Ver, SizeOf(Ver));
        if Ver <> SAVE_FORMAT_VERSION then
        begin
          Log.LogWarning(Format('Unsupported save file version: %d', [Ver]), 'FNSVMU');
          Exit;
        end;

        InFile.ReadBuffer(Salt[0], SizeOf(Salt));
        InFile.ReadBuffer(StoredMac, SizeOf(StoredMac));

        CipherStream.CopyFrom(InFile, InFile.Size - InFile.Position);
      finally
        InFile.Free;
      end;

      // Verify MAC BEFORE decrypting/decompressing
      ExpectedMac := ComputeSaveMAC(Ver, Salt, CipherStream.Memory, CipherStream.Size);
      if not SHA1Match(StoredMac, ExpectedMac) then
      begin
        Log.LogWarning('Save file integrity check failed (file was modified or corrupted)!', 'FNSVMU');
        Exit;
      end;

      // Decrypt with BlowFish
      KeyDigest := DeriveBlowfishKey(Salt);
      FillChar(BFKey, SizeOf(BFKey), 0);
      Move(KeyDigest[0], BFKey[0], SizeOf(KeyDigest));
      CipherStream.Position := 0;
      DecStream := TBlowFishDecryptStream.Create(BFKey, SizeOf(KeyDigest), CipherStream);
      try
        DecStream.ReadBuffer(PayloadLen, SizeOf(PayloadLen));
        if (PayloadLen = 0) or (PayloadLen > 4 * 1024 * 1024) then
        begin
          Log.LogWarning('Invalid decrypted save payload length.', 'FNSVMU');
          Exit;
        end;
        CompressedStream.CopyFrom(DecStream, PayloadLen);
      finally
        DecStream.Free;
      end;

      // Decompress with ZStream
      CompressedStream.Position := 0;
      DecompStream := TDecompressionStream.Create(CompressedStream, False);
      try
        repeat
          BytesRead := DecompStream.Read(Buf[0], SizeOf(Buf));
          if BytesRead > 0 then
            PlainStream.WriteBuffer(Buf[0], BytesRead);
        until BytesRead = 0;
      finally
        DecompStream.Free;
      end;

      SetLength(JsonText, PlainStream.Size);
      if PlainStream.Size > 0 then
      begin
        PlainStream.Position := 0;
        PlainStream.ReadBuffer(JsonText[1], PlainStream.Size);
      end;

      DeserializeFromJSON(JsonText);
      Log.LogStatus('Loaded and verified protected VMU file: ' + fFilePath, 'FNSVMU');
      Result := True;
    except
      on E: Exception do
      begin
        Log.LogWarning('Error reading save file: ' + E.Message, 'FNSVMU');
        Result := False;
      end;
    end;
  finally
    PlainStream.Free;
    CompressedStream.Free;
    CipherStream.Free;
  end;
end;

end.
