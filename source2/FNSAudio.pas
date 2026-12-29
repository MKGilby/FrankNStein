{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSAudio;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Generics.Collections, raylib, FNSOpenMPT;

type
  { TTrackerMusic }

  TTrackerMusic = class
  private
    fModule: POpenMPTModule;
    fLooped: Boolean;
    fName: string;
  public
    constructor Create(const AName: string; const AData: TBytes; ALoop: Boolean = True);
    destructor Destroy; override;

    procedure Rewind;
    function RenderFrames(ABuffer: PSmallInt; ASampleRate, AFrameCount: Integer): Integer;

    property Name: string read fName;
    property Looped: Boolean read fLooped;
    property Valid: Boolean read fLooped;
  end;

  { TAudioManager }

  TAudioManager = class
  private
    fAudioReady: Boolean;
    fOpenMPTReady: Boolean;
    fStream: TAudioStream;
    fStreamLoaded: Boolean;
    fPcmBuffer: array of SmallInt;
    fMusics: TObjectDictionary<string, TTrackerMusic>;
    fSounds: TDictionary<string, TSound>;
    fCurrentMusic: TTrackerMusic; // non-owning reference into fMusics
    fMusicPlaying: Boolean;
    fMusicPaused: Boolean;
    fMusicVolume: Single;
    fSoundVolume: Single;
    procedure SetMusicVolume(AValue: Single);
    procedure SetSoundVolume(AValue: Single);
    procedure FillStreamBuffer;
  public
    constructor Create;
    destructor Destroy; override;

    procedure LoadMusic(const ARelPath, AName: string; ALoop: Boolean = True);
    procedure PlayMusic(const AName: string; ARestart: Boolean = True);
    procedure StopMusic;
    procedure PauseMusic;
    procedure ResumeMusic;

    procedure LoadSound(const ARelPath, AName: string);
    procedure PlaySound(const AName: string);

    procedure Update;

    property AudioReady: Boolean read fAudioReady;
    property OpenMPTReady: Boolean read fOpenMPTReady;
    property MusicPlaying: Boolean read fMusicPlaying;
    property MusicVolume: Single read fMusicVolume write SetMusicVolume;
    property SoundVolume: Single read fSoundVolume write SetSoundVolume;
  end;

implementation

uses
  FNSAssetPaths, FNSLog;

const
  MUSIC_SAMPLE_RATE = 44100;
  MUSIC_CHANNELS = 2;
  MUSIC_BITS = 16;
  MUSIC_BUFFER_FRAMES = 4096;

{ TTrackerMusic }

constructor TTrackerMusic.Create(const AName: string; const AData: TBytes; ALoop: Boolean);
var
  ErrCode: Integer;
begin
  inherited Create;
  fName := AName;
  fLooped := ALoop;
  fModule := nil;

  if (not IsOpenMPTLoaded) or (Length(AData) = 0) then
    Exit;

  ErrCode := 0;
  fModule := openmpt_module_create_from_memory2(
    @AData[0],
    PtrUInt(Length(AData)),
    nil, nil,
    nil, nil,
    @ErrCode, nil,
    nil
  );

  if fModule = nil then
  begin
    Log.LogError(Format('libopenmpt failed to load module "%s" (error %d)', [AName, ErrCode]), 'FNSAudio');
    Exit;
  end;

  if Assigned(openmpt_module_set_repeat_count) then
  begin
    if fLooped then
      openmpt_module_set_repeat_count(fModule, -1)
    else
      openmpt_module_set_repeat_count(fModule, 0);
  end;
end;

destructor TTrackerMusic.Destroy;
begin
  if (fModule <> nil) and Assigned(openmpt_module_destroy) then
  begin
    openmpt_module_destroy(fModule);
    fModule := nil;
  end;
  inherited Destroy;
end;

procedure TTrackerMusic.Rewind;
begin
  if (fModule <> nil) and Assigned(openmpt_module_set_position_seconds) then
    openmpt_module_set_position_seconds(fModule, 0.0);
end;

function TTrackerMusic.RenderFrames(ABuffer: PSmallInt; ASampleRate, AFrameCount: Integer): Integer;
begin
  if (fModule = nil) or (not IsOpenMPTLoaded) or (AFrameCount <= 0) then
    Exit(0);

  Result := Integer(openmpt_module_read_interleaved_stereo(
    fModule,
    ASampleRate,
    PtrUInt(AFrameCount),
    ABuffer
  ));
end;

{ TAudioManager }

constructor TAudioManager.Create;
begin
  inherited Create;
  fAudioReady := False;
  fOpenMPTReady := False;
  fStreamLoaded := False;
  fCurrentMusic := nil;
  fMusicPlaying := False;
  fMusicPaused := False;
  fMusicVolume := 0.5;
  fSoundVolume := 0.5;

  fMusics := TObjectDictionary<string, TTrackerMusic>.Create([doOwnsValues]);
  fSounds := TDictionary<string, TSound>.Create;
  SetLength(fPcmBuffer, MUSIC_BUFFER_FRAMES * MUSIC_CHANNELS);

  InitAudioDevice;
  fAudioReady := IsAudioDeviceReady;
  if not fAudioReady then
  begin
    Log.LogWarning('Raylib audio device could not be initialized.', 'FNSAudio');
    Exit;
  end;
  Log.LogStatus('Raylib audio device initialized.', 'FNSAudio');

  fOpenMPTReady := LoadOpenMPTLibrary;
  if fOpenMPTReady then
  begin
    SetAudioStreamBufferSizeDefault(MUSIC_BUFFER_FRAMES);
    fStream := LoadAudioStream(MUSIC_SAMPLE_RATE, MUSIC_BITS, MUSIC_CHANNELS);
    fStreamLoaded := IsAudioStreamValid(fStream);
    if fStreamLoaded then
      SetAudioStreamVolume(fStream, fMusicVolume)
    else
      Log.LogError('Failed to create Raylib AudioStream for libopenmpt.', 'FNSAudio');
  end;
end;

destructor TAudioManager.Destroy;
var
  Snd: TSound;
begin
  StopMusic;

  if fStreamLoaded then
  begin
    UnloadAudioStream(fStream);
    fStreamLoaded := False;
  end;

  FreeAndNil(fMusics);

  if Assigned(fSounds) then
  begin
    for Snd in fSounds.Values do
      UnloadSound(Snd);
    FreeAndNil(fSounds);
  end;

  if fAudioReady then
  begin
    CloseAudioDevice;
    fAudioReady := False;
    Log.LogStatus('Raylib audio device closed.', 'FNSAudio');
  end;

  inherited Destroy;
end;

procedure TAudioManager.SetMusicVolume(AValue: Single);
begin
  if AValue < 0.0 then AValue := 0.0;
  if AValue > 1.0 then AValue := 1.0;
  fMusicVolume := AValue;
  if fStreamLoaded then
    SetAudioStreamVolume(fStream, fMusicVolume);
end;

procedure TAudioManager.SetSoundVolume(AValue: Single);
var
  Snd: TSound;
begin
  if AValue < 0.0 then AValue := 0.0;
  if AValue > 1.0 then AValue := 1.0;
  fSoundVolume := AValue;
  if fAudioReady then
    for Snd in fSounds.Values do
      raylib.SetSoundVolume(Snd, fSoundVolume);
end;

procedure TAudioManager.LoadMusic(const ARelPath, AName: string; ALoop: Boolean);
var
  Data: TBytes;
  Track: TTrackerMusic;
begin
  if not fOpenMPTReady then
  begin
    Log.LogDebug('Skipping music load (libopenmpt not loaded): ' + ARelPath, 'FNSAudio');
    Exit;
  end;

  if not Assets.AssetExists(ARelPath) then
  begin
    Log.LogWarning('Music asset not found: ' + ARelPath, 'FNSAudio');
    Exit;
  end;

  Data := Assets.LoadBytes(ARelPath);
  Track := TTrackerMusic.Create(AName, Data, ALoop);
  if Track.fModule = nil then
  begin
    Track.Free;
    Exit;
  end;

  fMusics.AddOrSetValue(AName, Track);
  Log.LogStatus(Format('Loaded tracker music "%s" from %s (%d bytes)', [AName, ARelPath, Length(Data)]), 'FNSAudio');
end;

procedure TAudioManager.PlayMusic(const AName: string; ARestart: Boolean);
var
  Track: TTrackerMusic;
begin
  if (not fAudioReady) or (not fStreamLoaded) then
    Exit;

  if not fMusics.TryGetValue(AName, Track) then
  begin
    Log.LogWarning('Music track not loaded: ' + AName, 'FNSAudio');
    Exit;
  end;

  if (fCurrentMusic <> Track) or ARestart then
    Track.Rewind;

  fCurrentMusic := Track;
  fMusicPlaying := True;
  fMusicPaused := False;
  SetAudioStreamVolume(fStream, fMusicVolume);
  PlayAudioStream(fStream);
  FillStreamBuffer;
end;

procedure TAudioManager.StopMusic;
begin
  if fStreamLoaded and fMusicPlaying then
    StopAudioStream(fStream);
  fMusicPlaying := False;
  fMusicPaused := False;
  fCurrentMusic := nil;
end;

procedure TAudioManager.PauseMusic;
begin
  if fStreamLoaded and fMusicPlaying and (not fMusicPaused) then
  begin
    PauseAudioStream(fStream);
    fMusicPaused := True;
  end;
end;

procedure TAudioManager.ResumeMusic;
begin
  if fStreamLoaded and fMusicPlaying and fMusicPaused then
  begin
    ResumeAudioStream(fStream);
    fMusicPaused := False;
  end;
end;

procedure TAudioManager.LoadSound(const ARelPath, AName: string);
var
  Data: TBytes;
  Ext: AnsiString;
  Wav: TWave;
  Snd, OldSnd: TSound;
begin
  if not fAudioReady then
    Exit;

  if not Assets.AssetExists(ARelPath) then
  begin
    Log.LogWarning('Sound asset not found: ' + ARelPath, 'FNSAudio');
    Exit;
  end;

  Data := Assets.LoadBytes(ARelPath);
  if Length(Data) = 0 then
    Exit;

  Ext := AnsiString(LowerCase(ExtractFileExt(ARelPath)));
  Wav := LoadWaveFromMemory(PAnsiChar(Ext), @Data[0], Length(Data));
  if Wav.data = nil then
  begin
    Log.LogWarning('Raylib failed to decode sound: ' + ARelPath, 'FNSAudio');
    Exit;
  end;

  try
    Snd := LoadSoundFromWave(Wav);
  finally
    UnloadWave(Wav);
  end;

  raylib.SetSoundVolume(Snd, fSoundVolume);
  if fSounds.TryGetValue(AName, OldSnd) then
    UnloadSound(OldSnd);
  fSounds.AddOrSetValue(AName, Snd);
  Log.LogDebug(Format('Loaded sound "%s" from %s', [AName, ARelPath]), 'FNSAudio');
end;

procedure TAudioManager.PlaySound(const AName: string);
var
  Snd: TSound;
begin
  if not fAudioReady then
    Exit;
  if fSounds.TryGetValue(AName, Snd) then
    raylib.PlaySound(Snd);
end;

procedure TAudioManager.FillStreamBuffer;
var
  FramesRead: Integer;
begin
  if (not fStreamLoaded) or (not fMusicPlaying) or fMusicPaused or (fCurrentMusic = nil) then
    Exit;

  while IsAudioStreamProcessed(fStream) do
  begin
    FramesRead := fCurrentMusic.RenderFrames(@fPcmBuffer[0], MUSIC_SAMPLE_RATE, MUSIC_BUFFER_FRAMES);
    if FramesRead <= 0 then
    begin
      StopMusic;
      Exit;
    end;

    if FramesRead < MUSIC_BUFFER_FRAMES then
      FillChar(fPcmBuffer[FramesRead * MUSIC_CHANNELS],
        (MUSIC_BUFFER_FRAMES - FramesRead) * MUSIC_CHANNELS * SizeOf(SmallInt), 0);

    UpdateAudioStream(fStream, @fPcmBuffer[0], MUSIC_BUFFER_FRAMES);
  end;
end;

procedure TAudioManager.Update;
begin
  FillStreamBuffer;
end;

end.
