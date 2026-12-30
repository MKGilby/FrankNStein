{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSShared;

{$mode delphi}{$H+}

interface

uses
  SysUtils, raylib, FNSEngine, FNSMedia, FNSVMU, FNSJsonMap, FNSAudio;

const
  LOGICAL_WINDOW_WIDTH = 256;
  LOGICAL_WINDOW_HEIGHT = 192;
  WINDOW_WIDTH = LOGICAL_WINDOW_WIDTH * 4;
  WINDOW_HEIGHT = LOGICAL_WINDOW_HEIGHT * 4;

  DEFAULT_COLORS: array[0..2, 0..2] of Byte = (
    (24, 36, 48),   // Main background color
    (48, 24, 36),   // Inactive slot background color
    (64, 36, 54)    // Active slot background color
  );

  MAP_WIDTH_IN_BLOCKS = 32;
  MAP_HEIGHT_IN_BLOCKS = 22;

  TILE_EMPTY = 0;
  TILE_WALL = 1;
  TILE_SPRING = 2;
  TILE_ICE = 3;
  TILE_ZAPPER = 4;
  TILE_MUD = 5;
  TILE_JUMPER = 6;
  TILE_POLE = 7;
  TILE_LEVER = 8;
  TILE_PIECE = 128;

  // Split the game loop elapsed time into this tiny fragment (in seconds).
  // Anything longer than this lets the player fall through walls.
  MAX_TIME_SLICE = 1 / 64;
  // If one game loop uses more than this time, consider it lag and skip it.
  MIN_LAG = 1.0;

  RES_BACK = -2;
  RES_TERMINATE = -1;
  RES_NONE = 0;
  RES_SUCCESS = 1;

var
  Engine: TGameEngine;
  MM: TMediaManager;
  VMU: TVMU;
  MapList: TMapList;
  Audio: TAudioManager;

function DefaultColor(AIndex: Integer; AAlpha: Byte = 255): TColorB; inline;
procedure LoadAssets;
procedure FreeAssets;

implementation

uses
  FNSLog;

function DefaultColor(AIndex: Integer; AAlpha: Byte): TColorB;
begin
  Result := MakeColor(
    DEFAULT_COLORS[AIndex, 0],
    DEFAULT_COLORS[AIndex, 1],
    DEFAULT_COLORS[AIndex, 2],
    AAlpha
  );
end;

procedure LoadAssets;
begin
  Log.LogStatus('Loading assets...', 'FNSShared');
  MM := TMediaManager.Create;

  Log.LogStatus('  Fonts...', 'FNSShared');
  MM.LoadFontSheet('cs_font.png', 'cs_font');
  MM.AddFontVariant('White',  'cs_font', MakeColor(255, 255, 255), 7, #128#129#130#131); // 0
  MM.AddFontVariant('Blue',   'cs_font', MakeColor(40, 128, 240),  7, #128#129#130#131); // 1
  MM.AddFontVariant('Green',  'cs_font', MakeColor(40, 240, 128),  7, #128#129#130#131); // 2
  MM.AddFontVariant('Yellow', 'cs_font', MakeColor(240, 128, 40),  7, #128#129#130#131); // 3
  MM.AddFontVariant('Pink',   'cs_font', MakeColor(240, 40, 128),  7, #128#129#130#131); // 4
  MM.AddFontVariant('Purple', 'cs_font', MakeColor(128, 40, 240),  7, #128#129#130#131); // 5
  MM.AddFontVariant('Lime',   'cs_font', MakeColor(128, 240, 40),  7, #128#129#130#131); // 6

  MM.LoadFontSheet('meterfont.png', 'meterfont');
  MM.AddFontVariant('Meter',       'meterfont', MakeColor(8, 8, 8),       3, '');
  MM.AddFontVariant('MeterShadow', 'meterfont', MakeColor(144, 144, 140), 3, '');

  Log.LogStatus('  Static textures...', 'FNSShared');
  MM.LoadTexture('logo.png', 'Logo');
  MM.LoadTexture('spectrum.png', 'Speccy');

  Log.LogStatus('  Sprite sheets and animations...', 'FNSShared');
  MM.LoadSpriteSheet('sprites.png', 'Sprites');
  MM.LoadSpriteSheet('msprites.png', 'MaskedSprites');
  MM.LoadSpriteSheet('shocking.png', 'Shocking');

  Log.LogStatus('  CPU images for map rendering...', 'FNSShared');
  MM.LoadCPUImage('backwall.png', 'Stones');
  MM.LoadCPUImage('tiles.png', 'Tiles');

  Log.LogStatus('  Maps metadata...', 'FNSShared');
  MapList := TMapList.Create;
  MapList.Load;

  Log.LogStatus('  Protected VMU...', 'FNSShared');
  VMU := TVMU.Create;
  VMU.MapCount := MapList.Count;

  Log.LogStatus('  Audio (Raylib + libopenmpt)...', 'FNSShared');
  Audio := TAudioManager.Create;
  Audio.MusicVolume := VMU.Config.MusicVolume;
  Audio.SoundVolume := VMU.Config.SoundVolume;
  Audio.LoadMusic('music' + PathDelim + 'rb_theme.mo3', 'Main', True);

  Log.LogStatus('Assets loaded.', 'FNSShared');
end;

procedure FreeAssets;
begin
  Log.LogStatus('Freeing assets...', 'FNSShared');
  if Assigned(Engine) then
  begin
    Engine.OnFrameUpdate := nil;
    Engine.OnDrawOverlay := nil;
  end;
  FreeAndNil(Audio);
  FreeAndNil(VMU);
  FreeAndNil(MapList);
  FreeAndNil(MM);
end;

end.
