{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSMedia;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Generics.Collections, raylib, FNSFont, FNSAnimation;

type
  { TMediaManager }

  TMediaManager = class
  private
    fFontSheets: TObjectDictionary<string, TBitmapFontSheet>;
    fFonts: TBitmapFontList;
    fTextures: TDictionary<string, TTexture2D>;
    fImages: TDictionary<string, TImage>;
    fAnimData: TObjectDictionary<string, TAnimationData>;
  public
    constructor Create;
    destructor Destroy; override;

    procedure LoadFontSheet(const APngRelPath, ASheetName: string);
    procedure AddFontVariant(const AFontName, ASheetName: string;
      const AColor: TColorB; ASpaceSpace: Integer;
      const AExcludeRecolorChars: string = '');

    procedure LoadTexture(const APngRelPath, AName: string);
    procedure LoadSpriteSheet(const APngRelPath, AName: string);
    procedure LoadCPUImage(const APngRelPath, AName: string);

    function GetTexture(const AName: string): TTexture2D;
    function GetCPUImage(const AName: string): TImage;
    function SpawnAnimation(const AAnimName: string): TAnimation;

    property Fonts: TBitmapFontList read fFonts;
  end;

implementation

uses
  FNSAssetPaths, FNSLog;

{ TMediaManager }

constructor TMediaManager.Create;
begin
  inherited Create;
  fFontSheets := TObjectDictionary<string, TBitmapFontSheet>.Create([doOwnsValues]);
  fFonts := TBitmapFontList.Create;
  fTextures := TDictionary<string, TTexture2D>.Create;
  fImages := TDictionary<string, TImage>.Create;
  fAnimData := TObjectDictionary<string, TAnimationData>.Create([doOwnsValues]);
end;

destructor TMediaManager.Destroy;
var
  Tex: TTexture2D;
  Img: TImage;
begin
  FreeAndNil(fAnimData);
  FreeAndNil(fFonts);
  FreeAndNil(fFontSheets);

  if Assigned(fTextures) then
  begin
    for Tex in fTextures.Values do
      if Tex.id <> 0 then
        UnloadTexture(Tex);
    FreeAndNil(fTextures);
  end;

  if Assigned(fImages) then
  begin
    for Img in fImages.Values do
      if Img.data <> nil then
        UnloadImage(Img);
    FreeAndNil(fImages);
  end;

  inherited Destroy;
end;

procedure TMediaManager.LoadFontSheet(const APngRelPath, ASheetName: string);
var
  Sheet: TBitmapFontSheet;
begin
  Sheet := TBitmapFontSheet.Create(APngRelPath);
  fFontSheets.AddOrSetValue(ASheetName, Sheet);
end;

procedure TMediaManager.AddFontVariant(const AFontName, ASheetName: string;
  const AColor: TColorB; ASpaceSpace: Integer; const AExcludeRecolorChars: string);
var
  Sheet: TBitmapFontSheet;
  FontObj: TBitmapFont;
begin
  if not fFontSheets.TryGetValue(ASheetName, Sheet) then
    raise Exception.CreateFmt('Font sheet not loaded: %s', [ASheetName]);
  FontObj := TBitmapFont.Create(Sheet, AFontName, AColor, ASpaceSpace, AExcludeRecolorChars);
  fFonts.Add(FontObj);
end;

procedure TMediaManager.LoadTexture(const APngRelPath, AName: string);
var
  Data: TBytes;
  Ext: AnsiString;
  Img: TImage;
  Tex, OldTex: TTexture2D;
begin
  Data := Assets.LoadBytes(APngRelPath);
  if Length(Data) = 0 then
    raise Exception.CreateFmt('Texture asset is empty: %s', [APngRelPath]);

  Ext := AnsiString(LowerCase(ExtractFileExt(APngRelPath)));
  Img := LoadImageFromMemory(PAnsiChar(Ext), @Data[0], Length(Data));
  if Img.data = nil then
    raise Exception.CreateFmt('Raylib failed to decode texture image: %s', [APngRelPath]);
  try
    Tex := LoadTextureFromImage(Img);
  finally
    UnloadImage(Img);
  end;

  if Tex.id = 0 then
    raise Exception.CreateFmt('Raylib failed to upload texture: %s', [APngRelPath]);

  SetTextureFilter(Tex, TEXTURE_FILTER_POINT);

  if fTextures.TryGetValue(AName, OldTex) and (OldTex.id <> 0) then
    UnloadTexture(OldTex);
  fTextures.AddOrSetValue(AName, Tex);
  Log.LogDebug(Format('Loaded texture "%s" (%dx%d)', [AName, Tex.width, Tex.height]), 'FNSMedia');
end;

procedure TMediaManager.LoadSpriteSheet(const APngRelPath, AName: string);
var
  Tex: TTexture2D;
  JsonRelPath: string;
begin
  LoadTexture(APngRelPath, AName);
  Tex := GetTexture(AName);
  JsonRelPath := ChangeFileExt(APngRelPath, '.json');
  if Assets.AssetExists(JsonRelPath) then
    LoadAnimationsFromJSON(JsonRelPath, Tex, fAnimData)
  else
    Log.LogWarning('No animation JSON found for sprite sheet: ' + APngRelPath, 'FNSMedia');
end;

procedure TMediaManager.LoadCPUImage(const APngRelPath, AName: string);
var
  Data: TBytes;
  Ext: AnsiString;
  Img, OldImg: TImage;
begin
  Data := Assets.LoadBytes(APngRelPath);
  if Length(Data) = 0 then
    raise Exception.CreateFmt('Image asset is empty: %s', [APngRelPath]);

  Ext := AnsiString(LowerCase(ExtractFileExt(APngRelPath)));
  Img := LoadImageFromMemory(PAnsiChar(Ext), @Data[0], Length(Data));
  if Img.data = nil then
    raise Exception.CreateFmt('Raylib failed to decode CPU image: %s', [APngRelPath]);
  ImageFormat(@Img, PIXELFORMAT_UNCOMPRESSED_R8G8B8A8);

  if fImages.TryGetValue(AName, OldImg) and (OldImg.data <> nil) then
    UnloadImage(OldImg);
  fImages.AddOrSetValue(AName, Img);
  Log.LogDebug(Format('Loaded CPU image "%s" (%dx%d)', [AName, Img.width, Img.height]), 'FNSMedia');
end;

function TMediaManager.GetTexture(const AName: string): TTexture2D;
begin
  if not fTextures.TryGetValue(AName, Result) then
    raise Exception.CreateFmt('Texture not found: %s', [AName]);
end;

function TMediaManager.GetCPUImage(const AName: string): TImage;
begin
  if not fImages.TryGetValue(AName, Result) then
    raise Exception.CreateFmt('CPU image not found: %s', [AName]);
end;

function TMediaManager.SpawnAnimation(const AAnimName: string): TAnimation;
var
  Data: TAnimationData;
begin
  if not fAnimData.TryGetValue(AAnimName, Data) then
    raise Exception.CreateFmt('Animation not found: %s', [AAnimName]);
  Result := TAnimation.Create(Data);
end;

end.
