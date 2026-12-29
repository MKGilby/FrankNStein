{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSFont;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Generics.Collections, raylib;

const
  mjLeft = 0;
  mjCenter = 1;
  mjRight = 2;

type
  TCharBox = record
    Left: Integer;
    Top: Integer;
    Width: Integer;
    Height: Integer;
  end;

  { TBitmapFontSheet }

  TBitmapFontSheet = class
  private
    fTexture: TTexture2D;
    fLoaded: Boolean;
    fCharBoxes: array[0..255] of TCharBox;
    fHeight: Integer;
    procedure LoadMetricsFromJSON(const AJsonRelPath: string);
  public
    constructor Create(const APngRelPath: string);
    destructor Destroy; override;

    function GetCharBox(ACode: Byte): TCharBox; inline;

    property Texture: TTexture2D read fTexture;
    property Height: Integer read fHeight;
  end;

  { TBitmapFont }

  TBitmapFont = class
  private
    fSheet: TBitmapFontSheet; // non-owning reference
    fColor: TColorB;
    fSpaceSpace: Integer;
    fLetterSpace: Integer;
    fExcludeRecolorChars: string;
    fName: string;
  public
    constructor Create(ASheet: TBitmapFontSheet; const AName: string;
      const AColor: TColorB; ASpaceSpace: Integer;
      const AExcludeRecolorChars: string = '');

    function TextWidth(const AText: string): Integer;
    procedure OutText(const AText: string; AX, AY: Integer; AAlign: Integer = mjLeft);

    property Color: TColorB read fColor write fColor;
    property SpaceSpace: Integer read fSpaceSpace write fSpaceSpace;
    property LetterSpace: Integer read fLetterSpace write fLetterSpace;
    property ExcludeRecolorChars: string read fExcludeRecolorChars write fExcludeRecolorChars;
    property Name: string read fName;
  end;

  { TBitmapFontList }

  TBitmapFontList = class
  private
    fOrdered: TObjectList<TBitmapFont>;
    fByName: TDictionary<string, TBitmapFont>;
    function GetFontByName(const AName: string): TBitmapFont;
    function GetFontByIndex(AIndex: Integer): TBitmapFont;
    function GetCount: Integer;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Add(AFont: TBitmapFont);
    procedure OutText(const AText: string; AX, AY: Integer; AAlign: Integer = mjLeft);

    property Fonts[const AName: string]: TBitmapFont read GetFontByName; default;
    property Items[AIndex: Integer]: TBitmapFont read GetFontByIndex;
    property Count: Integer read GetCount;
  end;

implementation

uses
  fpjson, jsonparser, FNSAssetPaths, FNSEngine, FNSLog;

{ TBitmapFontSheet }

constructor TBitmapFontSheet.Create(const APngRelPath: string);
var
  Data: TBytes;
  Ext: AnsiString;
  Img: TImage;
begin
  inherited Create;
  FillChar(fCharBoxes, SizeOf(fCharBoxes), 0);
  fLoaded := False;
  fHeight := 0;

  Data := Assets.LoadBytes(APngRelPath);
  if Length(Data) = 0 then
    raise Exception.CreateFmt('Font texture asset is empty: %s', [APngRelPath]);

  Ext := AnsiString(LowerCase(ExtractFileExt(APngRelPath)));
  Img := LoadImageFromMemory(PAnsiChar(Ext), @Data[0], Length(Data));
  if Img.data = nil then
    raise Exception.CreateFmt('Raylib failed to decode font image: %s', [APngRelPath]);
  try
    fTexture := LoadTextureFromImage(Img);
  finally
    UnloadImage(Img);
  end;

  if fTexture.id = 0 then
    raise Exception.CreateFmt('Raylib failed to upload font texture: %s', [APngRelPath]);

  SetTextureFilter(fTexture, TEXTURE_FILTER_POINT);
  fLoaded := True;
  fHeight := fTexture.height;

  LoadMetricsFromJSON(ChangeFileExt(APngRelPath, '.json'));
end;

destructor TBitmapFontSheet.Destroy;
begin
  if fLoaded and (fTexture.id <> 0) then
  begin
    UnloadTexture(fTexture);
    fLoaded := False;
  end;
  inherited Destroy;
end;

procedure TBitmapFontSheet.LoadMetricsFromJSON(const AJsonRelPath: string);
var
  Stream: TStream;
  Root, BoxesNode, Entry: TJSONData;
  BoxesArr: TJSONArray;
  Obj: TJSONObject;
  I, Code: Integer;
begin
  Stream := Assets.OpenStream(AJsonRelPath);
  try
    Root := GetJSON(Stream);
  finally
    Stream.Free;
  end;

  try
    BoxesNode := Root.FindPath('CharBoxes');
    if not (BoxesNode is TJSONArray) then
      raise Exception.CreateFmt('Invalid font JSON (missing CharBoxes array): %s', [AJsonRelPath]);

    BoxesArr := TJSONArray(BoxesNode);
    for I := 0 to BoxesArr.Count - 1 do
    begin
      Entry := BoxesArr.Items[I];
      if not (Entry is TJSONObject) then
        Continue;
      Obj := TJSONObject(Entry);
      Code := Obj.Get('AsciiCode', -1);
      if (Code >= 0) and (Code <= 255) then
      begin
        fCharBoxes[Code].Left := Obj.Get('Left', 0);
        fCharBoxes[Code].Top := Obj.Get('Top', 0);
        fCharBoxes[Code].Width := Obj.Get('Width', 0);
        fCharBoxes[Code].Height := Obj.Get('Height', 0);
        if fCharBoxes[Code].Top + fCharBoxes[Code].Height > fHeight then
          fHeight := fCharBoxes[Code].Top + fCharBoxes[Code].Height;
      end;
    end;
    Log.LogDebug(Format('Loaded %d glyph boxes from %s', [BoxesArr.Count, AJsonRelPath]), 'FNSFont');
  finally
    Root.Free;
  end;
end;

function TBitmapFontSheet.GetCharBox(ACode: Byte): TCharBox;
begin
  Result := fCharBoxes[ACode];
end;

{ TBitmapFont }

constructor TBitmapFont.Create(ASheet: TBitmapFontSheet; const AName: string;
  const AColor: TColorB; ASpaceSpace: Integer; const AExcludeRecolorChars: string);
begin
  inherited Create;
  fSheet := ASheet;
  fName := AName;
  fColor := AColor;
  fSpaceSpace := ASpaceSpace;
  fLetterSpace := 1;
  fExcludeRecolorChars := AExcludeRecolorChars;
end;

function TBitmapFont.TextWidth(const AText: string): Integer;
var
  I, W: Integer;
  Box: TCharBox;
begin
  if AText = '' then
    Exit(0);

  W := 0;
  for I := 1 to Length(AText) do
  begin
    if AText[I] = ' ' then
      Inc(W, fSpaceSpace)
    else
    begin
      Box := fSheet.GetCharBox(Ord(AText[I]));
      Inc(W, Box.Width + fLetterSpace);
    end;
  end;
  Result := W - fLetterSpace;
  if Result < 0 then
    Result := 0;
end;

procedure TBitmapFont.OutText(const AText: string; AX, AY: Integer; AAlign: Integer);
var
  I, DrawX: Integer;
  Ch: Char;
  Box: TCharBox;
  Tint: TColorB;
begin
  if AText = '' then
    Exit;

  DrawX := AX;
  case AAlign of
    mjCenter: DrawX := AX - (TextWidth(AText) div 2);
    mjRight:  DrawX := AX - TextWidth(AText);
  end;

  for I := 1 to Length(AText) do
  begin
    Ch := AText[I];
    if Ch = ' ' then
      Inc(DrawX, fSpaceSpace)
    else
    begin
      Box := fSheet.GetCharBox(Ord(Ch));
      if (Box.Width > 0) and (Box.Height > 0) then
      begin
        if (fExcludeRecolorChars <> '') and (Pos(Ch, fExcludeRecolorChars) > 0) then
          Tint := WHITE
        else
          Tint := fColor;

        DrawTextureRec(
          fSheet.Texture,
          MakeRect(Box.Left, Box.Top, Box.Width, Box.Height),
          MakeVec2(DrawX, AY + Box.Top),
          Tint
        );
      end;
      Inc(DrawX, Box.Width + fLetterSpace);
    end;
  end;
end;

{ TBitmapFontList }

constructor TBitmapFontList.Create;
begin
  inherited Create;
  fOrdered := TObjectList<TBitmapFont>.Create(True);
  fByName := TDictionary<string, TBitmapFont>.Create;
end;

destructor TBitmapFontList.Destroy;
begin
  FreeAndNil(fByName);
  FreeAndNil(fOrdered);
  inherited Destroy;
end;

procedure TBitmapFontList.Add(AFont: TBitmapFont);
begin
  fOrdered.Add(AFont);
  fByName.AddOrSetValue(AFont.Name, AFont);
end;

function TBitmapFontList.GetFontByName(const AName: string): TBitmapFont;
begin
  if not fByName.TryGetValue(AName, Result) then
    raise Exception.CreateFmt('Font not found: %s', [AName]);
end;

function TBitmapFontList.GetFontByIndex(AIndex: Integer): TBitmapFont;
begin
  Result := fOrdered[AIndex];
end;

function TBitmapFontList.GetCount: Integer;
begin
  Result := fOrdered.Count;
end;

procedure TBitmapFontList.OutText(const AText: string; AX, AY: Integer; AAlign: Integer);
var
  I, TotalW, ActiveIdx, DrawX: Integer;
  Ch: Char;
  CurFont: TBitmapFont;
begin
  if (fOrdered.Count = 0) or (AText = '') then
    Exit;

  TotalW := 0;
  ActiveIdx := 0;
  for I := 1 to Length(AText) do
  begin
    Ch := AText[I];
    if Ord(Ch) <= 15 then
    begin
      ActiveIdx := Ord(Ch);
      if ActiveIdx >= fOrdered.Count then
        ActiveIdx := fOrdered.Count - 1;
    end
    else
    begin
      CurFont := fOrdered[ActiveIdx];
      Inc(TotalW, CurFont.TextWidth(Ch) + CurFont.LetterSpace);
    end;
  end;
  if TotalW > 0 then
    Dec(TotalW, fOrdered[ActiveIdx].LetterSpace);

  DrawX := AX;
  case AAlign of
    mjCenter: DrawX := AX - (TotalW div 2);
    mjRight:  DrawX := AX - TotalW;
  end;

  ActiveIdx := 0;
  for I := 1 to Length(AText) do
  begin
    Ch := AText[I];
    if Ord(Ch) <= 15 then
    begin
      ActiveIdx := Ord(Ch);
      if ActiveIdx >= fOrdered.Count then
        ActiveIdx := fOrdered.Count - 1;
    end
    else
    begin
      CurFont := fOrdered[ActiveIdx];
      CurFont.OutText(Ch, DrawX, AY, mjLeft);
      Inc(DrawX, CurFont.TextWidth(Ch) + CurFont.LetterSpace);
    end;
  end;
end;

end.
