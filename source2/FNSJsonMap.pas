{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSJsonMap;

{$mode delphi}{$H+}

interface

uses
  SysUtils, Classes, Generics.Collections, raylib, FNSSpring;

type
  TMapMeta = record
    Index: Integer;
    FileName: string;
    Name: string;
    Author: string;
  end;

  { TMonsterData }

  TMonsterData = record
    Row: Integer;
    Left: Integer;
    Right: Integer;
    StartX: Integer;
    Speed: Double;
    AnimationIndex: Integer;
    class function Init(ARow, ALeft, ARight, AStart: Integer;
      ASpeed: Double; AAnimationIndex: Integer): TMonsterData; static;
  end;

  TMapType = (mtConstructing, mtInterim, mtCongratulations);
  TGameVersion = (gvOriginal, gvRebooted);

  { TTileMap }

  TTileMap = class
  private
    fWidth: Integer;
    fHeight: Integer;
    fOriginX: Integer;
    fOriginY: Integer;
    fTiles: array of Integer;
    function GetTile(AX, AY: Integer): Integer;
    procedure SetTile(AX, AY, AValue: Integer);
  public
    constructor Create(AWidth, AHeight: Integer; AOriginX: Integer = 0; AOriginY: Integer = 0);
    procedure Clear(AFillValue: Integer = 0);

    property Width: Integer read fWidth;
    property Height: Integer read fHeight;
    property OriginX: Integer read fOriginX write fOriginX;
    property OriginY: Integer read fOriginY write fOriginY;
    property Tiles[AX, AY: Integer]: Integer read GetTile write SetTile; default;
  end;

  { TJSONMap }

  TJSONMap = class
  private
    fName: string;
    fAuthor: string;
    fMapType: TMapType;
    fGameVersion: TGameVersion;
    fTileMap: TTileMap;
    fTexture: TTexture2D;
    fHasTexture: Boolean;
    fSprings: TSprings; // non-owning reference
    fMonsters: array of TMonsterData;

    procedure CreateTileMap;
    procedure FillBackWithStones(var ACanvas: TImage);
    procedure LoadOverlay(var ACanvas: TImage; const ABaseName: string);
    procedure LoadTiles(AJsonObj: TObject; var ACanvas: TImage);
    procedure LoadMonsters(AJsonObj: TObject);
    procedure LoadDecorations(AJsonObj: TObject; var ACanvas: TImage);
    function GetMonsterData(AIndex: Integer): TMonsterData;
    function GetMonsterCount: Integer;
  public
    constructor Create(AMapNo: Integer; ASprings: TSprings; AMetaDataOnly: Boolean = False);
    destructor Destroy; override;

    procedure Draw;

    property Name: string read fName;
    property Author: string read fAuthor;
    property MapType: TMapType read fMapType;
    property GameVersion: TGameVersion read fGameVersion;
    property TileMap: TTileMap read fTileMap;
    property MonsterData[AIndex: Integer]: TMonsterData read GetMonsterData;
    property MonsterCount: Integer read GetMonsterCount;
  end;

  { TMapList }

  TMapList = class
  private
    fItems: TList<TMapMeta>;
    function GetCount: Integer;
    function GetMapName(AIndex: Integer): string;
    function GetAuthor(AIndex: Integer): string;
    function GetMeta(AIndex: Integer): TMapMeta;
  public
    constructor Create;
    destructor Destroy; override;

    procedure Load;

    property Count: Integer read GetCount;
    property MapNames[AIndex: Integer]: string read GetMapName;
    property Authors[AIndex: Integer]: string read GetAuthor;
    property Items[AIndex: Integer]: TMapMeta read GetMeta; default;
  end;

implementation

uses
  Math, fpjson, jsonparser, FNSAssetPaths, FNSEngine, FNSShared, FNSLog;

function ReadNodeFloat(AObj: TJSONObject; const AKey: string; ADefault: Double = 0.0): Double;
var
  Node: TJSONData;
begin
  Node := AObj.Find(AKey);
  if (Node <> nil) and (Node.JSONType = jtNumber) then
    Result := Node.AsFloat
  else
    Result := ADefault;
end;

{ TMonsterData }

class function TMonsterData.Init(ARow, ALeft, ARight, AStart: Integer;
  ASpeed: Double; AAnimationIndex: Integer): TMonsterData;
begin
  Result.Row := ARow;
  Result.Left := ALeft;
  Result.Right := ARight;
  Result.StartX := AStart;
  Result.Speed := ASpeed;
  Result.AnimationIndex := AAnimationIndex;
end;

{ TTileMap }

constructor TTileMap.Create(AWidth, AHeight, AOriginX, AOriginY: Integer);
begin
  inherited Create;
  fWidth := AWidth;
  fHeight := AHeight;
  fOriginX := AOriginX;
  fOriginY := AOriginY;
  SetLength(fTiles, fWidth * fHeight);
  Clear(TILE_EMPTY);
end;

procedure TTileMap.Clear(AFillValue: Integer);
var
  I: Integer;
begin
  for I := 0 to High(fTiles) do
    fTiles[I] := AFillValue;
end;

function TTileMap.GetTile(AX, AY: Integer): Integer;
var
  IX, IY: Integer;
begin
  IX := AX - fOriginX;
  IY := AY - fOriginY;
  if (IX >= 0) and (IX < fWidth) and (IY >= 0) and (IY < fHeight) then
    Result := fTiles[IY * fWidth + IX]
  else
    Result := TILE_WALL;
end;

procedure TTileMap.SetTile(AX, AY, AValue: Integer);
var
  IX, IY: Integer;
begin
  IX := AX - fOriginX;
  IY := AY - fOriginY;
  if (IX >= 0) and (IX < fWidth) and (IY >= 0) and (IY < fHeight) then
    fTiles[IY * fWidth + IX] := AValue;
end;

{ TJSONMap }

constructor TJSONMap.Create(AMapNo: Integer; ASprings: TSprings; AMetaDataOnly: Boolean);
var
  RelPath: string;
  Stream: TStream;
  Root: TJSONData;
  Obj: TJSONObject;
  TypeStr, GameStr: string;
  Canvas: TImage;
  I: Integer;
begin
  inherited Create;
  fSprings := ASprings;
  fHasTexture := False;
  fTileMap := nil;
  SetLength(fMonsters, 0);

  RelPath := 'maps' + PathDelim + Format('%.2d.json', [AMapNo + 1]);
  Stream := Assets.OpenStream(RelPath);
  try
    Root := GetJSON(Stream);
  finally
    Stream.Free;
  end;

  try
    if not (Root is TJSONObject) then
      raise Exception.CreateFmt('Invalid map JSON root: %s', [RelPath]);
    Obj := TJSONObject(Root);

    TypeStr := UpperCase(Obj.Get('Type', 'Constructing'));
    if TypeStr = 'CONSTRUCTING' then
      fMapType := mtConstructing
    else if TypeStr = 'INTERIM' then
      fMapType := mtInterim
    else if TypeStr = 'CONGRATULATIONS' then
      fMapType := mtCongratulations
    else
      raise Exception.CreateFmt('Unknown map type: %s', [TypeStr]);

    GameStr := UpperCase(Obj.Get('Game', 'Original'));
    if GameStr = 'ORIGINAL' then
      fGameVersion := gvOriginal
    else if GameStr = 'REBOOTED' then
      fGameVersion := gvRebooted
    else
      raise Exception.CreateFmt('Unknown game version: %s', [GameStr]);

    fAuthor := Obj.Get('Author', 'N/A');
    fName := Obj.Get('Name', 'N/A');

    if not AMetaDataOnly then
    begin
      Canvas := GenImageColor(LOGICAL_WINDOW_WIDTH, LOGICAL_WINDOW_HEIGHT, MakeColor(0, 0, 0, 255));
      try
        ImageFormat(@Canvas, PIXELFORMAT_UNCOMPRESSED_R8G8B8A8);
        FillBackWithStones(Canvas);
        if fMapType = mtConstructing then
          LoadOverlay(Canvas, 'constr');

        CreateTileMap;
        if fMapType = mtConstructing then
        begin
          // Upper platform tiles matching the overlay graphics
          for I := 0 to 4 do
            fTileMap[I, 4] := TILE_WALL;
          for I := 8 to 25 do
            fTileMap[I, 4] := TILE_WALL;
        end;

        LoadTiles(Obj, Canvas);
        LoadMonsters(Obj);
        LoadDecorations(Obj, Canvas);

        fTexture := LoadTextureFromImage(Canvas);
        SetTextureFilter(fTexture, TEXTURE_FILTER_POINT);
        fHasTexture := (fTexture.id <> 0);
      finally
        UnloadImage(Canvas);
      end;
    end;
  finally
    Root.Free;
  end;
end;

destructor TJSONMap.Destroy;
begin
  if fHasTexture and (fTexture.id <> 0) then
  begin
    UnloadTexture(fTexture);
    fHasTexture := False;
  end;
  FreeAndNil(fTileMap);
  inherited Destroy;
end;

procedure TJSONMap.Draw;
begin
  if fHasTexture then
    Engine.DrawTextureAt(fTexture, 0, 0);
end;

procedure TJSONMap.CreateTileMap;
var
  I: Integer;
begin
  FreeAndNil(fTileMap);
  // Slightly larger tilemap covering one invisible wall tile border around play area
  fTileMap := TTileMap.Create(MAP_WIDTH_IN_BLOCKS + 2, MAP_HEIGHT_IN_BLOCKS + 2, -1, -1);

  for I := -1 to MAP_HEIGHT_IN_BLOCKS do
  begin
    fTileMap[-1, I] := TILE_WALL;
    fTileMap[MAP_WIDTH_IN_BLOCKS, I] := TILE_WALL;
  end;
  for I := 0 to MAP_WIDTH_IN_BLOCKS - 1 do
  begin
    fTileMap[I, -1] := TILE_WALL;
    fTileMap[I, MAP_HEIGHT_IN_BLOCKS] := TILE_WALL;
  end;

  if Assigned(fSprings) then
    fSprings.Clear;
end;

procedure TJSONMap.FillBackWithStones(var ACanvas: TImage);
const
  GRID_W = LOGICAL_WINDOW_WIDTH div 8;
  GRID_H = LOGICAL_WINDOW_HEIGHT div 8;
var
  Helper: array[0..GRID_W - 1, 0..GRID_H - 1] of Byte;
  Stones: array[0..3] of TImage;
  BaseStones: TImage;
  I, X, Y, Pick: Integer;
  Shade: Byte;

  function CheckSpace(AX, AY, AW, AH: Integer): Boolean;
  var
    IX, IY: Integer;
  begin
    if (AX < 0) or (AX + AW > GRID_W) or (AY < 0) or (AY + AH > GRID_H) then
      Exit(False);
    for IY := AY to AY + AH - 1 do
      for IX := AX to AX + AW - 1 do
        if Helper[IX, IY] <> 0 then
          Exit(False);
    Result := True;
  end;

  procedure FillSpace(AX, AY, AW, AH: Integer);
  var
    IX, IY: Integer;
  begin
    for IY := AY to AY + AH - 1 do
      for IX := AX to AX + AW - 1 do
        Helper[IX, IY] := 1;
  end;

  procedure BlitStone(AVariant, ASrcX, ASrcY, AW, AH, ADstX, ADstY: Integer);
  begin
    ImageDrawImageRec(
      @ACanvas,
      Stones[AVariant],
      MakeRect(ASrcX, ASrcY, AW, AH),
      MakeVec2(ADstX, ADstY),
      WHITE
    );
  end;

begin
  BaseStones := MM.GetCPUImage('Stones');
  for I := 0 to 3 do
  begin
    Stones[I] := ImageCopy(BaseStones);
    ImageFormat(@Stones[I], PIXELFORMAT_UNCOMPRESSED_R8G8B8A8);
    Shade := Byte(150 - I * 20);
    ImageColorTint(@Stones[I], MakeColor(Shade, Shade, Shade, 255));
  end;

  try
    FillChar(Helper, SizeOf(Helper), 0);

    for I := 0 to 30 do
    begin
      X := Random(GRID_W - 2);
      Y := Random(GRID_H - 2);
      if CheckSpace(X, Y, 3, 3) then
      begin
        FillSpace(X, Y, 3, 3);
        BlitStone(Random(4), 0, 0, 24, 24, X * 8, Y * 8);
      end;
    end;

    for Y := 0 to GRID_H - 1 do
      for X := 0 to GRID_W - 1 do
        while Helper[X, Y] = 0 do
        begin
          Pick := Random(12);
          case Pick of
            0, 1, 2:
              if CheckSpace(X, Y, 2, 2) then
              begin
                FillSpace(X, Y, 2, 2);
                BlitStone(Random(4), 24, 0, 16, 16, X * 8, Y * 8);
              end;
            3, 4, 5:
              if CheckSpace(X, Y, 2, 1) then
              begin
                FillSpace(X, Y, 2, 1);
                BlitStone(Random(4), 24, 16, 16, 8, X * 8, Y * 8);
              end;
            6, 7, 8:
              if CheckSpace(X, Y, 1, 2) then
              begin
                FillSpace(X, Y, 1, 2);
                BlitStone(Random(4), 40, 8, 8, 16, X * 8, Y * 8);
              end;
            9, 10:
              begin
                BlitStone(Random(4), 40, 0, 8, 8, X * 8, Y * 8);
                Helper[X, Y] := 1;
              end;
            11:
              if CheckSpace(X, Y, 3, 3) then
              begin
                FillSpace(X, Y, 3, 3);
                BlitStone(Random(4), 0, 0, 24, 24, X * 8, Y * 8);
              end;
          end;
        end;
  finally
    for I := 0 to 3 do
      UnloadImage(Stones[I]);
  end;
end;

procedure TJSONMap.LoadOverlay(var ACanvas: TImage; const ABaseName: string);
var
  RelPath: string;
  Data: TBytes;
  OvrImg: TImage;
begin
  if fGameVersion = gvOriginal then
    RelPath := Format('ovr_%s_org.png', [ABaseName])
  else
    RelPath := Format('ovr_%s_rbt.png', [ABaseName]);

  if not Assets.AssetExists(RelPath) then
  begin
    Log.LogWarning('Map overlay image not found: ' + RelPath, 'FNSJsonMap');
    Exit;
  end;

  Data := Assets.LoadBytes(RelPath);
  if Length(Data) = 0 then
    Exit;

  OvrImg := LoadImageFromMemory('.png', @Data[0], Length(Data));
  if OvrImg.data = nil then
    Exit;
  try
    ImageFormat(@OvrImg, PIXELFORMAT_UNCOMPRESSED_R8G8B8A8);
    ImageDrawImage(@ACanvas, OvrImg, 0, 0, WHITE);
  finally
    UnloadImage(OvrImg);
  end;
end;

procedure TJSONMap.LoadTiles(AJsonObj: TObject; var ACanvas: TImage);
const
  TILE_ORDER = 'xxx!()L></^|v{#}';
var
  Obj: TJSONObject;
  RowsNode: TJSONData;
  RowsArr: TJSONArray;
  TilesImg: TImage;
  WallTile, I, J, TileIdx: Integer;
  RowStr: string;
  Ch: Char;

  procedure DrawTile(ATileIdx, ACol, ARow: Integer);
  begin
    ImageDrawImageRec(
      @ACanvas,
      TilesImg,
      MakeRect(ATileIdx * 8, 0, 8, 8),
      MakeVec2(ACol * 8, ARow * 8),
      WHITE
    );
  end;

begin
  Obj := TJSONObject(AJsonObj);
  WallTile := Obj.Get('WallTileIndex', 0);
  TilesImg := MM.GetCPUImage('Tiles');

  RowsNode := Obj.Find('TileRows');
  if not (RowsNode is TJSONArray) then
    Exit;

  RowsArr := TJSONArray(RowsNode);
  for I := 0 to Min(RowsArr.Count - 1, MAP_HEIGHT_IN_BLOCKS - 1) do
  begin
    RowStr := RowsArr.Items[I].AsString;
    while Length(RowStr) < MAP_WIDTH_IN_BLOCKS do
      RowStr := RowStr + ' ';

    for J := 0 to MAP_WIDTH_IN_BLOCKS - 1 do
    begin
      Ch := RowStr[J + 1];
      case Ch of
        '-':
          begin
            fTileMap[J, I] := TILE_WALL;
            DrawTile(WallTile, J, I);
          end;
        'L', '>', '<', '/':
          begin
            fTileMap[J, I] := TILE_WALL;
            TileIdx := Pos(Ch, TILE_ORDER) - 1;
            DrawTile(TileIdx, J, I);
          end;
        '(', ')':
          begin
            fTileMap[J, I] := TILE_ICE;
            TileIdx := Pos(Ch, TILE_ORDER) - 1;
            DrawTile(TileIdx, J, I);
          end;
        '^', '|', 'v':
          begin
            fTileMap[J, I] := TILE_POLE;
            TileIdx := Pos(Ch, TILE_ORDER) - 1;
            DrawTile(TileIdx, J, I);
          end;
        '{', '#', '}':
          begin
            fTileMap[J, I] := TILE_MUD;
            TileIdx := Pos(Ch, TILE_ORDER) - 1;
            DrawTile(TileIdx, J, I);
          end;
        '!':
          begin
            fTileMap[J, I] := TILE_ZAPPER;
            TileIdx := Pos(Ch, TILE_ORDER) - 1;
            DrawTile(TileIdx, J, I);
          end;
        ':':
          begin
            fTileMap[J, I] := TILE_SPRING;
            if Assigned(fSprings) then
              fSprings.AddSpringAt(J, I);
          end;
        '1'..'7':
          begin
            fTileMap[J, I] := TILE_PIECE + (Ord(Ch) - Ord('1'));
            DrawTile(WallTile, J, I);
          end;
        'x':
          begin
            fTileMap[J, I] := TILE_WALL;
          end;
      end;
    end;
  end;
end;

procedure TJSONMap.LoadMonsters(AJsonObj: TObject);
var
  Obj, MObj: TJSONObject;
  Node: TJSONData;
  Arr: TJSONArray;
  I: Integer;
begin
  SetLength(fMonsters, 0);
  Obj := TJSONObject(AJsonObj);
  Node := Obj.Find('Monsters');
  if not (Node is TJSONArray) then
    Exit;

  Arr := TJSONArray(Node);
  SetLength(fMonsters, Arr.Count);
  for I := 0 to Arr.Count - 1 do
  begin
    if Arr.Items[I] is TJSONObject then
    begin
      MObj := TJSONObject(Arr.Items[I]);
      fMonsters[I] := TMonsterData.Init(
        MObj.Get('Row', 0),
        MObj.Get('Left', 0),
        MObj.Get('Right', 0),
        MObj.Get('Start', 0),
        ReadNodeFloat(MObj, 'PPS', 0.0),
        MObj.Get('AnimationNo', 1)
      );
    end;
  end;
end;

procedure TJSONMap.LoadDecorations(AJsonObj: TObject; var ACanvas: TImage);
var
  Obj, DObj: TJSONObject;
  Node: TJSONData;
  Arr: TJSONArray;
  I, X, Y: Integer;
  DecName: string;
  Data: TBytes;
  DecImg: TImage;
begin
  Obj := TJSONObject(AJsonObj);
  Node := Obj.Find('Decorations');
  if not (Node is TJSONArray) then
    Exit;

  Arr := TJSONArray(Node);
  for I := 0 to Arr.Count - 1 do
  begin
    if not (Arr.Items[I] is TJSONObject) then
      Continue;
    DObj := TJSONObject(Arr.Items[I]);
    DecName := DObj.Get('Type', '') + '.png';
    X := Trunc(ReadNodeFloat(DObj, 'Left', 0.0) * 8.0);
    Y := Trunc(ReadNodeFloat(DObj, 'Top', 0.0) * 8.0);

    if not Assets.AssetExists(DecName) then
    begin
      Log.LogWarning('Decoration image not found: ' + DecName, 'FNSJsonMap');
      Continue;
    end;

    Data := Assets.LoadBytes(DecName);
    if Length(Data) = 0 then
      Continue;

    DecImg := LoadImageFromMemory('.png', @Data[0], Length(Data));
    if DecImg.data = nil then
      Continue;
    try
      ImageFormat(@DecImg, PIXELFORMAT_UNCOMPRESSED_R8G8B8A8);
      ImageDrawImage(@ACanvas, DecImg, X, Y, WHITE);
    finally
      UnloadImage(DecImg);
    end;
  end;
end;

function TJSONMap.GetMonsterData(AIndex: Integer): TMonsterData;
begin
  if (AIndex >= 0) and (AIndex < Length(fMonsters)) then
    Result := fMonsters[AIndex]
  else
    Result := TMonsterData.Init(0, 0, 31, 15, 1.0, 1);
end;

function TJSONMap.GetMonsterCount: Integer;
begin
  Result := Length(fMonsters);
end;

{ TMapList }

constructor TMapList.Create;
begin
  inherited Create;
  fItems := TList<TMapMeta>.Create;
end;

destructor TMapList.Destroy;
begin
  FreeAndNil(fItems);
  inherited Destroy;
end;

function TMapList.GetCount: Integer;
begin
  Result := fItems.Count;
end;

function TMapList.GetMapName(AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex < fItems.Count) then
    Result := fItems[AIndex].Name
  else
    Result := 'N/A';
end;

function TMapList.GetAuthor(AIndex: Integer): string;
begin
  if (AIndex >= 0) and (AIndex < fItems.Count) then
    Result := fItems[AIndex].Author
  else
    Result := 'N/A';
end;

function TMapList.GetMeta(AIndex: Integer): TMapMeta;
begin
  Result := fItems[AIndex];
end;

procedure TMapList.Load;
var
  Idx: Integer;
  RelPath: string;
  Stream: TStream;
  Root: TJSONData;
  Obj: TJSONObject;
  Meta: TMapMeta;
begin
  fItems.Clear;
  Idx := 0;
  while True do
  begin
    RelPath := 'maps' + PathDelim + Format('%.2d.json', [Idx + 1]);
    if not Assets.AssetExists(RelPath) then
      Break;

    Stream := Assets.OpenStream(RelPath);
    try
      Root := GetJSON(Stream);
    finally
      Stream.Free;
    end;

    try
      if Root is TJSONObject then
      begin
        Obj := TJSONObject(Root);
        Meta.Index := Idx;
        Meta.FileName := RelPath;
        Meta.Name := UpperCase(Obj.Get('Name', 'N/A'));
        Meta.Author := UpperCase(Obj.Get('Author', 'N/A'));
        fItems.Add(Meta);
      end;
    finally
      Root.Free;
    end;

    Inc(Idx);
  end;

  Log.LogStatus(Format('Loaded metadata for %d maps', [fItems.Count]), 'FNSJsonMap');
end;

end.
