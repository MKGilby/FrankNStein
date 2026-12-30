{
  This file is part of the source code of Frank N Stein Refurbished.
  See "copyright.txt" for details.
}

unit FNSSlotSelector;

{$mode delphi}{$H+}

interface

uses
  SysUtils, FNSAnimation, FNSVMU;

type
  { TSlotCard }

  TSlotCard = class
  private
    fProf: TAnimation;
    fSlotIndex: Integer;
    fLeft: Integer;
    fCompletedMapCount: Integer;
    fIsUsed: Boolean;
    fLastDate: string;
    fLastTime: string;
  public
    Active: Boolean;

    constructor Create(ASlotIndex, ALeft: Integer);
    destructor Destroy; override;

    procedure Update(ADeltaTime: Double);
    procedure Draw;
    procedure UpdateData;
  end;

  { TSlotSelector }

  TSlotSelector = class
  private
    fSlots: array[0..MAX_SLOTS - 1] of TSlotCard;
  public
    constructor Create;
    destructor Destroy; override;

    function Run: Integer;
  end;

implementation

uses
  FNSShared, FNSEngine, FNSFont;

const
  SLOT_WIDTH = 76;
  SLOT_SPACE = (LOGICAL_WINDOW_WIDTH - (SLOT_WIDTH * MAX_SLOTS)) div (MAX_SLOTS + 1);
  SLOT_TOP = 42 + 16;
  SLOT_HEIGHT = 112;
  SLOT_LINE_HEIGHT = 8;
  SLOT_MARGIN = 6;

{ TSlotCard }

constructor TSlotCard.Create(ASlotIndex, ALeft: Integer);
begin
  inherited Create;
  fSlotIndex := ASlotIndex;
  fLeft := ALeft;
  Active := False;
  fProf := MM.SpawnAnimation('ProfRight');
  UpdateData;
end;

destructor TSlotCard.Destroy;
begin
  FreeAndNil(fProf);
  inherited Destroy;
end;

procedure TSlotCard.Update(ADeltaTime: Double);
begin
  if Active and fIsUsed then
    fProf.Animate(ADeltaTime);
end;

procedure TSlotCard.Draw;

  procedure Print(const AFontName, AText: string; AX, ALine, AAlign: Integer);
  begin
    MM.Fonts[AFontName].OutText(AText, fLeft + AX, SLOT_TOP + SLOT_MARGIN + SLOT_LINE_HEIGHT * ALine, AAlign);
  end;

begin
  Engine.DrawRectOutline(fLeft, SLOT_TOP, SLOT_WIDTH, SLOT_HEIGHT, MakeColor(0, 0, 0));
  if Active then
  begin
    Engine.DrawRectOutline(fLeft + 1, SLOT_TOP + 1, SLOT_WIDTH - 2, SLOT_HEIGHT - 2, MakeColor(128, 128, 128));
    Engine.DrawBar(fLeft + 2, SLOT_TOP + 2, SLOT_WIDTH - 4, SLOT_HEIGHT - 4, DefaultColor(2));
  end
  else
  begin
    Engine.DrawRectOutline(fLeft + 1, SLOT_TOP + 1, SLOT_WIDTH - 2, SLOT_HEIGHT - 2, MakeColor(64, 64, 64));
    Engine.DrawBar(fLeft + 2, SLOT_TOP + 2, SLOT_WIDTH - 4, SLOT_HEIGHT - 4, DefaultColor(1));
  end;

  Print('Blue', Format('SLOT %d', [fSlotIndex + 1]), SLOT_WIDTH div 2, 0, mjCenter);

  if fIsUsed then
  begin
    Print('White', 'MAPS:', SLOT_MARGIN, 2, mjLeft);
    Print('Yellow', Format('%d/%d', [fCompletedMapCount, MapList.Count]), SLOT_WIDTH - SLOT_MARGIN, 3, mjRight);
    Print('White', 'LAST', SLOT_MARGIN, 5, mjLeft);
    Print('White', 'PLAYED:', SLOT_WIDTH - SLOT_MARGIN, 6, mjRight);
    Print('Yellow', fLastDate, SLOT_WIDTH div 2, 7, mjCenter);
    Print('Yellow', fLastTime, SLOT_WIDTH div 2, 8, mjCenter);
    fProf.Draw(fLeft + (SLOT_WIDTH div 2) - 5, SLOT_TOP + SLOT_HEIGHT - 6 - 16);
  end
  else
  begin
    Print('Pink', 'EMPTY', SLOT_WIDTH div 2, 7, mjCenter);
  end;
end;

procedure TSlotCard.UpdateData;
var
  Slot: TSaveSlot;
begin
  Slot := VMU.Slots[fSlotIndex];
  fIsUsed := Slot.IsUsed;
  if fIsUsed then
  begin
    fLastDate := FormatDateTime('yyyy_mm_dd', Slot.LastUsed);
    fLastTime := FormatDateTime('hh:nn:ss', Slot.LastUsed);
  end
  else
  begin
    fLastDate := '';
    fLastTime := '';
  end;
  fCompletedMapCount := Slot.CompletedMapCount;
end;

{ TSlotSelector }

constructor TSlotSelector.Create;
var
  I: Integer;
begin
  inherited Create;
  for I := 0 to MAX_SLOTS - 1 do
    fSlots[I] := TSlotCard.Create(I, SLOT_SPACE * (I + 1) + SLOT_WIDTH * I);
end;

destructor TSlotSelector.Destroy;
var
  I: Integer;
begin
  for I := 0 to MAX_SLOTS - 1 do
    FreeAndNil(fSlots[I]);
  inherited Destroy;
end;

function TSlotSelector.Run: Integer;
var
  I, SelectedSlot: Integer;
  Dt: Double;
begin
  Result := RES_NONE;
  SelectedSlot := VMU.Config.LastUsedSlot;
  if (SelectedSlot < 0) or (SelectedSlot >= MAX_SLOTS) then
    SelectedSlot := 0;

  for I := 0 to MAX_SLOTS - 1 do
  begin
    fSlots[I].UpdateData;
    fSlots[I].Active := (I = SelectedSlot);
  end;

  repeat
    Dt := Engine.DeltaTime;
    for I := 0 to MAX_SLOTS - 1 do
      fSlots[I].Update(Dt);

    Engine.BeginLogicalFrame(DefaultColor(0));

      Engine.DrawTextureAt(MM.GetTexture('Speccy'), LOGICAL_WINDOW_WIDTH - 24, LOGICAL_WINDOW_HEIGHT - 48);
      Engine.DrawTextureAt(MM.GetTexture('Logo'), 57, 8);

      MM.Fonts['White'].OutText('SELECT SAVE SLOT', LOGICAL_WINDOW_WIDTH div 2, 42, mjCenter);
      if Engine.HasGamepad then
      begin
        MM.Fonts['Purple'].OutText('USE '#130' AND '#131' TO SELECT SLOT', LOGICAL_WINDOW_WIDTH div 2, LOGICAL_WINDOW_HEIGHT - 20, mjCenter);
        MM.Fonts['Purple'].OutText('PRESS '#128' TO CONTINUE', LOGICAL_WINDOW_WIDTH div 2, LOGICAL_WINDOW_HEIGHT - 10, mjCenter);
      end
      else
      begin
        MM.Fonts.OutText(#5'USE '#6'ARROWS'#5' TO SELECT SLOT', LOGICAL_WINDOW_WIDTH div 2, LOGICAL_WINDOW_HEIGHT - 20, mjCenter);
        MM.Fonts.OutText(#5'PRESS '#6'SPACE'#5' TO CONTINUE', LOGICAL_WINDOW_WIDTH div 2, LOGICAL_WINDOW_HEIGHT - 10, mjCenter);
      end;

      for I := 0 to MAX_SLOTS - 1 do
        fSlots[I].Draw;

    Engine.EndLogicalFrame;

    if Engine.IsLeftPressed and (SelectedSlot > 0) then
    begin
      fSlots[SelectedSlot].Active := False;
      Dec(SelectedSlot);
      fSlots[SelectedSlot].Active := True;
    end
    else if Engine.IsRightPressed and (SelectedSlot < MAX_SLOTS - 1) then
    begin
      fSlots[SelectedSlot].Active := False;
      Inc(SelectedSlot);
      fSlots[SelectedSlot].Active := True;
    end;

    if Engine.IsConfirmPressed then
    begin
      VMU.Config.LastUsedSlot := SelectedSlot;
      Result := RES_SUCCESS;
    end
    else if Engine.IsBackPressed or Engine.ShouldTerminate then
    begin
      Result := RES_TERMINATE;
    end;
  until Result <> RES_NONE;
end;

end.
