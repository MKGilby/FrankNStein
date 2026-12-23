# Projekt utasítások: 2D Platformer (Lazarus + Free Pascal)

## Technológiai verem és fordítás
- **Fejlesztõi környezet:** Lazarus + Free Pascal (FPC 3.2.x).
- **Szintaxis mód:** `{$mode delphi}{$H+}`
- **Célplatformok:** Fõleg Windows, másodsorban Linux (natív bináris).
- **Grafikus / hang könyvtár:** SDL2, saját wrapperekkel
- **Build parancs:** `BuildDebug_x64.bat`

## Mappastruktúra és konvenciók
- **Forráskód:** A játék teljes forráskódja a projekt `source/` almappájában van. A felhasznált kiszolgáló unitok a `source/units/` almappában vannak. Ha új állományt kell létrehozni és nincs megadva hely, akkor a `source/` mappába kell tenni. A `source/units/sdl2/` mappában az SDL2 könyvtár pascal nyelvû illesztõ állományai vannak.
- **Lazarus projektfájlok:** A `.lpi` és `.lpr` fájlok módosításakor ügyelj arra, hogy ne sérüljön az XML szerkezet, és az új unitok felkerüljenek a `uses` listába.
- **Erõforrások (assetek):** A meglévõ képek, hangok és zenék a `data/` mappában vannak - az AI ne módosítsa és ne törölje a bináris fájlokat. Az erõforrások elérése az FNSShared.pas unitban deklarált MM:TMediaManager entitással lehetséges.
- **Elnevezések:** Új unitoknál és osztályoknál kövesd a projektben már meglévõ névadási sémát (pl. `TPlayer`, `FNSPhysics.pas`, `FVelocity`).
- **Nem módosítható mappák:** A `release/`, `tools/` és `work/` mappákban a játék fejlesztéséhez közvetlenül nem szükséges állományok vannak, ezeket olvashatod, de ne módosíts bennük!

## Cross-platform (Windows / Linux) szabályok
- **Elérési utak:** Soha ne írj be égetett `\` vagy `/` elválasztót. Használd a `PathDelim` konstanst vagy az `IncludeTrailingPathDelimiter` / `ConcatPaths` függvényeket.
- **Kis- és nagybetûérzékenység:** Linuxon a fájlrendszer kis- és nagybetûérzékeny. Minden `assets/` mappában lévõ grafika, hang és adatfájl hivatkozásának pontosan egyeznie kell a lemezen lévõ fájlnévvel (ajánlott minden assetet kisbetûvel kezelni).
- **Platformfüggõ unitok:** Kerüld a `Windows` vagy `WinAPI` unitok közvetlen használatát a játéklogikában. Ha elkerülhetetlen, zárd be `{$IFDEF WINDOWS}...{$ENDIF}` vagy `{$IFDEF LINUX}...{$ENDIF}` blokkokba.
- **Futtatható fájl könyvtára:** Az assetek betöltéséhez használj az exe helyéhez viszonyított relatív útvonalat (pl. `ExtractFilePath(ParamStr(0))`), ne az aktuális munkakönyvtárra (`GetCurrentDir`) támaszkodj.

## Kódolási elvek és memóriakezelés
- **Memóriaszivárgás elkerülése:** Minden dinamikusan létrehozott osztályt (`Create`), listát (`TList`, `TFPGObjectList`) és lefoglalt puffert szabadíts fel (`Free` / `FreeAndNil`) a megfelelõ `Destroy` destruktorban vagy `try...finally` blokkban.
- **Szétválasztás:** A játéklogikát (fizika, ütközés, állapotgép) tartsd külön a megjelenítéstõl és a bemenetkezeléstõl, amennyire a meglévõ architektúra engedi.
- **Idõzítés (Delta Time):** A mozgás, gravitáció és animációk mindig idõfüggõek (`dt: Single` vagy `Double`) legyenek, ne képkockaszámhoz kötöttek, hogy eltérõ frissítési rátájú Windows/Linux rendszereken is azonos sebességgel fusson a játék.
- **Változtatások mértéke:** Kisebb, célzott módosításokat végezz; ne írj át teljes unitokat feleslegesen, és õrizd meg a meglévõ publikus interfészeket, hacsak nem az átalakítás a kifejezett kérés.

## Platformer specifikus iránymutatás
- Új mozgási vagy ugrási mechanikák hozzáadásakor törekedj a pontos, kiszámítható ütközéskezelésre (pl. tengelyenként külön kezelve a X és Y elmozdulást) és a jó játékérzetre (*coyote time*, *jump buffering*, változtatható ugrásmagasság).
