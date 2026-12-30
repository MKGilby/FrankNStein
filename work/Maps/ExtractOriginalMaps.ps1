<#
.SYNOPSIS
  Extracts all 33 constructing levels from Frank N Stein Re-Booted (fnsrb024.z80)
  or all 25 levels from the original 1984 Frank N Stein (fns_org.z80)
  into Frank N Stein Refurbished JSON map files.

.EXAMPLE
  .\ExtractOriginalMaps.ps1
  .\ExtractOriginalMaps.ps1 -OutDir .\extracted_maps -PlayerSpeedPPS 32
  .\ExtractOriginalMaps.ps1 -Z80Path ..\fns_org.z80
  .\ExtractOriginalMaps.ps1 -UseRawMonsterIndex
#>

param(
  [string]$Z80Path = (Join-Path $PSScriptRoot "..\fnsrb024.z80"),
  [string]$OutDir = (Join-Path $PSScriptRoot "extracted_maps"),
  [double]$PlayerSpeedPPS = 32.0,
  [switch]$UseRawMonsterIndex,
  [switch]$AllRebooted,
  [bool]$AddLivesFrameBlocker = $true
)

Set-StrictMode -Version Latest
$ErrorActionPreference = "Stop"

# Mapping from 0-based ZX Spectrum monster index (0..19 original, 20..22 Re-Booted)
# to currently available AnimationNo values in data/msprites.json (1,2,3,4,8,13,16,17).
# Update this table as new monster sprites are drawn!
$MonsterAnimMap = @{
  1  = 1   # Syringe
  6  = 17  # Snail
  7  = 3   # Double wheel
  13 = 8   # Rebooted map 03 bottom monster
  14 = 13  # Bat
  18 = 2   # Snake
}
$DefaultPlaceholderAnim = 1
$AvailableWallTiles = 3  # tiles.png currently has wall tiles 0..2

function Decompress-Z80Block {
  param(
    [byte[]]$Src,
    [int]$Offset,
    [int]$Length,
    [bool]$Compressed
  )
  $out = New-Object System.Collections.Generic.List[byte]
  if (-not $Compressed) {
    for ($i = 0; $i -lt $Length; $i++) {
      $out.Add($Src[$Offset + $i])
    }
    return $out.ToArray()
  }

  $i = $Offset
  $end = $Offset + $Length
  while ($i -lt $end) {
    if (($i + 3 -lt $end) -and ($Src[$i] -eq 0xED) -and ($Src[$i + 1] -eq 0xED)) {
      $cnt = [int]$Src[$i + 2]
      $val = $Src[$i + 3]
      for ($k = 0; $k -lt $cnt; $k++) {
        $out.Add($val)
      }
      $i += 4
    } else {
      $out.Add($Src[$i])
      $i++
    }
  }
  return $out.ToArray()
}

function Load-Z80Memory {
  param([string]$Path)

  if (-not (Test-Path $Path)) {
    throw "Z80 snapshot not found: $Path"
  }

  $raw = [System.IO.File]::ReadAllBytes($Path)
  $mem = New-Object byte[] 65536
  $pc = [int]$raw[6] + 256 * [int]$raw[7]

  if ($pc -ne 0) {
    # Version 1 .z80 snapshot
    $flags = [int]$raw[12]
    if ($flags -eq 255) { $flags = 1 }
    $compressed = (($flags -band 32) -ne 0)
    $dataLen = $raw.Length - 30
    if ($compressed -and $raw.Length -ge 34) {
      if ($raw[$raw.Length - 4] -eq 0x00 -and $raw[$raw.Length - 3] -eq 0xED -and
          $raw[$raw.Length - 2] -eq 0xED -and $raw[$raw.Length - 1] -eq 0x00) {
        $dataLen -= 4
      }
    }
    $dec = Decompress-Z80Block -Src $raw -Offset 30 -Length $dataLen -Compressed $compressed
    [Array]::Copy($dec, 0, $mem, 0x4000, [Math]::Min($dec.Length, 49152))
  } else {
    # Version 2 or 3 .z80 snapshot (48K memory map: page 4=0x8000, 5=0xC000, 8=0x4000)
    $extraLen = [int]$raw[30] + 256 * [int]$raw[31]
    $pos = 32 + $extraLen
    $pageMap = @{ 4 = 0x8000; 5 = 0xC000; 8 = 0x4000 }

    while ($pos + 3 -le $raw.Length) {
      $blen = [int]$raw[$pos] + 256 * [int]$raw[$pos + 1]
      $page = [int]$raw[$pos + 2]
      $pos += 3

      if ($blen -eq 0xFFFF) {
        $compressed = $false
        $rlen = 16384
      } else {
        $compressed = $true
        $rlen = $blen
      }

      $dec = Decompress-Z80Block -Src $raw -Offset $pos -Length $rlen -Compressed $compressed
      if ($pageMap.ContainsKey($page)) {
        [Array]::Copy($dec, 0, $mem, $pageMap[$page], [Math]::Min($dec.Length, 16384))
      }
      $pos += $rlen
    }
  }

  return $mem
}

function Detect-SnapshotFormat {
  param([byte[]]$Mem)

  # Check Re-Booted (2011) 33-map pointer table at 0x7239
  $p0 = [int]$Mem[0x7239] + 256 * [int]$Mem[0x723A]
  $p1 = [int]$Mem[0x723B] + 256 * [int]$Mem[0x723C]
  if (($p0 -eq 0x6408) -and ($p1 -eq 0x6D8F) -and ($Mem[$p0] -eq 10) -and ($Mem[$p0 + 2] -eq 9)) {
    return "Rebooted"
  }

  # Check Original (1984) 25-map pointer table at 55400 (0xD868)
  $o0 = [int]$Mem[55400] + 256 * [int]$Mem[55401]
  if (($o0 -ge 0x5B00) -and ($o0 -lt 0xFF00) -and ($Mem[$o0 + 1] -ge 145) -and ($Mem[$o0 + 1] -le 151)) {
    return "Original"
  }

  throw "Unrecognized Frank N Stein .z80 snapshot layout."
}

function New-EmptyGrid {
  $grid = New-Object 'object[]' 22
  for ($r = 0; $r -lt 22; $r++) {
    $rowArr = New-Object char[] 32
    for ($c = 0; $c -lt 32; $c++) { $rowArr[$c] = ' ' }
    $grid[$r] = $rowArr
  }
  return ,$grid
}

function Apply-SpecialTile {
  param(
    [object[]]$Grid,
    [byte[]]$Mem,
    [int]$Op,
    [int]$ArgPos
  )

  $tpAdded = 0
  switch ($Op) {
    1 { # Spring
      $Grid[[int]$Mem[$ArgPos]][[int]$Mem[$ArgPos + 1]] = ':'
    }
    2 { # Ice (2 tiles)
      $r = [int]$Mem[$ArgPos]; $c = [int]$Mem[$ArgPos + 1]
      $Grid[$r][$c] = '('
      if ($c + 1 -lt 32) { $Grid[$r][$c + 1] = ')' }
    }
    3 { # Zapper
      $Grid[[int]$Mem[$ArgPos]][[int]$Mem[$ArgPos + 1]] = '!'
    }
    4 { # Mud / Slime (3 tiles)
      $r = [int]$Mem[$ArgPos]; $c = [int]$Mem[$ArgPos + 1]
      $Grid[$r][$c] = '{'
      if ($c + 1 -lt 32) { $Grid[$r][$c + 1] = '#' }
      if ($c + 2 -lt 32) { $Grid[$r][$c + 2] = '}' }
    }
    5 { # Teleporter / Jumper
      $Grid[[int]$Mem[$ArgPos]][[int]$Mem[$ArgPos + 1]] = 'T'
      $tpAdded = 1
    }
    6 { # Fireman's Pole (vertical)
      $len = [int]$Mem[$ArgPos]; $d = [int]$Mem[$ArgPos + 1]; $col = [int]$Mem[$ArgPos + 2]
      $Grid[$d][$col] = '^'
      for ($s = 1; $s -le ($len - 2); $s++) {
        $Grid[$d + $s][$col] = '|'
      }
      $Grid[$d + $len - 1][$col] = 'v'
    }
    7 { # Stairs down-right
      $len = [int]$Mem[$ArgPos]; $d = [int]$Mem[$ArgPos + 1]; $col = [int]$Mem[$ArgPos + 2]
      for ($s = 0; $s -lt $len; $s++) {
        if ($col + $s - 1 -ge 0) { $Grid[$d + $s][$col + $s - 1] = 'L' }
        if ($col + $s -lt 32)    { $Grid[$d + $s][$col + $s] = '>' }
      }
    }
    8 { # Stairs down-left
      $len = [int]$Mem[$ArgPos]; $d = [int]$Mem[$ArgPos + 1]; $col = [int]$Mem[$ArgPos + 2]
      for ($s = 0; $s -lt $len; $s++) {
        if ($col - $s -ge 0)      { $Grid[$d + $s][$col - $s] = '<' }
        if ($col - $s + 1 -lt 32) { $Grid[$d + $s][$col - $s + 1] = '/' }
      }
    }
    9 { # Horizontal wall run (Re-Booted unified opcode)
      $d = [int]$Mem[$ArgPos]; $i = [int]$Mem[$ArgPos + 1]; $l = [int]$Mem[$ArgPos + 2]
      for ($c = $i; $c -lt ($i + $l); $c++) {
        if ($d -ge 0 -and $d -lt 22 -and $c -ge 0 -and $c -lt 32) {
          $Grid[$d][$c] = '-'
        }
      }
    }
    default {
      throw "Unknown tile opcode $Op at address $($ArgPos - 1)"
    }
  }
  return $tpAdded
}

function Build-MonsterEntry {
  param(
    [int]$OrigIdx,
    [int]$Delay,
    [int]$StartCol,
    [int]$Row,
    [int]$Ink,
    [int]$MinCol,
    [int]$MaxCol,
    [bool]$StartLeft = $false
  )

  $leftPx = $MinCol * 8
  $rightPx = ($MaxCol - 1) * 8
  if ($rightPx -lt $leftPx) { $rightPx = $leftPx }

  $startPx = $StartCol * 8
  if ($startPx -lt $leftPx) { $startPx = $leftPx }
  if ($startPx -gt $rightPx) { $startPx = $rightPx }

  $pps = if ($Delay -gt 0) { [Math]::Round($PlayerSpeedPPS / $Delay, 2) } else { $PlayerSpeedPPS }
  if ($StartLeft) { $pps = -$pps }

  if ($UseRawMonsterIndex) {
    $animNo = $OrigIdx
  } elseif ($MonsterAnimMap.ContainsKey($OrigIdx)) {
    $animNo = $MonsterAnimMap[$OrigIdx]
  } else {
    $animNo = $DefaultPlaceholderAnim
  }

  return [PSCustomObject]@{
    Row            = $Row
    Left           = $leftPx
    Right          = $rightPx
    Start          = $startPx
    PPS            = $pps
    AnimationNo    = $animNo
    OrigMonsterIdx = $OrigIdx
    OrigDelay      = $Delay
    OrigInk        = $Ink
    OrigStartCol   = $StartCol
    OrigMinCol     = $MinCol
    OrigMaxCol     = $MaxCol
  }
}

function Extract-RebootedLevel {
  param(
    [byte[]]$Mem,
    [int]$MapIndex,        # 1..33 in Re-Booted campaign order
    [int]$OrigCounter      # 1..25 sequential counter for original maps
  )

  $grid = New-EmptyGrid
  $ptrAddr = 0x7239 + 2 * ($MapIndex - 1)
  $ptr = [int]$Mem[$ptrAddr] + 256 * [int]$Mem[$ptrAddr + 1]
  $headerB0 = [int]$Mem[$ptr]
  $rawWall = [int]$Mem[$ptr + 1]          # 1..7 original, 8..12 new Re-Booted
  $origWallTile = $rawWall - 1
  if ($origWallTile -lt 0) { $origWallTile = 0 }
  $wallTileIndex = $origWallTile % $AvailableWallTiles

  $isNewRebootedMap = ($ptr -ge 0x6D8F) -or ($rawWall -ge 8)
  $gameVer = if ($AllRebooted -or $isNewRebootedMap) { "Rebooted" } else { "Original" }
  $campaignStage = 2 * $MapIndex - 1
  if ($isNewRebootedMap) {
    $mapName = ("Rebooted Map {0:D2}" -f $campaignStage)
  } else {
    $mapName = ("Original Map {0:D2}" -f (2 * $OrigCounter - 1))
  }

  # Unified 00-terminated tile command stream (opcodes 1..9)
  $cur = $ptr + 2
  $teleporterCount = 0
  while ($Mem[$cur] -ne 0) {
    $op = [int]$Mem[$cur]
    $teleporterCount += Apply-SpecialTile -Grid $grid -Mem $Mem -Op $op -ArgPos ($cur + 1)
    if ($op -ge 6) { $cur += 4 } else { $cur += 3 }
  }
  $cur++ # skip 00 terminator

  # 7 skeleton pieces (14 bytes)
  for ($p = 1; $p -le 7; $p++) {
    $r = [int]$Mem[$cur]
    $c = [int]$Mem[$cur + 1]
    $grid[$r][$c] = [char]([int][char]'0' + $p)
    $cur += 2
  }

  if ($AddLivesFrameBlocker -and $grid[3][2] -eq ' ') {
    $grid[3][2] = 'x'
  }

  # 00-terminated 8-byte monster records:
  # [id(1..23), delay, startCol, row1, row2, ink, minCol, maxCol]
  $monsters = New-Object System.Collections.Generic.List[object]
  while ($Mem[$cur] -ne 0) {
    $monsterId = [int]$Mem[$cur]
    $delay     = [int]$Mem[$cur + 1]
    $startCol  = [int]$Mem[$cur + 2]
    $row       = [int]$Mem[$cur + 3]
    # $row2    = [int]$Mem[$cur + 4] (always equals $row across all 33 maps)
    $ink       = [int]$Mem[$cur + 5]
    $minCol    = [int]$Mem[$cur + 6]
    $maxCol    = [int]$Mem[$cur + 7]

    $monsters.Add((Build-MonsterEntry `
      -OrigIdx ($monsterId - 1) `
      -Delay $delay `
      -StartCol $startCol `
      -Row $row `
      -Ink $ink `
      -MinCol $minCol `
      -MaxCol $maxCol))
    $cur += 8
  }

  $tileRows = @()
  for ($r = 0; $r -lt 22; $r++) {
    $tileRows += (-join $grid[$r]).TrimEnd()
  }

  return [PSCustomObject]@{
    LevelNo         = $MapIndex
    CampaignStage   = $campaignStage
    GameVersion     = $gameVer
    Name            = $mapName
    IsNewRebooted   = $isNewRebootedMap
    AddressHex      = ("0x{0:X4}" -f $ptr)
    HeaderByte0     = $headerB0
    OrigWallTile    = $origWallTile
    WallTileIndex   = $wallTileIndex
    TeleporterCount = $teleporterCount
    TileRows        = $tileRows
    Monsters        = $monsters
  }
}

function Extract-OriginalLevel {
  param(
    [byte[]]$Mem,
    [int]$LevNo
  )

  $grid = New-EmptyGrid
  $ptrAddr = 55400 + 2 * ($LevNo - 1)
  $ptr = [int]$Mem[$ptrAddr] + 256 * [int]$Mem[$ptrAddr + 1]
  $ti = [int]$Mem[$ptr]
  $wallChar = [int]$Mem[$ptr + 1]
  $origWallTile = $wallChar - 145
  if ($origWallTile -lt 0) { $origWallTile = 0 }
  $wallTileIndex = $origWallTile % $AvailableWallTiles

  # 9010: Horizontal wall runs
  $pie = $ptr + 2
  $numWalls = [int]$Mem[$pie]
  $y = $pie
  for ($wIdx = 1; $wIdx -le $numWalls; $wIdx++) {
    [void](Apply-SpecialTile -Grid $grid -Mem $Mem -Op 9 -ArgPos ($y + 1))
    $y += 3
  }

  # 9020-9070: Special tiles
  $pie = $y + 1
  $numSpecials = [int]$Mem[$pie]
  $teleporterCount = 0
  for ($sIdx = 1; $sIdx -le $numSpecials; $sIdx++) {
    $pie++
    $t = [int]$Mem[$pie]
    $teleporterCount += Apply-SpecialTile -Grid $grid -Mem $Mem -Op $t -ArgPos ($pie + 1)
    $pie += if ($t -ge 6) { 3 } else { 2 }
  }

  # 9080: 7 skeleton pieces
  $pie++
  for ($p = 1; $p -le 7; $p++) {
    $r = [int]$Mem[$pie]
    $c = [int]$Mem[$pie + 1]
    $grid[$r][$c] = [char]([int][char]'0' + $p)
    $pie += 2
  }

  if ($AddLivesFrameBlocker -and $grid[3][2] -eq ' ') {
    $grid[3][2] = 'x'
  }

  # 9102: Up to 8 monster records (10 bytes each)
  $pq = $pie
  $monsters = New-Object System.Collections.Generic.List[object]
  for ($m = 0; $m -lt 8; $m++) {
    if ($Mem[$pq] -eq 1) {
      $delay = [int]$Mem[$pq + 1]
      $udgAddr = [int]$Mem[$pq + 2] + 256 * [int]$Mem[$pq + 3]
      $origIdx = [int](($udgAddr - 53800) / 80)
      $phase = [int]$Mem[$pq + 4]
      $startCol = [int]$Mem[$pq + 5]
      $row = [int]$Mem[$pq + 6]
      $ink = [int]$Mem[$pq + 7]
      $minCol = [int]$Mem[$pq + 8]
      $maxCol = [int]$Mem[$pq + 9]

      $monsters.Add((Build-MonsterEntry `
        -OrigIdx $origIdx `
        -Delay $delay `
        -StartCol $startCol `
        -Row $row `
        -Ink $ink `
        -MinCol $minCol `
        -MaxCol $maxCol `
        -StartLeft ($phase -gt 100)))
      $pq += 10
    } else {
      break
    }
  }

  $tileRows = @()
  for ($r = 0; $r -lt 22; $r++) {
    $tileRows += (-join $grid[$r]).TrimEnd()
  }

  return [PSCustomObject]@{
    LevelNo         = $LevNo
    CampaignStage   = (2 * $LevNo - 1)
    GameVersion     = "Original"
    Name            = ("Original Map {0:D2}" -f (2 * $LevNo - 1))
    IsNewRebooted   = $false
    AddressHex      = ("0x{0:X4}" -f $ptr)
    HeaderByte0     = $ti
    OrigWallTile    = $origWallTile
    WallTileIndex   = $wallTileIndex
    TeleporterCount = $teleporterCount
    TileRows        = $tileRows
    Monsters        = $monsters
  }
}

function Escape-JsonString {
  param([string]$Text)
  return $Text.Replace('\', '\\').Replace('"', '\"')
}

function Format-MapJson {
  param([PSCustomObject]$Level)

  $inv = [System.Globalization.CultureInfo]::InvariantCulture
  $sb = New-Object System.Text.StringBuilder
  [void]$sb.AppendLine("{")
  [void]$sb.AppendLine('  "Type" : "Constructing",')
  [void]$sb.AppendLine(('  "Game" : "{0}",' -f $Level.GameVersion))
  [void]$sb.AppendLine('  "Author" : "Colin Stewart",')
  [void]$sb.AppendLine(('  "Name" : "{0}",' -f (Escape-JsonString $Level.Name)))
  [void]$sb.AppendLine('  "TileRows" : [')
  for ($r = 0; $r -lt $Level.TileRows.Count; $r++) {
    $comma = if ($r -lt $Level.TileRows.Count - 1) { "," } else { "" }
    [void]$sb.AppendLine(('    "{0}"{1}' -f (Escape-JsonString $Level.TileRows[$r]), $comma))
  }
  [void]$sb.AppendLine("  ],")
  [void]$sb.AppendLine(('  "WallTileIndex" : {0},' -f $Level.WallTileIndex))
  [void]$sb.AppendLine(('  "OrigWallTile" : {0},' -f $Level.OrigWallTile))
  [void]$sb.AppendLine('  "Monsters" : [')
  for ($i = 0; $i -lt $Level.Monsters.Count; $i++) {
    $m = $Level.Monsters[$i]
    $comma = if ($i -lt $Level.Monsters.Count - 1) { "," } else { "" }
    $ppsStr = $m.PPS.ToString("0.##", $inv)
    [void]$sb.AppendLine(('    {{ "Row" : {0},' -f $m.Row))
    [void]$sb.AppendLine(('      "Left" : {0},' -f $m.Left))
    [void]$sb.AppendLine(('      "Right" : {0},' -f $m.Right))
    [void]$sb.AppendLine(('      "Start" : {0},' -f $m.Start))
    [void]$sb.AppendLine(('      "PPS" : {0},' -f $ppsStr))
    [void]$sb.AppendLine(('      "AnimationNo" : {0},' -f $m.AnimationNo))
    [void]$sb.AppendLine(('      "OrigMonsterIdx" : {0},' -f $m.OrigMonsterIdx))
    [void]$sb.AppendLine(('      "OrigDelay" : {0},' -f $m.OrigDelay))
    [void]$sb.AppendLine(('      "OrigInk" : {0}' -f $m.OrigInk))
    [void]$sb.AppendLine(('    }}{0}' -f $comma))
  }
  [void]$sb.AppendLine("  ],")
  [void]$sb.AppendLine('  "Decorations" : [')
  [void]$sb.AppendLine("  ]")
  [void]$sb.AppendLine("}")
  return $sb.ToString()
}

# --- Main ---
$mem = Load-Z80Memory -Path $Z80Path
$format = Detect-SnapshotFormat -Mem $mem
$totalMaps = if ($format -eq "Rebooted") { 33 } else { 25 }

if (-not (Test-Path $OutDir)) {
  New-Item -ItemType Directory -Path $OutDir | Out-Null
}

$summaryLines = New-Object System.Collections.Generic.List[string]
$summaryLines.Add("Frank N Stein ($format, $totalMaps Constructing Levels)")
$summaryLines.Add("Source: $Z80Path | PlayerSpeedPPS: $PlayerSpeedPPS")
$summaryLines.Add("=" * 78)

$origCounter = 0
for ($lev = 1; $lev -le $totalMaps; $lev++) {
  if ($format -eq "Rebooted") {
    $ptrAddr = 0x7239 + 2 * ($lev - 1)
    $ptr = [int]$mem[$ptrAddr] + 256 * [int]$mem[$ptrAddr + 1]
    $rawWall = [int]$mem[$ptr + 1]
    if (-not (($ptr -ge 0x6D8F) -or ($rawWall -ge 8))) {
      $origCounter++
    }
    $data = Extract-RebootedLevel -Mem $mem -MapIndex $lev -OrigCounter $origCounter
  } else {
    $data = Extract-OriginalLevel -Mem $mem -LevNo $lev
  }

  $json = Format-MapJson -Level $data
  $outFile = Join-Path $OutDir ("{0:D2}.json" -f $lev)
  [System.IO.File]::WriteAllText($outFile, $json, (New-Object System.Text.UTF8Encoding($false)))

  $mSummary = ($data.Monsters | ForEach-Object {
    "r=$($_.Row) [$($_.Left)..$($_.Right) s=$($_.Start)] pps=$($_.PPS) (del=$($_.OrigDelay) idx=$($_.OrigMonsterIdx) ink=$($_.OrigInk))"
  }) -join "; "

  $tpNote = if ($data.TeleporterCount -gt 0) { " TP=$($data.TeleporterCount)" } else { "" }
  $tag = if ($data.IsNewRebooted) { "RBT" } else { "ORG" }
  $line = ("{0:D2} [{1}] ({2,-15}, {3}, wall={4,2}{5}): {6}" -f $lev, $tag, $data.Name, $data.AddressHex, $data.OrigWallTile, $tpNote, $mSummary)
  $summaryLines.Add($line)
  Write-Host $line
}

$summaryPath = Join-Path $OutDir "summary.txt"
[System.IO.File]::WriteAllLines($summaryPath, $summaryLines, (New-Object System.Text.UTF8Encoding($false)))
Write-Host ""
Write-Host "Extracted $totalMaps maps ($format) + summary.txt into: $OutDir"
