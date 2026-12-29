<#
.SYNOPSIS
  Extracts all 25 original ZX Spectrum 48K Frank N Stein (1984) constructing levels
  from a .z80 snapshot into Frank N Stein Refurbished JSON map files.

.EXAMPLE
  .\ExtractOriginalMaps.ps1
  .\ExtractOriginalMaps.ps1 -OutDir .\extracted_maps -PlayerSpeedPPS 32
  .\ExtractOriginalMaps.ps1 -UseRawMonsterIndex
#>

param(
  [string]$Z80Path = (Join-Path $PSScriptRoot "..\work\fns_org.z80"),
  [string]$OutDir = (Join-Path $PSScriptRoot "extracted_maps"),
  [double]$PlayerSpeedPPS = 32.0,
  [switch]$UseRawMonsterIndex,
  [bool]$AddLivesFrameBlocker = $true
)

Set-StrictMode -Version Latest
$ErrorActionPreference = "Stop"

# Mapping from original ZX Spectrum monster UDG index (0..19, at 53800 + idx*80)
# to currently available AnimationNo values in data/msprites.json (1,2,3,4,8,13,16,17).
# Update this table as new monster sprites are drawn!
$MonsterAnimMap = @{
  1  = 1   # Syringe
  6  = 17  # Snail
  7  = 3   # Double wheel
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
      # Strip trailing 00 ED ED 00 marker if present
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

function Escape-JsonString {
  param([string]$Text)
  return $Text.Replace('\', '\\').Replace('"', '\"')
}

function Extract-Level {
  param(
    [byte[]]$Mem,
    [int]$LevNo
  )

  $grid = New-Object 'object[]' 22
  for ($r = 0; $r -lt 22; $r++) {
    $rowArr = New-Object char[] 32
    for ($c = 0; $c -lt 32; $c++) { $rowArr[$c] = ' ' }
    $grid[$r] = $rowArr
  }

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
    $d = [int]$Mem[$y + 1]
    $i = [int]$Mem[$y + 2]
    $l = [int]$Mem[$y + 3]
    for ($c = $i; $c -lt ($i + $l); $c++) {
      if ($d -ge 0 -and $d -lt 22 -and $c -ge 0 -and $c -lt 32) {
        $grid[$d][$c] = '-'
      }
    }
    $y += 3
  }

  # 9020-9070: Special tiles (springs, ice, zappers, mud, teleporters, poles, stairs)
  $pie = $y + 1
  $numSpecials = [int]$Mem[$pie]
  $teleporterCount = 0
  for ($sIdx = 1; $sIdx -le $numSpecials; $sIdx++) {
    $pie++
    $t = [int]$Mem[$pie]
    $am = 2
    switch ($t) {
      1 { # Spring
        $grid[[int]$Mem[$pie + 1]][[int]$Mem[$pie + 2]] = ':'
      }
      2 { # Ice (2 tiles)
        $r = [int]$Mem[$pie + 1]; $c = [int]$Mem[$pie + 2]
        $grid[$r][$c] = '('
        if ($c + 1 -lt 32) { $grid[$r][$c + 1] = ')' }
      }
      3 { # Zapper
        $grid[[int]$Mem[$pie + 1]][[int]$Mem[$pie + 2]] = '!'
      }
      4 { # Mud / Slime (3 tiles)
        $r = [int]$Mem[$pie + 1]; $c = [int]$Mem[$pie + 2]
        $grid[$r][$c] = '{'
        if ($c + 1 -lt 32) { $grid[$r][$c + 1] = '#' }
        if ($c + 2 -lt 32) { $grid[$r][$c + 2] = '}' }
      }
      5 { # Teleporter / Jumper (BASIC line 1201 / 3300)
        $grid[[int]$Mem[$pie + 1]][[int]$Mem[$pie + 2]] = 'T'
        $teleporterCount++
      }
      6 { # Fireman's Pole (vertical)
        $am = 3
        $len = [int]$Mem[$pie + 1]; $d = [int]$Mem[$pie + 2]; $col = [int]$Mem[$pie + 3]
        $grid[$d][$col] = '^'
        for ($s = 1; $s -le ($len - 2); $s++) {
          $grid[$d + $s][$col] = '|'
        }
        $grid[$d + $len - 1][$col] = 'v'
      }
      7 { # Stairs down-right
        $am = 3
        $len = [int]$Mem[$pie + 1]; $d = [int]$Mem[$pie + 2]; $col = [int]$Mem[$pie + 3]
        for ($s = 0; $s -lt $len; $s++) {
          if ($col + $s - 1 -ge 0) { $grid[$d + $s][$col + $s - 1] = 'L' }
          if ($col + $s -lt 32)    { $grid[$d + $s][$col + $s] = '>' }
        }
      }
      8 { # Stairs down-left
        $am = 3
        $len = [int]$Mem[$pie + 1]; $d = [int]$Mem[$pie + 2]; $col = [int]$Mem[$pie + 3]
        for ($s = 0; $s -lt $len; $s++) {
          if ($col - $s -ge 0)     { $grid[$d + $s][$col - $s] = '<' }
          if ($col - $s + 1 -lt 32){ $grid[$d + $s][$col - $s + 1] = '/' }
        }
      }
      default {
        throw "Unknown special tile type $t in level $LevNo at address $pie"
      }
    }
    $pie += $am
  }

  # 9080: 7 skeleton pieces (1..7)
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

  # 9102: Up to 8 monster records (10 bytes each; game loop 8030 processes first 7)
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

      $leftPx = $minCol * 8
      # Original right turn triggers when x1 + 2 >= maxCol; for 16px remake sprites
      # (maxCol - 1) * 8 aligns the sprite's right edge with the original patrol boundary.
      $rightPx = ($maxCol - 1) * 8
      if ($rightPx -lt $leftPx) { $rightPx = $leftPx }

      $startPx = $startCol * 8
      if ($startPx -lt $leftPx) { $startPx = $leftPx }
      if ($startPx -gt $rightPx) { $startPx = $rightPx }

      $pps = if ($delay -gt 0) { [Math]::Round($PlayerSpeedPPS / $delay, 2) } else { $PlayerSpeedPPS }
      if ($phase -gt 100) { $pps = -$pps }

      if ($UseRawMonsterIndex) {
        $animNo = $origIdx
      } elseif ($MonsterAnimMap.ContainsKey($origIdx)) {
        $animNo = $MonsterAnimMap[$origIdx]
      } else {
        $animNo = $DefaultPlaceholderAnim
      }

      $monsters.Add([PSCustomObject]@{
        Row            = $row
        Left           = $leftPx
        Right          = $rightPx
        Start          = $startPx
        PPS            = $pps
        AnimationNo    = $animNo
        OrigMonsterIdx = $origIdx
        OrigDelay      = $delay
        OrigInk        = $ink
        OrigStartCol   = $startCol
        OrigMinCol     = $minCol
        OrigMaxCol     = $maxCol
      })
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
    OddStageNo      = (2 * $LevNo - 1)
    AddressHex      = ("0x{0:X4}" -f $ptr)
    HeaderByte0     = $ti
    OrigWallTile    = $origWallTile
    WallTileIndex   = $wallTileIndex
    TeleporterCount = $teleporterCount
    TileRows        = $tileRows
    Monsters        = $monsters
  }
}

function Format-MapJson {
  param([PSCustomObject]$Level)

  $inv = [System.Globalization.CultureInfo]::InvariantCulture
  $sb = New-Object System.Text.StringBuilder
  [void]$sb.AppendLine("{")
  [void]$sb.AppendLine('  "Type" : "Constructing",')
  [void]$sb.AppendLine('  "Game" : "Original",')
  [void]$sb.AppendLine('  "Author" : "Colin Stewart",')
  [void]$sb.AppendLine(('  "Name" : "Original Map {0:D2}",' -f $Level.OddStageNo))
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
if (-not (Test-Path $OutDir)) {
  New-Item -ItemType Directory -Path $OutDir | Out-Null
}

$summaryLines = New-Object System.Collections.Generic.List[string]
$summaryLines.Add("Frank N Stein (ZX Spectrum 1984) - Extracted 25 Original Constructing Levels")
$summaryLines.Add("Source: $Z80Path | PlayerSpeedPPS: $PlayerSpeedPPS")
$summaryLines.Add("=" * 78)

for ($lev = 1; $lev -le 25; $lev++) {
  $data = Extract-Level -Mem $mem -LevNo $lev
  $json = Format-MapJson -Level $data
  $outFile = Join-Path $OutDir ("orig_{0:D2}.json" -f $lev)
  [System.IO.File]::WriteAllText($outFile, $json, (New-Object System.Text.UTF8Encoding($false)))

  $mSummary = ($data.Monsters | ForEach-Object {
    "r=$($_.Row) [$($_.Left)..$($_.Right) s=$($_.Start)] pps=$($_.PPS) (del=$($_.OrigDelay) idx=$($_.OrigMonsterIdx) ink=$($_.OrigInk))"
  }) -join "; "

  $tpNote = if ($data.TeleporterCount -gt 0) { " TP=$($data.TeleporterCount)" } else { "" }
  $line = ("Lev {0,2} (Stage {1,2}, {2}, wall={3}{4}): {5}" -f $lev, $data.OddStageNo, $data.AddressHex, $data.OrigWallTile, $tpNote, $mSummary)
  $summaryLines.Add($line)
  Write-Host $line
}

$summaryPath = Join-Path $OutDir "summary.txt"
[System.IO.File]::WriteAllLines($summaryPath, $summaryLines, (New-Object System.Text.UTF8Encoding($false)))
Write-Host ""
Write-Host "Extracted 25 maps + summary.txt into: $OutDir"
