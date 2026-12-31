<#
.SYNOPSIS
  Split the RDesk-built Windows portable zip into fixed-size parts, emit complete
  checksums, and generate a self-verifying merge-parts.bat (v0.2.2 起).
.DESCRIPTION
  1) Split into N parts: <base>.zip.001 ... <base>.zip.NNN
  2) Generate SHA256SUMS.txt containing the SHA256 of EVERY part AND the merged zip
     -- fixes the v0.2.0 issue where SHA256SUMS.txt had only the merged line (audit F3)
  3) SHA256SUMS.txt also covers merge-parts.bat itself (second audit P2), and can
     be signed: -SignKey <ssh private key> -> SHA256SUMS.txt.sig (ssh-keygen -Y sign, namespace file)
  4) Generate merge-parts.bat that (unlike the v0.2.1 script):
     - refuses to run when a part or SHA256SUMS.txt is missing            -> exit 1
     - aborts when copy /b fails                                          -> exit 1
     - recomputes SHA256 of every part and of the merged zip and compares
       against SHA256SUMS.txt (any mismatch)                              -> exit 2
     - deletes the untrusted merged zip on verification failure
     - always ends with pause (success and failure paths), exit /b 0 on success
     - is pure ASCII + CRLF (no mojibake / mixed line endings)
.PARAMETER ZipPath
  Full path to the zip to split (e.g. tcmnetpharma-0.2.2-windows-final.zip)
.PARAMETER OutDir
  Output directory for parts, default dist/
.PARAMETER PartBytes
  Bytes per part, default 83886080 (80 MiB)
.PARAMETER EmitMergeBatOnly
  Test hook: do not split anything; only render merge-parts.bat from -BatZipName /
  -BatPartNames into -BatOutFile. Used by tools/test-merge-parts.ps1.
.PARAMETER SignKey
  Optional path to an SSH private key. When given, SHA256SUMS.txt is signed into
  SHA256SUMS.txt.sig (ssh-keygen -Y sign -f <key> -n file SHA256SUMS.txt).
  Verify with: ssh-keygen -Y verify -f allowed_signers -I <identity> -n file -s SHA256SUMS.txt.sig < SHA256SUMS.txt
.EXAMPLE
  powershell -ExecutionPolicy Bypass -File tools/split-release.ps1 `
    -ZipPath "tcmnetpharma-0.2.2-windows-final.zip" -OutDir dist
#>
param(
  [Parameter(Mandatory = $false)] [string]$ZipPath,
  [string]$OutDir = "dist",
  [long]$PartBytes = 83886080,
  [switch]$EmitMergeBatOnly,
  [string]$BatZipName,
  [string[]]$BatPartNames,
  [string]$BatOutFile,
  [string]$SignKey = ""
)

$ErrorActionPreference = "Stop"

function Compute-Sha256File ($path) {
  $sha = [System.Security.Cryptography.SHA256]::Create()
  $s   = [System.IO.File]::OpenRead($path)
  try { ($sha.ComputeHash($s) | ForEach-Object { $_.ToString("x2") }) -join "" }
  finally { $s.Close(); $sha.Dispose() }
}

function New-MergeBatContent {
  param(
    [Parameter(Mandatory = $true)] [string]$ZipName,
    [Parameter(Mandatory = $true)] [string[]]$PartNames,
    [string]$SumsName = "SHA256SUMS.txt"
  )
  if (-not $ZipName) { throw "BatZipName/ZipName is required" }
  if (-not $PartNames -or $PartNames.Count -lt 1) { throw "BatPartNames/PartNames is required" }

  $partList = ($PartNames -join " ")
  $copySrc  = ($PartNames -join " + ")

  $lines = @(
    "@echo off",
    "setlocal EnableExtensions EnableDelayedExpansion",
    "cd /d `"%~dp0`"",
    "",
    "set `"ZIP=$ZipName`"",
    "set `"SUMS=$SumsName`"",
    "set `"PARTS=$partList`"",
    "",
    "echo ============================================================",
    "echo  tcmnetpharma portable package: merge parts and verify SHA256",
    "echo ============================================================",
    "echo.",
    "",
    "rem --- step 1: every part and the checksum manifest must exist ---",
    "if not exist `"%SUMS%`" (",
    "  echo [FAIL] SHA256SUMS.txt not found next to this script.",
    "  goto :fail1",
    ")",
    "for %%F in (%PARTS%) do (",
    "  if not exist `"%%F`" (",
    "    echo [FAIL] missing part: %%F",
    "    goto :fail1",
    "  )",
    ")",
    "",
    "rem --- step 2: merge parts in order ---",
    "echo [1/3] merging parts with copy /b ...",
    "copy /b $copySrc `"%ZIP%`" >nul",
    "if errorlevel 1 (",
    "  echo [FAIL] copy /b failed. Free disk space or check permissions, then retry.",
    "  goto :fail1",
    ")",
    "",
    "rem --- step 3: verify every part against SHA256SUMS.txt ---",
    "echo [2/3] verifying each part against %SUMS% ...",
    "for %%F in (%PARTS%) do (",
    "  set `"ACT=`"",
    "  for /f `"skip=1 delims=`" %%H in ('certutil -hashfile `"%%F`" SHA256') do if not defined ACT set `"ACT=%%H`"",
    "  set `"ACT=!ACT: =!`"",
    "  set `"EXP=`"",
    "  for /f `"usebackq tokens=1,2`" %%A in (`"%SUMS%`") do if /i `"%%B`"==`"%%F`" set `"EXP=%%A`"",
    "  if /i not `"!ACT!`"==`"!EXP!`" (",
    "    echo [FAIL] sha256 mismatch: %%F",
    "    echo        expected: !EXP!",
    "    echo        actual  : !ACT!",
    "    goto :fail2",
    "  )",
    "  echo   [OK] %%F",
    ")",
    "",
    "rem --- step 4: verify the merged zip against SHA256SUMS.txt ---",
    "echo [3/3] verifying merged zip against %SUMS% ...",
    "set `"ACT=`"",
    "for /f `"skip=1 delims=`" %%H in ('certutil -hashfile `"%ZIP%`" SHA256') do if not defined ACT set `"ACT=%%H`"",
    "set `"ACT=!ACT: =!`"",
    "set `"EXP=`"",
    "for /f `"usebackq tokens=1,2`" %%A in (`"%SUMS%`") do if /i `"%%B`"==`"%ZIP%`" set `"EXP=%%A`"",
    "if /i not `"!ACT!`"==`"!EXP!`" (",
    "  echo [FAIL] sha256 mismatch: %ZIP%",
    "  echo        expected: !EXP!",
    "  echo        actual  : !ACT!",
    "  goto :fail2",
    ")",
    "echo   [OK] %ZIP%",
    "",
    "echo.",
    "echo [OK] All parts verified. The merged zip is ready to unzip.",
    "echo.",
    "pause",
    "exit /b 0",
    "",
    ":fail2",
    "echo.",
    "echo [FAIL] Verification failed. Do NOT use the merged file.",
    "echo        Delete it, re-download the damaged or missing part, and run again.",
    "echo.",
    "if exist `"%ZIP%`" del /q `"%ZIP%`"",
    "pause",
    "exit /b 2",
    "",
    ":fail1",
    "echo.",
    "echo [FAIL] Merge aborted.",
    "echo.",
    "pause",
    "exit /b 1"
  )
  # CRLF only, pure ASCII -> no mixed line endings, no mojibake
  return (($lines -join "`r`n") + "`r`n")
}

if ($EmitMergeBatOnly) {
  if (-not $BatOutFile) { throw "-BatOutFile is required with -EmitMergeBatOnly" }
  $content = New-MergeBatContent -ZipName $BatZipName -PartNames $BatPartNames
  [System.IO.File]::WriteAllText($BatOutFile, $content, [System.Text.Encoding]::ASCII)
  Write-Host ("  wrote merge-parts.bat (test mode) -> {0}" -f $BatOutFile)
  exit 0
}

if (-not $ZipPath) { throw "-ZipPath is required (or use -EmitMergeBatOnly for tests)" }
if (-not (Test-Path $ZipPath)) { Write-Error "zip not found: $ZipPath"; exit 1 }

$zip     = (Resolve-Path $ZipPath).Path
$zipName = Split-Path $zip -Leaf
$base    = [System.IO.Path]::GetFileNameWithoutExtension($zipName)

if (-not (Test-Path $OutDir)) { New-Item -ItemType Directory -Path $OutDir | Out-Null }

$reader = [System.IO.File]::OpenRead($zip)
$buf    = New-Object byte[] $PartBytes
$lines  = [System.Collections.Generic.List[string]]::new()
$parts  = [System.Collections.Generic.List[string]]::new()
$i = 1
try {
  while (($read = $reader.Read($buf, 0, $buf.Length)) -gt 0) {
    $partName = "{0}.zip.{1:D3}" -f $base, $i
    $partPath = Join-Path $OutDir $partName
    $writer   = [System.IO.File]::Create($partPath)
    try { $writer.Write($buf, 0, $read) } finally { $writer.Close() }
    $hash = Compute-Sha256File $partPath
    $lines.Add("$hash  $partName")
    $parts.Add($partName)
    Write-Host ("  wrote {0,-44} {1,12} B  sha256 {2}" -f $partName, $read, $hash.Substring(0, 16))
    $i++
  }
} finally { $reader.Close() }

# Whole-file hash of the merged zip (the merged zip line of SHA256SUMS.txt)
$mergedHash = Compute-Sha256File $zip
$lines.Add("$mergedHash  $zipName")

# Write merge-parts.bat (v0.2.2: validating, pausing, ASCII, CRLF)
$batContent = New-MergeBatContent -ZipName $zipName -PartNames $parts.ToArray()
$batPath = Join-Path $OutDir "merge-parts.bat"
[System.IO.File]::WriteAllText($batPath, $batContent, [System.Text.Encoding]::ASCII)
Write-Host ("  wrote merge-parts.bat  (verify {0} parts + merged, CRLF/ASCII)" -f $parts.Count)

# Manifests also covers merge-parts.bat itself (second audit P2: single, incomplete anchor)
$batHash = Compute-Sha256File $batPath
$lines.Add("$batHash  merge-parts.bat")
$sumsPath = Join-Path $OutDir "SHA256SUMS.txt"
Set-Content -Path $sumsPath -Value $lines -Encoding ASCII
Write-Host ("  wrote SHA256SUMS.txt  ({0} lines = {1} parts + 1 merged + 1 merge-parts.bat)" -f $lines.Count, $parts.Count)

if ($SignKey) {
  if (-not (Test-Path $SignKey)) { throw "sign key not found: $SignKey" }
  if (-not (Get-Command ssh-keygen -ErrorAction SilentlyContinue)) { throw "ssh-keygen not found in PATH" }
  $sigPath = "$sumsPath.sig"
  if (Test-Path $sigPath) { Remove-Item $sigPath -Force }
  # ssh-keygen writes progress to stderr; PS 5.1 + EAP Stop would treat that as a
  # terminating NativeCommandError, so relax EAP for this call only.
  $prevEap = $ErrorActionPreference
  $ErrorActionPreference = "Continue"
  & ssh-keygen -Y sign -f $SignKey -n file $sumsPath 2>$null | Out-Null
  $signExit = $LASTEXITCODE
  $ErrorActionPreference = $prevEap
  if ($signExit -ne 0 -or -not (Test-Path $sigPath)) { throw "ssh-keygen -Y sign failed (exit $signExit)" }
  Write-Host ("  wrote SHA256SUMS.txt.sig  (ssh-keygen -Y sign, -n file, key {0})" -f (Split-Path $SignKey -Leaf))
} else {
  Write-Host "  NOTE: SHA256SUMS.txt left UNSIGNED (pass -SignKey <ssh private key> to emit SHA256SUMS.txt.sig)"
}

Write-Host ""
Write-Host "Done. dist/ contents:"
Get-ChildItem $OutDir | ForEach-Object { Write-Host ("  {0,-44} {1,12} B" -f $_.Name, $_.Length) }
