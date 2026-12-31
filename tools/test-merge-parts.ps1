<#
.SYNOPSIS
  Self-test for tools/split-release.ps1 merge-parts.bat generation (v0.2.2).
.DESCRIPTION
  Verifies the generated merge-parts.bat on a throwaway directory:
    1) happy path: parts merge and SHA256 matches       -> exit 0
    2) missing part: aborts before merging              -> exit 1
    3) corrupted part: SHA256 mismatch detected         -> exit 2 (+ merged zip deleted)
    4) format: CRLF-only, pure ASCII, has pause + all exit codes
    5) end-to-end: split-release.ps1 -ZipPath on a tiny file produced parts, SHA256SUMS
       and merge-parts.bat that verify and merge back to the original bytes.
  Exit code 0 = all passed, 1 = at least one failure.
.EXAMPLE
  powershell -NoProfile -ExecutionPolicy Bypass -File tools/test-merge-parts.ps1
#>
$ErrorActionPreference = "Stop"
$gen = Join-Path $PSScriptRoot "split-release.ps1"
$tmp = Join-Path $env:TEMP ("tcmnp-merge-test-" + [guid]::NewGuid().ToString("N").Substring(0,8))
New-Item -ItemType Directory -Path $tmp | Out-Null

$script:pass = 0
$script:fail = 0
function Check([string]$name, [bool]$cond, [string]$detail = "") {
  if ($cond) { $script:pass++; Write-Host ("  [PASS] " + $name) }
  else { $script:fail++; Write-Host ("  [FAIL] " + $name + $(if ($detail) { " :: " + $detail } else { "" })) }
}
function Sha([string]$p) {
  $sha = [System.Security.Cryptography.SHA256]::Create()
  $s = [System.IO.File]::OpenRead($p)
  try { ($sha.ComputeHash($s) | ForEach-Object { $_.ToString("x2") }) -join "" } finally { $s.Close(); $sha.Dispose() }
}
function Run-Bat([string]$batPath) {
  $line = '"' + $batPath + '" < nul'
  $out = (& cmd.exe /c $line 2>&1 | Out-String)
  return [pscustomobject]@{ Code = $LASTEXITCODE; Out = $out }
}

try {
  # ---------- fixture ----------
  $zip = "demo-pkg.zip"
  $p1 = "demo-pkg.zip.001"
  $p2 = "demo-pkg.zip.002"
  $b1 = [System.Text.Encoding]::ASCII.GetBytes("FIRST-PART-CONTENT-0123456789")
  $b2 = [System.Text.Encoding]::ASCII.GetBytes("SECOND-PART-CONTENT-ABCDEFGH")
  $dir = Join-Path $tmp "s1"
  New-Item -ItemType Directory -Path $dir | Out-Null
  [System.IO.File]::WriteAllBytes((Join-Path $dir $p1), $b1)
  [System.IO.File]::WriteAllBytes((Join-Path $dir $p2), $b2)
  $merged = New-Object byte[] ($b1.Length + $b2.Length)
  [Array]::Copy($b1, 0, $merged, 0, $b1.Length)
  [Array]::Copy($b2, 0, $merged, $b1.Length, $b2.Length)
  $mergedPath = Join-Path $dir $zip
  [System.IO.File]::WriteAllBytes($mergedPath, $merged)
  $h1 = Sha (Join-Path $dir $p1); $h2 = Sha (Join-Path $dir $p2); $hm = Sha $mergedPath
  $sums = @(
    "$h1  $p1",
    "$h2  $p2",
    "$hm  $zip"
  ) -join "`r`n"
  [System.IO.File]::WriteAllText((Join-Path $dir "SHA256SUMS.txt"), ($sums + "`r`n"), [System.Text.Encoding]::ASCII)

  $bat = Join-Path $dir "merge-parts.bat"
  $genCmd = "& '" + $gen + "' -EmitMergeBatOnly -BatZipName '" + $zip + "' -BatPartNames @('" + $p1 + "','" + $p2 + "') -BatOutFile '" + $bat + "'"
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -Command $genCmd | Out-Null
  if (-not (Test-Path $bat)) { throw "generator did not write $bat" }

  Write-Host "--- 4) format (CRLF / ASCII / pause / exit codes) ---"
  $bytes = [System.IO.File]::ReadAllBytes($bat)
  $ascii = -not ($bytes | Where-Object { $_ -gt 127 })
  $text = [System.Text.Encoding]::ASCII.GetString($bytes)
  $lf = ([regex]::Matches($text, "(?<!`r)`n")).Count
  $crlf = ([regex]::Matches($text, "`r`n")).Count
  Check "pure ASCII" $ascii ("non-ascii bytes found: " + (($bytes | Where-Object { $_ -gt 127 } | Select-Object -First 1)))
  Check "no bare LF (CRLF only)" ($lf -eq 0 -and $crlf -gt 20) ("bareLF=$lf CRLF=$crlf")
  Check "has pause" ($text -match "(?m)^pause\r?$")
  Check "has exit /b 0/1/2" (($text -match "exit /b 0") -and ($text -match "exit /b 1") -and ($text -match "exit /b 2"))
  Check "has sha256 mismatch branch" ($text -match "sha256 mismatch")
  Check "compares with SHA256SUMS.txt" ($text -match "SHA256SUMS\.txt")

  Write-Host "--- 1) happy path -> exit 0 ---"
  Remove-Item $mergedPath -Force
  $r = Run-Bat $bat
  Check "exit code 0" ($r.Code -eq 0) ("code=$($r.Code) out=$($r.Out)")
  Check "merged zip recreated with original bytes" ((Test-Path $mergedPath) -and ((Sha $mergedPath) -eq $hm))
  Check "output says all parts verified" ($r.Out -match "\[OK\] All parts verified")

  Write-Host "--- 2) missing part -> exit 1 ---"
  Remove-Item $mergedPath -Force
  Remove-Item (Join-Path $dir $p2) -Force
  $r = Run-Bat $bat
  Check "exit code 1" ($r.Code -eq 1) ("code=$($r.Code) out=$($r.Out)")
  Check "names the missing part" ($r.Out -match "missing part: demo-pkg\.zip\.002")
  Check "no merged zip left behind" (-not (Test-Path $mergedPath))
  [System.IO.File]::WriteAllBytes((Join-Path $dir $p2), $b2)

  Write-Host "--- 3) corrupted part -> exit 2 ---"
  $bad = [byte[]]$b2.Clone(); $bad[0] = $bad[0] -bxor 0xFF
  [System.IO.File]::WriteAllBytes((Join-Path $dir $p2), $bad)
  $r = Run-Bat $bat
  Check "exit code 2" ($r.Code -eq 2) ("code=$($r.Code) out=$($r.Out)")
  Check "reports sha256 mismatch on the part" ($r.Out -match "sha256 mismatch: demo-pkg\.zip\.002")
  Check "merged zip deleted on failure" (-not (Test-Path $mergedPath))

  Write-Host "--- 5) end-to-end split-release.ps1 on a tiny file ---"
  $src = Join-Path $tmp "tiny.bin"
  $payload = New-Object byte[] 30000
  (New-Object System.Random 42).NextBytes($payload)
  [System.IO.File]::WriteAllBytes($src, $payload)
  $e2e = Join-Path $tmp "e2e"
  New-Item -ItemType Directory -Path $e2e | Out-Null
  $tinyZip = Join-Path $e2e "tiny-run.zip"
  Copy-Item $src $tinyZip
  & powershell.exe -NoProfile -ExecutionPolicy Bypass -File $gen -ZipPath $tinyZip -OutDir $e2e -PartBytes 8192 | Out-Null
  $e2eParts = @(Get-ChildItem $e2e | Where-Object { $_.Name -match '^tiny-run\.zip\.\d{3}$' } | Sort-Object Name)
  Check "split produced 4 parts of <=8192 B" (($e2eParts.Count -eq 4) -and (@($e2eParts | Where-Object { $_.Length -le 8192 }).Count -eq 4)) ("parts=" + $e2eParts.Count)
  $sumsLines = @(Get-Content (Join-Path $e2e "SHA256SUMS.txt"))
  Check "SHA256SUMS.txt has 6 lines (4 parts + merged + merge-parts.bat)" ($sumsLines.Count -eq 6) ("lines=" + $sumsLines.Count)
  Check "manifest covers merge-parts.bat with matching hash" (($sumsLines | Where-Object { $_ -match '^\S{64}  merge-parts\.bat$' }).Count -eq 1 -and $sumsLines[-1] -eq ((Sha (Join-Path $e2e "merge-parts.bat")) + "  merge-parts.bat"))
  $ebat = Join-Path $e2e "merge-parts.bat"
  Remove-Item $tinyZip -Force
  $r = Run-Bat $ebat
  Check "generated bat exits 0" ($r.Code -eq 0) ("code=$($r.Code) out=$($r.Out)")
  Check "merged zip bytes identical to original" ((Test-Path $tinyZip) -and ((Sha $tinyZip) -eq (Sha $src)))

  Write-Host "--- 6) optional manifest signing (-SignKey) ---"
  if (-not (Get-Command ssh-keygen -ErrorAction SilentlyContinue)) {
    Write-Host "  [SKIP] ssh-keygen not in PATH"
  } else {
    $sdir = Join-Path $tmp "sign"
    New-Item -ItemType Directory -Path $sdir | Out-Null
    $key = Join-Path $sdir "testkey"
    & ssh-keygen -q -t ed25519 -N '""' -f $key 2>&1 | Out-Null
    if (-not (Test-Path $key)) {
      Check "temp ssh key created for signing test" $false
    } else {
      $sz = Join-Path $sdir "signed.zip"
      Copy-Item $src $sz
      & powershell.exe -NoProfile -ExecutionPolicy Bypass -File $gen -ZipPath $sz -OutDir $sdir -PartBytes 8192 -SignKey $key | Out-Null
      $sig = Join-Path $sdir "SHA256SUMS.txt.sig"
      Check "signature file SHA256SUMS.txt.sig written" (Test-Path $sig)
      $allowed = Join-Path $sdir "allowed_signers"
      [System.IO.File]::WriteAllText($allowed, ("tester " + (Get-Content ($key + ".pub") -Raw).Trim() + "`n"), [System.Text.Encoding]::ASCII)
      $inFile = Join-Path $sdir "manifest.in"
      [System.IO.File]::WriteAllText($inFile, (Get-Content (Join-Path $sdir "SHA256SUMS.txt") -Raw), [System.Text.Encoding]::ASCII)
      $line = 'ssh-keygen -Y verify -f "' + $allowed + '" -I tester -n file -s "' + $sig + '" < "' + $inFile + '"'
      $out = (& cmd.exe /c $line 2>&1 | Out-String)
      Check "signature verifies (ssh-keygen -Y verify, namespace file)" ($LASTEXITCODE -eq 0) ("out=" + $out)
    }
  }
}
finally {
  Remove-Item $tmp -Recurse -Force -ErrorAction SilentlyContinue
}

Write-Host ""
Write-Host ("RESULT: {0} passed, {1} failed" -f $script:pass, $script:fail)
if ($script:fail -gt 0) { exit 1 } else { exit 0 }
