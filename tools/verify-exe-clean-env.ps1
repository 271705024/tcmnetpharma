<#
.SYNOPSIS
    Clean-machine acceptance check for the tcmnetpharma Windows portable build.

.DESCRIPTION
    Semi-automated P0-2 acceptance (QA-CHECKLIST.md section 4). Runs on a
    CLEAN Windows machine (no system R, no previously installed package).
    It automates every check that does not need a human eye:

      S1  clean-environment assertion (system R / user R library / stale env vars)
      S2  release download integrity (optional: -ReleaseDir with SHA256SUMS.txt)
      S3  bundle structure + 19 bundled parquet + 4 distribution declarations
      S4  headless functional smoke using the BUNDLED R runtime
      S5  optional GUI launch (-LaunchGui) + process-alive check
      S6  machine-readable acceptance report (Markdown)

    Two checks remain MANUAL by design and are listed in the report:
      - visual confirmation of the GUI window and a four-step analysis
      - exporting a PNG and opening it

    IMPORTANT (verified 2026-11-11 against the v0.2.1 final zip):
      The exe distribution is SELF-CONTAINED. All 19 parquet files are already
      inside packages/library/tcmnetpharma/extdata/. There is NO fetch-data.R
      in the bundle and no first-run download from Zenodo. The earlier QA
      checklist step 4 ("first-run auto fetch via tools/fetch-data.R") applied
      to the R package / CI layer, NOT to the exe layer, and was corrected.

    LANGUAGE NOTE: all literals in this file are ASCII on purpose. Windows
    PowerShell 5.1 reads BOM-less .ps1 as ANSI, so non-ASCII string constants
    get mangled (same class of defect as the project's E8 encoding rule).
    Chinese instructions live in docs/QA-EXE-ACCEPTANCE.md instead.

.PARAMETER BundleRoot
    Extracted bundle directory (the folder containing tcmnetpharma.exe).
    If omitted, auto-detect: a single sibling/child directory matching
    tcmnetpharma-*-windows.

.PARAMETER ReleaseDir
    Optional directory holding the downloaded release parts + SHA256SUMS.txt.
    When given, S2 verifies every listed file hash.

.PARAMETER LaunchGui
    Launch tcmnetpharma.exe and check the process stays alive for 20 seconds.

.PARAMETER SkipCleanEnvCheck
    Treat S1 findings as warnings instead of failures (useful when re-running
    on a developer machine). Do NOT use for the official acceptance run.

.PARAMETER ReportDir
    Where to write acceptance-report-<timestamp>.md. Default: current dir.

.EXAMPLE
    powershell -ExecutionPolicy Bypass -File .\verify-exe-clean-env.ps1 `
        -BundleRoot "D:\tcmnetpharma-0.2.1-windows" -LaunchGui

.EXAMPLE
    powershell -ExecutionPolicy Bypass -File .\verify-exe-clean-env.ps1 `
        -ReleaseDir "D:\release" -BundleRoot "D:\release\tcmnetpharma-0.2.1-windows"

.NOTES
    Exit codes: 0 = no FAIL, 1 = at least one FAIL, 2 = script-level error.
    Requires no modules, no admin rights, no network.
#>
[CmdletBinding()]
param(
    [string]$BundleRoot = "",
    [string]$ReleaseDir = "",
    [switch]$LaunchGui,
    [switch]$SkipCleanEnvCheck,
    [string]$ReportDir = ""
)

$ErrorActionPreference = 'Stop'
$script:Results = New-Object System.Collections.ArrayList
$script:FailCount = 0

function Add-Result {
    param(
        [Parameter(Mandatory = $true)][string]$Step,
        [Parameter(Mandatory = $true)][ValidateSet('PASS', 'FAIL', 'WARN', 'SKIP', 'INFO')][string]$Status,
        [string]$Detail = ""
    )
    if ($Status -eq 'FAIL') { $script:FailCount++ }
    [void]$script:Results.Add([pscustomobject]@{
            Step   = $Step
            Status = $Status
            Detail = $Detail
        })
    $line = "[{0,-4}] {1,-7} {2}" -f $Status, $Step, $Detail
    Write-Host $line
}

function Test-RequiredFile {
    param([string]$Root, [string]$Rel, [string]$Why)
    $p = Join-Path $Root $Rel
    if (Test-Path -LiteralPath $p -PathType Leaf) {
        return $true
    }
    Add-Result -Step 'S3' -Status 'FAIL' -Detail ("MISSING {0} ({1})" -f $Rel, $Why)
    return $false
}

# ---------------------------------------------------------------------------
# Resolve bundle root
# ---------------------------------------------------------------------------
if ([string]::IsNullOrWhiteSpace($BundleRoot)) {
    $candidates = @()
    $candidates += Get-ChildItem -LiteralPath (Get-Location).Path -Directory -ErrorAction SilentlyContinue |
        Where-Object { $_.Name -like 'tcmnetpharma-*-windows' }
    if ($ReleaseDir -and (Test-Path -LiteralPath $ReleaseDir)) {
        $candidates += Get-ChildItem -LiteralPath $ReleaseDir -Directory -ErrorAction SilentlyContinue |
            Where-Object { $_.Name -like 'tcmnetpharma-*-windows' }
    }
    $candidates = @($candidates | Sort-Object FullName -Unique)
    if ($candidates.Count -eq 1) { $BundleRoot = $candidates[0].FullName }
}
if ([string]::IsNullOrWhiteSpace($BundleRoot)) {
    Write-Host "BundleRoot not given and could not be auto-detected. Use -BundleRoot <dir>." -ForegroundColor Red
    exit 2
}
try {
    $BundleRoot = (Resolve-Path -LiteralPath $BundleRoot -ErrorAction Stop).Path
} catch {
    Write-Host ("BundleRoot does not exist: {0}" -f $BundleRoot) -ForegroundColor Red
    exit 2
}
Write-Host ("Bundle root: {0}" -f $BundleRoot)
Write-Host ("Run time   : {0}" -f (Get-Date -Format 'yyyy-MM-dd HH:mm:ss zzz'))
Write-Host ""

# ---------------------------------------------------------------------------
# S1 - clean environment assertion
# ---------------------------------------------------------------------------
Write-Host "--- S1 clean environment ---"
$cleanIssues = New-Object System.Collections.ArrayList

foreach ($exe in @('R.exe', 'Rscript.exe')) {
    $cmd = Get-Command $exe -ErrorAction SilentlyContinue
    if ($cmd) { [void]$cleanIssues.Add(("system {0} on PATH: {1}" -f $exe, $cmd.Source)) }
}
# NOTE: do NOT use `Get-ChildItem Env:` here. PS 5.1 throws
# "An item with the same key has already been added" on machines whose
# environment block has case-duplicated keys (observed on this project's
# Windows box). The .NET enumerator returns plain key names and is safe.
$staleVars = @([System.Environment]::GetEnvironmentVariables().Keys |
        Where-Object { $_ -match '^(R_LIBS|R_LIBS_USER|R_USER|R_HOME|R_ENVIRON|TCMNETPHARMA_)' })
foreach ($v in $staleVars) { [void]$cleanIssues.Add(("stale env var {0}" -f $v)) }

$userLibs = @(
    (Join-Path $env:USERPROFILE 'Documents\R\win-library'),
    (Join-Path $env:LOCALAPPDATA 'R\win-library'),
    (Join-Path $env:APPDATA 'R\win-library')
)
foreach ($lib in $userLibs) {
    if (Test-Path -LiteralPath $lib) {
        $installed = Get-ChildItem -LiteralPath $lib -Directory -Filter 'tcmnetpharma' -Recurse -ErrorAction SilentlyContinue
        if ($installed) { [void]$cleanIssues.Add(("old tcmnetpharma installed under {0}" -f $lib)) }
    }
}

if ($cleanIssues.Count -eq 0) {
    Add-Result -Step 'S1' -Status 'PASS' -Detail 'no system R on PATH, no stale R/TCMNP vars, no old installed package'
} else {
    $detail = ($cleanIssues -join '; ')
    $status = 'FAIL'
    if ($SkipCleanEnvCheck) { $status = 'WARN' }
    Add-Result -Step 'S1' -Status $status -Detail $detail
}

# ---------------------------------------------------------------------------
# S2 - release download integrity (optional)
# ---------------------------------------------------------------------------
Write-Host "--- S2 release download integrity ---"
if ([string]::IsNullOrWhiteSpace($ReleaseDir)) {
    Add-Result -Step 'S2' -Status 'SKIP' -Detail 'no -ReleaseDir given; run with -ReleaseDir to verify SHA256SUMS.txt'
} elseif (-not (Test-Path -LiteralPath (Join-Path $ReleaseDir 'SHA256SUMS.txt') -PathType Leaf)) {
    Add-Result -Step 'S2' -Status 'FAIL' -Detail 'SHA256SUMS.txt not found in ReleaseDir'
} else {
    $sumFile = Join-Path $ReleaseDir 'SHA256SUMS.txt'
    $rows = @(Get-Content -LiteralPath $sumFile | Where-Object { $_ -match '^([0-9a-fA-F]{64})\s+\*?(.+)$' })
    if ($rows.Count -eq 0) {
        Add-Result -Step 'S2' -Status 'FAIL' -Detail 'SHA256SUMS.txt has no parseable "<64hex>  <file>" rows'
    } else {
        $bad = New-Object System.Collections.ArrayList
        foreach ($row in $rows) {
            $m = [regex]::Match($row, '^([0-9a-fA-F]{64})\s+\*?(.+)$')
            $expected = $m.Groups[1].Value.ToLowerInvariant()
            $name = $m.Groups[2].Value.Trim()
            $f = Join-Path $ReleaseDir $name
            if (-not (Test-Path -LiteralPath $f -PathType Leaf)) {
                [void]$bad.Add(("missing: {0}" -f $name)); continue
            }
            $actual = (Get-FileHash -LiteralPath $f -Algorithm SHA256).Hash.ToLowerInvariant()
            if ($actual -ne $expected) { [void]$bad.Add(("hash mismatch: {0}" -f $name)) }
        }
        if ($bad.Count -eq 0) {
            Add-Result -Step 'S2' -Status 'PASS' -Detail ("{0} listed file(s) match SHA256SUMS.txt" -f $rows.Count)
        } else {
            Add-Result -Step 'S2' -Status 'FAIL' -Detail (($bad -join '; '))
        }
    }
}

# ---------------------------------------------------------------------------
# S3 - bundle structure (criteria reused from data-raw/tools/build_app.py [4/5])
# ---------------------------------------------------------------------------
Write-Host "--- S3 bundle structure ---"
$REQUIRED = @(
    @('tcmnetpharma.exe', 'GUI launcher'),
    @('app/app.R', 'GUI entry'),
    @('app/DESCRIPTION', 'app metadata'),
    @('app/www/index.html', 'GUI front page'),
    @('packages/library/tcmnetpharma/DESCRIPTION', 'package body'),
    @('packages/library/tcmnetpharma/BUILD-INFO.json', 'build identity'),
    @('runtime/R/bin/x64/Rscript.exe', 'bundled R interpreter'),
    @('runtime/R/share/R/nspackloader.R', 'lazy-load loader'),
    @('runtime/R/share/Rd/macros/system.Rd', 'Rd macros (fatal if missing)'),
    @('runtime/R/doc/html/R.css', 'help index CSS'),
    @('runtime/R/etc/Rprofile.site', 'cli exit fix injection point'),
    @('LICENSE.txt', 'GPL-3 license copy'),
    @('CITATION.txt', 'DOI citations'),
    @('BUILD-INFO.txt', 'human-readable build identity')
)
$missing = 0
foreach ($r in $REQUIRED) {
    if (-not (Test-RequiredFile -Root $BundleRoot -Rel $r[0] -Why $r[1])) { $missing++ }
}
if ($missing -eq 0) {
    Add-Result -Step 'S3' -Status 'PASS' -Detail ("{0} required bundle files present" -f $REQUIRED.Count)
}

# 19 bundled parquet (list copied verbatim from tools/fetch-data.R)
$parquet = @(
    'disease_main', 'disease_target', 'etcm2_disease_gene', 'etcm2_herb_property',
    'etcm2_herb_target', 'etcm2_mol_adme', 'herb_key_collapse', 'herb_key_map',
    'herb_main', 'layer_a_disease_ontology_map', 'mol_entity_alias',
    'provenance_rows', 'provenance_tables', 'raw_unmapped',
    'standard_herb_mol_target', 'string_ppi_human', 'tcm_mol_indication',
    'tcm_network_compat', 'tcm_target_moa'
)
$extdata = Join-Path $BundleRoot 'packages/library/tcmnetpharma/extdata'
$pqBad = New-Object System.Collections.ArrayList
foreach ($name in $parquet) {
    $f = Join-Path $extdata ($name + '.parquet')
    if (-not (Test-Path -LiteralPath $f -PathType Leaf)) { [void]$pqBad.Add(("missing " + $name)) }
    elseif ((Get-Item -LiteralPath $f).Length -lt 1024) { [void]$pqBad.Add(("too small " + $name)) }
}
if ($pqBad.Count -eq 0) {
    Add-Result -Step 'S3' -Status 'PASS' -Detail ("all {0} parquet bundled and non-trivial" -f $parquet.Count)
} else {
    Add-Result -Step 'S3' -Status 'FAIL' -Detail ($pqBad -join '; ')
}

# distribution declarations: content-level checks (ASCII markers only)
$DOC_SPECS = @(
    @('LICENSE.txt', 30000, 'GNU GENERAL PUBLIC LICENSE'),
    @('CITATION.txt', 300, '10.5281/zenodo.'),
    @('BUILD-INFO.txt', 100, 'tcmnetpharma'),
    @('app/www/index.html', 1000, 'tcmnetpharma')
)
$docBad = New-Object System.Collections.ArrayList
foreach ($spec in $DOC_SPECS) {
    $f = Join-Path $BundleRoot $spec[0]
    if (-not (Test-Path -LiteralPath $f -PathType Leaf)) {
        [void]$docBad.Add(("missing " + $spec[0])); continue
    }
    if ((Get-Item -LiteralPath $f).Length -lt $spec[1]) { [void]$docBad.Add(("too small " + $spec[0])); continue }
    $raw = Get-Content -LiteralPath $f -Raw -Encoding UTF8
    if ($raw.IndexOf($spec[2], [System.StringComparison]::Ordinal) -lt 0) {
        [void]$docBad.Add(("marker not found in " + $spec[0] + ": " + $spec[2]))
    }
}
if ($docBad.Count -eq 0) {
    Add-Result -Step 'S3' -Status 'PASS' -Detail ("{0} declaration/page files pass content checks" -f $DOC_SPECS.Count)
} else {
    Add-Result -Step 'S3' -Status 'FAIL' -Detail ($docBad -join '; ')
}

# Metadata-consistency checks. These are WARN, not FAIL: they are known release
# documentation drift, not runtime defects. Kept visible so a sign-off cannot
# silently ignore them (project rule: "no check item != pass").
$citPath = Join-Path $BundleRoot 'CITATION.txt'
$biPath = Join-Path $BundleRoot 'BUILD-INFO.txt'
if ((Test-Path -LiteralPath $citPath) -and (Test-Path -LiteralPath $biPath)) {
    $cit = Get-Content -LiteralPath $citPath -Raw -Encoding UTF8
    $bi = Get-Content -LiteralPath $biPath -Raw -Encoding UTF8
    if ($cit.IndexOf('10.5281/zenodo.23681366', [System.StringComparison]::Ordinal) -lt 0) {
        Add-Result -Step 'S3' -Status 'WARN' -Detail 'CITATION.txt lacks dataset CONCEPT DOI 10.5281/zenodo.23681366 (uses a version DOI)'
    }
    if ($cit.IndexOf('10.5281/zenodo.23688902', [System.StringComparison]::Ordinal) -lt 0) {
        Add-Result -Step 'S3' -Status 'WARN' -Detail 'CITATION.txt lacks software CONCEPT DOI 10.5281/zenodo.23688902'
    }
    $mCit = [regex]::Match($cit, 'Version\s+(0\.\d+\.\d+)')
    $mBi = [regex]::Match($bi, 'version\s*:\s*(0\.\d+\.\d+)')
    if ($mCit.Success -and $mBi.Success -and ($mCit.Groups[1].Value -ne $mBi.Groups[1].Value)) {
        Add-Result -Step 'S3' -Status 'WARN' -Detail ("version drift: CITATION.txt says {0}, BUILD-INFO.txt says {1}" -f $mCit.Groups[1].Value, $mBi.Groups[1].Value)
    }
    # 2026-11-05 sign-off: Zheng, JianXiao (1st) + Yu, Hui Juan (2nd, corresponding).
    if ($cit.IndexOf('Yu, Hui Juan', [System.StringComparison]::Ordinal) -lt 0) {
        Add-Result -Step 'S3' -Status 'WARN' -Detail 'CITATION.txt lacks co-author "Yu, Hui Juan"'
    }
}

# Stale 0.2.0 strings in ANY root-level declaration file, including the two
# CJK-named ones. Never hardcode CJK literals here: PS 5.1 reads UTF-8-no-BOM
# scripts as ANSI and would garble them; enumerate *.txt by filesystem instead.
$declFiles = @(Get-ChildItem -LiteralPath $BundleRoot -Filter '*.txt' -File -ErrorAction SilentlyContinue)
foreach ($df in $declFiles) {
    $body = Get-Content -LiteralPath $df.FullName -Raw -Encoding UTF8
    if ([regex]::IsMatch($body, '(?<!\d)0\.2\.0(?!\d)')) {
        Add-Result -Step 'S3' -Status 'WARN' -Detail ("stale version 0.2.0 in " + $df.Name)
    }
}

# ---------------------------------------------------------------------------
# S4 - headless functional smoke with the BUNDLED R runtime
# ---------------------------------------------------------------------------
Write-Host "--- S4 headless R smoke ---"
$rscript = Join-Path $BundleRoot 'runtime/R/bin/x64/Rscript.exe'
if (-not (Test-Path -LiteralPath $rscript -PathType Leaf)) {
    Add-Result -Step 'S4' -Status 'FAIL' -Detail 'bundled Rscript.exe missing; cannot run functional smoke'
} else {
    $tmpR = Join-Path $env:TEMP ("tcmnp_smoke_" + [guid]::NewGuid().ToString('N') + ".R")
    $rCode = @'
root <- commandArgs(trailingOnly = TRUE)[1]
.libPaths(c(file.path(root, "packages", "library"), .libPaths()))
library(tcmnetpharma)
bid <- tcmnp_build_info("build_id")
cat("BUILD_ID:", bid, "\n")
p <- system.file("extdata", "disease_main.parquet", package = "tcmnetpharma")
stopifnot(nzchar(p), file.exists(p))
cat("DATA_OK:", basename(p), file.info(p)$size, "bytes\n")
d <- disease_target("Asthma")
stopifnot(is.data.frame(d), nrow(d) > 100)
cat("SMOKE_OK rows=", nrow(d), "\n", sep = "")
'@
    try {
        [System.IO.File]::WriteAllText($tmpR, $rCode, [System.Text.UTF8Encoding]::new($false))
        Push-Location $BundleRoot
        # Native stderr (R messages) must not become a terminating ErrorRecord:
        # with $ErrorActionPreference='Stop' PS 5.1 turns 2>&1 output into
        # NativeCommandError and aborts the run. Relax only around this call.
        $prevEap = $ErrorActionPreference
        $ErrorActionPreference = 'Continue'
        $out = & $rscript --no-save --no-restore $tmpR $BundleRoot 2>&1
        $rc = $LASTEXITCODE
        $ErrorActionPreference = $prevEap
        Pop-Location
        $text = ($out | Out-String)
        if ($rc -eq 0 -and $text -match 'SMOKE_OK') {
            $rows = [regex]::Match($text, 'SMOKE_OK rows=(\d+)').Groups[1].Value
            $bid = [regex]::Match($text, 'BUILD_ID:\s*(\S+)').Groups[1].Value
            Add-Result -Step 'S4' -Status 'PASS' -Detail ("library()+extdata+disease_target OK (rows={0}, build_id={1})" -f $rows, $bid)
        } else {
            $tail = ($text.Trim() -split "`n" | Select-Object -Last 6) -join ' | '
            if ([string]::IsNullOrWhiteSpace($tail)) {
                $tail = 'no output captured (bundled runtime may be missing DLLs)'
            }
            Add-Result -Step 'S4' -Status 'FAIL' -Detail ("R smoke rc={0}; {1}" -f $rc, $tail)
        }
    } catch {
        Add-Result -Step 'S4' -Status 'FAIL' -Detail ("smoke raised: " + $_.Exception.Message)
        if ((Get-Location).Path -eq $BundleRoot) { Pop-Location }
    } finally {
        Remove-Item -LiteralPath $tmpR -Force -ErrorAction SilentlyContinue
    }
}

# ---------------------------------------------------------------------------
# S5 - GUI launch (optional)
# ---------------------------------------------------------------------------
Write-Host "--- S5 GUI launch ---"
$guiExe = Join-Path $BundleRoot 'tcmnetpharma.exe'
if (-not $LaunchGui) {
    Add-Result -Step 'S5' -Status 'SKIP' -Detail 'not requested; re-run with -LaunchGui to include process-alive check'
} elseif (-not (Test-Path -LiteralPath $guiExe -PathType Leaf)) {
    Add-Result -Step 'S5' -Status 'FAIL' -Detail 'tcmnetpharma.exe missing'
} else {
    try {
        $proc = Start-Process -FilePath $guiExe -WorkingDirectory $BundleRoot -PassThru
        Start-Sleep -Seconds 20
        $proc.Refresh()
        if ($proc.HasExited) {
            Add-Result -Step 'S5' -Status 'FAIL' -Detail ("GUI exited early (exit code {0})" -f $proc.ExitCode)
        } else {
            Add-Result -Step 'S5' -Status 'PASS' -Detail ("GUI process alive after 20s (pid {0}); visual check still required" -f $proc.Id)
        }
    } catch {
        Add-Result -Step 'S5' -Status 'FAIL' -Detail ("launch raised: " + $_.Exception.Message)
    }
}

# ---------------------------------------------------------------------------
# S6 - report
# ---------------------------------------------------------------------------
$stamp = Get-Date -Format 'yyyyMMdd-HHmmss'
if ([string]::IsNullOrWhiteSpace($ReportDir)) { $ReportDir = (Get-Location).Path }
if (-not (Test-Path -LiteralPath $ReportDir)) { New-Item -ItemType Directory -Path $ReportDir -Force | Out-Null }
$reportPath = Join-Path $ReportDir ("acceptance-report-" + $stamp + ".md")

$sb = New-Object System.Text.StringBuilder
[void]$sb.AppendLine("# tcmnetpharma clean-machine acceptance report")
[void]$sb.AppendLine("")
[void]$sb.AppendLine("- generated: " + (Get-Date -Format 'yyyy-MM-dd HH:mm:ss zzz'))
[void]$sb.AppendLine("- bundle: " + $BundleRoot)
[void]$sb.AppendLine("- machine: " + $env:COMPUTERNAME + " / " + $env:USERNAME)
[void]$sb.AppendLine("- OS: " + [System.Environment]::OSVersion.VersionString)
[void]$sb.AppendLine("- PS: " + $PSVersionTable.PSVersion.ToString())
[void]$sb.AppendLine("- result: " + $(if ($script:FailCount -eq 0) { "NO FAILURES (manual checks still pending)" } else { "$($script:FailCount) FAILURE(S)" }))
[void]$sb.AppendLine("")
[void]$sb.AppendLine("## Automated results")
[void]$sb.AppendLine("")
[void]$sb.AppendLine("| Step | Status | Detail |")
[void]$sb.AppendLine("|---|---|---|")
foreach ($r in $script:Results) {
    $d = $r.Detail -replace '\|', '\|'
    [void]$sb.AppendLine(("| {0} | {1} | {2} |" -f $r.Step, $r.Status, $d))
}
[void]$sb.AppendLine("")
[void]$sb.AppendLine("## Manual checks (MUST be done by a human on this clean machine)")
[void]$sb.AppendLine("")
[void]$sb.AppendLine("- [ ] GUI window opened and is readable (no blank/placeholder page).")
[void]$sb.AppendLine("- [ ] Step 1 data query: enter herb 'Ma Huang' or a gene, table returns rows.")
[void]$sb.AppendLine("- [ ] Step 2 intersection targets returns a non-empty result.")
[void]$sb.AppendLine("- [ ] Step 3 enrichment (GO / Reactome / WikiPathways) runs offline.")
[void]$sb.AppendLine("- [ ] Step 4 network topology renders a plot.")
[void]$sb.AppendLine("- [ ] Export PNG and CSV, then open both files.")
[void]$sb.AppendLine("- [ ] Record any error text / screenshot and attach to this report.")
[void]$sb.AppendLine("")
[void]$sb.AppendLine("## Notes")
[void]$sb.AppendLine("")
[void]$sb.AppendLine("- The exe bundle is self-contained: 19 parquet are already inside the package.")
[void]$sb.AppendLine("  There is NO first-run Zenodo download; do not look for tools/fetch-data.R here.")
[void]$sb.AppendLine("- S4 uses the bundled R runtime only; it never touches a system R installation.")
[void]$sb.AppendLine("- Chinese step-by-step instructions: docs/QA-EXE-ACCEPTANCE.md.")
[void]$sb.AppendLine("")

$reportText = $sb.ToString() -replace "`r`n", "`n"
[System.IO.File]::WriteAllText($reportPath, $reportText, [System.Text.UTF8Encoding]::new($false))
Add-Result -Step 'S6' -Status 'INFO' -Detail ("report written: " + $reportPath)

Write-Host ""
if ($script:FailCount -eq 0) {
    Write-Host "RESULT: no automated failures. Complete the manual checklist in the report." -ForegroundColor Green
    exit 0
} else {
    Write-Host ("RESULT: {0} automated failure(s). Do NOT sign off P0-2." -f $script:FailCount) -ForegroundColor Red
    exit 1
}
