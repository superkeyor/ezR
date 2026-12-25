# Install ezR with its own R (uvr) on Windows, or upgrade it. See -Help.
# Keep this file ASCII without BOM: it is also run from the web with irm.
# without a name, a value is a package
[CmdletBinding(PositionalBinding = $false)]
param(
    [switch]$Default,
    [switch]$Upgrade,
    [Alias('r')][string]$RVersion,
    [Alias('d')][string]$Date,
    [Alias('s')][string]$Source = 'superkeyor/ezR',
    [Alias('h')][switch]$Help,
    [Parameter(ValueFromRemainingArguments = $true)][string[]]$Package = @()
)

function Show-Usage {
    Write-Host @'
Install R and ezR with all its packages, at the versions ezR is tested with, in %USERPROFILE%\uvr\rho.

Usage: install.ps1 [-Default] [-RVersion VERSION] [-Date DATE] [-Source SOURCE] [PACKAGE...]
       install.ps1 -Upgrade [-RVersion VERSION] [-Date DATE]

  PACKAGE               Extra package(s): CRAN name or user/repo.
  -Default              Make this the R of the terminal: put its folder first in your PATH.
  -Upgrade              Move uvr\rho to the R, packages and ezR of the newest ezR. Quit R and RStudio first.
  -r, -RVersion VERSION R version (default: the one ezR is tested with).
  -d, -Date DATE        CRAN snapshot YYYY-MM-DD (default: the one ezR is tested with).
  -s, -Source SOURCE    ezR from user/repo[@ref] or a local folder (default: superkeyor/ezR).
  -h, -Help             Show this help.

Notes:
  1. It uses uvr (https://github.com/nbafrank/uvr), which is installed if missing. No admin rights are needed.
  2. An R you already have is not touched and stays the R of the terminal without -Default. RStudio uses the new one;
     change that in Tools > Global Options > General > R version.
  3. A second run changes nothing. If the setup failed midway, delete uvr\rho and run it again.
  4. -Upgrade goes back to the old versions if it fails. It removes packages that ezR no longer needs, and keeps those
     you added.
  5. Open a new terminal afterwards. In PowerShell type R.exe, because R is its history command.

Example:
  irm https://raw.githubusercontent.com/superkeyor/ezR/master/inst/install.ps1 | iex
  & ([scriptblock]::Create((irm https://raw.githubusercontent.com/superkeyor/ezR/master/inst/install.ps1))) -Default brms
'@
}

# writes PATH as it is stored, with variables like %USERPROFILE% kept; $Drop: pattern of entries to replace
function Add-UserPath($Dir, $Drop) {
    $key = [Microsoft.Win32.Registry]::CurrentUser.OpenSubKey('Environment', $true)
    $old = [string]$key.GetValue('Path', '', 'DoNotExpandEnvironmentNames')
    $rest = @($old -split ';' | Where-Object { $_ -and $_ -ne $Dir -and -not ($Drop -and $_ -like $Drop) })
    $new = (@($Dir) + $rest) -join ';'
    if ($Drop -or ($old -split ';') -notcontains $Dir) {
        if ($new -ne $old) {
            $key.SetValue('Path', $new, 'ExpandString')
            # tells Windows that the variables changed
            [Environment]::SetEnvironmentVariable('EZR_REFRESH', $null, 'User')
        }
    }
    $env:Path = "$Dir;$env:Path"
}

function Get-Toml($Key) {
    if ((Get-Content -Raw "$dir\uvr.toml") -match "(?m)^$Key = `"(.*?)`"") { $Matches[1] }
}

# R version and date that ezR from $From (user/repo[@ref] or a local folder) is tested with
function Get-Pins($From) {
    if (Test-Path -LiteralPath "$From\DESCRIPTION") { $desc = Get-Content -Raw "$From\DESCRIPTION" }
    else {
        $repo, $ref = $From -split '@', 2
        if (-not $ref) { $ref = 'HEAD' }
        $desc = (Invoke-WebRequest "https://raw.githubusercontent.com/$repo/$ref/DESCRIPTION" -UseBasicParsing).Content
    }
    if ($desc -notmatch '(?m)^Config/ezR/r-version: *([\d.]+)') { throw "no R version in the DESCRIPTION of $From" }
    $r = $Matches[1]
    if ($desc -notmatch '(?m)^Config/ezR/cran-snapshot: *([\d-]+)') { throw "no snapshot date in the DESCRIPTION of $From" }
    $r, $Matches[1]
}

function Install-R($Version) {
    # cmd: PowerShell takes the progress that uvr writes for errors
    $log = cmd /c "uvr.exe r install $Version 2>&1"
    if ($LASTEXITCODE -ne 0) { throw "uvr could not install R ${Version}: $log" }
}

# Get-Pins, but -RVersion and -Date come first
function Select-Pins($From) {
    $r, $d = $RVersion, $Date
    if (-not $r -or -not $d) {
        $r, $d = Get-Pins $From
        if ($RVersion) { $r = $RVersion }
        if ($Date) { $d = $Date }
    }
    $r, $d
}

function New-Rho {
    $RVersion, $Date = Select-Pins $Source
    Write-Host "Installing R $RVersion and the packages of $Date to $dir ..."
    Install-R $RVersion
    New-Item -ItemType Directory -Path $dir -Force | Out-Null
    Set-Location $dir
    cmd /c "uvr.exe init -q --bare --here rho --r-version $RVersion 2>&1"
    if ($LASTEXITCODE -ne 0) { throw 'uvr init failed, see above' }
    [IO.File]::AppendAllText("$dir\uvr.toml", "`n[resolution]`nexclude-newer = `"$Date`"`n")
    $add = @($Source -replace '\\', '/') + $Package | ForEach-Object { "`"$_`"" }
    cmd /c "uvr.exe add -q $add 2>&1"
    if ($LASTEXITCODE -ne 0) { throw "setup failed, see above; $dir is left for you to inspect" }
}

function Update-Rho {
    if (Get-Process rstudio, rsession, rsession-utf8, Rgui, Rterm -ErrorAction SilentlyContinue) { throw 'quit R and RStudio first: Windows cannot replace packages in use' }
    Set-Location $dir
    $toml = Get-Content -Raw uvr.toml
    # where ezR is from: { git = "user/repo", rev = "ref" } or { path = "folder" }
    $from = 'superkeyor/ezR'
    if ($toml -match '(?m)^ezR = .*(git|path) = "(.*?)"') { $from = $Matches[2] }
    if ($toml -match '(?m)^ezR = .*rev = "(.*?)"') { $from += '@' + $Matches[1] }
    $r, $d = Select-Pins $from
    Write-Host "R $(Get-Toml r_version) -> $r, packages of $(Get-Toml exclude-newer) -> $d"
    Install-R $r
    Copy-Item uvr.toml uvr.toml.old -Force
    Copy-Item uvr.lock uvr.lock.old -Force
    $toml = $toml -replace '(?m)^r_version = [^\r\n]*', "r_version = `"$r`"" -replace '(?m)^exclude-newer = [^\r\n]*', "exclude-newer = `"$d`""
    [IO.File]::WriteAllText("$dir\uvr.toml", $toml)
    # update leaves packages that are no longer needed, sync removes them
    cmd /c 'uvr.exe update 2>&1 && uvr.exe sync 2>&1'
    if ($LASTEXITCODE -ne 0) {
        Move-Item uvr.toml.old uvr.toml -Force
        Move-Item uvr.lock.old uvr.lock -Force
        cmd /c 'uvr.exe sync >nul 2>&1'
        throw 'upgrade failed, see above; the old versions are back'
    }
    Remove-Item uvr.toml.old, uvr.lock.old
    if ($RVersion -or $Date) { return }
    # GitHub can deliver the old DESCRIPTION for some minutes after a push
    $r, $d = Get-Pins "$dir\.uvr\library\ezR"
    if ($r -ne (Get-Toml r_version) -or $d -ne (Get-Toml exclude-newer)) { Write-Warning "the new ezR wants R $r and the packages of ${d}: run the upgrade again in some minutes" }
}

function Install-Ezr {
    if ($RVersion -and $RVersion -notmatch '^\d+\.\d+\.\d+$') { throw "R version $RVersion is not of the form X.Y.Z" }
    if ($Date -and $Date -notmatch '^\d{4}-\d\d-\d\d$') { throw "date $Date is not of the form YYYY-MM-DD" }
    $bin = "$env:USERPROFILE\.local\bin"
    if (-not (Test-Path -LiteralPath "$bin\uvr.exe")) {
        New-Item -ItemType Directory -Path $bin -Force | Out-Null
        $zip = Join-Path $env:TEMP 'uvr.zip'
        # x64 only; Windows on ARM emulates it
        Invoke-WebRequest 'https://github.com/nbafrank/uvr/releases/latest/download/uvr-x86_64-pc-windows-msvc.zip' -OutFile $zip -UseBasicParsing
        Expand-Archive -Path $zip -DestinationPath $bin -Force
        Remove-Item $zip
    }
    Add-UserPath $bin
    # cli 3.6.6 crashes R at exit when Windows on ARM emulates x64
    if ((Get-ItemProperty 'HKLM:\SYSTEM\CurrentControlSet\Control\Session Manager\Environment').PROCESSOR_ARCHITECTURE -eq 'ARM64') {
        [Environment]::SetEnvironmentVariable('CLI_NO_THREAD', 'true', 'User')
        $env:CLI_NO_THREAD = 'true'
    }

    if ($Upgrade) {
        if (-not (Test-Path -LiteralPath "$dir\uvr.toml")) { throw "$dir does not exist yet, run this without -Upgrade" }
        Update-Rho
    }
    elseif (Test-Path -LiteralPath "$dir\.uvr\library\ezR") { Write-Host "$dir exists already: its packages stay as they are (-Upgrade for newer ones, ``uvr add`` there for more)." }
    elseif (Test-Path -LiteralPath $dir) { throw "an unfinished setup is in $dir; delete that folder and run this again" }
    else { New-Rho }

    Set-Location $dir
    $r = cmd /c 'uvr.exe r find 2>nul'
    # an upgrade follows only where this R was in PATH before
    $ours = "$env:USERPROFILE\.uvr\r-versions\*"
    $path = [string][Microsoft.Win32.Registry]::CurrentUser.OpenSubKey('Environment').GetValue('Path', '')
    if ($Default -or ($path -split ';' -like $ours)) { Add-UserPath (Split-Path $r) $ours }

    $env:R_LIBS = "$dir\.uvr\library"
    Set-Location $env:USERPROFILE
    cmd /c "`"$r`" --no-init-file --no-echo -e ezR::ez.setup() 2>&1"
    if ($LASTEXITCODE -ne 0) { throw 'ez.setup() failed, see above' }
    Write-Host "Done: $r"
}

if ($Help) { Show-Usage; return }
$dir = Join-Path $env:USERPROFILE 'uvr\rho'
$ErrorActionPreference = 'Stop'
$ProgressPreference = 'SilentlyContinue'
# those of an activated project would send the packages there
$saved = @{}
foreach ($n in 'R_HOME', 'RHOME', 'R_LIBS', 'R_LIBS_USER', 'R_LIBS_SITE', 'UVR_PROJECT', 'UVR_LIBRARY') {
    $saved[$n] = [Environment]::GetEnvironmentVariable($n)
    [Environment]::SetEnvironmentVariable($n, $null)
}
$here = Get-Location
try { Install-Ezr }
finally {
    Set-Location $here
    foreach ($n in $saved.Keys) { [Environment]::SetEnvironmentVariable($n, $saved[$n]) }
}
