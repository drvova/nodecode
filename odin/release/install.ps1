<#
Install nodecode-odin on Windows, or move an install to the newest release:

  irm https://raw.githubusercontent.com/drvova/nodecode/main/odin/release/install.ps1 | iex

It offers to install what the program needs and this machine lacks, has
install.sh do the install in the shell of Git for Windows, and puts the
program's folder on the PATH of this account.

This file stays ASCII: Windows PowerShell may read a script it fetches as Latin-1.
#>
param([string]$From, [string]$Version)

# A function, so that nothing set here stays in the window that ran it.
function Install-NodecodeOdin([string]$From, [string]$Version, [string]$Beside) {
  $ErrorActionPreference = 'Stop'
  $ProgressPreference = 'SilentlyContinue'
  function Say([string]$text) { Write-Host "nodecode-odin: $text" }

  # Where Git for Windows is, by the rule of git_root in src/sys/process_windows.odin.
  function Find-Shell {
    $folders = @()
    $git = Get-Command git -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
    if ($git) {
      $folder = Split-Path $git.Source
      while ($folder) { $folders += $folder; $folder = Split-Path $folder }
    }
    $folders += "$env:ProgramFiles\Git", "$env:LOCALAPPDATA\Programs\Git"
    foreach ($folder in $folders) {
      if ((Test-Path "$folder\usr\bin\sh.exe") -and (Test-Path "$folder\bin\sh.exe")) { return "$folder\bin\sh.exe" }
    }
  }
  $studio = "${env:ProgramFiles(x86)}\Microsoft Visual Studio\Installer"
  function Find-BuildTools {
    $kits = (Get-ItemProperty 'HKLM:\SOFTWARE\WOW6432Node\Microsoft\Windows Kits\Installed Roots' -ErrorAction SilentlyContinue).KitsRoot10
    if (-not $kits -or -not (Test-Path "${kits}Lib\*\um\x64\kernel32.lib") -or -not (Test-Path "$studio\vswhere.exe")) { return }
    & "$studio\vswhere.exe" -latest -products * -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath
  }
  function Install-WithWinget([string[]]$words) {
    if (-not (Get-Command winget -ErrorAction SilentlyContinue)) { Say 'this machine has no winget'; return }
    & winget install --exact --source winget --accept-package-agreements --accept-source-agreements @words | Out-Host
  }
  function Install-BuildTools {
    $parts = '--add Microsoft.VisualStudio.Workload.VCTools --includeRecommended --passive --norestart'
    # Build tools that are there without the C++ ones: winget would upgrade them, and add nothing.
    $there = if (Test-Path "$studio\vswhere.exe") { & "$studio\vswhere.exe" -all -latest -products Microsoft.VisualStudio.Product.BuildTools -property installationPath }
    if (-not $there) { Install-WithWinget @('--id', 'Microsoft.VisualStudio.2022.BuildTools', '--override', "--wait $parts"); return }
    Say "adding the C++ tools to $there; this takes some minutes"
    $done = Start-Process "$studio\setup.exe" "modify --installPath `"$there`" $parts" -Verb RunAs -Wait -PassThru
    if ($done.ExitCode -notin 0, 3010) { Say "the installer of Visual Studio ended with code $($done.ExitCode)" }
  }
  # Has $find find it, once $install brought it if need be and the person agrees.
  function Get-Needed([string]$what, [string]$page, [scriptblock]$find, [scriptblock]$install) {
    $found = & $find
    if ($found) { return $found }
    $answer = 'n'
    try { $answer = Read-Host "nodecode-odin needs $what. Install now? [Y/n]" } catch { }
    if ($answer -match '^\s*(y|yes)?\s*$') {
      try { & $install } catch { Say $_.Exception.Message }
      $found = & $find
      if ($found) { return $found }
    }
    throw "nodecode-odin needs $what. Install it, then run this again: $page"
  }

  $shell = Get-Needed 'Git for Windows' 'https://gitforwindows.org' ${function:Find-Shell} { Install-WithWinget @('--id', 'Git.Git') }
  Get-Needed 'the C++ build tools of Visual Studio with a Windows SDK (some GB)' 'https://visualstudio.microsoft.com/visual-cpp-build-tools/' ${function:Find-BuildTools} ${function:Install-BuildTools} | Out-Null

  $bin = "$env:LOCALAPPDATA\Programs\nodecode-odin\bin"
  if (($env:Path -split ';') -notcontains $bin) { $env:Path = "$bin;$env:Path" }

  $words = @()
  if ($From) { $words += '--from', $From }
  if ($Version) { $words += '--version', $Version }
  # Beside this file, when it is one of a checkout.
  $script = if ($Beside -and (Test-Path "$Beside\install.sh")) { "$Beside\install.sh" }
  $fetched = $null
  try {
    if (-not $script) {
      $script = $fetched = Join-Path ([IO.Path]::GetTempPath()) "nodecode-odin-$([Guid]::NewGuid()).sh"
      [Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12
      Invoke-WebRequest -UseBasicParsing 'https://raw.githubusercontent.com/drvova/nodecode/main/odin/release/install.sh' -OutFile $script
    }
    & $shell $script @words | Out-Host
    if ($LASTEXITCODE -ne 0) { throw 'nodecode-odin was not installed; the reason is above' }
  } finally {
    if ($fetched) { Remove-Item $fetched -ErrorAction SilentlyContinue }
  }

  # Raw, and of the kind it is, so that its %NAMES% stay names.
  $key = [Microsoft.Win32.Registry]::CurrentUser.CreateSubKey('Environment')
  try {
    $path = [string]$key.GetValue('Path', '', 'DoNotExpandEnvironmentNames')
    $kind = if ($key.GetValueNames() -contains 'Path') { $key.GetValueKind('Path') } else { 'ExpandString' }
    $entries = @($path -split ';' | Where-Object { $_ })
    $new = $entries -notcontains $bin
    if ($new) { $key.SetValue('Path', (($entries + $bin) -join ';'), $kind) }
  } finally { $key.Close() }
  if ($new) {
    # Setting any variable this way has Windows tell the desktop, whose new windows then have the PATH.
    [Environment]::SetEnvironmentVariable('NODECODE_ODIN_INSTALL', '1', 'User')
    [Environment]::SetEnvironmentVariable('NODECODE_ODIN_INSTALL', $null, 'User')
  }
  Say 'run it with: nodecode-odin'
}
Install-NodecodeOdin $From $Version $PSScriptRoot
