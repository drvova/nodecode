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
  function Find-BuildTools {
    $vswhere = "${env:ProgramFiles(x86)}\Microsoft Visual Studio\Installer\vswhere.exe"
    if (-not (Test-Path $vswhere) -or -not (Test-Path "${env:ProgramFiles(x86)}\Windows Kits\10\Lib\*\um\x64\kernel32.lib")) { return }
    & $vswhere -latest -products * -requires Microsoft.VisualStudio.Component.VC.Tools.x86.x64 -property installationPath
  }
  # Has $find find it, once winget installed it if need be and the person agrees.
  function Get-Needed([string]$what, [string]$page, [scriptblock]$find, [string[]]$winget) {
    $found = & $find
    if ($found) { return $found }
    if (Get-Command winget -ErrorAction SilentlyContinue) {
      $answer = 'n'
      try { $answer = Read-Host "nodecode-odin needs $what. Install with winget now? [Y/n]" } catch { }
      if ($answer -match '^\s*(y|yes)?\s*$') {
        & winget install --exact --source winget --accept-package-agreements --accept-source-agreements @winget | Out-Host
        $found = & $find
        if ($found) { return $found }
      }
    }
    throw "nodecode-odin needs $what. Install it, then run this again: $page"
  }

  $shell = Get-Needed 'Git for Windows' 'https://gitforwindows.org' ${function:Find-Shell} @('--id', 'Git.Git')
  Get-Needed 'the C++ build tools of Visual Studio with a Windows SDK (some GB)' 'https://visualstudio.microsoft.com/visual-cpp-build-tools/' ${function:Find-BuildTools} @(
    '--id', 'Microsoft.VisualStudio.2022.BuildTools', '--override', '--wait --passive --norestart --add Microsoft.VisualStudio.Workload.VCTools --includeRecommended') | Out-Null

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
