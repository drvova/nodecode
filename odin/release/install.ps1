<#
Install nodecode-odin on Windows, or move an install to the newest release:

  irm https://raw.githubusercontent.com/drvova/nodecode/main/odin/release/install.ps1 | iex

It offers to install Git for Windows where that is missing, has install.sh do
the install in its shell, and puts the program's folder on the PATH of this
account.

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
  $shell = Find-Shell
  if (-not $shell -and (Get-Command winget -ErrorAction SilentlyContinue)) {
    $answer = 'n'
    try { $answer = Read-Host 'nodecode-odin needs Git for Windows. Install it with winget now? [Y/n]' } catch { }
    if ($answer -match '^\s*(y|yes)?\s*$') {
      & winget install --exact --id Git.Git --source winget --accept-package-agreements --accept-source-agreements | Out-Host
      $shell = Find-Shell
    }
  }
  if (-not $shell) { throw 'nodecode-odin needs Git for Windows. Install it, then run this again: https://gitforwindows.org' }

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
      # GitHub now and then has no room for a request, and has it a moment later.
      foreach ($wait in 1, 2, 4, 0) {
        try {
          Invoke-WebRequest -UseBasicParsing 'https://raw.githubusercontent.com/drvova/nodecode/main/odin/release/install.sh' -OutFile $script
          break
        } catch {
          $status = [int]$_.Exception.Response.StatusCode
          if (-not $wait -or ($status -ge 400 -and $status -lt 500 -and $status -ne 429)) { throw }
          Start-Sleep $wait
        }
      }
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
  Say 'completions, in your $PROFILE: nodecode-odin completions powershell | Out-String | Invoke-Expression'
}
Install-NodecodeOdin $From $Version $PSScriptRoot
