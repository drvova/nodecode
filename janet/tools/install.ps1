<#
.SYNOPSIS
  Install the Janet build of Nodecode on Windows in one line.

.DESCRIPTION
    irm https://github.com/drvova/nodecode/releases/latest/download/install.ps1 | iex

  The twin of install.sh. Lays the release out the way the build's own
  update expects it (update.janet): %LOCALAPPDATA%\Programs\nodecode\<label>\
  holding nodecode.exe, a `current` junction naming it, the host it came
  from in base-url, and `current` on the user PATH. Re-running installs the
  newer release beside the old one and moves the junction; a running
  organism keeps its own files.

    find    the channel pointer <base>/<channel>-x86_64-windows-janet names
            a label
    fetch   nodecode-<label>-x86_64-windows-janet.zip and its .sha256
            sidecar; no sidecar or a mismatch, no install
    lay     unpacked beside the others, probed with --version where it lies
    link    `current` made again on the label, the user PATH told

  Git for Windows is needed at run time; the installer says so when it is
  missing.

  Environment (all optional):
    NODECODE_BASE_URL     the release host (https:// or file://); default
                          GitHub's latest release of NODECODE_REPO
    NODECODE_REPO         owner/name on GitHub (default drvova/nodecode)
    NODECODE_CHANNEL      the pointer to read (default stable)
    NODECODE_VERSION      a label to install instead of the pointer's
    NODECODE_INSTALL_DIR  where releases lie
                          (default %LOCALAPPDATA%\Programs\nodecode)
    NODECODE_NO_MODIFY_PATH=1  leave the user PATH alone

  This file stays ASCII: Windows PowerShell decodes a script fetched with
  irm as Latin-1 when the server names no charset. It never calls exit,
  which would close the window it was piped into.

  SPDX-License-Identifier: MIT
#>

function Install-NodecodeJanet {
  $ErrorActionPreference = 'Stop'
  $ProgressPreference = 'SilentlyContinue'
  [Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12

  $repo = if ($env:NODECODE_REPO) { $env:NODECODE_REPO } else { 'drvova/nodecode' }
  $base = if ($env:NODECODE_BASE_URL) { $env:NODECODE_BASE_URL } else { "https://github.com/$repo/releases/latest/download" }
  $base = $base.TrimEnd('/')
  $channel = if ($env:NODECODE_CHANNEL) { $env:NODECODE_CHANNEL } else { 'stable' }
  $root = if ($env:NODECODE_INSTALL_DIR) { $env:NODECODE_INSTALL_DIR } else { Join-Path $env:LOCALAPPDATA 'Programs\nodecode' }
  # Windows on ARM runs the x86_64 build under its emulation.
  $platform = 'x86_64-windows-janet'
  # Windows PowerShell 5.1 has no $IsWindows; PowerShell 7 off Windows (a
  # test of this script) lays a symbolic link where Windows has a junction.
  $onWindows = ($null -eq $IsWindows) -or $IsWindows

  # https:// or a folder, as the build's own update check holds it.
  if ($base -notmatch '^(https|file)://') { throw "nodecode: the release host must be https:// or file:// (got $base)" }

  # A native program's stderr, redirected under Stop, throws in Windows
  # PowerShell 5.1: the probe runs under Continue and reads the exit code.
  function Get-Answer([string]$Exe) {
    $ErrorActionPreference = 'Continue'
    try { $out = (& $Exe --version 2>$null | Out-String).Trim() } catch { return $null }
    if ($LASTEXITCODE -eq 0 -and $out) { return $out }
    return $null
  }

  function Get-Release([string]$Url, [string]$OutFile) {
    if ($Url -like 'file://*') {
      $path = ([Uri]$Url).LocalPath
      if (-not (Test-Path -LiteralPath $path)) { throw "no such file: $path" }
      Copy-Item -LiteralPath $path -Destination $OutFile -Force
    } else {
      Invoke-WebRequest -Uri $Url -OutFile $OutFile -UseBasicParsing -MaximumRedirection 5
    }
  }

  $work = Join-Path ([IO.Path]::GetTempPath()) ("nodecode-install-" + [Guid]::NewGuid().ToString('N'))
  New-Item -ItemType Directory -Path $work | Out-Null
  try {
    if ($env:NODECODE_VERSION) {
      $label = $env:NODECODE_VERSION
    } else {
      $pointer = Join-Path $work 'pointer'
      try { Get-Release "$base/$channel-$platform" $pointer }
      catch { throw "nodecode: no $channel release is published for $platform at $base" }
      $label = (Get-Content -LiteralPath $pointer -Raw).Trim()
    }
    # A label becomes a folder: 7 to 40 hex digits, as the update's prune reads it.
    if ($label -notmatch '^[0-9a-f]{7,40}$') { throw "nodecode: the pointer names no release label: '$label'" }

    $name = "nodecode-$label-$platform"
    $target = Join-Path $root $label
    $exe = Join-Path $target 'nodecode.exe'
    New-Item -ItemType Directory -Path $root -Force | Out-Null

    if ((Test-Path -LiteralPath $exe) -and (Get-Answer $exe)) {
      Write-Host "nodecode: $label is already laid out"
    } else {
      Write-Host "nodecode: downloading $name"
      $zip = Join-Path $work 'release.zip'
      $sidecar = Join-Path $work 'release.sha256'
      Get-Release "$base/$name.zip" $zip
      try { Get-Release "$base/$name.zip.sha256" $sidecar }
      catch { throw "nodecode: no sha256 is published for $name.zip: a release nothing vouches for is not installed" }
      $want = ((Get-Content -LiteralPath $sidecar -Raw).Trim() -split '\s+')[0].ToLowerInvariant()
      $got = (Get-FileHash -LiteralPath $zip -Algorithm SHA256).Hash.ToLowerInvariant()
      if ($want -ne $got) { throw "nodecode: sha256 mismatch: expected $want, got $got" }
      $unpacked = Join-Path $work 'unpacked'
      Expand-Archive -LiteralPath $zip -DestinationPath $unpacked -Force
      $inner = Join-Path $unpacked $name
      if (-not (Test-Path -LiteralPath (Join-Path $inner 'nodecode.exe'))) { throw 'nodecode: the archive did not carry an executable' }
      # Beside the old, never over it.
      $fresh = "$target.new"
      if (Test-Path -LiteralPath $fresh) { Remove-Item -LiteralPath $fresh -Recurse -Force }
      Move-Item -LiteralPath $inner -Destination $fresh
      if (Test-Path -LiteralPath $target) { Remove-Item -LiteralPath $target -Recurse -Force }
      Move-Item -LiteralPath $fresh -Destination $target
    }

    # Downloaded files carry mark-of-the-web; the executable runs without a
    # SmartScreen stop once it is cleared.
    if ($onWindows) { Get-ChildItem -LiteralPath $target -Recurse -File | Unblock-File -ErrorAction SilentlyContinue }

    $said = Get-Answer $exe
    if (-not $said) {
      Remove-Item -LiteralPath $target -Recurse -Force
      throw 'nodecode: the installed executable did not answer'
    }
    Set-Content -LiteralPath (Join-Path $target 'version') -Value $said -Encoding ASCII
    Set-Content -LiteralPath (Join-Path $root 'base-url') -Value $base -Encoding ASCII

    # `current` is a junction, removed and made again -- retried while
    # another process holds it -- as the build's own update does it.
    $current = Join-Path $root 'current'
    $made = $false
    for ($try = 0; $try -lt 20 -and -not $made; $try++) {
      try {
        if (Test-Path -LiteralPath $current) {
          if ($onWindows) { [IO.Directory]::Delete($current, $false) } else { Remove-Item -LiteralPath $current -Force }
        }
        New-Item -ItemType $(if ($onWindows) { 'Junction' } else { 'SymbolicLink' }) -Path $current -Target $target | Out-Null
        $made = $true
      } catch { Start-Sleep -Milliseconds 150 }
    }
    if (-not $made) { throw "nodecode: could not point $current at $target" }

    if ($env:NODECODE_NO_MODIFY_PATH -eq '1') {
      Write-Host "nodecode: add $current to your PATH"
    } else {
      $userPath = [Environment]::GetEnvironmentVariable('Path', 'User')
      $entries = @(if ($userPath) { $userPath -split ';' | Where-Object { $_ } })
      if (-not ($entries | Where-Object { $_.TrimEnd('\') -ieq $current })) {
        [Environment]::SetEnvironmentVariable('Path', ((@($current) + $entries) -join ';'), 'User')
        Write-Host "nodecode: added $current to your user PATH"
      }
      if (-not (($env:Path -split ';') | Where-Object { $_.TrimEnd('\') -ieq $current })) { $env:Path = "$current;$env:Path" }
    }

    if (-not (Get-Command git -ErrorAction SilentlyContinue)) {
      Write-Host 'nodecode: Git for Windows is needed at run time: winget install --id Git.Git -e'
    }
    Write-Host "nodecode: installed $said"
    Write-Host 'nodecode: run: nodecode  (open a new terminal if this one does not find it)'
  } finally {
    Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue
  }
}

Install-NodecodeJanet
