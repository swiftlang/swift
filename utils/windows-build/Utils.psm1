# The helpers of the scripts building the Windows toolchain that have no state:
# running programs and copying files. The other modules import it.

Set-StrictMode -Version 3.0
$ErrorActionPreference = "Stop"

# Runs $Executable with $Arguments, and throws if it fails.
function Invoke-Program() {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [string] $Executable,
    [Parameter(Position = 1)]
    [string[]] $Arguments = @(),
    [switch] $OutNull,
    [string] $OutFile = ""
  )

  if ($OutNull) {
    & $Executable @Arguments | Out-Null
  } elseif ($OutFile) {
    & $Executable @Arguments | Out-File -FilePath $OutFile -Encoding UTF8
  } else {
    & $Executable @Arguments | Out-Host
  }

  if ($LastExitCode -ne 0) {
    $ErrorMessage = "Error: $([IO.Path]::GetFileName($Executable)) exited with code $($LastExitCode).`n"

    $ErrorMessage += "Invocation:`n"
    $ErrorMessage += "  $Executable $Arguments`n"

    $ErrorMessage += "Call stack:`n"
    foreach ($Frame in @(Get-PSCallStack)) {
      $ErrorMessage += "  $Frame`n"
    }

    throw $ErrorMessage
  }
}

function Invoke-IsolatingEnvVars([scriptblock]$Block) {
  $OldVars = @{}
  foreach ($Var in (Get-ChildItem env:*).GetEnumerator()) {
    $OldVars.Add($Var.Key, $Var.Value)
  }

  try {
    & $Block
  } finally {
    Remove-Item env:*
    foreach ($Var in $OldVars.GetEnumerator()) {
      New-Item -Path "env:\$($Var.Key)" -Value $Var.Value -ErrorAction Ignore | Out-Null
    }
  }
}

function Copy-File($Src, $Dst) {
  # Create the directory tree first so Copy-Item succeeds
  # If $Dst is the target directory, make sure it ends with "\"
  $DstDir = [IO.Path]::GetDirectoryName($Dst)
  New-Item -ItemType Directory -ErrorAction Ignore $DstDir | Out-Null
  Copy-Item -Force -Path $Src -Destination $Dst
}

function Copy-Directory($Src, $Dst) {
  New-Item -ItemType Directory -ErrorAction Ignore $Dst | Out-Null
  Copy-Item -Force -Recurse -Path $Src -Destination $Dst
}

function Move-Directory($Src, $Dst) {
  $Destination = Join-Path -Path $Dst -ChildPath (Split-Path -Path $Src -Leaf)
  New-Item -ItemType Directory -ErrorAction Ignore $Dst | Out-Null
  if (Test-Path -Path $Destination -Type Container) {
    # Destination already exists - merge source files in rather than replacing
    # the whole tree, so that files already placed by earlier steps (e.g. the
    # dispatch module.modulemap copied by the post-dispatch repair) are preserved.
    Get-ChildItem $Src | ForEach-Object {
      Move-Item -Force $_.FullName $Destination | Out-Null
    }
    Remove-Item -Force $Src | Out-Null
  } else {
    Move-Item -Path $Src -Destination $Destination -Force | Out-Null
  }
}

Export-ModuleMember -Function Invoke-Program, Invoke-IsolatingEnvVars, Copy-File, Copy-Directory, Move-Directory
