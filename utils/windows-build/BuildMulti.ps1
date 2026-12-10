<#
.SYNOPSIS
Builds the Swift toolchain like build.ps1, with some steps at the same time.

.DESCRIPTION
CI builds the toolchain with this script. It takes the parameters of build.ps1,
except those that choose the versions of the tools, which are the ones that
Get-Dependencies pins. It runs BuildToolchain.ps1, FinishToolchain.ps1,
BuildSDK.ps1, TestToolchain.ps1 and BuildInstaller.ps1 in separate processes,
and runs the steps that do not depend on each other at the same time:

- The early swift-driver builds while the tools that run during the build do,
  before the Stage1 compilers.
- After the Stage1 toolchain, the Windows SDKs of the other architectures and
  the Android SDK build in the background, while the SDK of the host and then
  the toolchain build. The Stage2 compilers are configured while the SDK of the
  host builds. The other Windows SDKs install into build roots of their own,
  which are merged into the image when they are done.
- The developer tools that only need the SDK, including swift-driver and
  swift-build, build while the Stage2 compilers do. Then compiler-rt, the
  macros, swift-format and what the tests of the compilers need build while
  SwiftPM and SourceKit-LSP do.
- The package tests run in the background. The test suites of the compilers
  build what they need once, then check-swift runs while the other tests run
  in the background.
- The installer builds in the background while the tests run.

The SDKs, the installer and what the tests of the compilers need build at a
lower priority, and the Stage2 compilers and check-swift at the lowest. The
steps after Get-Dependencies log to <BinaryCache>\BuildMulti\<name>.log. This
script prints the log of the step that it waits for as the step writes it, and
the log of each background process in one piece once the process ended and
that step is done, so that no log is split by another. When nothing was printed
for a minute, it prints the last line that the processes that it waits for
logged. After a failure, it also prints the logs of the processes that it stops.
At the end, after the summary, it prints the lines of the logs of the processes
that failed that report their failures, then the error.

The scripts in this directory copy the build steps of build.ps1, which remains
the way to build the toolchain. Changes only need to keep build.ps1 working:
those who maintain CI keep these scripts in sync with it.

See build.ps1 for the parameters.
#>
using module .\Utils.psm1
using module .\Dependencies.psm1
using module .\BuildSupport.psm1
using module .\Timing.psm1

[CmdletBinding(PositionalBinding = $false)]
param
(
  # Build Paths
  [System.IO.FileInfo] $SourceCache = "S:\SourceCache",
  [System.IO.FileInfo] $BinaryCache = "S:\BinaryCache",
  [System.IO.FileInfo] $ArtifactCache = "S:\ArtifactCache",
  [Alias("ImageRoot")]
  [System.IO.FileInfo] $BuildRoot = "S:",
  [Alias("Cache")]
  [System.IO.FileInfo] $ObjectStore = "S:\ObjectStore",
  [string] $Stage = "",

  # Build Caching
  [switch] $EnableCaching,

  # SBoM Support
  [switch] $IncludeSBoM = $false,

  # Dependencies
  [switch] $DependenciesOnly = $False,

  # Toolchain Version Info
  [string] $ProductVersion = "0.0.0",
  [ValidatePattern("^[A-Fa-f0-9]{16}$")]
  [string] $WindowsSxSAssemblyPublicKeyToken = "0000000000000000",
  [string] $ToolchainIdentifier = $(if ($env:TOOLCHAIN_VERSION) { $env:TOOLCHAIN_VERSION } else { "$env:USERNAME.development" }),

  # Toolchain Cross-compilation
  [ValidateSet("AMD64", "ARM64")]
  [string] $HostArchName = $(if ($env:PROCESSOR_ARCHITEW6432) { $env:PROCESSOR_ARCHITEW6432 } else { $env:PROCESSOR_ARCHITECTURE }),
  [object] $UseHostToolchain = $true,

  # Debug Information
  [switch] $DebugInfo,

  # Android SDK Options
  [switch] $Android = $false,
  [ValidateRange(21, 36)]
  [int] $AndroidAPILevel = 23,
  [string[]] $AndroidSDKArchitectures = @("aarch64", "armv7", "i686", "x86_64"),
  [ValidateSet("dynamic", "static")]
  [string[]] $AndroidSDKLinkModes = @("dynamic", "static"),

  # Windows SDK Options
  [switch] $Windows = $false,
  [string[]] $WindowsSDKArchitectures = @("X64","X86","Arm64"),
  [ValidateSet("dynamic", "static")]
  [string[]] $WindowsSDKLinkModes = @("dynamic", "static"),

  # Build Phases
  [switch] $Toolchain = $true,
  [switch] $Package = $false,

  # Incremental Build Support
  [switch] $Clean,
  [string[]] $Test = @(),

  [switch] $IncludeDS2 = $false,
  [ValidateSet("none", "full", "thin")]
  [string] $LTO = "none",
  [switch] $IncludeNoAsserts = $false,
  [ValidateSet("debug", "release")]
  [string] $FoundationTestConfiguration = "debug",

  [switch] $Summary,
  [switch] $Trace
)

$ErrorActionPreference = "Stop"
Set-StrictMode -Version 3.0

# Work around limitations of cmd passing in array arguments via powershell.exe -File
if ($AndroidSDKArchitectures.Length -eq 1) { $AndroidSDKArchitectures = $AndroidSDKArchitectures[0].Split(",") }

if ($WindowsSDKArchitectures.Length -eq 1) { $WindowsSDKArchitectures = $WindowsSDKArchitectures[0].Split(",") }

if ($Test.Length -eq 1) { $Test = $Test[0].Split(",") }

if ($Test -contains "*") {
  # Explicitly don't include llbuild yet since tests are known to fail on Windows
  $Test = @("lld", "lldb", "lldb-swift", "swift", "dispatch", "foundation", "xctest", "swift-format", "sourcekit-lsp")
}

if ($UseHostToolchain -is [string]) {
  $UseHostToolchain = [System.Convert]::ToBoolean($UseHostToolchain)
}

Initialize-BuildTimings -Summary:$Summary -Trace:$Trace
# The build scripts find what this downloads in the artifact cache.
$Dependencies = Get-Dependencies -ArtifactCache $ArtifactCache -HostArchName $HostArchName `
  -IncludeSBoM:$IncludeSBoM -Android:$Android -IncludeDS2:$IncludeDS2 -Test $Test
$BuildConfig = New-BuildConfig -Dependencies $Dependencies -SourceCache $SourceCache -BinaryCache $BinaryCache `
  -BuildRoot $BuildRoot -ObjectStore $ObjectStore -ProductVersion $ProductVersion -HostArchName $HostArchName `
  -AndroidAPILevel $AndroidAPILevel -UseHostToolchain $UseHostToolchain -WindowsSDKLinkModes $WindowsSDKLinkModes `
  -AndroidSDKLinkModes $AndroidSDKLinkModes -DebugInfo:$DebugInfo -EnableCaching:$EnableCaching
$KnownPlatforms = $BuildConfig.KnownPlatforms
$HostPlatform = $BuildConfig.HostPlatform
$BuildPlatform = $BuildConfig.BuildPlatform
$IsCrossCompiling = $BuildConfig.IsCrossCompiling

# Resolve the architectures received as argument
$AndroidSDKBuilds = @($AndroidSDKArchitectures | ForEach-Object {
  switch ($_) {
    "aarch64" { $KnownPlatforms["AndroidARM64"] }
    "armv7" { $KnownPlatforms["AndroidARMv7"] }
    "i686" { $KnownPlatforms["AndroidX86"] }
    "x86_64" { $KnownPlatforms["AndroidX64"] }
    default { throw "No Android platform for architecture $_" }
  }
})

$WindowsSDKBuilds = @($WindowsSDKArchitectures | ForEach-Object {
  switch ($_) {
    "X64" { $KnownPlatforms["WindowsX64"] }
    "X86" { $KnownPlatforms["WindowsX86"] }
    "Arm64" { $KnownPlatforms["WindowsArm64"] }
    default { throw "No Windows platform for architecture $_" }
  }
})

# Returns the values of the parameters of the script at $Path, which is running.
function Get-ScriptParameters([string] $Path) {
  $Parameters = @{}
  foreach ($Name in (Get-Command $Path).Parameters.Keys) {
    if ([System.Management.Automation.PSCmdlet]::CommonParameters.Contains($Name)) { continue }
    $Parameters[$Name] = Get-Variable -Name $Name -ValueOnly
  }
  return $Parameters
}

# Returns the arguments that pass to a build script the values in $Parameters of
# the parameters that it takes, after applying $Overrides. Switches are passed
# only when they are set, and arrays as comma-separated lists.
function Get-BuildScriptArguments([string] $Script, [Hashtable] $Parameters, [Hashtable] $Overrides = @{}) {
  $ScriptParameters = (Get-Command "$PSScriptRoot\$Script").Parameters
  $Values = $Parameters.Clone()
  foreach ($Override in $Overrides.GetEnumerator()) {
    if (-not $ScriptParameters.ContainsKey($Override.Key)) {
      throw "$Script does not take -$($Override.Key)"
    }
    $Values[$Override.Key] = $Override.Value
  }

  foreach ($Parameter in ($Values.GetEnumerator() | Sort-Object Name)) {
    if (-not $ScriptParameters.ContainsKey($Parameter.Key)) { continue }
    $Value = $Parameter.Value
    if ($ScriptParameters[$Parameter.Key].SwitchParameter) {
      if ($Value) { "-$($Parameter.Key)" }
    } elseif ($Value -is [array]) {
      if ($Value.Count -gt 0) { "-$($Parameter.Key)"; $Value -join "," }
    } elseif ("$Value" -ne "") {
      "-$($Parameter.Key)"; "$Value"
    }
  }
}

# Removes the build trees of the given platforms, and the image of the host
# toolchain.
function Clear-BuildTree([Hashtable[]] $Platforms) {
  # Fail instead of leaving a partially-cleaned tree behind.
  function Clean-Path([string] $Path) {
    if (-not (Test-Path -LiteralPath $Path)) { return }
    try {
      [System.IO.Directory]::Delete("\\?\$Path", $true)
    } catch {
      throw "Failed to clean '$Path': $_"
    }
  }

  foreach ($Platform in (@($BuildPlatform, $HostPlatform) + $Platforms)) {
    Clean-Path "$BinaryCache\$($Platform.Triple)"
  }
  Clean-Path (Get-InstallDir $BuildConfig $HostPlatform)
}

# Removes the SDKs and the Windows runtimes from the image, so that the SDKs
# that a toolchain is built against are installed from scratch.
function Remove-InstalledSDKs([Hashtable[]] $WindowsPlatforms) {
  Remove-Item -Force -Recurse ([IO.Path]::Combine((Get-InstallDir $BuildConfig $HostPlatform), "Platforms")) -ErrorAction Ignore
  if ($HostPlatform.OS -eq [OS]::Windows) {
    (@($HostPlatform) + @($WindowsPlatforms)) | ForEach-Object {
      Remove-Item -Force -Recurse (Get-WindowsRuntimeInstallRoot $BuildConfig $_) -ErrorAction Ignore
    }
  }
}

# The build scripts run with the PowerShell that runs this script.
$PowerShell = [Diagnostics.Process]::GetCurrentProcess().MainModule.FileName

# The parameters of this script, which the build scripts take by name.
$Parameters = Get-ScriptParameters $PSCommandPath

# The architecture of the Windows SDK that the toolchain is built against.
$HostSDKArchitecture = if ($HostArchName -eq "ARM64") { "Arm64" } else { "X64" }
$SelectedWindowsSDKArchitectures = @(if ($Windows) { $WindowsSDKArchitectures })
# The SDKs of the other architectures build in the background.
$OtherWindowsSDKArchitectures = @($SelectedWindowsSDKArchitectures | Where-Object { $_ -ne $HostSDKArchitecture })
$SelectedAndroidSDKArchitectures = @(if ($Android) { $AndroidSDKArchitectures })

$JobLogs = "$BinaryCache\BuildMulti"
$BuildFailure = $null
$Jobs = New-Object System.Collections.ArrayList
$FailedJobs = New-Object System.Collections.ArrayList
# The logs are printed as the jobs wrote them, without decoding them.
$StandardOutput = [Console]::OpenStandardOutput()

# Quotes an argument for a command line in a batch file.
function ConvertTo-CommandLineArgument([string] $Argument) {
  if ($Argument -and $Argument -notmatch '[\s"&|<>^]') {
    return $Argument.Replace("%", "%%")
  }
  $Escaped = ($Argument -replace '(\\*)"', '$1$1\"') -replace '(\\+)$', '$1$1'
  return "`"$($Escaped.Replace("%", "%%"))`""
}

# The priority of a job. The SDKs build below normal priority, and check-swift
# runs at the lowest priority.
enum BuildJobPriority {
  Idle
  BelowNormal
  Normal
}

# Starts one of the build scripts in a process of its own, which logs to a file.
function Start-BuildJob([string] $Name, [string] $Script, [Hashtable] $Overrides = @{}, [BuildJobPriority] $Priority = [BuildJobPriority]::Normal) {
  Write-EndedBuildJobs
  $Arguments = @(Get-BuildScriptArguments $Script $Parameters $Overrides)
  $Now = [DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss")
  Write-Host -ForegroundColor Cyan "[$Now] Starting $Name at $Priority priority: $Script $Arguments"

  # cmd.exe runs the script at the requested priority and logs its output.
  $Log = "$JobLogs\$Name.log"
  # The log of an earlier build would be printed until cmd.exe replaces it.
  Remove-Item $Log -ErrorAction Ignore
  $CommandLine = @($PowerShell, "-NoProfile", "-ExecutionPolicy", "RemoteSigned", "-File", "$PSScriptRoot\$Script") + $Arguments
  $PriorityFlag = switch ($Priority) {
    Idle { "/low" }
    BelowNormal { "/belownormal" }
    Normal { "" }
  }
  $Batch = "$JobLogs\$Name.cmd"
  [IO.File]::WriteAllLines($Batch, @(
    "@echo off",
    "start `"`" /b /wait $PriorityFlag $(($CommandLine | ForEach-Object { ConvertTo-CommandLineArgument $_ }) -join " ") > `"$Log`" 2>&1",
    "exit /b %errorlevel%"
  ))
  # The script writes its timings there, as with Invoke-BuildScript.
  $TimingDataPath = "$JobLogs\$Name.json"
  Remove-Item $TimingDataPath -ErrorAction Ignore
  $Process = Invoke-IsolatingEnvVars {
    $env:SWIFT_BUILD_TIMINGS_PATH = $TimingDataPath
    Start-Process -FilePath cmd.exe -ArgumentList "/d /c `"$Batch`"" -NoNewWindow -PassThru
  }
  # Windows PowerShell only reports the exit code after the handle was opened.
  $null = $Process.Handle

  $Job = [PSCustomObject]@{
    Name = $Name
    Process = $Process
    Log = $Log
    TimingDataPath = $TimingDataPath
    # The bytes of the log that were printed.
    Offset = [long] 0
    Printed = $false
    Stopped = $false
  }
  [void]$Jobs.Add($Job)
  return $Job
}

# Reads the last bytes of the log of a job, while the job may still write it.
function Read-BuildJobLog([PSCustomObject] $Job, [long] $Last) {
  $Stream = [IO.File]::Open($Job.Log, [IO.FileMode]::Open, [IO.FileAccess]::Read, [IO.FileShare]::ReadWrite)
  try {
    if ($Stream.Length -gt $Last) {
      $null = $Stream.Seek(-$Last, [IO.SeekOrigin]::End)
    }
    return (New-Object IO.StreamReader($Stream, [Text.Encoding]::UTF8, $true)).ReadToEnd()
  } finally {
    $Stream.Dispose()
  }
}

# The last line that a job logged, which shows what it does.
function Get-BuildJobLastLine([PSCustomObject] $Job) {
  try {
    $Lines = @((Read-BuildJobLog $Job 4096) -split "[\r\n]+" | Where-Object { $_.Trim() })
  } catch {
    return ""
  }
  if (-not $Lines) { return "" }
  $Line = $Lines[-1].Trim()
  if ($Line.Length -gt 200) { $Line = "$($Line.Substring(0, 200))..." }
  return $Line
}

# Prints what a job logged since this script last did, up to its last complete
# line unless -All, and returns whether it printed anything.
function Write-BuildJobOutput([PSCustomObject] $Job, [switch] $All) {
  try {
    $Stream = [IO.File]::Open($Job.Log, [IO.FileMode]::Open, [IO.FileAccess]::Read, [IO.FileShare]::ReadWrite)
  } catch [IO.FileNotFoundException] {
    # cmd.exe did not create it yet.
    return $false
  }
  try {
    $Count = $Stream.Length - $Job.Offset
    if ($Count -le 0) { return $false }
    $null = $Stream.Seek($Job.Offset, [IO.SeekOrigin]::Begin)
    $Bytes = New-Object byte[] $Count
    $Count = $Stream.Read($Bytes, 0, $Count)
  } finally {
    $Stream.Dispose()
  }
  $Length = if ($All) { $Count } elseif ($Count -gt 0) { [Array]::LastIndexOf($Bytes, [byte]10, $Count - 1) + 1 } else { 0 }
  if ($Length -le 0) { return $false }
  $StandardOutput.Write($Bytes, 0, $Length)
  # What this script prints next starts a line.
  if ($Bytes[$Length - 1] -ne 10) {
    $StandardOutput.Write([byte[]](13, 10), 0, 2)
  }
  $StandardOutput.Flush()
  $Job.Offset += $Length
  return $true
}

# Prints the rest of the log of a job. The log of a job that was not streamed is
# printed at once, between two lines that name the job, so that it does not
# interleave with what this script prints.
function Write-BuildJobLog([PSCustomObject] $Job) {
  $Job.Printed = $true
  $Result = if ($Job.Stopped) { "was stopped" } else { "exited with code $($Job.Process.ExitCode)" }
  if ($Job.Offset -eq 0) {
    $Start = $Job.Process.StartTime
    $End = if ($Job.Process.HasExited) { $Job.Process.ExitTime } else { [DateTime]::Now }
    Write-Host -ForegroundColor Cyan "===== $($Job.Name) ($($Start.ToString("HH:mm:ss")) to $($End.ToString("HH:mm:ss")), $($End - $Start)), from $($Job.Log) ====="
  }
  $null = Write-BuildJobOutput $Job -All
  Write-Host -ForegroundColor Cyan "===== $($Job.Name) $Result ====="
}

# Prints the logs of the jobs that ended since this script last did, in the
# order in which they ended.
function Write-EndedBuildJobs {
  $Ended = @($Jobs | Where-Object { -not $_.Printed -and $_.Process.HasExited } | Sort-Object { $_.Process.ExitTime })
  foreach ($Job in $Ended) {
    Write-BuildJobLog $Job
  }
}

# Records the time that a job took, with the timings of the steps of its script,
# under the current step with -Measured, as the step that waited for the job.
function Complete-BuildJob([PSCustomObject] $Job, [switch] $Measured) {
  [void]$Jobs.Remove($Job)
  if ($Measured) {
    Import-TimingData $Job.TimingDataPath
    return
  }
  # The job may have ended well before this script waited for it.
  $End = if ($Job.Process.HasExited) { $Job.Process.ExitTime } else { [DateTime]::Now }
  Import-TimingData $Job.TimingDataPath -Name $Job.Name -Platform $BuildPlatform -Variant "Background" -Start $Job.Process.StartTime -End $End
}

# How often this script reports the jobs that it waits for.
$JobHeartbeat = [TimeSpan]::FromMinutes(1)

# Waits for jobs to end, or for one of them to fail with -FailFast. It prints
# the log of $Stream as it is written, and the logs of the other jobs that end
# meanwhile in one piece, after the log of $Stream so that they do not split it.
# It reports the jobs that it waits for when nothing was printed for a while,
# so that the build does not look stuck. Then it records the jobs that ended,
# and throws if any of them failed.
function Wait-BuildJobs([Object[]] $Wait, [PSCustomObject] $Stream = $null, [switch] $FailFast, [switch] $Measured) {
  $Heartbeat = [DateTime]::Now + $JobHeartbeat
  while ($true) {
    $Running = @(foreach ($Job in $Wait) { if (-not $Job.Process.HasExited) { $Job } })
    if ($Stream -and -not $Stream.Printed) {
      if ($Stream.Process.HasExited) {
        Write-BuildJobLog $Stream
      } elseif (Write-BuildJobOutput $Stream) {
        $Heartbeat = [DateTime]::Now + $JobHeartbeat
      }
    }
    if (-not $Stream -or $Stream.Printed) {
      Write-EndedBuildJobs
    }
    if (-not $Running) { break }
    if ($FailFast -and @($Wait | Where-Object { $_.Process.HasExited -and $_.Process.ExitCode -ne 0 })) { break }

    if ([DateTime]::Now -ge $Heartbeat) {
      foreach ($Job in $Running) {
        $Line = Get-BuildJobLastLine $Job
        Write-Host "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] Waiting for $($Job.Name) ($(([DateTime]::Now - $Job.Process.StartTime).ToString("hh\:mm\:ss")))$(if ($Line) { ": $Line" })"
      }
      $Heartbeat = [DateTime]::Now + $JobHeartbeat
    }
    $null = $Running[0].Process.WaitForExit(1000)
  }
  if ($Stream -and -not $Stream.Printed) {
    Write-BuildJobLog $Stream
  }
  Write-EndedBuildJobs

  $Failed = @()
  foreach ($Job in $Wait) {
    # The jobs that still run after a failure are stopped.
    if (-not $Job.Process.HasExited) { continue }
    Complete-BuildJob $Job -Measured:$Measured
    if ($Job.Process.ExitCode -ne 0) {
      $Failed += $Job.Name
      [void]$FailedJobs.Add($Job)
    }
  }
  if ($Failed) {
    throw "$($Failed -join ", ") failed"
  }
}

# Waits for the job that the next steps depend on, as a step of this script,
# printing its log as it is written.
function Wait-PrimaryBuildJob([PSCustomObject] $Job) {
  Measure-OperationTime $BuildPlatform $Job.Name {
    Wait-BuildJobs @($Job) -Stream $Job -Measured
  }
}

# Waits for jobs that run in the background, and stops at the first failure.
function Wait-SecondaryBuildJobs([Object[]] $Wait) {
  Wait-BuildJobs $Wait -FailFast
}

# Waits for all the test jobs, so that all their failures are reported, printing
# the log of $Stream as it is written.
function Wait-TestJobs([Object[]] $Wait, [PSCustomObject] $Stream = $null) {
  Wait-BuildJobs $Wait -Stream $Stream
}

# Runs one of the build scripts and waits for it, printing its log as it runs.
function Invoke-PrimaryBuildJob([string] $Name, [string] $Script, [Hashtable] $Overrides = @{}) {
  Wait-PrimaryBuildJob (Start-BuildJob $Name $Script $Overrides)
}

# Stops the jobs that are still running after a failure, and prints the logs
# that were not printed yet, as only the output of this script is kept.
function Stop-BuildJobs {
  foreach ($Job in $Jobs.ToArray()) {
    if (-not $Job.Process.HasExited) {
      Write-Host -ForegroundColor Red "Stopping $($Job.Name), which logs to $($Job.Log)"
      $null = & cmd.exe /d /c "taskkill /T /F /PID $($Job.Process.Id) > nul 2>&1"
      $null = $Job.Process.WaitForExit(10000)
      $Job.Stopped = $true
    }
  }
  foreach ($Job in $Jobs.ToArray()) {
    if (-not $Job.Printed) {
      try {
        Write-BuildJobLog $Job
      } catch {
        Write-Host -ForegroundColor Red "Could not print $($Job.Log): $_"
      }
    }
    if (-not $Job.Stopped -and $Job.Process.HasExited -and $Job.Process.ExitCode -ne 0) {
      [void]$FailedJobs.Add($Job)
    }
    Complete-BuildJob $Job
  }
}

# What the build and test tools print about failures.
$FailurePattern = "recorded an issue|failed after .* with \d+ issues?|^error: |: (fatal )?error: |\berror (LNK|C)\d+:|^FAILED: |^(FAIL|XPASS|UNRESOLVED|TIMEOUT): |^Test Case .* failed|^Error: |CMake Error"
# lit lists the tests that failed at the end of its output, under these lines.
$LitListPattern = "^(Failed|Unexpectedly Passed|Unresolved|Timed Out) Tests \(\d+\):$"
$LitResultPattern = "^(FAIL|XPASS|UNRESOLVED|TIMEOUT): (.+) \(\d+ of \d+(, \d+ of \d+ attempts)?\)$"
# lit prints the output of each of these tests between these lines.
$LitOutputPattern = "^\*{20} TEST '(.+)' FAILED \*{20}$"

# Prints the lists of the tests that failed and the lines that report failures
# in the logs of the jobs that failed, with the lines that follow these, as the
# logs may be far above the error that ends the output. Without such lines, it
# prints the end of the log.
function Write-BuildJobFailures {
  foreach ($Job in $FailedJobs) {
    $Name = "$($Job.Name) ($($Job.Process.StartTime.ToString("HH:mm:ss")) to $($Job.Process.ExitTime.ToString("HH:mm:ss")))"
    try {
      # Some tools end lines with \r\r\n.
      $Lines = [regex]::Split([IO.File]::ReadAllText($Job.Log, [Text.Encoding]::UTF8).TrimEnd("`r", "`n"), "\r*\n")
    } catch {
      Write-Host -ForegroundColor Red "===== $Name exited with code $($Job.Process.ExitCode), and its log could not be read: $_"
      continue
    }

    # The tests that lit lists, which are not shown again.
    $Listed = New-Object System.Collections.Generic.HashSet[string]
    for ($Index = 0; $Index -lt $Lines.Count; $Index++) {
      if ($Lines[$Index] -cmatch $LitListPattern) {
        for ($Line = $Index + 1; $Line -lt $Lines.Count -and $Lines[$Line].StartsWith("  "); $Line++) {
          [void]$Listed.Add($Lines[$Line].Trim())
        }
      }
    }

    $Shown = New-Object System.Collections.Generic.List[string]
    $Next = 0
    $Found = 0
    for ($Index = 0; $Index -lt $Lines.Count; $Index++) {
      if ($Lines[$Index] -cmatch $LitListPattern) {
        # The list, with at most 200 tests.
        $End = $Index + 1
        while ($End -lt $Lines.Count -and $Lines[$End].StartsWith("  ") -and $End -le $Index + 200) { $End++ }
        for ($Line = [Math]::Max($Index, $Next); $Line -lt $End; $Line++) {
          $Shown.Add($Lines[$Line])
        }
        if ($End -lt $Lines.Count -and $Lines[$End].StartsWith("  ")) {
          $Shown.Add("  ...")
        }
        $Next = [Math]::Max($Next, $End)
        $Found++
      } elseif ($Lines[$Index] -cmatch $LitOutputPattern -and $Listed.Contains($Matches[1])) {
        # The output of a listed test, which a search for its name finds.
        while ($Index + 1 -lt $Lines.Count -and $Lines[$Index + 1] -cne "********************") { $Index++ }
      } elseif ($Found -lt 50 -and $Lines[$Index] -cmatch $FailurePattern) {
        if ($Lines[$Index] -cmatch $LitResultPattern -and $Listed.Contains($Matches[2])) { continue }
        $Found++
        for ($Line = [Math]::Max($Index, $Next); $Line -le [Math]::Min($Index + 3, $Lines.Count - 1); $Line++) {
          $Shown.Add($Lines[$Line])
        }
        $Next = [Math]::Max($Next, $Index + 4)
      }
    }
    if ($Found) {
      Write-Host -ForegroundColor Red "===== $Name exited with code $($Job.Process.ExitCode), with these failures in its log above ====="
    } else {
      Write-Host -ForegroundColor Red "===== $Name exited with code $($Job.Process.ExitCode), at the end of its log above ====="
      $Shown.AddRange([string[]]@($Lines | Select-Object -Last 20))
    }
    $Bytes = [Text.Encoding]::UTF8.GetBytes(($Shown -join "`r`n") + "`r`n")
    $StandardOutput.Write($Bytes, 0, $Bytes.Length)
    $StandardOutput.Flush()
  }
}

try {

New-Item -ItemType Directory -Path $JobLogs -ErrorAction Ignore | Out-Null

if ($DependenciesOnly) {
  exit 0
}

if ($Clean) {
  Clear-BuildTree ($WindowsSDKBuilds + $AndroidSDKBuilds)
}

$ToolchainOverrides = @{
  WindowsSDKArchitectures = $SelectedWindowsSDKArchitectures;
  AndroidSDKArchitectures = $SelectedAndroidSDKArchitectures;
}

# Runs steps of a stage of BuildToolchain.ps1 and waits for them, or starts them
# in the background with -Background. The projects of -ConfigureSteps are
# configured first, and with -Configured, the projects of -Steps that are
# configured are not configured again.
function Invoke-ToolchainSteps([string] $Mode, [string[]] $Steps = @(), [string[]] $ConfigureSteps = @(), [switch] $Configured, [switch] $Background, [BuildJobPriority] $Priority = [BuildJobPriority]::Normal) {
  $Name = "BuildToolchain-$Mode$(if ($ConfigureSteps -and -not $Steps) { "-Configure-$($ConfigureSteps -join "-")" })$(if ($Steps) { "-$($Steps -join "-")" })"
  $Overrides = $ToolchainOverrides + @{
    Mode = $Mode;
    Steps = $Steps;
    ConfigureSteps = $ConfigureSteps;
    Configured = $Configured;
  }
  $Job = Start-BuildJob $Name BuildToolchain.ps1 $Overrides -Priority $Priority
  if ($Background) {
    return $Job
  }
  Wait-PrimaryBuildJob $Job
}

if ($Toolchain) {
  # The early swift-driver only needs the pinned toolchain.
  $DriverJob = Invoke-ToolchainSteps Stage1 EarlySwiftDriver -Background
  Invoke-ToolchainSteps Stage1 BuildTools
  Wait-SecondaryBuildJobs @($DriverJob)
  Invoke-ToolchainSteps Stage1 Stage1
  Remove-InstalledSDKs $WindowsSDKBuilds
}

$CompilerTests = @()
$PackageTests = @()
$OtherTests = @()
$TestBuildJob = $null
if ($Test -and -not $IsCrossCompiling) {
  $CompilerTests = @($Test | Where-Object { $_ -in "clang", "lld", "lldb", "lldb-swift", "llvm", "swift" })
  $PackageTests = @($Test | Where-Object { $_ -in "foundation", "swift-format", "sourcekit-lsp", "swiftpm", "llbuild" })
  # The xctest tests use the FileCheck that the compiler tests build, and the
  # libdispatch that the dispatch tests rebuild.
  $OtherTests = @($Test | Where-Object { $_ -notin $CompilerTests -and $_ -notin $PackageTests })
}

# The toolchain builds against the dynamic SDK of the host.
$HostSDKOverrides = $null
if ($SelectedWindowsSDKArchitectures -contains $HostSDKArchitecture) {
  $HostSDKOverrides = @{
    Platform = "Windows";
    Architectures = @($HostSDKArchitecture);
    SupportedArchitectures = $SelectedWindowsSDKArchitectures;
    LinkModes = @($WindowsSDKLinkModes) + @(if ($Toolchain -and $WindowsSDKLinkModes -notcontains "dynamic") { "dynamic" });
  }
} elseif ($Toolchain) {
  $HostSDKOverrides = @{
    Platform = "Windows";
    Architectures = @($HostSDKArchitecture);
    LinkModes = @("dynamic");
  }
}

# The Stage2 compilers only need the C libdispatch of the SDK of the host to be
# configured, so they are configured while the rest of the SDK builds.
$Stage2ConfigureJob = $null
$HostSDKJob = $null
if ($HostSDKOverrides) {
  if ($Toolchain) {
    Invoke-PrimaryBuildJob "BuildSDK-Windows-$HostSDKArchitecture-CDispatch" BuildSDK.ps1 ($HostSDKOverrides + @{
      Steps = @("CDispatch");
    })
    Invoke-ToolchainSteps Stage2 CMark
    $Stage2ConfigureJob = Invoke-ToolchainSteps Stage2 -ConfigureSteps Compilers -Background
  }
  $HostSDKJob = Start-BuildJob "BuildSDK-Windows-$HostSDKArchitecture" BuildSDK.ps1 $HostSDKOverrides
}

# The projects of the SDK install some files to the same paths for every
# architecture, so the SDKs of the other architectures install into build roots
# of their own, merged into the image when they are done.
$SDKJobs = @()
$StagedBuildRoots = @()

# Merges the SDKs of the other architectures into the image once they are
# built. This rewrites files that the builds with the SDK of the host read, so
# it happens while nothing else uses the image.
function Merge-StagedBuildRoots {
  Wait-SecondaryBuildJobs $script:SDKJobs
  $script:SDKJobs = @()
  if ($script:StagedBuildRoots) {
    Measure-OperationTime $BuildPlatform "Merge-SDKBuildRoots" {
      foreach ($StagedBuildRoot in $script:StagedBuildRoots) {
        # The SDK in the platform root, and the Windows runtime of its architecture.
        foreach ($Directory in @(Get-ChildItem -Directory $StagedBuildRoot)) {
          $Destination = Join-Path $BuildRoot $Directory.Name
          Write-Host "Merging '$($Directory.FullName)' into '$Destination'"
          & robocopy.exe $Directory.FullName $Destination /E /NFL /NDL /NJH /NJS /NP | Out-Null
          # robocopy reports copied files with exit codes below 8.
          if ($LastExitCode -ge 8) {
            throw "robocopy failed with exit code $LastExitCode"
          }
        }
      }
    }
  }
  $script:StagedBuildRoots = @()
}

foreach ($Architecture in $OtherWindowsSDKArchitectures) {
  $StagedBuildRoot = "$BinaryCache\SDKStaging\$Architecture"
  if ($Toolchain) {
    Remove-Item -Force -Recurse $StagedBuildRoot -ErrorAction Ignore
  }
  $SDKJobs += Start-BuildJob "BuildSDK-Windows-$Architecture" BuildSDK.ps1 -Priority BelowNormal @{
    Platform = "Windows";
    Architectures = @($Architecture);
    SupportedArchitectures = $SelectedWindowsSDKArchitectures;
    LinkModes = $WindowsSDKLinkModes;
    BuildRoot = $StagedBuildRoot;
  }
  $StagedBuildRoots += $StagedBuildRoot
}

$AndroidSDKJobs = @()
if ($Android) {
  $AndroidSDKJobs += Start-BuildJob "BuildSDK-Android" BuildSDK.ps1 -Priority BelowNormal @{
    Platform = "Android";
    Architectures = $AndroidSDKArchitectures;
    LinkModes = $AndroidSDKLinkModes;
  }
}

if ($HostSDKJob) {
  Wait-PrimaryBuildJob $HostSDKJob
}

if ($Toolchain) {
  # The developer tools that only need the SDK build while the Stage2 compilers
  # build. They build at normal priority, as they mostly compile one Swift
  # module at a time and would otherwise wait for the compilers.
  #
  # The macros only need the configuration of the Stage2 compilers, so the job
  # of the tools also configures them, after the Stage2 compilers are
  # configured. They then build without being configured again. The other
  # tools need the projects that they use to be built: CMake checks that their
  # module directories exist.
  if ($Stage2ConfigureJob) {
    Wait-SecondaryBuildJobs @($Stage2ConfigureJob)
  } else {
    Invoke-ToolchainSteps Stage2 CMark
    Invoke-ToolchainSteps Stage2 -ConfigureSteps Compilers
  }
  $ToolsJob = Invoke-ToolchainSteps Stage2 Tools -ConfigureSteps Macros -Configured -Background

  # The Stage2 compilers have enough work to use all the processors, so they
  # build at the lowest priority. Otherwise the tools and the SDKs, which build
  # one project at a time, wait for processors and end well after them.
  Invoke-ToolchainSteps Stage2 Compilers -Configured -Priority Idle

  # Then, what uses the Stage2 build tree, with the longest chain of
  # dependencies here. The Macros wait for the configuration of the tools.
  $LateJobs = @(Invoke-ToolchainSteps Stage2 CompilerRuntime -Background)
  Wait-SecondaryBuildJobs @($ToolsJob)
  Merge-StagedBuildRoots
  $LateJobs += Invoke-ToolchainSteps Stage2 Macros -Configured -Background
  $LateJobs += Invoke-ToolchainSteps Stage2 Format -Background
  # The tests of the compilers only use the Stage2 build tree, so what they need
  # builds now. It builds many files at the same time, so it does not take the
  # processors from the tools, which build one project at a time.
  if ($CompilerTests) {
    $TestBuildJob = Start-BuildJob "TestToolchain-Build" TestToolchain.ps1 -Priority BelowNormal @{
      Test = $CompilerTests;
      Steps = @("Build");
    }
  }
  Invoke-ToolchainSteps Stage2 PackageManager
  Wait-SecondaryBuildJobs $LateJobs

  if ($IncludeNoAsserts) {
    Invoke-ToolchainSteps Stage2NoAsserts
  }
  Invoke-PrimaryBuildJob "FinishToolchain" FinishToolchain.ps1
}

Merge-StagedBuildRoots
Wait-SecondaryBuildJobs $AndroidSDKJobs

# The tests without -Toolchain use the toolchain in the image, which is bound to
# the runtime again, as the SDK may have been built again since.
if ($Test -and -not $Toolchain -and -not $IsCrossCompiling) {
  Invoke-PrimaryBuildJob "FinishToolchain" FinishToolchain.ps1
}

# The installer does not change the image, so it builds while the tests run.
$InstallerJobs = @()
if ($Package) {
  $InstallerJobs += Start-BuildJob "BuildInstaller" BuildInstaller.ps1 -Priority BelowNormal @{
    WindowsSDKArchitectures = $SelectedWindowsSDKArchitectures;
    AndroidSDKArchitectures = $SelectedAndroidSDKArchitectures;
  }
} elseif ($IncludeSBoM) {
  Write-Warning "The SBoM is only generated with the installer, with -Package."
}

$TestJobs = @()
$SwiftTestJob = $null
if ($Test -and -not $IsCrossCompiling) {
  # The package tests build in their own trees, with the toolchain of the image.
  # They run at the same priority as the tests of the compilers, as the tests of
  # SourceKit-LSP time out when they wait for processors.
  if ($PackageTests) {
    $TestJobs += Start-BuildJob "TestToolchain-Packages" TestToolchain.ps1 @{
      Test = $PackageTests;
    }
  }

  # The compiler suites build what they need in the same tree, so this happens
  # once before they run.
  if ($TestBuildJob) {
    Wait-PrimaryBuildJob $TestBuildJob
  } elseif ($CompilerTests) {
    Invoke-PrimaryBuildJob "TestToolchain-Build" TestToolchain.ps1 @{
      Test = $CompilerTests;
      Steps = @("Build");
    }
  }

  $Tests = @($CompilerTests | Where-Object { $_ -ne "swift" }) + $OtherTests
  if ($Tests) {
    $TestJobs += Start-BuildJob "TestToolchain-Others" TestToolchain.ps1 @{
      Test = $Tests;
      Steps = @("Run");
    }
  }

  # check-swift, the longest suite, runs many tests at the same time, so it runs
  # at the lowest priority, as the background indexing of SourceKit-LSP does,
  # which its tests wait for.
  if ($CompilerTests -contains "swift") {
    $SwiftTestJob = Start-BuildJob "TestToolchain-swift" TestToolchain.ps1 -Priority Idle @{
      Test = @("swift");
      Steps = @("Run");
    }
    $TestJobs += $SwiftTestJob
  }

  # TODO: restore Android Swift runtime tests against the new Runtimes/* layout.
  # The previous `Test-Runtime` reconfigured the in-tree stdlib build (built by
  # the now-removed `Build-LegacySDK` -> `Build-Runtime`) with
  # `SWIFT_INCLUDE_TESTS=YES` and ran `check-swift-validation-only_non_executable`.
  # The new SDK build path (Runtimes/*) does not expose that test target, so a
  # straight re-point is not possible.  Wiring this back will likely require
  # either plumbing `SWIFT_INCLUDE_TESTS` into the new runtime CMake or driving
  # the lit suite from a separate test-only build.  Until then, `-Test swift`
  # for Android is silently a no-op here.
  if ($Test -contains "swift" -and $Android) {
    Write-Warning "Android Swift runtime tests are not currently wired up to the new SDK layout; skipping."
  }
}

# All the failures of the tests and of the installer are reported. The log of
# the installer is printed as it is written when no test streams its log.
if ($TestJobs -or $InstallerJobs) {
  $Stream = if ($SwiftTestJob) { $SwiftTestJob } elseif (-not $TestJobs -and $InstallerJobs) { $InstallerJobs[0] } else { $null }
  Wait-TestJobs ($TestJobs + $InstallerJobs) $Stream
}

} catch {
  Stop-BuildJobs
  $BuildFailure = $_
} finally {
  if ($Summary) {
    Write-Summary
  }
  if ($Trace) {
    # Stage the trace with the other CI artifacts so that it can be downloaded.
    $TimingTraceDir = if ($Stage) { $Stage } else { $BinaryCache }
    Write-TimingTrace "$TimingTraceDir\build-timings.json" -TrackPerStep
  }
}

# The failures end the output, where they are easy to find.
if ($BuildFailure) {
  Write-BuildJobFailures
  Write-BuildError $BuildFailure
  exit 1
}
