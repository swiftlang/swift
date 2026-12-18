# Records how long the steps of the build take, and writes the summary and the
# timeline of the build. The scripts call Initialize-BuildTimings first, then run
# their steps in Measure-OperationTime.

Set-StrictMode -Version 3.0
$ErrorActionPreference = "Stop"

# Set by Initialize-BuildTimings.
$TimingData = $null
$CurrentOperation = $null
$BuildStopwatch = $null
$BuildStartTime = $null
$ExternalTraceEvents = $null
$RecordTimings = $false
$Summary = $false
$Trace = $false
$BuildStartProcessorTimes = $null
$ScriptName = $null
$TimingDataExportPath = $null

# Returns the time all processors have spent busy and idle since boot.
function Get-ProcessorTimes {
  $IdleTime = $KernelTime = $UserTime = [long] 0
  $null = [Win32.Kernel32]::GetSystemTimes([ref] $IdleTime, [ref] $KernelTime, [ref] $UserTime)
  # The kernel time includes the idle time.
  return @{ Busy = $KernelTime + $UserTime - $IdleTime; Idle = $IdleTime }
}

function Add-TimingData {
  param
  (
    [Parameter(Mandatory)]
    [Hashtable] $Platform,
    [Parameter(Mandatory)]
    [string] $BuildStep,
    [string] $Variant = "",
    [PSCustomObject] $Parent = $null
  )

  $TimingEntry = [PSCustomObject]@{
    Arch = $Platform.Architecture.LLVMName
    Platform = $Platform.OS.ToString()
    "Build Step" = $BuildStep
    Variant = $Variant
    Start = $BuildStopwatch.Elapsed
    "Elapsed Time" = [TimeSpan]::Zero
    CPU = 0
    Parent = $Parent
    Children = @()
  }

  if ($Parent) {
    $Parent.Children += $TimingEntry
  }

  $TimingData.Add($TimingEntry)
  return $TimingEntry
}

function Measure-OperationTime {
  param
  (
    [Parameter(Mandatory)]
    [Hashtable] $Platform,
    [Parameter(Mandatory)]
    [string] $BuildStep,
    [Parameter(Mandatory)]
    [ScriptBlock] $ScriptBlock,
    [string] $SummaryVariant = ""
  )
  if (!$RecordTimings) {
    & $ScriptBlock
    return
  }

  $Stopwatch = [Diagnostics.Stopwatch]::StartNew()
  $StartTimes = Get-ProcessorTimes
  $TimingEntry = Add-TimingData $Platform $BuildStep -Variant $SummaryVariant -Parent $script:CurrentOperation
  $script:CurrentOperation = $TimingEntry

  try {
    & $ScriptBlock
  } finally {
    $Stopwatch.Stop()
    $EndTimes = Get-ProcessorTimes
    $BusyTime = $EndTimes.Busy - $StartTimes.Busy
    $TotalTime = $BusyTime + $EndTimes.Idle - $StartTimes.Idle
    $TimingEntry."Elapsed Time" = $Stopwatch.Elapsed
    $TimingEntry.CPU = if ($TotalTime -gt 0) { $BusyTime / $TotalTime } else { 0 }
    $script:CurrentOperation = $TimingEntry.Parent
  }
}

function ConvertTo-FlatTimingEntry {
  param(
    [Parameter(Mandatory)]
    [PSCustomObject] $Entry,
    [Parameter(Mandatory)]
    [TimeSpan] $TotalTime,
    [int] $Depth = 0
  )

  $Indent = "  " * $Depth
  $Percentage = [math]::Round(($Entry."Elapsed Time".TotalSeconds / $TotalTime.TotalSeconds) * 100, 1)
  $FormattedTime = "{0:hh\:mm\:ss\.ff}" -f $Entry."Elapsed Time"
  # Time spent in the step itself rather than in its children (configuring,
  # installing, copying files, ...). Only meaningful for steps with children.
  $FormattedSelfTime = ""
  if ($Entry.Children) {
    $ChildrenTicks = ($Entry.Children | ForEach-Object { $_."Elapsed Time".Ticks } | Measure-Object -Sum).Sum
    $FormattedSelfTime = "{0:hh\:mm\:ss\.ff}" -f ($Entry."Elapsed Time" - [TimeSpan]::FromTicks($ChildrenTicks))
  }

  [PSCustomObject]@{
    "Build Step" = "$Indent$($Entry.'Build Step')"
    Variant = $Entry.Variant
    Platform = $Entry.Platform
    Arch = $Entry.Arch
    "Elapsed Time" = $FormattedTime
    Self = $FormattedSelfTime
    "%" = "$Percentage%"
    CPU = "$([math]::Round($Entry.CPU * 100))%"
  }

  $SortedChildren = $Entry.Children | Sort-Object -Descending -Property "Elapsed Time"
  foreach ($Child in $SortedChildren) {
    ConvertTo-FlatTimingEntry $Child $TotalTime ($Depth + 1)
  }
}

function Write-Summary {
  Write-Host "Summary:" -ForegroundColor Cyan

  $TotalTime = $BuildStopwatch.Elapsed
  $EndTimes = Get-ProcessorTimes
  $BusyTime = $EndTimes.Busy - $BuildStartProcessorTimes.Busy
  $AllTime = $BusyTime + $EndTimes.Idle - $BuildStartProcessorTimes.Idle
  $TotalCPU = if ($AllTime -gt 0) { $BusyTime / $AllTime } else { 0 }

  $TrackedTime = [TimeSpan]::Zero
  $TrackedBusySeconds = 0
  $RootEntries = @($TimingData | Where-Object { -not $_.Parent })
  # The steps can run at the same time, so count the time during which any of
  # them runs.
  $TrackedEnd = [TimeSpan]::Zero
  foreach ($Entry in ($RootEntries | Sort-Object Start)) {
    $End = $Entry.Start + $Entry."Elapsed Time"
    if ($End -le $TrackedEnd) { continue }
    $Start = if ($Entry.Start -gt $TrackedEnd) { $Entry.Start } else { $TrackedEnd }
    $TrackedTime = $TrackedTime.Add($End - $Start)
    $TrackedBusySeconds += $Entry.CPU * ($End - $Start).TotalSeconds
    $TrackedEnd = $End
  }

  # Account for the time spent outside of any recorded build step.
  $UntrackedTime = $TotalTime - $TrackedTime
  if ($UntrackedTime -gt [TimeSpan]::Zero) {
    $UntrackedBusySeconds = $TotalCPU * $TotalTime.TotalSeconds - $TrackedBusySeconds
    $RootEntries += [PSCustomObject]@{
      Arch = ""
      Platform = ""
      "Build Step" = "(untracked)"
      Variant = ""
      "Elapsed Time" = $UntrackedTime
      CPU = [math]::Max(0, [math]::Min(1, $UntrackedBusySeconds / $UntrackedTime.TotalSeconds))
      Parent = $null
      Children = @()
    }
  }

  $RootEntries = $RootEntries | Sort-Object -Descending -Property "Elapsed Time"
  $Result = foreach ($RootEntry in $RootEntries) {
    ConvertTo-FlatTimingEntry $RootEntry $TotalTime
  }

  $FormattedTotalTime = "{0:hh\:mm\:ss\.ff}" -f $TotalTime
  $TotalRow = [PSCustomObject]@{
    "Build Step" = "TOTAL"
    Variant = ""
    Platform = ""
    Arch = ""
    "Elapsed Time" = $FormattedTotalTime
    Self = ""
    "%" = "100.0%"
    CPU = "$([math]::Round($TotalCPU * 100))%"
  }

  @($Result) + $TotalRow | Format-Table -AutoSize

  # CMake configures each project before building it, one at a time.
  $Configures = @($TimingData | Where-Object { $_."Build Step" -eq "Configure" })
  if ($Configures) {
    $ConfigureTicks = ($Configures | ForEach-Object { $_."Elapsed Time".Ticks } | Measure-Object -Sum).Sum
    $FormattedConfigureTime = "{0:hh\:mm\:ss\.ff}" -f [TimeSpan]::FromTicks($ConfigureTicks)
    Write-Host "Configuring the $($Configures.Count) CMake projects took $FormattedConfigureTime in total, some of them at the same time."
  }
}

# Writes the timing data in the Chrome Trace Event format, which can be loaded
# in https://ui.perfetto.dev or chrome://tracing to view the build timeline.
# With -TrackPerStep, each top-level step shows in its own track, so that the
# steps that run at the same time do not overlap.
function Write-TimingTrace([string] $Path, [switch] $TrackPerStep) {
  function Get-TraceEvents([PSCustomObject] $Entry, [int] $Track) {
    [ordered]@{
      name = $Entry."Build Step"
      cat = "$($Entry.Platform) $($Entry.Arch)"
      ph = "X"
      # Timestamps are in microseconds, TimeSpan ticks are 100ns.
      ts = [long]($Entry.Start.Ticks / 10)
      dur = [long]($Entry."Elapsed Time".Ticks / 10)
      pid = 0
      tid = $Track
      args = [ordered]@{
        Platform = $Entry.Platform
        Arch = $Entry.Arch
        CPU = [math]::Round($Entry.CPU, 2)
      }
    }
    foreach ($Child in $Entry.Children) {
      Get-TraceEvents $Child $Track
    }
  }

  $Track = 0
  $Events = foreach ($Entry in @($TimingData | Where-Object { -not $_.Parent } | Sort-Object Start)) {
    if ($TrackPerStep) {
      $Track += 1
      [ordered]@{ name = "thread_name"; ph = "M"; pid = 0; tid = $Track; args = @{ name = $Entry."Build Step" } }
    }
    Get-TraceEvents $Entry $Track
  }

  $Metadata = @(
    [ordered]@{ name = "process_name"; ph = "M"; pid = 0; args = @{ name = $ScriptName } },
    [ordered]@{ name = "process_name"; ph = "M"; pid = 1; args = @{ name = "lit" } }
  )

  New-Item -ItemType Directory (Split-Path -Path $Path -Parent) -ErrorAction Ignore | Out-Null
  $Json = ConvertTo-Json -Depth 4 -InputObject ([ordered]@{ traceEvents = $Metadata + @($Events) + @($ExternalTraceEvents) })
  [IO.File]::WriteAllText($Path, $Json)
  Write-Host "Build timeline written to $Path" -ForegroundColor Cyan
}

# Writes the timing data for Import-TimingData.
function Export-TimingData([string] $Path) {
  function ConvertTo-TimingRecord([PSCustomObject] $Entry) {
    [ordered]@{
      Name = $Entry."Build Step"
      Variant = $Entry.Variant
      Platform = $Entry.Platform
      Arch = $Entry.Arch
      Start = $Entry.Start.Ticks
      Elapsed = $Entry."Elapsed Time".Ticks
      CPU = $Entry.CPU
      Children = @(foreach ($Child in $Entry.Children) { ConvertTo-TimingRecord $Child })
    }
  }

  $Steps = @(foreach ($Entry in $TimingData) {
    if (-not $Entry.Parent) { ConvertTo-TimingRecord $Entry }
  })
  New-Item -ItemType Directory (Split-Path -Path $Path -Parent) -ErrorAction Ignore | Out-Null
  $Json = ConvertTo-Json -Depth 100 -InputObject ([ordered]@{ Start = $BuildStartTime.Ticks; Steps = $Steps; Events = @($ExternalTraceEvents) })
  [IO.File]::WriteAllText($Path, $Json)
}

# Adds the steps that a build script that ran in another process wrote with
# Export-TimingData: under the step that runs, or with -Name, under a step of
# that name, which ran from -Start to -End.
function Import-TimingData {
  param
  (
    [Parameter(Mandatory)]
    [string] $Path,
    [string] $Name = "",
    [Hashtable] $Platform = $null,
    [string] $Variant = "",
    [DateTime] $Start = [DateTime]::MinValue,
    [DateTime] $End = [DateTime]::MinValue
  )

  if (-not $RecordTimings) { return }
  $Parent = $CurrentOperation
  if ($Name) {
    $Parent = Add-TimingData $Platform $Name -Variant $Variant
    $Parent.Start = $Start.ToUniversalTime() - $BuildStartTime
    $Parent."Elapsed Time" = $End - $Start
  }
  if (-not $Parent -or -not (Test-Path $Path)) { return }
  $Data = [IO.File]::ReadAllText($Path) | ConvertFrom-Json
  Remove-Item $Path
  # The steps start relative to the start of the script.
  $Offset = [TimeSpan]::FromTicks($Data.Start - $BuildStartTime.Ticks)

  function Import-TimingRecord($Record, [PSCustomObject] $ParentEntry) {
    $Entry = [PSCustomObject]@{
      Arch = $Record.Arch
      Platform = $Record.Platform
      "Build Step" = $Record.Name
      Variant = $Record.Variant
      Start = $Offset + [TimeSpan]::FromTicks($Record.Start)
      "Elapsed Time" = [TimeSpan]::FromTicks($Record.Elapsed)
      CPU = $Record.CPU
      Parent = $ParentEntry
      Children = @()
    }
    $ParentEntry.Children += $Entry
    $TimingData.Add($Entry)
    foreach ($Child in $Record.Children) {
      Import-TimingRecord $Child $Entry
    }
  }

  foreach ($Record in $Data.Steps) {
    Import-TimingRecord $Record $Parent
  }

  # The events of lit, also relative to the start of the script.
  $OffsetUs = [long]($Offset.Ticks / 10)
  foreach ($TraceEvent in @($Data.Events)) {
    $ExternalTraceEvents.Add([ordered]@{
      name = $TraceEvent.name
      cat = $TraceEvent.cat
      ph = $TraceEvent.ph
      ts = $TraceEvent.ts + $OffsetUs
      dur = $TraceEvent.dur
      pid = $TraceEvent.pid
      tid = $TraceEvent.tid
    })
  }

  if ($Name) {
    # The use of the processors during the steps of the script.
    $Seconds = 0
    $BusySeconds = 0
    foreach ($Step in $Parent.Children) {
      $Seconds += $Step."Elapsed Time".TotalSeconds
      $BusySeconds += $Step.CPU * $Step."Elapsed Time".TotalSeconds
    }
    $Parent.CPU = if ($Seconds -gt 0) { $BusySeconds / $Seconds } else { 0 }
  }
}

# lit makes the timestamps relative to the first test, so align each trace to end
# when its file was written.
function Import-LitTimeTraces([string] $Directory, [TimeSpan] $MinDuration = [TimeSpan]::FromSeconds(1)) {
  $MinDurationUs = [long]($MinDuration.Ticks / 10)
  foreach ($File in Get-ChildItem -Path $Directory -Filter "*.json" -File -ErrorAction Ignore) {
    try {
      $Events = @((Get-Content -Raw $File.FullName | ConvertFrom-Json).traceEvents)
    } catch {
      Write-Warning "Ignoring unreadable lit trace '$($File.FullName)': $_"
      continue
    }
    if ($Events.Count -eq 0) { continue }

    $TraceEnd = [long] 0
    foreach ($TraceEvent in $Events) { $TraceEnd = [math]::Max($TraceEnd, $TraceEvent.ts + $TraceEvent.dur) }
    $Offset = [long](($File.LastWriteTimeUtc - $BuildStartTime).Ticks / 10) - $TraceEnd

    foreach ($TraceEvent in $Events) {
      if ($TraceEvent.dur -lt $MinDurationUs) { continue }
      $ExternalTraceEvents.Add([ordered]@{
        name = $TraceEvent.name
        cat = "lit"
        ph = "X"
        ts = $TraceEvent.ts + $Offset
        dur = $TraceEvent.dur
        pid = 1
        tid = $TraceEvent.pid
      })
    }
  }
}

function Invoke-WithLitTimeTraces([string] $Directory, [ScriptBlock] $ScriptBlock) {
  # lit's --time-trace-output fails on the unset start time of excluded tests.
  if (-not $Trace -or $env:LIT_FILTER) {
    & $ScriptBlock
    return
  }

  Remove-Item -Recurse -Force $Directory -ErrorAction Ignore
  New-Item -ItemType Directory -Force -Path $Directory | Out-Null
  $LitOpts = $env:LIT_OPTS
  try {
    # lit parses LIT_OPTS with shlex, quote the path to preserve backslashes.
    # Several lit invocations can run concurrently, have each write its own file.
    $env:LIT_OPTS = "$env:LIT_OPTS --time-trace-output='$Directory\lit.json' --use-unique-output-file-name".Trim()
    & $ScriptBlock
  } finally {
    $env:LIT_OPTS = $LitOpts
    Import-LitTimeTraces $Directory
  }
}

# Prints the summary and writes the timeline to $TracePath, as requested from
# Initialize-BuildTimings, or writes the timings for the script that runs this one.
function Write-BuildTimings([string] $TracePath) {
  if ($TimingDataExportPath) {
    if ($RecordTimings) {
      Export-TimingData $TimingDataExportPath
    }
    return
  }
  if ($Summary) {
    Write-Summary
  }
  if ($Trace) {
    Write-TimingTrace $TracePath
  }
}

<#
.SYNOPSIS
Starts recording the timings of the build.

.DESCRIPTION
With -Summary or -Trace, Measure-OperationTime records the steps that it runs,
for Write-Summary and Write-TimingTrace, which Write-BuildTimings calls as
requested. With -Trace, Invoke-WithLitTimeTraces also records the tests that
lit runs. Calling it again starts over.
#>
function Initialize-BuildTimings([switch] $Summary, [switch] $Trace) {
  # Avoid New-Object: enumerating its [psobject]-wrapped List[object] throws
  # "Argument types do not match", see https://github.com/PowerShell/PowerShell/issues/27558
  $script:TimingData = [System.Collections.Generic.List[System.Object]]::new()
  $script:CurrentOperation = $null
  $script:BuildStopwatch = [Diagnostics.Stopwatch]::StartNew()
  $script:BuildStartTime = [DateTime]::UtcNow
  $script:ExternalTraceEvents = [System.Collections.Generic.List[System.Object]]::new()
  $script:RecordTimings = $Summary -or $Trace
  $script:Summary = $Summary
  $script:Trace = $Trace
  $script:BuildStartProcessorTimes = $null
  $script:ScriptName = [IO.Path]::GetFileName($MyInvocation.PSCommandPath)
  # The scripts that run other build scripts make them write their timings to
  # this path instead of printing them, so that the summary and the timeline
  # cover the whole build.
  $script:TimingDataExportPath = $env:SWIFT_BUILD_TIMINGS_PATH
  Remove-Item env:SWIFT_BUILD_TIMINGS_PATH -ErrorAction Ignore

  if ($RecordTimings) {
    if (-not ('Win32.Kernel32' -as [type])) {
      Add-Type -Namespace Win32 -Name Kernel32 -MemberDefinition @"
[DllImport("kernel32.dll")]
public static extern bool GetSystemTimes(out long lpIdleTime, out long lpKernelTime, out long lpUserTime);
"@
    }
    $script:BuildStartProcessorTimes = Get-ProcessorTimes
  }
}

Export-ModuleMember -Function `
  Initialize-BuildTimings, Measure-OperationTime, Write-Summary, Write-TimingTrace, Write-BuildTimings,
  Import-TimingData, Invoke-WithLitTimeTraces
