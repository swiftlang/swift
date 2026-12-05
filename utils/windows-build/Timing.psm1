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
  foreach ($Entry in $RootEntries) {
    $TrackedTime = $TrackedTime.Add($Entry."Elapsed Time")
    $TrackedBusySeconds += $Entry.CPU * $Entry."Elapsed Time".TotalSeconds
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
}

# Writes the timing data in the Chrome Trace Event format, which can be loaded
# in https://ui.perfetto.dev or chrome://tracing to view the build timeline.
function Write-TimingTrace([string] $Path) {
  $Events = foreach ($Entry in $TimingData) {
    [ordered]@{
      name = $Entry."Build Step"
      cat = "$($Entry.Platform) $($Entry.Arch)"
      ph = "X"
      # Timestamps are in microseconds, TimeSpan ticks are 100ns.
      ts = [long]($Entry.Start.Ticks / 10)
      dur = [long]($Entry."Elapsed Time".Ticks / 10)
      pid = 0
      tid = 0
      args = [ordered]@{
        Platform = $Entry.Platform
        Arch = $Entry.Arch
        CPU = [math]::Round($Entry.CPU, 2)
      }
    }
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
# Initialize-BuildTimings.
function Write-BuildTimings([string] $TracePath) {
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
  Invoke-WithLitTimeTraces
