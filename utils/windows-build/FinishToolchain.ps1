<#
.SYNOPSIS
Finishes the toolchains in the image.

.DESCRIPTION
After BuildToolchain.ps1 -Mode Stage2, and -Mode Stage2NoAsserts with
-IncludeNoAsserts, completes the layout of each toolchain in the image, writes
its ToolchainInfo.plist, and binds its executables to the Swift runtime of the
SDK of the host with side-by-side assemblies. It then patches the compilers to
use mimalloc. It runs again when the SDK of the host was built again after the
toolchain, which the tests need.

.PARAMETER SourceCache
The path to a directory where projects contributing to the Swift toolchain have
been cloned.
Default: 'S:\SourceCache'

.PARAMETER BinaryCache
The path to a directory where to write build system files and outputs.
Default: 'S:\BinaryCache'

.PARAMETER ArtifactCache
The path to a directory containing downloaded build artifacts that can be
shared by multiple build trees, where Get-Dependencies finds the tools that
the build uses.
Default: 'S:\ArtifactCache'

.PARAMETER BuildRoot
The path to the merged file system image populated by the build. The
"Program Files" subdirectories will be created beneath this directory.
ImageRoot is retained as a compatibility alias.
Default: 'S:\'

.PARAMETER ProductVersion
The product version of the toolchain. Default: "0.0.0"

.PARAMETER WindowsSxSAssemblyPublicKeyToken
The public key token to embed in Windows side-by-side assembly manifests.
Default: "0000000000000000"

.PARAMETER ToolchainIdentifier
The toolchain version identifier for the toolchain being built.
Default: Uses TOOLCHAIN_VERSION environment variable or "$USERNAME.development"

.PARAMETER HostArchName
The architecture where the toolchain will execute. Valid values: AMD64, ARM64

.PARAMETER UseHostToolchain
Build the helpers with MSVC rather than with the pinned toolchain.

.PARAMETER IncludeNoAsserts
Also finish the toolchain without assertions.

.PARAMETER Summary
Display a build time summary at the end of the build.

.PARAMETER Trace
Write the build timings to build-timings-<name>.json in the binary cache.

.EXAMPLE
PS> .\FinishToolchain.ps1 -IncludeNoAsserts
#>
using module .\Utils.psm1
using module .\Dependencies.psm1
using module .\BuildSupport.psm1
using module .\Timing.psm1
using module .\WindowsSxS.psm1

[CmdletBinding(PositionalBinding = $false)]
param
(
  [System.IO.FileInfo] $SourceCache = "S:\SourceCache",
  [System.IO.FileInfo] $BinaryCache = "S:\BinaryCache",
  [System.IO.FileInfo] $ArtifactCache = "S:\ArtifactCache",
  [Alias("ImageRoot")]
  [System.IO.FileInfo] $BuildRoot = "S:",

  [string] $ProductVersion = "0.0.0",
  [ValidatePattern("^[A-Fa-f0-9]{16}$")]
  [string] $WindowsSxSAssemblyPublicKeyToken = "0000000000000000",
  [string] $ToolchainIdentifier = $(if ($env:TOOLCHAIN_VERSION) { $env:TOOLCHAIN_VERSION } else { "$env:USERNAME.development" }),

  [ValidateSet("AMD64", "ARM64")]
  [string] $HostArchName = $(if ($env:PROCESSOR_ARCHITEW6432) { $env:PROCESSOR_ARCHITEW6432 } else { $env:PROCESSOR_ARCHITECTURE }),
  [object] $UseHostToolchain = $true,
  [switch] $IncludeNoAsserts = $false,

  [switch] $Summary,
  [switch] $Trace
)

$ErrorActionPreference = "Stop"
Set-StrictMode -Version 3.0

$WindowsSxSAssemblyPublicKeyToken = $WindowsSxSAssemblyPublicKeyToken.ToLowerInvariant()

if ($UseHostToolchain -is [string]) {
  $UseHostToolchain = [System.Convert]::ToBoolean($UseHostToolchain)
}

Initialize-BuildTimings -Summary:$Summary -Trace:$Trace
$Dependencies = Get-Dependencies -ArtifactCache $ArtifactCache -HostArchName $HostArchName
$BuildConfig = New-BuildConfig -Dependencies $Dependencies -SourceCache $SourceCache -BinaryCache $BinaryCache `
  -BuildRoot $BuildRoot -ProductVersion $ProductVersion -HostArchName $HostArchName -UseHostToolchain $UseHostToolchain
$KnownPlatforms = $BuildConfig.KnownPlatforms
$HostPlatform = $BuildConfig.HostPlatform
$BuildPlatform = $BuildConfig.BuildPlatform

function Write-ToolchainInfo([Hashtable] $Platform,
                             [string]    $Variant       = "Asserts",
                             [string]    $ToolchainRoot = $(if ($Variant -eq "NoAsserts") { $Platform.NoAssertsToolchainInstallRoot } else { $Platform.ToolchainInstallRoot })) {
  $Settings = @{
    FallbackLibrarySearchPaths = @("usr/bin")
    Identifier = "${ToolchainIdentifier}.${Variant}"
    Version = "${ProductVersion}"
  }
  Write-PList $BuildConfig -Settings $Settings -Path "$ToolchainRoot\ToolchainInfo.plist"
}

# Return the imported DLL names from a PE file.  Use the pinned host toolchain
# so this also works while cross-compiling a non-host Windows toolchain.
function Get-DLLImports([string] $Path) {
  if (-not (Test-Path $Path)) {
    throw "Get-DLLImports: '$Path' does not exist"
  }
  $ReadObj = Join-Path -Path $Dependencies.PinnedToolchain.ToolsDir -ChildPath "llvm-readobj.exe"
  if (-not (Test-Path $ReadObj)) {
    throw "Get-DLLImports: pinned 'llvm-readobj.exe' not found at '$ReadObj'"
  }
  # `llvm-readobj --coff-imports` prints a `Name: <dll>` line per import.
  $Output = & $ReadObj --coff-imports $Path 2>$null
  $Imports = New-Object System.Collections.Generic.List[string]
  foreach ($Line in $Output) {
    if ($Line -match '^\s*Name:\s*(\S+)\s*$') {
      [void]$Imports.Add($Matches[1])
    }
  }
  $Imports | Sort-Object -Unique
}

function Get-DirectRuntimeImports([string] $Path, $RuntimeSet) {
  $Imports = [System.Collections.Generic.HashSet[string]]::new(
    [System.StringComparer]::OrdinalIgnoreCase
  )
  foreach ($Raw in (Get-DLLImports -Path $Path)) {
    $Base = [IO.Path]::GetFileNameWithoutExtension($Raw)
    if ($RuntimeSet.Contains($Base)) {
      [void]$Imports.Add($Base)
    }
  }
  $Imports | Sort-Object
}

function Get-StaticRuntimeImports([string] $Path,
                                  [string] $BinaryDir,
                                  [object] $RuntimeSet) {
  $Imports = [System.Collections.Generic.HashSet[string]]::new(
    [System.StringComparer]::OrdinalIgnoreCase
  )
  $Visited = [System.Collections.Generic.HashSet[string]]::new(
    [System.StringComparer]::OrdinalIgnoreCase
  )
  $Queue = [System.Collections.Generic.Queue[string]]::new()
  $Queue.Enqueue($Path)

  while ($Queue.Count -gt 0) {
    $Current = [IO.Path]::GetFullPath($Queue.Dequeue())
    if (-not $Visited.Add($Current)) { continue }

    foreach ($Raw in (Get-DLLImports -Path $Current)) {
      $DLLName = [IO.Path]::GetFileName($Raw)
      $Base = [IO.Path]::GetFileNameWithoutExtension($DLLName)
      if ($RuntimeSet.Contains($Base)) {
        [void]$Imports.Add($Base)
        continue
      }

      $LocalDLL = Join-Path $BinaryDir $DLLName
      if (Test-Path $LocalDLL -PathType Leaf) {
        $Queue.Enqueue($LocalDLL)
      }
    }
  }

  $Imports | Sort-Object
}

function Get-RuntimeImportClosure([string[]] $Roots, [Hashtable] $RuntimeGraph) {
  $Seen = [System.Collections.Generic.HashSet[string]]::new(
    [System.StringComparer]::OrdinalIgnoreCase
  )
  $Queue = New-Object System.Collections.Generic.Queue[string]
  foreach ($Root in $Roots) {
    if ($RuntimeGraph.ContainsKey($Root)) {
      $Queue.Enqueue($Root)
    }
  }

  while ($Queue.Count -gt 0) {
    $Current = $Queue.Dequeue()
    if (-not $Seen.Add($Current)) { continue }
    if ($RuntimeGraph.ContainsKey($Current)) {
      foreach ($Next in $RuntimeGraph[$Current]) {
        $Queue.Enqueue($Next)
      }
    }
  }
  $Seen | Sort-Object
}

# Stage one private SxS assembly per runtime DLL.  Each EXE manifest names the
# runtime closure needed by its static import graph.
function Set-WindowsSxSToolchainRuntimePerDLL {
  [CmdletBinding()]
  param(
    [Parameter(Mandatory)] [string]    $BinaryDir,
    [Parameter(Mandatory)] [string]    $RuntimeSourceDir,
    [Parameter(Mandatory)] [Hashtable] $EXEDependencies,
    [Parameter(Mandatory)] [string[]]  $DLLsToInject,
    [Parameter(Mandatory)] [string]    $AssemblyVersion,
    [Parameter(Mandatory)] [string]    $ProcessorArchitecture,
    [string]                           $PublicKeyToken = $WindowsSxSAssemblyPublicKeyToken
  )

  if (-not (Test-Path $BinaryDir)) {
    throw "Set-WindowsSxSToolchainRuntimePerDLL: BinaryDir '$BinaryDir' does not exist"
  }
  if (-not (Test-Path $RuntimeSourceDir)) {
    Write-Warning "Set-WindowsSxSToolchainRuntimePerDLL: RuntimeSourceDir '$RuntimeSourceDir' does not exist; skipping SxS bind"
    return
  }
  if ($AssemblyVersion -notmatch '^\d+\.\d+\.\d+\.\d+$') {
    throw "Set-WindowsSxSToolchainRuntimePerDLL: AssemblyVersion '$AssemblyVersion' is not in the required 4-part 'a.b.c.d' form (Windows SxS rejects any other shape)."
  }

  Write-Host "Set-WindowsSxSToolchainRuntimePerDLL: source            = '$RuntimeSourceDir'"
  Write-Host "Set-WindowsSxSToolchainRuntimePerDLL: destination       = '$BinaryDir'"
  Write-Host "Set-WindowsSxSToolchainRuntimePerDLL: assembly version  = $AssemblyVersion"
  Write-Host "Set-WindowsSxSToolchainRuntimePerDLL: architecture      = $ProcessorArchitecture"

  Write-Host "Set-WindowsSxSToolchainRuntimePerDLL: staging $($DLLsToInject.Count) per-DLL assemblies:"
  $InjectedDLLs = New-Object System.Collections.Generic.HashSet[string]
  foreach ($DLLName in ($DLLsToInject | Sort-Object)) {
    $SourceDLL = Join-Path $RuntimeSourceDir "$DLLName.dll"
    if (-not (Test-Path $SourceDLL)) {
      throw "Set-WindowsSxSToolchainRuntimePerDLL: '$SourceDLL' not found in source; refusing to bind EXEs to a missing SxS assembly"
    }
    $AssemblyDir = Join-Path $BinaryDir $DLLName
    New-Item -ItemType Directory -Path $AssemblyDir -Force -ErrorAction Stop | Out-Null
    $StagedDLL = Join-Path $AssemblyDir "$DLLName.dll"
    Copy-Item -Path $SourceDLL -Destination $StagedDLL -Force -ErrorAction Stop
    Update-WindowsAssemblyManifest `
      -ImagePath              $StagedDLL `
      -AssemblyVersion        $AssemblyVersion `
      -ProcessorArchitecture  $ProcessorArchitecture `
      -PublicKeyToken         $PublicKeyToken `
      -LogPrefix              "Set-WindowsSxSToolchainRuntimePerDLL"
    Assert-WindowsManifestResourcesAreSxSSafe $StagedDLL "Set-WindowsSxSToolchainRuntimePerDLL" (Join-Path $Dependencies.PinnedToolchain.ToolsDir "llvm-readobj.exe")
    $Length = (Get-Item $StagedDLL).Length
    Write-Host ("  [{0,-32}]  {1,12:N0}b  ->  {2}" -f "$DLLName.dll", $Length, $AssemblyDir)
    [void]$InjectedDLLs.Add($DLLName)
  }

  # Do not inspect arbitrary DLLs in `usr\bin` here.  Windows DLLs commonly
  # carry RT_MANIFEST #2, and this pass only owns the staged runtime DLL
  # assemblies plus the EXE manifests it rewrites below.
  $BoundEXECount = 0
  $SkippedCount = 0
  foreach ($ToolPath in ($EXEDependencies.Keys | Sort-Object)) {
    $DirectRuntimeDeps = @($EXEDependencies[$ToolPath])
    if ($DirectRuntimeDeps.Count -eq 0) {
      Write-Host "Set-WindowsSxSToolchainRuntimePerDLL: skipped '$ToolPath' -- no Swift runtime imports"
      $SkippedCount++
      continue
    }
    if (-not (Test-Path $ToolPath)) {
      Write-Warning "Set-WindowsSxSToolchainRuntimePerDLL: tool '$ToolPath' does not exist; skipping"
      continue
    }

    Write-Host "Set-WindowsSxSToolchainRuntimePerDLL: binding EXE '$ToolPath' -> [$($DirectRuntimeDeps -join ', ')]"

    $MissingDLLs = @($DirectRuntimeDeps | Where-Object { -not $InjectedDLLs.Contains($_) })
    if ($MissingDLLs.Count -gt 0) {
      throw "Set-WindowsSxSToolchainRuntimePerDLL: refusing to bind '$ToolPath'; missing injected SxS DLL(s): $($MissingDLLs -join ', ')"
    }

    $Dependencies = @(
      foreach ($DLLName in ($DirectRuntimeDeps | Sort-Object)) {
        New-WindowsManifestDependency $DLLName $AssemblyVersion $ProcessorArchitecture $PublicKeyToken
      }
    )
    Set-WindowsExecutableManifestDependencies $ToolPath $Dependencies "Set-WindowsSxSToolchainRuntimePerDLL"
    $BoundEXECount++
  }

  Write-Host "Set-WindowsSxSToolchainRuntimePerDLL: bound $BoundEXECount EXE(s); skipped $SkippedCount EXE(s) with no runtime imports"
}

function Repair-Toolchain([string] $ToolchainInstallRoot) {
  # We've already special-cased $HostPlatform.ToolchainInstallRoot to point to $ToolchainInstallRoot.
  # There are only a few extra restructuring steps we need to take care of.

  # Restructure _InternalSwiftScan (keep the original one for the installer)
  Copy-Item -Force `
    -Path "$ToolchainInstallRoot\usr\lib\swift\_InternalSwiftScan" `
    -Destination "$ToolchainInstallRoot\usr\include"
  Copy-Item -Force `
    -Path "$ToolchainInstallRoot\usr\lib\swift\windows\_InternalSwiftScan.lib" `
    -Destination "$ToolchainInstallRoot\usr\lib"

  # Switch to swift-driver and copy swift-driver tools. The latter is necessary for the NoAsserts
  # variant, which otherwise carries the early swift-driver from the native compiler build.
  $SwiftDriver = ([IO.Path]::Combine((Get-ProjectBinaryCache $BuildConfig $HostPlatform Driver), "bin", "swift-driver.exe"))
  Copy-Item -Force `
    -Path $SwiftDriver `
    -Destination "$ToolchainInstallRoot\usr\bin\swift.exe"
  Copy-Item -Force `
    -Path $SwiftDriver `
    -Destination "$ToolchainInstallRoot\usr\bin\swiftc.exe"
  Copy-Item -Force `
    -Path $SwiftDriver `
    -Destination "$ToolchainInstallRoot\usr\bin\swift-driver.exe"
  Copy-Item -Force `
    -Path ([IO.Path]::Combine((Get-ProjectBinaryCache $BuildConfig $HostPlatform Driver), "bin", "swift-help.exe")) `
    -Destination "$ToolchainInstallRoot\usr\bin\swift-help.exe"

  # Copy swift-inspect tools.
  Copy-Item -Force `
    -Path "$(Get-PlatformRoot $BuildConfig $HostPlatform.OS)\Developer\Library\$(Get-ModuleTriple $BuildConfig $HostPlatform)\bin\swift-inspect.exe" `
    -Destination "$ToolchainInstallRoot\usr\bin\swift-inspect.exe"
  Copy-Item -Force `
    -Path "$(Get-PlatformRoot $BuildConfig $HostPlatform.OS)\Developer\Library\$(Get-ModuleTriple $BuildConfig $HostPlatform)\bin\SwiftInspectClient.dll" `
    -Destination "$ToolchainInstallRoot\usr\bin\SwiftInspectClient.dll"

  # Copy embeddable Python
  New-Item -ItemType Directory -Path "$(Get-EmbeddedPythonInstallDir $BuildConfig)" -ErrorAction Ignore | Out-Null
  Copy-Item -Force -Recurse `
    -Path "$(Get-EmbeddedPythonPath $BuildConfig $HostPlatform)\*" `
    -Destination "$(Get-EmbeddedPythonInstallDir $BuildConfig)"
}

# Once the staged toolchain image is laid out, bind each toolchain EXE to
# private SxS assemblies for the Swift runtime DLLs in its static import
# closure.
# The caller provides the exact runtime image the toolchain was linked against.
# The WiX package authoring remains canonical; this pass only warns when the
# live import graph and the checked-in package layout drift.
function Stage-WindowsToolchainSxS([Hashtable] $Platform,
                                   [string]    $ToolchainRoot,
                                   [string]    $RuntimeLocation) {
  # Ordered by package dependency.  `bld` is the common base package for the
  # tool packages, and `dbg` is not useful without the base toolchain.
  $PackageWxiFiles = [ordered] @{
    "bld" = "$SourceCache\swift-installer-scripts\platforms\Windows\bld\bld.wxi"
    "cli" = "$SourceCache\swift-installer-scripts\platforms\Windows\cli\cli.wxi"
    "dbg" = "$SourceCache\swift-installer-scripts\platforms\Windows\dbg\dbg.wxi"
    "ide" = "$SourceCache\swift-installer-scripts\platforms\Windows\ide\ide.wxi"
  }

  # Parse each `*.wxi` once: EXE name -> package, and package -> declared SxS DLLs.
  $EXEToPackage   = @{}
  $PackageToSxS   = @{}
  foreach ($Module in $PackageWxiFiles.Keys) {
    $WxiPath = $PackageWxiFiles[$Module]
    if (-not (Test-Path $WxiPath)) {
      Write-Warning "Stage-WindowsToolchainSxS: '$WxiPath' not found; package '$Module' will be omitted from cross-reference"
      continue
    }
    $WxiText = Get-Content -Raw -LiteralPath $WxiPath
    # Match `$(ToolchainRoot)\usr\bin\<basename>.exe` references (any
    # quoting style, forward or back slashes).
    $EXEMatches = [regex]::Matches(
      $WxiText,
      '\$\(ToolchainRoot\)[\\/]+usr[\\/]+bin[\\/]+([A-Za-z0-9_+\-\.]+)\.exe'
    )
    foreach ($M in $EXEMatches) {
      $EXEName = $M.Groups[1].Value + ".exe"
      if (-not $EXEToPackage.ContainsKey($EXEName)) {
        $EXEToPackage[$EXEName] = $Module
      }
    }
    # Match the per-DLL SxS layout: `usr\bin\<basename>\<basename>.dll`.
    $SxSMatches = [regex]::Matches(
      $WxiText,
      '\$\(ToolchainRoot\)[\\/]+usr[\\/]+bin[\\/]+([A-Za-z0-9_+\-\.]+)[\\/]+\1\.dll'
    )
    $Names = New-Object System.Collections.Generic.HashSet[string]
    foreach ($M in $SxSMatches) {
      [void]$Names.Add($M.Groups[1].Value)
    }
    $PackageToSxS[$Module] = @($Names | Sort-Object)
  }

  if (-not (Test-Path $RuntimeLocation)) {
    throw "Stage-WindowsToolchainSxS: RuntimeLocation '$RuntimeLocation' not found"
  }

  if (-not (Test-Path $ToolchainRoot)) {
    throw "Stage-WindowsToolchainSxS: ToolchainRoot '$ToolchainRoot' not found"
  }

  $RuntimeDLLs = @(Get-WindowsSxSRuntimeDLLs $RuntimeLocation)
  if (-not $RuntimeDLLs) {
    throw "Stage-WindowsToolchainSxS: no *.dll found under '$RuntimeLocation'"
  }

  $BinDir = [IO.Path]::Combine($ToolchainRoot, "usr", "bin")
  if (-not (Test-Path $BinDir)) {
    throw "Stage-WindowsToolchainSxS: BinDir '$BinDir' not found"
  }

  Write-Host "Stage-WindowsToolchainSxS: toolchain root     = '$ToolchainRoot'"
  Write-Host "Stage-WindowsToolchainSxS: runtime source     = '$RuntimeLocation'"

  # Build basename -> direct Swift runtime imports.  Keep only edges within
  # the runtime DLL set; system and CRT DLLs are not part of the SxS graph.
  $RuntimeBaseNames = @(
    $RuntimeDLLs |
      ForEach-Object { [IO.Path]::GetFileNameWithoutExtension($_.Name) }
  )
  $RuntimeSet = New-Object System.Collections.Generic.HashSet[string]
  foreach ($D in $RuntimeBaseNames) { [void]$RuntimeSet.Add($D) }

  $RuntimeDependencies = @{}
  foreach ($DLL in $RuntimeBaseNames) {
    $DLLPath = Join-Path $RuntimeLocation "$DLL.dll"
    $RuntimeDependencies[$DLL] = @(Get-DirectRuntimeImports -Path $DLLPath -RuntimeSet $RuntimeSet)
  }
  Write-Host "Stage-WindowsToolchainSxS: built runtime graph with $($RuntimeDependencies.Count) DLL(s)"

  $EXEDependencies = @{}
  $EXEPackageClosures = @{}
  $DLLDependencies = @{}
  $DLLsNeeded = [System.Collections.Generic.HashSet[string]]::new(
    [System.StringComparer]::OrdinalIgnoreCase
  )
  $TotalEXEs = 0

  Get-ChildItem -Path $BinDir -Filter "*.exe" -File | ForEach-Object {
    $TotalEXEs++
    $StaticRuntimeDeps = @(
      Get-StaticRuntimeImports `
        -Path       $_.FullName `
        -BinaryDir  $BinDir `
        -RuntimeSet $RuntimeSet
    )
    $EXEDependencies[$_.FullName] = @(
      Get-RuntimeImportClosure `
        -Roots        $StaticRuntimeDeps `
        -RuntimeGraph $RuntimeDependencies
    )
    $EXEPackageClosures[$_.FullName] = $EXEDependencies[$_.FullName]
    foreach ($D in $EXEDependencies[$_.FullName]) { [void]$DLLsNeeded.Add($D) }
  }

  Get-ChildItem -Path $BinDir -Filter "*.dll" -File -ErrorAction SilentlyContinue | ForEach-Object {
    $ImageName = [IO.Path]::GetFileNameWithoutExtension($_.Name)
    if (-not $RuntimeSet.Contains($ImageName)) {
      $DirectRuntimeDeps = @(Get-DirectRuntimeImports -Path $_.FullName -RuntimeSet $RuntimeSet)
      if ($DirectRuntimeDeps.Count -gt 0) {
        $DLLDependencies[$_.FullName] = $DirectRuntimeDeps
        foreach ($D in $DirectRuntimeDeps) { [void]$DLLsNeeded.Add($D) }
      }
    }
  }

  # Remove flat copies that would shadow the private SxS assemblies.  The
  # excluded flat DLL and all link-time import libraries are left in place.
  $RuntimeBaseNameSet = New-Object System.Collections.Generic.HashSet[string]
  foreach ($D in $RuntimeBaseNames) { [void]$RuntimeBaseNameSet.Add($D) }
  $RemovedFlat = New-Object System.Collections.Generic.List[string]
  Get-ChildItem -Path $BinDir -Filter "*.dll" -File -ErrorAction SilentlyContinue | ForEach-Object {
    $Base = [IO.Path]::GetFileNameWithoutExtension($_.Name)
    if ($RuntimeBaseNameSet.Contains($Base)) {
      Remove-Item -LiteralPath $_.FullName -Force
      [void]$RemovedFlat.Add($_.Name)
    }
  }
  if ($RemovedFlat.Count -gt 0) {
    Write-Host "Stage-WindowsToolchainSxS: removed flat runtime DLL(s) from '$BinDir' to make room for per-assembly SxS layout: $(@($RemovedFlat) -join ', ')"
  }

  $DLLRootImports = @($DLLsNeeded | Sort-Object)
  $DLLsToInject = @(Get-RuntimeImportClosure -Roots $DLLRootImports -RuntimeGraph $RuntimeDependencies)
  $EXEsToBind = ($EXEDependencies.Keys | Where-Object { @($EXEDependencies[$_]).Count -gt 0 } | Measure-Object).Count
  Write-Host "Stage-WindowsToolchainSxS: discovered $TotalEXEs exe(s); $EXEsToBind need EXE binding; $($DLLDependencies.Count) DLL(s) import Swift runtime DLLs; $($DLLsToInject.Count) DLL(s) in bind set"

  # Prefer an MSI that already ships a dependent tool.  If a DLL is needed by
  # a tool in `bld`, keep it in `bld` so the dependent `cli`/`ide` packages
  # do not need to duplicate it.
  $PackageOrder = @("bld", "cli", "dbg", "ide")
  $ExpectedPackage = @{}
  foreach ($DLL in $DLLsToInject) {
    # Avoid `$Home`, which is a read-only PowerShell automatic variable.
    $OwningPackage = $null
    foreach ($Module in $PackageOrder) {
      $PackageEXEs = @($EXEToPackage.GetEnumerator() | Where-Object { $_.Value -eq $Module } | ForEach-Object { $_.Key })
      $Found = $false
      foreach ($EXE in $PackageEXEs) {
        $FullPath = Join-Path $BinDir $EXE
        if ($EXEPackageClosures.ContainsKey($FullPath) -and ($EXEPackageClosures[$FullPath] -contains $DLL)) {
          $Found = $true
          break
        }
      }
      if ($Found) { $OwningPackage = $Module; break }
    }
    if ($OwningPackage) { $ExpectedPackage[$DLL] = $OwningPackage }
    else                { $ExpectedPackage[$DLL] = "(unattributed)" }
  }

  # Warn about WiX drift, but keep the checked-in package layout canonical.
  foreach ($DLL in $DLLsToInject) {
    $Want = $ExpectedPackage[$DLL]
    $WiXPackage = $null
    foreach ($Key in $PackageToSxS.Keys) {
      if ($PackageToSxS[$Key] -contains $DLL) {
        if ($WiXPackage) {
          Write-Host -BackgroundColor DarkRed -ForegroundColor White "Stage-WindowsToolchainSxS: '$DLL' is declared in multiple package .wxi files ($WiXPackage, $Key)"
        } else {
          $WiXPackage = $Key
        }
      }
    }
    if (-not $WiXPackage) {
      Write-Host -BackgroundColor DarkRed -ForegroundColor White "Stage-WindowsToolchainSxS: '$DLL' is needed by staged PE files (expected package: $Want) but not declared in any package .wxi"
    } elseif ($Want -ne "(unattributed)" -and $WiXPackage -ne $Want) {
      Write-Host -BackgroundColor DarkRed -ForegroundColor White "Stage-WindowsToolchainSxS: '$DLL' is declared in $WiXPackage.wxi but expected package is $Want.wxi"
    }
  }
  foreach ($Key in $PackageToSxS.Keys) {
    foreach ($DLL in $PackageToSxS[$Key]) {
      if (-not $ExpectedPackage.ContainsKey($DLL)) {
        Write-Host -BackgroundColor DarkRed -ForegroundColor White "Stage-WindowsToolchainSxS: '$DLL' is declared in $Key.wxi but no toolchain EXE imports it"
      }
    }
  }

  # Nothing to bind if no PE imports the Swift runtime graph.
  if ($DLLsToInject.Count -eq 0) {
    Write-Host "Stage-WindowsToolchainSxS: no PE in '$BinDir' has Swift runtime imports; skipping per-DLL bind"
    return
  }
  Invoke-IsolatingEnvVars {
    Invoke-VsDevShell $BuildConfig $Platform
    Set-WindowsSxSToolchainRuntimePerDLL `
      -BinaryDir              $BinDir `
      -RuntimeSourceDir       $RuntimeLocation `
      -EXEDependencies        $EXEDependencies `
      -DLLsToInject           $DLLsToInject `
      -AssemblyVersion        (ConvertTo-FourPartVersion $ProductVersion) `
      -ProcessorArchitecture  $Platform.Architecture.VSName
  }
}

# Reference: https://github.com/microsoft/mimalloc/tree/dev/bin#minject
function Build-mimalloc() {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [hashtable]$Platform
  )

  $MimallocBinaryCache = "$BinaryCache\$($Platform.Triple)\mimalloc"
  # Match the architecture baselines in mimalloc's Visual Studio projects.
  # MI_OPT_ARCH may select a newer ARM architecture as mimalloc evolves.
  $MimallocArchitectureFlag = switch ($Platform.Architecture.ShortName) {
    "x64" { "/arch:AVX2" }
    "arm64" { "/arch:armv8.2" }
    default { throw "Unsupported mimalloc architecture '$($Platform.Architecture.ShortName)'" }
  }

  $ToolchainRoots = @($Platform.ToolchainInstallRoot)
  if ($IncludeNoAsserts) {
    $ToolchainRoots += $Platform.NoAssertsToolchainInstallRoot
  }

  foreach ($ToolchainRoot in $ToolchainRoots) {
    Invoke-CMakeProject $BuildConfig `
      -Src "$SourceCache\mimalloc" `
      -Bin $MimallocBinaryCache `
      -InstallTo "$ToolchainRoot\usr" `
      -Platform $Platform `
      -CCompiler "MSVC.C" `
      -CXXCompiler "MSVC.CXX" `
      -Defines @{
        CMAKE_CXX_FLAGS = @($MimallocArchitectureFlag);
        MI_BUILD_OBJECT = "NO";
        MI_BUILD_SHARED = "YES";
        MI_BUILD_STATIC = "NO";
        MI_BUILD_TESTS = "NO";
        MI_NO_OPT_ARCH = "YES";
      }
  }
}

function Patch-mimalloc() {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [hashtable]$Platform
  )

  $BuildSuffix = if ($BuildPlatform -eq $KnownPlatforms["WindowsX64"]) { "" } else { "-arm64" }

  $Tools = @(
    "swift.exe",
    "swiftc.exe",
    "swift-api-digester.exe",
    "swift-autolink-extract.exe",
    "swift-driver.exe",
    "swift-frontend.exe",
    "swift-symbolgraph-extract.exe",
    "swift-synthesize-interface.exe",
    "clang.exe",
    "clang++.exe",
    "clang-cache.exe",
    "clang-cl.exe",
    "clang-cpp.exe",
    "lld.exe",
    "lld-link.exe",
    "ld.lld.exe",
    "ld64.lld.exe",
    "wasm-ld.exe"
  )
  $Binaries = $Tools | ForEach-Object {[IO.Path]::Combine($Platform.ToolchainInstallRoot, "usr", "bin", $_)}
  if ($IncludeNoAsserts) {
    $NoAssertBinaries = $Tools | ForEach-Object {[IO.Path]::Combine($Platform.NoAssertsToolchainInstallRoot, "usr", "bin", $_)}
    $Binaries = $Binaries + $NoAssertBinaries
  }

  $minject = "$SourceCache\mimalloc\bin\minject$BuildSuffix"
  # minject creates an intermediate path by extending the input filename.
  # Stage the input under a short name to avoid its pathname-length bug.
  $PatchBinary = [IO.Path]::Combine([IO.Path]::GetDirectoryName($minject), "binary.exe")

  try {
    foreach ($Binary in $Binaries) {
      $Name = [IO.Path]::GetFileName($Binary)
      # This script runs again on the toolchain of an earlier build, which is
      # patched already.
      if (@(Get-DLLImports $Binary) -like "mimalloc*") {
        Write-Host "Patch-mimalloc: '$Binary' already uses mimalloc"
        continue
      }

      Copy-Item -Force -LiteralPath $Binary -Destination $PatchBinary
      Invoke-Program $minject @("-f", "-i", $PatchBinary)
      Copy-Item -Force -LiteralPath $PatchBinary -Destination $Binary

      # Log the import table
      $LogFile = "$BinaryCache\$($Platform.Triple)\mimalloc\minject-log-$Name.txt"
      Invoke-Program $minject @("-l", $Binary) -OutFile $LogFile

      # Verify patching
      $Found = Select-String -Path $LogFile -Pattern "mimalloc"
      if (-not $Found) {
        Get-Content $LogFile | Out-Host
        throw "Failed to patch mimalloc for $Name"
      }
    }
  } finally {
    if (Test-Path -LiteralPath $PatchBinary) {
      Remove-Item -Force -LiteralPath $PatchBinary
    }
  }
}

try {

# TODO: Do this in the CMake builds of the projects instead.
$Variants = @("Asserts") + @(if ($IncludeNoAsserts) { "NoAsserts" })
foreach ($Variant in $Variants) {
  $ToolchainRoot = if ($Variant -eq "NoAsserts") { $HostPlatform.NoAssertsToolchainInstallRoot } else { $HostPlatform.ToolchainInstallRoot }
  Measure-OperationTime $HostPlatform Repair-Toolchain -SummaryVariant $Variant { Repair-Toolchain $ToolchainRoot }
  Measure-OperationTime $HostPlatform Write-ToolchainInfo -SummaryVariant $Variant { Write-ToolchainInfo $HostPlatform -Variant $Variant }
}

if ($HostPlatform.OS -eq [OS]::Windows) {
  $HostSDKRoot = Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS
  $HostRuntimeBin = Get-SDKRuntimeBin $BuildConfig $HostPlatform $HostSDKRoot
  foreach ($Variant in $Variants) {
    $ToolchainRoot = if ($Variant -eq "NoAsserts") { $HostPlatform.NoAssertsToolchainInstallRoot } else { $HostPlatform.ToolchainInstallRoot }
    Measure-OperationTime $HostPlatform Stage-WindowsToolchainSxS -SummaryVariant $Variant {
      Stage-WindowsToolchainSxS $HostPlatform -ToolchainRoot $ToolchainRoot -RuntimeLocation $HostRuntimeBin
    }
  }
}

# Patching rewrites the compilers, so it comes after the last step that writes
# them, and before the installer and the tests use them.
if ($HostPlatform.OS -eq [OS]::Windows) {
  Measure-OperationTime $HostPlatform Build-mimalloc { Build-mimalloc $HostPlatform }
  Measure-OperationTime $HostPlatform Patch-mimalloc { Patch-mimalloc $HostPlatform }
}

} catch {
  Write-BuildError $_
  exit 1
} finally {
  Write-BuildTimings "$BinaryCache\build-timings-FinishToolchain.json"
}
