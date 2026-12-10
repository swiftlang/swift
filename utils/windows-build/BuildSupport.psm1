# The helpers that the scripts building the Windows toolchain share: the
# configuration of the build, the layout of the build tree and of the image, and
# building CMake projects. It knows nothing about the projects that they build.
#
# The scripts import it with `using module`, which also gives them its enums.
# New-BuildConfig returns the configuration, which the other functions take.

using module .\Utils.psm1

Set-StrictMode -Version 3.0
$ErrorActionPreference = "Stop"

## Platforms.

enum OS {
  Windows
  Android
}

$BuildArchName = if ($env:PROCESSOR_ARCHITEW6432) { $env:PROCESSOR_ARCHITEW6432 } else { $env:PROCESSOR_ARCHITECTURE }
# TODO: Support other cross-compilation scenarios.
$BuildOS = [OS]::Windows
$HostOS = [OS]::Windows

## The tools that Get-Dependencies downloaded.

function Get-AndroidNDK([Hashtable] $BuildConfig) {
  $NDK = $BuildConfig.Dependencies.AndroidNDK
  if (-not $NDK) {
    throw "The dependencies have no Android NDK; call Get-Dependencies with -Android."
  }
  return $NDK
}

function Get-PythonPath([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  return $BuildConfig.Dependencies.Python.Roots.($Platform.Architecture.CMakeName)
}

function Get-EmbeddedPythonPath([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  return $BuildConfig.Dependencies.Python.EmbeddedRoots.($Platform.Architecture.CMakeName)
}

function Get-EmbeddedPythonInstallDir([Hashtable] $BuildConfig) {
  return [IO.Path]::Combine("$($BuildConfig.BuildRoot)\", "Program Files", "Swift", "Python-$($BuildConfig.Dependencies.Python.Version)")
}

function Get-PinnedToolchainSDK([Hashtable] $BuildConfig, [OS] $OS = $BuildConfig.BuildPlatform.OS, [string] $Identifier = $OS.ToString()) {
  return [IO.Path]::Combine($BuildConfig.Dependencies.PinnedToolchain.PlatformsDir,
    "$($OS.ToString()).platform", "Developer", "SDKs", "$Identifier.sdk")
}

## The layout of the image and of the build tree.

function Get-InstallDir([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  $BuildRoot = $BuildConfig.BuildRoot
  $KnownPlatforms = $BuildConfig.KnownPlatforms
  if ($Platform -eq $BuildConfig.HostPlatform) {
    return [IO.Path]::Combine("$BuildRoot\", "Program Files", "Swift")
  }
  if ($Platform -eq $KnownPlatforms["WindowsARM64"]) {
    return [IO.Path]::Combine("$BuildRoot\", "Program Files (Arm64)", "Swift")
  }
  if ($Platform -eq $KnownPlatforms["WindowsX64"]) {
    return [IO.Path]::Combine("$BuildRoot\", "Program Files (Amd64)", "Swift")
  }
  if ($Platform -eq $KnownPlatforms["WindowsX86"]) {
    return [IO.Path]::Combine("$BuildRoot\", "Program Files (x86)", "Swift")
  }
  throw "Unknown Platform"
}

function Get-WindowsRuntimeInstallRoot([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  return [IO.Path]::Combine((Get-InstallDir $BuildConfig $Platform), "Runtimes", $BuildConfig.ProductVersion)
}

function Get-WindowsRuntimeBin([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  return [IO.Path]::Combine((Get-WindowsRuntimeInstallRoot $BuildConfig $Platform), "usr", "bin")
}

function Get-WindowsRuntimeLibexec([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  return [IO.Path]::Combine((Get-WindowsRuntimeInstallRoot $BuildConfig $Platform), "usr", "libexec")
}

enum Project {
  BuildTools
  RegsGen2

  EarlySwiftDriver
  EarlySwiftDriverSQLite
  CompilerXML2
  BootstrapRuntime
  BootstrapOverlay
  BootstrapRuntimeModule
  BootstrapStringProcessing
  BootstrapSynchronization
  BootstrapDistributed
  BootstrapObservation
  BootstrapDifferentiation
  BootstrapVolatile
  BootstrapFoundationMacros
  BootstrapTestingMacros
  BootstrapCDispatch
  BootstrapZLib
  BootstrapBrotli
  BootstrapXML2
  BootstrapCURL
  BootstrapDispatch
  BootstrapFoundation
  Stage1Compilers

  CDispatch
  Stage2Compilers
  Stage2CompilersNoAsserts
  Compilers
  FoundationMacros
  TestingMacros
  ToolsSupportCore
  LLBuild
  ArgumentParser
  SQLite
  Driver
  Crypto
  Collections
  ASN1
  Certificates
  System
  Subprocess
  ToolsProtocols
  Build
  PackageManager
  PackageManagerRuntime
  Markdown
  Format
  LMDB
  IndexStoreDB
  SourceKitLSP
  SymbolKit
  DocC
  ZLib
  brotli
  XML2
  CURL
  BoringSSL

  XCTest
  Testing
  ClangBuiltins
  ClangRuntime
  SwiftInspect
  DynamicCDispatch
  DynamicRuntime
  DynamicOverlay
  DynamicRuntimeModule
  DynamicStringProcessing
  DynamicSynchronization
  DynamicDistributed
  DynamicObservation
  DynamicDispatch
  DynamicDifferentiation
  DynamicVolatile
  DynamicFoundation
  StaticCDispatch
  StaticRuntime
  StaticOverlay
  StaticRuntimeModule
  StaticStringProcessing
  StaticSynchronization
  StaticDistributed
  StaticObservation
  StaticDifferentiation
  StaticVolatile
  StaticDispatch
  StaticFoundation
  Backtrace
}
function Get-ProjectBinaryCache([Hashtable] $BuildConfig, [Hashtable] $Platform, [Project] $Project) {
  return "$([IO.Path]::Combine("$($BuildConfig.BinaryCache)\", $Platform.Triple, $Project.ToString()))"
}

function Get-ProjectToolchainRoot([Hashtable] $BuildConfig, [Hashtable] $Platform, [Project] $Project) {
  return [IO.Path]::Combine((Get-ProjectBinaryCache $BuildConfig $Platform $Project), "toolchain")
}

function Get-ProjectToolchainBin([Hashtable] $BuildConfig, [Hashtable] $Platform, [Project] $Project) {
  return [IO.Path]::Combine((Get-ProjectToolchainRoot $BuildConfig $Platform $Project), "usr", "bin")
}

function Get-ProjectCMakeModules {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [Hashtable] $BuildConfig,
    [Parameter(Position = 1, Mandatory = $true)]
    [Hashtable] $Platform,
    [Parameter(Position = 2, Mandatory = $true)]
    [Project] $Project
  )

  return "$([IO.Path]::Combine((Get-ProjectBinaryCache $BuildConfig $Platform $Project), "cmake", "modules"))"
}

function Get-TargetInfo([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  # Cache the result of "swiftc -print-target-info" as $Platform.Cache.TargetInfo
  $CacheKey = "TargetInfo"
  if (-not $Platform.Cache.ContainsKey($CacheKey)) {
    $SwiftCompiler = Join-Path $BuildConfig.Dependencies.PinnedToolchain.ToolsDir "swiftc.exe"
    $TargetInfo = & $SwiftCompiler -target $Platform.Triple -print-target-info
    if ($LastExitCode -ne 0) {
      throw "Unable to print target info for '$($Platform.Triple)'"
    }
    $TargetInfo = $TargetInfo | ConvertFrom-JSON
    $Platform.Cache[$CacheKey] = $TargetInfo.target
  }
  return $Platform.Cache[$CacheKey]
}

function Get-ModuleTriple([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  return (Get-TargetInfo $BuildConfig $Platform).moduleTriple
}

function Get-PlatformRoot([Hashtable] $BuildConfig, [OS] $OS) {
  return ([IO.Path]::Combine((Get-InstallDir $BuildConfig $BuildConfig.HostPlatform), "Platforms", "$($OS.ToString()).platform"))
}

function Get-SwiftSDK([Hashtable] $BuildConfig, [OS] $OS, [string] $Identifier = $OS.ToString()) {
  return ([IO.Path]::Combine((Get-PlatformRoot $BuildConfig $OS), "Developer", "SDKs", "$Identifier.sdk"))
}

function Get-SDKRuntimeBin([Hashtable] $BuildConfig, [Hashtable] $Platform, [string] $SDKRoot, [bool] $InstallRuntimeToStage = $true) {
  # The Windows runtime is installed beside the architecture-specific toolchain
  # image for staged SDK builds. Bootstrap and non-Windows SDKs keep their
  # runtime payloads in the SDK root.
  if ($Platform.OS -eq [OS]::Windows -and $InstallRuntimeToStage) {
    return Get-WindowsRuntimeBin $BuildConfig $Platform
  }
  return [IO.Path]::Combine($SDKRoot, "usr", "bin")
}

function Get-SDKLibexecDir([Hashtable] $BuildConfig, [Hashtable] $Platform, [string] $SDKRoot, [bool] $InstallRuntimeToStage = $true) {
  # See Get-SDKRuntimeBin $BuildConfig for the Windows-only install layout split.
  if ($Platform.OS -eq [OS]::Windows -and $InstallRuntimeToStage) {
    return Get-WindowsRuntimeLibexec $BuildConfig $Platform
  }
  return [IO.Path]::Combine($SDKRoot, "usr", "libexec")
}

# TODO(compnerd): replace this with Get-{Build,Host,Target}ProjectBinaryCache
function Get-CMarkBinaryCache([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  return "$($BuildConfig.BinaryCache)\$($Platform.Triple)\cmark-gfm-0.29.0.gfm.13"
}

function Get-LLVMVersion([string] $LLVMBinaryCache) {
  # Read the version from the configured LLVMConfig.cmake. These are the values
  # that name the LLVM DLL, LLVM-<Major><Suffix>.dll.
  $LLVMConfig = "$LLVMBinaryCache\lib\cmake\llvm\LLVMConfig.cmake"
  $Content = Get-Content -Raw $LLVMConfig -ErrorAction Stop
  if (-not ($Content -match '(?m)^set\(LLVM_VERSION_MAJOR (\d+)\)')) {
    throw "LLVM_VERSION_MAJOR not found in '$LLVMConfig'"
  }
  $Major = $Matches.1
  if (-not ($Content -match '(?m)^set\(LLVM_VERSION_SUFFIX ?([^)\s]*)\)')) {
    throw "LLVM_VERSION_SUFFIX not found in '$LLVMConfig'"
  }
  return @{ Major = $Major; Suffix = $Matches.1 }
}

function Get-LLVMVersionMajor([string] $LLVMBinaryCache) {
  return (Get-LLVMVersion $LLVMBinaryCache).Major
}

function Get-LLVMDylibVersion([string] $LLVMBinaryCache) {
  $Version = Get-LLVMVersion $LLVMBinaryCache
  return "$($Version.Major)$($Version.Suffix)"
}

## Running programs.

# Enter-VsDevShell runs VsDevCmd.bat, which starts many processes and takes
# long when the processors are busy, so the changes that it makes to the
# environment are reused for the next calls with the same arguments.
$VsDevShellChanges = @{}

# The scripts that this build starts reuse these changes too, through files in a
# directory that the first script creates for the build.
if (-not $env:SWIFT_BUILD_VSDEVSHELL_CACHE) {
  $env:SWIFT_BUILD_VSDEVSHELL_CACHE = [IO.Path]::Combine([IO.Path]::GetTempPath(), "swift-vsdevshell-$([Guid]::NewGuid())")
}

function Get-EnvironmentVariables {
  $Variables = @{}
  foreach ($Variable in [Environment]::GetEnvironmentVariables().GetEnumerator()) {
    $Variables[$Variable.Key] = $Variable.Value
  }
  return $Variables
}

function Invoke-VsDevShell([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  $BuildPlatform = $BuildConfig.BuildPlatform
  $VSInstallRoot = $BuildConfig.VSInstallRoot
  if (($Platform.OS -ne [OS]::Windows) -or ($BuildPlatform.OS -ne [OS]::Windows)) {
    Write-Warning "Invoke-VsDevShell called on non-Windows platform."
    return
  }

  $WinSDKVersion = $BuildConfig.Dependencies.WinSDK.Version
  $CustomWinSDKRoot = $BuildConfig.Dependencies.WinSDK.Root

  $DevCmdArguments = "-no_logo -host_arch=$($BuildPlatform.Architecture.VSName) -arch=$($Platform.Architecture.VSName)"
  if ($CustomWinSDKRoot) {
    $DevCmdArguments += " -winsdk=none"
  } elseif ($WinSDKVersion) {
    $DevCmdArguments += " -winsdk=$WinSDKVersion"
  }
  if ($BuildConfig.VCToolsVersion) {
    $DevCmdArguments += " -vcvars_ver=$($BuildConfig.VCToolsVersion)"
  }

  $CacheFile = [IO.Path]::Combine($env:SWIFT_BUILD_VSDEVSHELL_CACHE, "$($DevCmdArguments -replace '[^A-Za-z0-9.=]+', '_').json")
  if (-not $script:VsDevShellChanges.Contains($DevCmdArguments) -and (Test-Path $CacheFile)) {
    # Windows PowerShell does not enumerate the array that ConvertFrom-Json returns.
    $Cached = Get-Content -Raw -ErrorAction Stop $CacheFile | ConvertFrom-Json
    $script:VsDevShellChanges[$DevCmdArguments] = @(foreach ($Change in $Cached) {
      @{ Name = $Change.Name; Value = $Change.Value; Prefix = $Change.Prefix; Suffix = $Change.Suffix }
    })
  }

  if ($script:VsDevShellChanges.Contains($DevCmdArguments)) {
    foreach ($Change in $script:VsDevShellChanges[$DevCmdArguments]) {
      $Value = $Change.Value
      if ($null -ne $Change.Prefix) {
        $Value = $Change.Prefix + [Environment]::GetEnvironmentVariable($Change.Name) + $Change.Suffix
      }
      [Environment]::SetEnvironmentVariable($Change.Name, $Value)
    }
  } else {
    $Before = Get-EnvironmentVariables

    # This dll path is valid for VS2019 and VS2022, but it was under a vsdevcmd subfolder in VS2017
    Import-Module "$VSInstallRoot\Common7\Tools\Microsoft.VisualStudio.DevShell.dll"
    Enter-VsDevShell -VsInstallPath $VSInstallRoot -SkipAutomaticLocation -DevCmdArguments $DevCmdArguments

    # VsDevCmd.bat adds entries around the values of lists like PATH.
    $After = Get-EnvironmentVariables
    $Changes = @()
    foreach ($Name in $After.Keys) {
      $Old = $Before[$Name]
      $New = $After[$Name]
      if ($Old -ceq $New) { continue }
      $Index = if ($Old -and $New.Contains(";")) { $New.IndexOf($Old, [StringComparison]::Ordinal) } else { -1 }
      if ($Index -ge 0) {
        $Changes += @{ Name = $Name; Value = $null; Prefix = $New.Substring(0, $Index); Suffix = $New.Substring($Index + $Old.Length) }
      } else {
        $Changes += @{ Name = $Name; Value = $New; Prefix = $null; Suffix = $null }
      }
    }
    foreach ($Name in $Before.Keys) {
      if (-not $After.Contains($Name)) {
        $Changes += @{ Name = $Name; Value = $null; Prefix = $null; Suffix = $null }
      }
    }
    $script:VsDevShellChanges[$DevCmdArguments] = $Changes

    # Written to another file first, as other scripts may read it at any time.
    # The first script to write it wins.
    New-Item -ItemType Directory -Force $env:SWIFT_BUILD_VSDEVSHELL_CACHE | Out-Null
    $TemporaryFile = "$CacheFile.$PID.tmp"
    ConvertTo-Json -InputObject $Changes -Depth 3 | Set-Content -Path $TemporaryFile -Encoding UTF8
    try {
      Move-Item -ErrorAction Stop $TemporaryFile $CacheFile
    } catch {
      Remove-Item -ErrorAction Ignore $TemporaryFile
    }
  }

  if ($CustomWinSDKRoot) {
    # Using a non-installed Windows SDK. Setup environment variables manually.
    $WinSDKVerIncludeRoot = "$CustomWinSDKRoot\include\$WinSDKVersion"
    $WinSDKIncludePath = "$WinSDKVerIncludeRoot\ucrt;$WinSDKVerIncludeRoot\um;$WinSDKVerIncludeRoot\shared;$WinSDKVerIncludeRoot\winrt;$WinSDKVerIncludeRoot\cppwinrt"
    $WinSDKVerLibRoot = "$CustomWinSDKRoot\lib\$WinSDKVersion"

    $env:WindowsLibPath = "$CustomWinSDKRoot\UnionMetadata\$WinSDKVersion;$CustomWinSDKRoot\References\$WinSDKVersion"
    $env:WindowsSdkBinPath = "$CustomWinSDKRoot\bin"
    $env:WindowsSDKLibVersion = "$WinSDKVersion\"
    $env:WindowsSdkVerBinPath = "$CustomWinSDKRoot\bin\$WinSDKVersion"
    $env:WindowsSdkDir = $CustomWinSDKRoot
    $env:WindowsSDKVersion = "$WinSDKVersion\"

    $env:EXTERNAL_INCLUDE += ";$WinSDKIncludePath"
    $env:INCLUDE += ";$WinSDKIncludePath"
    $env:LIB += ";$WinSDKVerLibRoot\ucrt\$($Platform.Architecture.ShortName);$WinSDKVerLibRoot\um\$($Platform.Architecture.ShortName)"
    $env:LIBPATH += ";$env:WindowsLibPath"
    $env:PATH += ";$env:WindowsSdkVerBinPath\$($Platform.Architecture.ShortName);$env:WindowsSdkBinPath\$($Platform.Architecture.ShortName)"
    $env:UCRTVersion = $WinSDKVersion
    $env:UniversalCRTSdkDir = $CustomWinSDKRoot
  }
}

function Write-PList {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [Hashtable] $BuildConfig,
    [Parameter(Mandatory = $true)]
    [PSCustomObject] $Settings,
    [Parameter(Mandatory = $true)]
    [string] $Path
  )

  Invoke-Program $BuildConfig.Dependencies.Python.Executable @("-c", "import plistlib; print(str(plistlib.dumps($(($Settings | ConvertTo-JSON -Compress) -replace '"', "'")), encoding='utf-8'))") `
      -OutFile $Path
}

## Building CMake projects.

function Add-KeyValueIfNew([hashtable]$Hashtable, [string]$Key, [string]$Value) {
  if (-not $Hashtable.Contains($Key)) {
    $Hashtable.Add($Key, $Value)
  }
}

function Add-FlagsDefine([hashtable]$Defines, [string]$Name, [string[]]$Value) {
  $Value = @($Value | Where-Object { $null -ne $_ })
  if ($Value.Count -eq 0) {
    return
  }

  if ($Defines.Contains($Name)) {
    $Defines[$name] = @($Defines[$name] | Where-Object { $null -ne $_ }) + $Value
  } else {
    $Defines.Add($Name, $Value)
  }
}

function ConvertTo-CMakeArgument([string] $Argument) {
  # Backslashes in CMakeCache.txt are escape characters, but the synthetic CAS
  # roots deliberately use a UNC spelling. Preserve the complete synthetic
  # path while normalizing ordinary Windows path separators. A synthetic path
  # may be the complete argument or the value of an option using `=`.
  $SyntheticPath = $Argument.IndexOf('\\swift\')
  if ($SyntheticPath -eq 0 -or
      ($SyntheticPath -gt 0 -and $Argument[$SyntheticPath - 1] -eq '=')) {
    $Prefix = $Argument.Substring(0, $SyntheticPath).Replace("\", "/")
    $Path = $Argument.Substring($SyntheticPath).Replace('$', '$$')
    return $Prefix + $Path
  }

  # Preserve a leading double backslash for ordinary UNC paths, while using
  # forward slashes for the remaining components as before. As above, the UNC
  # path may be the value of an option using `=`.
  $UNCPath = if ($Argument.StartsWith("\\")) {
    0
  } else {
    $OptionValue = $Argument.IndexOf("=\\")
    if ($OptionValue -ge 0) { $OptionValue + 1 } else { -1 }
  }
  if ($UNCPath -lt 0) {
    return $Argument.Replace("\", "/")
  }

  $Prefix = $Argument.Substring(0, $UNCPath).Replace("\", "/")
  $Suffix = $Argument.Substring($UNCPath + 2).Replace("\", "/")
  return "$Prefix\\$Suffix"
}

enum DriverStyle {
  CL
  ClangCL
  GNU
  Swift
}

# The compiler of $BuildConfig that a name like "Stage1.C" designates.
function Get-Compiler([Hashtable] $BuildConfig, [string] $Name) {
  if (-not $Name) {
    return $null
  }
  $Toolchain, $Driver = $Name.Split(".")
  return $BuildConfig.Compilers[$Toolchain][$Driver]
}

# The paths that stand for the source and build trees in what the compilers
# cache with -EnableCaching, so that it does not depend on where they are.
$SyntheticSourceCache = '\\swift\SourceCache$'
$SyntheticBinaryCache = '\\swift\BinaryCache$'

function Get-CASPrefixMappings([Hashtable] $BuildConfig) {
  return [ordered]@{
    [IO.Path]::GetFullPath($BuildConfig.SourceCache) = $SyntheticSourceCache;
    [IO.Path]::GetFullPath($BuildConfig.BinaryCache) = $SyntheticBinaryCache;
  }
}

<#
.SYNOPSIS
Sets the environment to configure and to build a CMake project.

.DESCRIPTION
Sets the environment variables that CMake and the tools that it runs need for
a project of the given platform. The caller isolates them with
Invoke-IsolatingEnvVars.
#>
function Set-CMakeEnvironment([Hashtable] $BuildConfig, [Hashtable] $Platform) {
  if ($Platform.OS -eq [OS]::Windows) {
    Invoke-VsDevShell $BuildConfig $Platform
  }

  $env:CMAKE_ROOT = $BuildConfig.Dependencies.CMake.CMakeRoot

  if ($BuildConfig.EnableCaching) {
    $env:LLVM_CACHE_CAS_PATH = "$($BuildConfig.ObjectStore)"
    $env:LLVM_CACHE_PREFIX_MAPS = ((Get-CASPrefixMappings $BuildConfig).GetEnumerator() | ForEach-Object {
      "$($_.Key)=$($_.Value)"
    }) -join ";"
  }
}

# The file, in a build tree, that records what Invoke-CMakeConfigure configured
# the tree with.
$CMakeConfigureRecordName = "swift-cmake-config"

# Returns what the build tree was configured with: the inputs of the last
# configure, and the inputs of the incremental configure that followed it, if
# any. Both are $null if nothing recorded them.
function Read-CMakeConfigureRecord([string] $Bin) {
  $Record = @{ Configure = $null; Incremental = $null }
  $Path = Join-Path -Path $Bin -ChildPath $CMakeConfigureRecordName
  if (-not (Test-Path $Path)) {
    return $Record
  }

  $Section = $null
  foreach ($Line in [IO.File]::ReadAllLines($Path)) {
    if ($Line -eq "[configure]") {
      $Section = "Configure"
      $Record[$Section] = @()
    } elseif ($Line -eq "[incremental]") {
      $Section = "Incremental"
      $Record[$Section] = @()
    } elseif ($Section) {
      $Record[$Section] += $Line
    }
  }
  return $Record
}

function Write-CMakeConfigureRecord([string] $Bin, [string[]] $Configure, [string[]] $Incremental) {
  $Lines = @("[configure]")
  if ($null -ne $Configure) {
    $Lines += $Configure
  }
  if ($null -ne $Incremental) {
    $Lines += @("[incremental]") + $Incremental
  }
  [IO.File]::WriteAllLines((Join-Path -Path $Bin -ChildPath $CMakeConfigureRecordName), [string[]] $Lines)
}

function Test-SameCMakeConfigureInputs([string[]] $Recorded, [string[]] $Inputs) {
  return ($null -ne $Recorded) -and [Linq.Enumerable]::SequenceEqual($Recorded, $Inputs)
}

<#
.SYNOPSIS
Returns the arguments to configure a CMake project.

.DESCRIPTION
Returns the arguments that Invoke-CMakeConfigure gives CMake to configure a
project with the compilers, the flags and the defines of the given platform.
It changes nothing: it tells what a build tree would be configured with.
#>
function Get-CMakeConfigureArguments {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [Hashtable] $BuildConfig,
    [string] $Src,
    [string] $Bin,
    [string] $InstallTo = "",
    [hashtable] $Platform,
    [string] $CacheScript = "",
    # The compilers and the assembler of $BuildConfig, for example "Stage1.C".
    [ValidateSet("", "MSVC", "Pinned", "Stage1", "Host")]
    [string] $Assembler = "",
    [ValidateSet("", "MSVC.C", "Pinned.C", "Stage1.C", "Stage1.GNUC", "Host.C")]
    [string] $CCompiler = "",
    [ValidateSet("", "MSVC.CXX", "Pinned.CXX", "Stage1.CXX", "Stage1.GNUCXX", "Host.CXX")]
    [string] $CXXCompiler = "",
    [ValidateSet("", "Pinned.Swift", "Stage1.Swift")]
    [string] $SwiftCompiler = "",
    [string] $SwiftSDK = $null,
    [hashtable] $Defines = @{} # Values are either single strings or arrays of flags
  )

  $SourceCache = $BuildConfig.SourceCache
  $ObjectStore = $BuildConfig.ObjectStore
  $BuildPlatform = $BuildConfig.BuildPlatform
  $AndroidAPILevel = $BuildConfig.AndroidAPILevel
  $DebugInfo = $BuildConfig.DebugInfo
  $EnableCaching = $BuildConfig.EnableCaching
  $ModuleCache = $BuildConfig.ModuleCache
  $ASM = if ($Assembler) { $BuildConfig.Assemblers[$Assembler] } else { $null }
  $C = Get-Compiler $BuildConfig $CCompiler
  $CXX = Get-Compiler $BuildConfig $CXXCompiler
  $Swift = Get-Compiler $BuildConfig $SwiftCompiler

  $UseASM = $ASM -ne $null
  $UseC = $C -ne $null
  $UseCXX = $CXX -ne $null
  $UseSwift = $Swift -ne $null
  $PlatformDebugFormat = $Platform.DebugFormat

  function Add-LinkerFlagsDefine([hashtable]$Defines, [string[]]$Value) {
    $Value = $Value | ForEach-Object { "LINKER:$_" }
    Add-FlagsDefine $Defines CMAKE_EXE_LINKER_FLAGS $Value
    Add-FlagsDefine $Defines CMAKE_SHARED_LINKER_FLAGS $Value
  }

  function Add-SharedLinkerFlagsDefine([hashtable]$Defines, [string[]]$Value) {
    $Value = $Value | ForEach-Object { "LINKER:$_" }
    Add-FlagsDefine $Defines CMAKE_SHARED_LINKER_FLAGS $Value
    Add-FlagsDefine $Defines CMAKE_MODULE_LINKER_FLAGS $Value
  }

  # Add additional defines (unless already present)
  $Defines = $Defines.Clone()

  # CMake configuration.
  # Enable CMP0181: Link command-line fragment variables are parsed and re-quoted.
  Add-KeyValueIfNew $Defines CMAKE_POLICY_DEFAULT_CMP0181 NEW
  # Enable CMP0214: Honor CMAKE_EXE_LINKER_FLAGS for Swift executable targets.
  Add-KeyValueIfNew $Defines CMAKE_POLICY_DEFAULT_CMP0214 NEW

  Add-KeyValueIfNew $Defines CMAKE_BUILD_TYPE Release

  # Avoid specifying `CMAKE_SYSTEM_NAME` and `CMAKE_SYSTEM_PROCESSOR` on
  # Windows and in the case that we are not cross-compiling.
  #
  # TODO(etcwilde) consider removing this once we have removed
  # SwiftSupport.cmake across the project.
  if (($Platform.OS -ne [OS]::Windows) -or ($Platform.Architecture.CMakeName -ne $BuildPlatform.Architecture.CMakeName)) {
    Add-KeyValueIfNew $Defines CMAKE_SYSTEM_NAME $Platform.OS.ToString()
    Add-KeyValueIfNew $Defines CMAKE_SYSTEM_PROCESSOR $Platform.Architecture.CMakeName
  }

  # Always prefer the CONFIG format for the packages so that we can build
  # against the build tree.
  Add-KeyValueIfNew $Defines CMAKE_FIND_PACKAGE_PREFER_CONFIG YES

  switch ($Platform.OS) {
    Windows {
      if ($UseASM) {
        $ASMDialect = $ASM.Dialect

        Add-KeyValueIfNew $Defines "CMAKE_${ASMDialect}_COMPILER" (& $ASM.Executable $BuildConfig $Platform)
        Add-KeyValueIfNew $Defines "CMAKE_${ASMDialect}_FLAGS" (& $ASM.Flags $Platform)

        # CMake's assembler detection computes the MSVC-like frontend
        # correctly but does not cache CMAKE_<ASMDialect>_SIMULATE_ID and
        # CMAKE_<ASMDialect>_COMPILER_FRONTEND_VARIANT. On every re-configure,
        # the assembler is reloaded from the saved compiler file with both
        # fields empty, the Ninja generator then misidentifies it as GCC on
        # Windows and rewrites the include path with forward slashes,
        # resulting in a full rebuild.
        Add-KeyValueIfNew $Defines "CMAKE_${ASMDialect}_SIMULATE_ID" MSVC
        Add-KeyValueIfNew $Defines "CMAKE_${ASMDialect}_COMPILER_FRONTEND_VARIANT" MSVC

        if ($ASMDialect -eq "ASM") {
          Add-KeyValueIfNew $Defines CMAKE_ASM_COMPILE_OPTIONS_MSVC_RUNTIME_LIBRARY_MultiThreadedDLL "/MD"

          if ($DebugInfo) {
            # CMake's MSVC_DEBUG_INFORMATION_FORMAT support also applies to ASM
            # targets, but clang-cl-as-ASM does not get a built-in mapping for
            # the Embedded format. Provide the mapping before setting the global
            # CMAKE_MSVC_DEBUG_INFORMATION_FORMAT below. MASM has no equivalent.
            Add-FlagsDefine $Defines CMAKE_ASM_COMPILE_OPTIONS_MSVC_DEBUG_INFORMATION_FORMAT_Embedded `
              $(& $ASM.DebugFlags $PlatformDebugFormat)
          }
        }
      }

      if ($UseC) {
        Add-KeyValueIfNew $Defines CMAKE_C_COMPILER $C.Executable
        Add-KeyValueIfNew $Defines CMAKE_C_COMPILER_TARGET $Platform.Triple
        Add-FlagsDefine $Defines CMAKE_C_FLAGS $C.Flags

        if ($DebugInfo) {
          Add-FlagsDefine $Defines CMAKE_C_FLAGS $(& $C.DebugFlags $PlatformDebugFormat)
        }
      }

      if ($UseCXX) {
        Add-KeyValueIfNew $Defines CMAKE_CXX_COMPILER $CXX.Executable
        Add-KeyValueIfNew $Defines CMAKE_CXX_COMPILER_TARGET $Platform.Triple
        Add-FlagsDefine $Defines CMAKE_CXX_FLAGS $CXX.Flags

        # With clang-cl, CMake generates MSVC-style archive rules (/nologo /out:...).
        # If llvm-lib.exe is not found next to clang-cl.exe, CMake can fall back to
        # whatever 'ar' is on PATH (e.g. the installed toolchain's POSIX ar.exe),
        # causing a flags mismatch.  Explicitly pin CMAKE_AR to llvm-lib.exe from
        # the compiler bin directory so the right tool is always selected.
        if ($CXX.DriverStyle -eq [DriverStyle]::ClangCL) {
          $librarian = [IO.Path]::Combine([IO.Path]::GetDirectoryName($CXX.Executable), "llvm-lib.exe")
          if (Test-Path $librarian) {
            Add-KeyValueIfNew $Defines CMAKE_AR $librarian
          }
        }

        if ($DebugInfo) {
          Add-FlagsDefine $Defines CMAKE_CXX_FLAGS $(& $CXX.DebugFlags $PlatformDebugFormat)
        }
      }

      if ($UseSwift) {
        if ($Swift.AssumeFunctional) {
          Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_WORKS "YES"
        }

        Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER $Swift.Executable
        Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_TARGET $Platform.Triple
        # Skip compiler ID detection: avoids compiling+scanning a multi-MB test binary on every configure.
        Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_ID "Apple"

        Add-FlagsDefine $Defines CMAKE_Swift_FLAGS $Swift.Flags
        if ($SwiftSDK) {
          Add-FlagsDefine $Defines CMAKE_Swift_FLAGS @("-sdk", $SwiftSDK)
        }
        if ($DebugInfo) {
          Add-FlagsDefine $Defines CMAKE_Swift_FLAGS $(& $Swift.DebugFlags $PlatformDebugFormat)
        } else {
          Add-FlagsDefine $Defines CMAKE_Swift_FLAGS @("-gnone")
        }

        # CMake 3.30+ passes all linker flags to Swift as the linker driver,
        # including those from the internal CMake modules files, without
        # a `-Xlinker` prefix. This causes build failures as Swift cannot
        # parse linker flags.
        # Overwrite the release linker flags to be empty to avoid this.
        Add-KeyValueIfNew $Defines CMAKE_EXE_LINKER_FLAGS_RELEASE ""
        Add-KeyValueIfNew $Defines CMAKE_SHARED_LINKER_FLAGS_RELEASE ""
      }

      Add-LinkerFlagsDefine $Defines @("/INCREMENTAL:NO", "/OPT:REF", "/OPT:ICF")
      Add-SharedLinkerFlagsDefine $Defines @("/MANIFEST:NO")
      Add-KeyValueIfNew $Defines CMAKE_USER_MAKE_RULES_OVERRIDE `
        "$SourceCache\swift\utils\windows-build\windows-clang-overrides.cmake"

      if ($DebugInfo) {
        if ($UseASM -or $UseC -or $UseCXX) {
          # Prefer `/Z7` over `/ZI`
          # By setting the debug information format, the appropriate C/C++
          # flags will be set for codeview debug information format so there
          # is no need to set them explicitly above.
          Add-KeyValueIfNew $Defines CMAKE_MSVC_DEBUG_INFORMATION_FORMAT Embedded
          Add-KeyValueIfNew $Defines CMAKE_POLICY_DEFAULT_CMP0141 NEW
          Add-LinkerFlagsDefine $Defines @("/DEBUG")
        }
      }
    }

    Android {
      $AndroidNDKPath = (Get-AndroidNDK $BuildConfig).Path
      $AndroidPrebuiltRoot = "$AndroidNDKPath\toolchains\llvm\prebuilt\$($BuildPlatform.OS.ToString().ToLowerInvariant())-$($BuildPlatform.Architecture.LLVMName)"
      $AndroidSysroot = "$AndroidPrebuiltRoot\sysroot"

      Add-KeyValueIfNew $Defines CMAKE_ANDROID_API "$AndroidAPILevel"
      Add-KeyValueIfNew $Defines CMAKE_ANDROID_ARCH_ABI $Platform.Architecture.ABI
      Add-KeyValueIfNew $Defines CMAKE_ANDROID_NDK "$AndroidNDKPath"
      # Use the shared C++ runtime so that libraries like libswiftCore and
      # _FoundationICU don't carry their own copy.
      Add-KeyValueIfNew $Defines CMAKE_ANDROID_STL_TYPE c++_shared
      Add-KeyValueIfNew $Defines CMAKE_SYSROOT "$AndroidSysroot"

      if ($UseASM) {
      }

      if ($UseC) {
        Add-KeyValueIfNew $Defines CMAKE_C_COMPILER_TARGET $Platform.Triple
        Add-FlagsDefine $Defines CMAKE_C_FLAGS $C.Flags
        if ($DebugInfo) {
          Add-FlagsDefine $Defines CMAKE_C_FLAGS $(& $C.DebugFlags $PlatformDebugFormat)
        }
      }

      if ($UseCXX) {
        Add-KeyValueIfNew $Defines CMAKE_CXX_COMPILER_TARGET $Platform.Triple
        Add-FlagsDefine $Defines CMAKE_CXX_FLAGS $CXX.Flags
        if ($DebugInfo) {
          Add-FlagsDefine $Defines CMAKE_CXX_FLAGS $(& $CXX.DebugFlags $PlatformDebugFormat)
        }
      }

      if ($UseSwift) {
        if ($Swift.AssumeFunctional) {
          Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_WORKS "YES"
        }

        # FIXME(compnerd) remove this once the old runtimes build path is removed.
        Add-KeyValueIfNew $Defines SWIFT_ANDROID_NDK_PATH "$AndroidNDKPath"

        Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER $Swift.Executable
        Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_TARGET $Platform.Triple
        # Skip compiler ID detection: avoids compiling+scanning a multi-MB test binary on every configure.
        Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_ID "Apple"

        Add-FlagsDefine $Defines CMAKE_Swift_FLAGS $Swift.Flags
        if ($SwiftSDK) {
          # TODO: CMake does not yet have support for passing `CMAKE_SYSROOT`
          # to the Swift compiler yet.  Once we have that, we can drop
          # `-sysroot $AndroidSysroot` here.
          Add-FlagsDefine $Defines CMAKE_Swift_FLAGS @("-sdk", $SwiftSDK, "-sysroot", $AndroidSysroot)
        }
        if ($DebugInfo) {
          Add-FlagsDefine $Defines CMAKE_Swift_FLAGS $(& $Swift.DebugFlags $PlatformDebugFormat)
        } else {
          Add-FlagsDefine $Defines CMAKE_Swift_FLAGS @("-gnone")
        }

        Add-FlagsDefine $Defines CMAKE_Swift_FLAGS @(
          "-Xclang-linker", "-target", "-Xclang-linker", $Platform.Triple,
          "-Xclang-linker", "--sysroot", "-Xclang-linker", $AndroidSysroot,
          "-Xclang-linker", "-resource-dir", "-Xclang-linker", "${AndroidPrebuiltRoot}\lib\clang\$((Get-AndroidNDK $BuildConfig).ClangVersion)"
        )
      }

      if (($UseASM -and $ASM.AssumeFunctional) -or ($UseC -and $C.AssumeFunctional) -or ($UseCXX -and $CXX.AssumeFunctional)) {
        # Use a built lld linker as the Android's NDK linker might be too old
        # and not support all required relocations needed by the Swift
        # runtime.
        $Executable = if ($UseC) {
          $C.Executable
        } elseif ($UseCXX) {
          $CXX.Executable
        } elseif ($UseASM) {
          (& $ASM.Executable $BuildConfig $Platform)
        }
        $ld = Join-Path -Path (Split-Path $Executable) -ChildPath "ld.lld"
        if ($UseSwift) {
          # The Android NDK injects `-Wl,<arg>` flags into
          # `CMAKE_*_LINKER_FLAGS` via `CMAKE_*_LINKER_FLAGS_INIT` variables.
          # CMake 3.30+ passes these to the Swift driver, which doesn't
          # understand the `-Wl,` syntax. Pre-set the flags in a portable form
          # (`-Xlinker <arg>`) from the command line as this takes precedence
          # over the NDK's `*_INIT` mechanism.
          #
          # `--ld-path` and `-Qunused-arguments` are Clang driver flags,
          # handled via `CMAKE_PROJECT_INCLUDE` with a `LINK_LANGUAGE` guard,
          # so they do not affect Swift linking.
          $AndroidLinkerFlags = @(
            "-Xlinker", "--build-id=sha1",
            "-Xlinker", "--no-rosegment",
            "-Xlinker", "--no-undefined-version",
            "-Xlinker", "--fatal-warnings",
            "-Xlinker", "--gc-sections",
            "-Xlinker", "--no-undefined"
          )
          Add-FlagsDefine $Defines CMAKE_SHARED_LINKER_FLAGS $AndroidLinkerFlags
          Add-FlagsDefine $Defines CMAKE_EXE_LINKER_FLAGS ($AndroidLinkerFlags + @("-Xlinker", "--gc-sections"))
          Add-FlagsDefine $Defines CMAKE_MODULE_LINKER_FLAGS $AndroidLinkerFlags
          Add-KeyValueIfNew $Defines SWIFT_ANDROID_LD_PATH $ld
          Add-KeyValueIfNew $Defines CMAKE_PROJECT_INCLUDE "$SourceCache\swift\utils\windows-build\android-overrides.cmake"
        } else {
          # Clang Runtime explicitly sets linker flags for every target,
          # making the `add_link_options()` approach via
          # `CMAKE_PROJECT_INCLUDE` not viable. Since the problem that the
          # above block aims to solve only concerns projects that use Swift,
          # we can get away with just overriding `CMAKE_*_LINKER_FLAGS` for
          # non-Swift projects.
          Add-FlagsDefine $Defines CMAKE_SHARED_LINKER_FLAGS "--ld-path=$ld"
          Add-FlagsDefine $Defines CMAKE_EXE_LINKER_FLAGS "--ld-path=$ld"
        }
      }

      # TODO(compnerd) we should understand why CMake does not understand
      # that the object file format is ELF when targeting Android on Windows.
      # This indication allows it to understand that it can use `chrpath` to
      # change the RPATH on the dynamic libraries.
      Add-FlagsDefine $Defines CMAKE_EXECUTABLE_FORMAT "ELF"
    }
  }

  if ($UseSwift) {
    Add-FlagsDefine $Defines CMAKE_Swift_FLAGS @(
      "-module-cache-path", $ModuleCache
    )
  }

  if ($EnableCaching) {
    $CASPrefixMappings = Get-CASPrefixMappings $BuildConfig

    # Skip the clang-cache launcher when targeting Android: cmake auto-detects
    # the NDK's clang (e.g. 19.x) as the actual compiler, but the launcher
    # we'd point at lives under Stage1Compilers (a newer LLVM, e.g. 21.x).
    # The version skew makes the in-process dep scanner look for builtin
    # headers (`stddef.h`, `float.h`, ...) under the wrong resource-dir
    # layout and fail with "CAS-based dependency scan failed: failed to get
    # include-tree".  Compiler-rt builds for Android are fast enough without
    # the launcher.
    $LauncherSafe = ($Platform.OS -ne [OS]::Android)

    # The dependency scanner presents source inputs to Clang using the
    # synthetic paths from LLVM_CACHE_PREFIX_MAPS. This covers source paths
    # in debug info, coverage, and macros without putting a host-specific
    # `-ffile-prefix-map=<physical>=<synthetic>` in the cached command. Set
    # the remaining compilation directory explicitly, and omit the CodeView
    # command line because it contains the physical scanner replay mappings.
    $ClangCachingFlags = @("-ffile-compilation-dir=$SyntheticBinaryCache")
    if ($DebugInfo) {
      $ClangCachingFlags += "-gno-codeview-command-line"
    }

    if ($LauncherSafe -and $UseC -and $C.DriverStyle -ne [DriverStyle]::CL) {
      Add-FlagsDefine $Defines CMAKE_C_FLAGS $ClangCachingFlags
      Add-KeyValueIfNew $Defines CMAKE_C_COMPILER_LAUNCHER `
          (Join-Path -Path (Split-Path $C.Executable) -ChildPath "clang-cache.exe")
    }

    if ($LauncherSafe -and $UseCXX -and $CXX.DriverStyle -ne [DriverStyle]::CL) {
      Add-FlagsDefine $Defines CMAKE_CXX_FLAGS $ClangCachingFlags
      Add-KeyValueIfNew $Defines CMAKE_CXX_COMPILER_LAUNCHER `
          (Join-Path -Path (Split-Path $CXX.Executable) -ChildPath "clang-cache.exe")
    }

    if ($UseSwift) {
      $SwiftCachingFlags = @(
        "-explicit-module-build",
        "-cache-compile-job",
        "-cas-path", $ObjectStore,
        "-incremental-dependency-scan",
        "-file-compilation-dir", $SyntheticBinaryCache
      )

      if ($Swift.SourceInfoMapping) {
        $SwiftCachingFlags += @("-Xfrontend", "-prefix-map-sourceinfo")
      }

      foreach ($Mapping in $CASPrefixMappings.GetEnumerator()) {
        $SwiftCachingFlags += @(
          "-scanner-prefix-map-paths", $Mapping.Key, $Mapping.Value
        )
      }

      Add-FlagsDefine $Defines CMAKE_Swift_FLAGS $SwiftCachingFlags
    }
  }

  if ($InstallTo) {
    Add-KeyValueIfNew $Defines CMAKE_INSTALL_PREFIX $InstallTo
  }

  Add-KeyValueIfNew $Defines CMAKE_MAKE_PROGRAM "$($BuildConfig.Dependencies.Ninja.Path)"

  # Generate the project
  $cmakeGenerateArgs = @("-B", $Bin, "-S", $Src, "-G", "Ninja")
  if ($CacheScript) {
    $cmakeGenerateArgs += @("-C", $CacheScript)
  }
  foreach ($Define in ($Defines.GetEnumerator() | Sort-Object Name)) {
    # The quoting gets tricky to support defines containing compiler flags args,
    # some of which can contain spaces, for example `-D` `Flags=-flag "C:/Program Files"`
    # Avoid backslashes since they are going into CMakeCache.txt,
    # where they are interpreted as escapes.
    if ($Define.Value -is [string]) {
      # Single token value, no need to quote spaces, the splat operator does the right thing.
      $Value = ConvertTo-CMakeArgument $Define.Value
    } else {
      # Flags array, multiple tokens, quoting needed for tokens containing spaces
      $Value = ""
      foreach ($Arg in $Define.Value) {
        if ($Value.Length -gt 0) {
          $Value += " "
        }

        $ArgWithForwardSlashes = ConvertTo-CMakeArgument $Arg
        if ($ArgWithForwardSlashes.Contains(" ")) {
          # Escape the quote so it makes it through. PowerShell 5 and Core
          # handle quotes differently, so we need to check the version.
          $quote = if ($PSEdition  -eq "Core") { '"' } else { '\"' }
          $Value += "$quote$ArgWithForwardSlashes$quote"
        } else {
          $Value += $ArgWithForwardSlashes
        }
      }
    }

    $cmakeGenerateArgs += @("-D", "$($Define.Key)=$Value")
  }

  return $cmakeGenerateArgs
}

<#
.SYNOPSIS
Configures a CMake project, unless it is configured with the same arguments.

.DESCRIPTION
Runs the CMake configure step of a project with the compilers, the flags and
the defines of the given platform, and records the arguments in the build
tree. If the tree is configured and the arguments did not change since, CMake
does not run: building the project configures it again if a file that CMake
read changed. Otherwise, the tree is configured from scratch (`cmake --fresh`),
so that nothing remains of the previous arguments.

.PARAMETER Incremental
Configure a tree that is already configured without starting from scratch: the
given defines are set over what the tree was configured with. The next
configure without -Incremental starts from scratch.
#>
function Invoke-CMakeConfigure {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [Hashtable] $BuildConfig,
    [string] $Src,
    [string] $Bin,
    [string] $InstallTo = "",
    [hashtable] $Platform,
    [string] $CacheScript = "",
    # The compilers and the assembler of $BuildConfig, for example "Stage1.C".
    [ValidateSet("", "MSVC", "Pinned", "Stage1", "Host")]
    [string] $Assembler = "",
    [ValidateSet("", "MSVC.C", "Pinned.C", "Stage1.C", "Stage1.GNUC", "Host.C")]
    [string] $CCompiler = "",
    [ValidateSet("", "MSVC.CXX", "Pinned.CXX", "Stage1.CXX", "Stage1.GNUCXX", "Host.CXX")]
    [string] $CXXCompiler = "",
    [ValidateSet("", "Pinned.Swift", "Stage1.Swift")]
    [string] $SwiftCompiler = "",
    [string] $SwiftSDK = $null,
    [hashtable] $Defines = @{}, # Values are either single strings or arrays of flags
    [switch] $Incremental
  )

  $ArgumentParameters = @{}
  foreach ($Parameter in $PSBoundParameters.GetEnumerator()) {
    if ($Parameter.Key -ne "Incremental") {
      $ArgumentParameters[$Parameter.Key] = $Parameter.Value
    }
  }
  $ConfigureArguments = @(Get-CMakeConfigureArguments @ArgumentParameters)
  $CMakeBin = $BuildConfig.Dependencies.CMake.Path

  # What the configuration depends on, other than the files that CMake reads,
  # which the build system tracks: CMake itself, the Visual Studio environment,
  # the sources, the cache script, which CMake only reads when it is given,
  # and the defines.
  $ConfigureInputs = @("cmake=$CMakeBin")
  if ($Platform.OS -eq [OS]::Windows) {
    $ConfigureInputs += @(
      "vs=$($BuildConfig.VSInstallRoot)",
      "toolset=$($BuildConfig.VCToolsVersion)",
      "winsdk=$($BuildConfig.Dependencies.WinSDK.Version)",
      "winsdk-root=$($BuildConfig.Dependencies.WinSDK.Root)"
    )
  }
  $ConfigureInputs += "source=$Src"
  if ($CacheScript) {
    $ConfigureInputs += @(
      "cache-script=$CacheScript",
      "cache-script-sha256=$((Get-FileHash -Algorithm SHA256 -Path $CacheScript).Hash)"
    )
  }
  # Then the defines, each of which follows -D in the arguments.
  $ConfigureInputs += ""
  for ($Index = 0; $Index -lt $ConfigureArguments.Length - 1; $Index++) {
    if ($ConfigureArguments[$Index] -eq "-D") {
      $Index++
      $ConfigureInputs += $ConfigureArguments[$Index]
    }
  }

  $IsConfigured = (Test-Path "$Bin\CMakeCache.txt") -and (Test-Path "$Bin\build.ninja")
  $Record = Read-CMakeConfigureRecord $Bin
  if ($Incremental) {
    if (-not $IsConfigured) {
      throw "Cannot configure '$Bin' incrementally: it is not configured."
    }
    $UpToDate = Test-SameCMakeConfigureInputs $Record.Incremental $ConfigureInputs
    $Fresh = @()
  } else {
    $UpToDate = $IsConfigured -and ($null -eq $Record.Incremental) -and
        (Test-SameCMakeConfigureInputs $Record.Configure $ConfigureInputs)
    $Fresh = @("--fresh")
  }

  if ($UpToDate) {
    Write-Host -ForegroundColor Cyan "Configuration skipped for '$Bin'."
    return
  }

  # The record only describes the tree once CMake succeeded.
  if ($Incremental) {
    Write-CMakeConfigureRecord $Bin $Record.Configure $null
  } else {
    Remove-Item -Force -ErrorAction Ignore (Join-Path -Path $Bin -ChildPath $CMakeConfigureRecordName)
  }

  Write-Host -ForegroundColor Cyan "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] Configuring '$Src' to '$Bin' ..."
  $Stopwatch = [Diagnostics.Stopwatch]::StartNew()

  Invoke-IsolatingEnvVars {
    Set-CMakeEnvironment $BuildConfig $Platform

    Write-Host "$CMakeBin $Fresh $ConfigureArguments"
    Invoke-Program $CMakeBin ($Fresh + $ConfigureArguments)
  }

  if ($Incremental) {
    Write-CMakeConfigureRecord $Bin $Record.Configure $ConfigureInputs
  } else {
    Write-CMakeConfigureRecord $Bin $ConfigureInputs $null
  }

  Write-Host -ForegroundColor Cyan "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] Finished configuring '$Src' to '$Bin' in $($Stopwatch.Elapsed)"
  Write-Host ""
}

<#
.SYNOPSIS
Builds targets of a CMake project that Invoke-CMakeConfigure configured.

.PARAMETER BuildTargets
The targets to build. "default" is the default target of the project.
#>
function Invoke-CMakeBuild {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [Hashtable] $BuildConfig,
    [string] $Bin,
    [hashtable] $Platform,
    [string[]] $BuildTargets = @("default")
  )

  Write-Host -ForegroundColor Cyan "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] Building '$Bin' ..."
  $Stopwatch = [Diagnostics.Stopwatch]::StartNew()

  Invoke-IsolatingEnvVars {
    Set-CMakeEnvironment $BuildConfig $Platform
    $CMakeBin = $BuildConfig.Dependencies.CMake.Path

    # Build all requested targets in one invocation. Test targets such as
    # ExperimentalTest do not depend on the default target, so build it first.
    if ($BuildTargets -contains "default") {
      Invoke-Program $CMakeBin @("--build", $Bin)
    }
    $Targets = @($BuildTargets | Where-Object { $_ -ne "default" })
    if ($Targets.Length -gt 0) {
      Invoke-Program $CMakeBin (@("--build", $Bin, "--target") + $Targets)
    }
  }

  Write-Host -ForegroundColor Cyan "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] Finished building '$Bin' in $($Stopwatch.Elapsed)"
  Write-Host ""
}

# Records the time of a part of Invoke-CMakeProject as a step of the build, with
# the Timing module that the script imported, if any.
function Measure-CMakeOperationTime([Hashtable] $Platform, [string] $BuildStep, [string] $Project, [ScriptBlock] $ScriptBlock) {
  $Timing = Get-Module Timing
  if (-not $Timing) {
    & $ScriptBlock
    return
  }
  & $Timing {
    param($Platform, $BuildStep, $Project, $ScriptBlock)
    Measure-OperationTime $Platform $BuildStep -SummaryVariant $Project $ScriptBlock
  } $Platform $BuildStep $Project $ScriptBlock
}

<#
.SYNOPSIS
Configures a CMake project with Invoke-CMakeConfigure, then builds it with
Invoke-CMakeBuild.

.PARAMETER BuildTargets
The targets to build. Without targets, the project is installed if -InstallTo
is given, and only configured otherwise.

.PARAMETER IncrementalConfigure
Configure a tree that another call configured, over its configuration. See
-Incremental of Invoke-CMakeConfigure.
#>
function Invoke-CMakeProject {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [Hashtable] $BuildConfig,
    [string] $Src,
    [string] $Bin,
    [string] $InstallTo = "",
    [hashtable] $Platform,
    [string] $CacheScript = "",
    # The compilers and the assembler of $BuildConfig, for example "Stage1.C".
    [ValidateSet("", "MSVC", "Pinned", "Stage1", "Host")]
    [string] $Assembler = "",
    [ValidateSet("", "MSVC.C", "Pinned.C", "Stage1.C", "Stage1.GNUC", "Host.C")]
    [string] $CCompiler = "",
    [ValidateSet("", "MSVC.CXX", "Pinned.CXX", "Stage1.CXX", "Stage1.GNUCXX", "Host.CXX")]
    [string] $CXXCompiler = "",
    [ValidateSet("", "Pinned.Swift", "Stage1.Swift")]
    [string] $SwiftCompiler = "",
    [string] $SwiftSDK = $null,
    [hashtable] $Defines = @{}, # Values are either single strings or arrays of flags
    [string[]] $BuildTargets = @(),
    [switch] $IncrementalConfigure
  )

  $ConfigureParameters = @{}
  foreach ($Parameter in $PSBoundParameters.GetEnumerator()) {
    if ($Parameter.Key -notin @("BuildTargets", "IncrementalConfigure")) {
      $ConfigureParameters[$Parameter.Key] = $Parameter.Value
    }
  }

  # A tree that was configured ahead is not configured again: ninja
  # configures it again if a file that CMake read changed.
  $CMakeMode = $BuildConfig.CMakeMode
  $Project = Split-Path -Leaf $Bin
  if ($CMakeMode -ne "Build" -or -not (Test-Path "$Bin\CMakeCache.txt")) {
    Measure-CMakeOperationTime $Platform "Configure" $Project {
      Invoke-CMakeConfigure @ConfigureParameters -Incremental:$IncrementalConfigure
    }
  } else {
    Write-Host "Using the configuration of '$Bin'"
  }

  if ($CMakeMode -eq "Configure") {
    return
  }

  $Targets = $BuildTargets
  if ($Targets.Length -eq 0 -and $InstallTo) {
    $Targets = @("install")
  }
  if ($Targets.Length -gt 0) {
    Measure-CMakeOperationTime $Platform "Build" $Project {
      Invoke-CMakeBuild $BuildConfig -Bin $Bin -Platform $Platform -BuildTargets $Targets
    }
  }
}

<#
.SYNOPSIS
Returns the configuration of the build, which the other functions take.

.DESCRIPTION
Returns a dictionary with the paths and options of the build, the platforms,
the compilers and the assemblers, and the dependencies that Get-Dependencies
returned. It also sets CLANG_MODULE_CACHE_PATH and clears SDKROOT for the
process, and fails in a Visual Studio developer shell, whose variables would
confuse the shells that the build starts.

.PARAMETER Dependencies
What Get-Dependencies returned.

.PARAMETER SourceCache
The path to the sources of the projects.

.PARAMETER BinaryCache
The path to the build trees.

.PARAMETER BuildRoot
The path to the image of the toolchain and the SDKs.

.PARAMETER ObjectStore
The path to the compiler cache, with -EnableCaching.

.PARAMETER ProductVersion
The version of the toolchain, which names its directories in the image.

.PARAMETER HostArchName
The architecture where the toolchain will run. Valid values: AMD64, ARM64

.PARAMETER AndroidAPILevel
The API level of the Android SDKs.

.PARAMETER UseHostToolchain
Build the C, C++ and assembly code of the host with MSVC rather than with the
pinned toolchain, except with -EnableCaching.

.PARAMETER WindowsSDKLinkModes
How to link the libraries of the Windows SDKs: dynamic, static, or both.

.PARAMETER AndroidSDKLinkModes
How to link the libraries of the Android SDKs: dynamic, static, or both.

.PARAMETER DebugInfo
Build with debug information.

.PARAMETER EnableCaching
Cache the compilations in -ObjectStore.

.EXAMPLE
PS> $Dependencies = Get-Dependencies -ArtifactCache S:\ArtifactCache
PS> $BuildConfig = New-BuildConfig -Dependencies $Dependencies -SourceCache S:\SourceCache -BinaryCache S:\b -BuildRoot S:\
PS> Get-ProjectBinaryCache $BuildConfig $BuildConfig.HostPlatform Stage2Compilers
#>
function New-BuildConfig {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Mandatory = $true)]
    [System.Collections.IDictionary] $Dependencies,
    [Parameter(Mandatory = $true)]
    [string] $SourceCache,
    [Parameter(Mandatory = $true)]
    [string] $BinaryCache,
    [Parameter(Mandatory = $true)]
    [string] $BuildRoot,
    [string] $ObjectStore = "",
    [string] $ProductVersion = "0.0.0",
    [ValidateSet("AMD64", "ARM64")]
    [string] $HostArchName = $BuildArchName,
    [ValidateRange(21, 36)]
    [int] $AndroidAPILevel = 23,
    [bool] $UseHostToolchain = $true,
    [ValidateSet("dynamic", "static")]
    [string[]] $WindowsSDKLinkModes = @("dynamic", "static"),
    [ValidateSet("dynamic", "static")]
    [string[]] $AndroidSDKLinkModes = @("dynamic", "static"),
    [switch] $DebugInfo,
    [switch] $EnableCaching
  )

  if ($EnableCaching) {
    $UseHostToolchain = $false
  }

  $BuildConfig = @{
    Dependencies = $Dependencies
    SourceCache = $SourceCache
    BinaryCache = $BinaryCache
    BuildRoot = $BuildRoot
    ObjectStore = $ObjectStore
    ProductVersion = $ProductVersion
    BuildArchName = $BuildArchName
    HostArchName = $HostArchName
    AndroidAPILevel = $AndroidAPILevel
    DebugInfo = [bool] $DebugInfo
    EnableCaching = [bool] $EnableCaching
    # What Invoke-CMakeProject does: "All" configures and builds the project,
    # "Configure" only configures it, and "Build" builds it without configuring
    # it again if it is configured, after a run with "Configure".
    CMakeMode = "All"
    # Share Clang modules across build phases without using the per-user cache.
    ModuleCache = "$BinaryCache\ModuleCache"
  }

  $env:CLANG_MODULE_CACHE_PATH = $BuildConfig.ModuleCache

  # Avoid being run in a "Developer" shell since this script launches its own sub-shells targeting
  # different architectures, and these variables cause confusion.
  if ($env:VSCMD_ARG_HOST_ARCH -or $env:VSCMD_ARG_TGT_ARCH) {
    throw "At least one of VSCMD_ARG_HOST_ARCH and VSCMD_ARG_TGT_ARCH is set, which is incompatible with this script. Likely need to run outside of a Developer shell."
  }

  # Prevent elsewhere-installed swift modules from confusing our builds.
  $env:SDKROOT = ""

  $KnownPlatforms = @{
    WindowsARM64 = @{
      OS = [OS]::Windows;
      Triple = "aarch64-unknown-windows-msvc";
      Architecture = @{
        VSName = "arm64";
        CMakeName = "ARM64";
        LLVMName = "aarch64";
        ShortName = "arm64";
      };
      BinaryDir = "bin64a";
      Cache = @{};
      LinkModes = $WindowsSDKLinkModes;
      DebugFormat = "codeview";
    };

    WindowsX64 = @{
      OS = [OS]::Windows;
      Triple = "x86_64-unknown-windows-msvc";
      Architecture = @{
        VSName = "amd64";
        CMakeName = "AMD64";
        LLVMName = "x86_64";
        ShortName = "x64";
      };
      BinaryDir = "bin64";
      Cache = @{};
      LinkModes = $WindowsSDKLinkModes;
      DebugFormat = "codeview";
    };

    WindowsX86  = @{
      OS = [OS]::Windows;
      Triple = "i686-unknown-windows-msvc";
      Architecture = @{
        VSName = "x86";
        CMakeName = "i686";
        LLVMName = "i686";
        ShortName = "x86";
      };
      BinaryDir = "bin32";
      Cache = @{};
      LinkModes = $WindowsSDKLinkModes;
      DebugFormat = "codeview";
    };

    AndroidARMv7 = @{
      OS = [OS]::Android;
      Triple = "armv7-unknown-linux-androideabi$AndroidAPILevel";
      Architecture = @{
        ABI = "armeabi-v7a";
        CMakeName = "armv7-a";
        LLVMName = "armv7";
        ShortName = "armv7";
      };
      BinaryDir = "bin32a";
      Cache = @{};
      LinkModes = $AndroidSDKLinkModes;
      DebugFormat = "dwarf";
    };

    AndroidARM64 = @{
      OS = [OS]::Android;
      Triple = "aarch64-unknown-linux-android$AndroidAPILevel";
      Architecture = @{
        ABI = "arm64-v8a";
        CMakeName = "aarch64";
        LLVMName = "aarch64";
        ShortName = "arm64";
      };
      BinaryDir = "bin64a";
      Cache = @{};
      LinkModes = $AndroidSDKLinkModes;
      DebugFormat = "dwarf";
    };

    AndroidX86 = @{
      OS = [OS]::Android;
      Triple = "i686-unknown-linux-android$AndroidAPILevel";
      Architecture = @{
        ABI = "x86";
        CMakeName = "i686";
        LLVMName = "i686";
        ShortName = "x86";
      };
      BinaryDir = "bin32";
      Cache = @{};
      LinkModes = $AndroidSDKLinkModes;
      DebugFormat = "dwarf";
    };

    AndroidX64 = @{
      OS = [OS]::Android;
      Triple = "x86_64-unknown-linux-android$AndroidAPILevel";
      Architecture = @{
        ABI = "x86_64";
        CMakeName = "x86_64";
        LLVMName = "x86_64";
        ShortName = "x64";
      };
      BinaryDir = "bin64";
      Cache = @{};
      LinkModes = $AndroidSDKLinkModes;
      DebugFormat = "dwarf";
    };
  }

  $vswhere = "${env:ProgramFiles(x86)}\Microsoft Visual Studio\Installer\vswhere.exe"
  $BuildConfig.KnownPlatforms = $KnownPlatforms
  $BuildConfig.VSInstallRoot = & $vswhere -nologo -latest -products "*" -all -prerelease -property installationPath

  # TODO: Remove the 14.52 bound once the bootstrap toolchain has been updated to 6.5.
  # The MSVC 14.52 headers require Clang 22+, and Swift 6.4 ships with Clang 21.
  $VCHostArch = if ($BuildConfig.BuildArchName -eq "ARM64") { "ARM64" } else { "X64" }
  $BuildConfig.VCToolsVersion = & $vswhere -nologo -latest -products "*" -all -prerelease -include packages -format json |
    ConvertFrom-Json |
    ForEach-Object { $_.packages } |
    Where-Object { $_.id -match "^Microsoft\.VC\.[\d.]+\.Tools\.Host$VCHostArch\.Target$VCHostArch\.base$" } |
    ForEach-Object { [version]([version]$_.version).ToString(2) } |
    Where-Object { $_ -lt [version]"14.52" } |
    Sort-Object -Descending | Select-Object -First 1 | ForEach-Object { $_.ToString() }
  if (-not $BuildConfig.VCToolsVersion) {
    Write-Warning "No MSVC toolset older than 14.52 is installed; using the default toolset."
  }

  $HostPlatform = switch ($HostArchName) {
    "AMD64" { $KnownPlatforms[$HostOS.ToString() + "X64"] }
    "ARM64" { $KnownPlatforms[$HostOS.ToString() + "ARM64"] }
    default { throw "Unsupported processor architecture" }
  }

  $BuildPlatform = switch ($BuildArchName) {
    "AMD64" { $KnownPlatforms[$BuildOS.ToString() + "X64"] }
    "ARM64" { $KnownPlatforms[$BuildOS.ToString() + "ARM64"] }
    default { throw "Unsupported processor architecture" }
  }

  $BuildConfig.HostPlatform = $HostPlatform
  $BuildConfig.BuildPlatform = $BuildPlatform
  $BuildConfig.IsCrossCompiling = $HostArchName -ne $BuildArchName

  # For dev productivity, install the host toolchain directly using CMake.
  # This allows iterating on the toolchain using ninja builds.
  $HostPlatform.ToolchainInstallRoot = "$(Get-InstallDir $BuildConfig $HostPlatform)\Toolchains\$ProductVersion+Asserts"
  $HostPlatform.NoAssertsToolchainInstallRoot = "$(Get-InstallDir $BuildConfig $HostPlatform)\Toolchains\$ProductVersion+NoAsserts"
  $BuildPlatform.ToolchainInstallRoot = "$(Get-InstallDir $BuildConfig $BuildPlatform)\Toolchains\$ProductVersion+Asserts"
  $BuildPlatform.NoAssertsToolchainInstallRoot = "$(Get-InstallDir $BuildConfig $BuildPlatform)\Toolchains\$ProductVersion+NoAsserts"

  # Compiler Configurations
  $BuildConfig.Compilers = @{
    MSVC = @{
      C = @{
        Executable        = "cl.exe"
        DriverStyle       = [DriverStyle]::CL
        Flags             = @("/GS-", "/Gw", "/Gy", "/Oy", "/Oi", "/Zc:inline", "/Zc:preprocessor", "/source-charset:utf-8")
        DebugFlags        = { param([string] $Format)
          @()
        }
        AssumeFunctional  = $false
      }
      CXX = @{
        Executable        = "cl.exe"
        DriverStyle       = [DriverStyle]::CL
        Flags             = @("/GS-", "/Gw", "/Gy", "/Oy", "/Oi", "/Zc:inline", "/Zc:preprocessor", "/Zc:__cplusplus", "/source-charset:utf-8")
        DebugFlags        = { param([string] $Format)
          @()
        }
        AssumeFunctional  = $false
      }
    }

    Stage1 = @{
      C = @{
        Executable        = [IO.Path]::Combine((Get-ProjectToolchainBin $BuildConfig $BuildPlatform Stage1Compilers), "clang-cl.exe")
        DriverStyle       = [DriverStyle]::ClangCL
        Flags             = @("/GS-", "/Gw", "/Gy", "/Oy", "/Oi", "/Zc:inline")
        DebugFlags        = { param([string] $Format)
          if ($Format -eq "dwarf") { @("-clang:-gdwarf") } else { @() }
        }
        AssumeFunctional  = $true
      }

      CXX = @{
        Executable        = [IO.Path]::Combine((Get-ProjectToolchainBin $BuildConfig $BuildPlatform Stage1Compilers), "clang-cl.exe")
        DriverStyle       = [DriverStyle]::ClangCL
        Flags             = @("/GS-", "/Gw", "/Gy", "/Oy", "/Oi", "/Zc:inline", "/Zc:__cplusplus")
        DebugFlags        = { param([string] $Format)
          if ($Format -eq "dwarf") { @("-clang:-gdwarf") } else { @() }
        }
        AssumeFunctional  = $true
      }

      GNUC = @{
        Executable        = [IO.Path]::Combine((Get-ProjectToolchainBin $BuildConfig $BuildPlatform Stage1Compilers), "clang.exe")
        DriverStyle       = [DriverStyle]::GNU
        Flags             = @("-fno-stack-protector", "-ffunction-sections", "-fdata-sections", "-fomit-frame-pointer", "-finline-functions")
        DebugFlags        = { param([string] $Format)
          if ($Format -eq "dwarf") { @("-gdwarf") } else { @("-gcodeview") }
        }
        AssumeFunctional  = $true
      }

      GNUCXX = @{
        Executable        = [IO.Path]::Combine((Get-ProjectToolchainBin $BuildConfig $BuildPlatform Stage1Compilers), "clang++.exe")
        DriverStyle       = [DriverStyle]::GNU
        Flags             = @("-fno-stack-protector", "-ffunction-sections", "-fdata-sections", "-fomit-frame-pointer", "-finline-functions")
        DebugFlags        = { param([string] $Format)
          if ($Format -eq "dwarf") { @("-gdwarf") } else { @("-gcodeview") }
        }
        AssumeFunctional  = $true
      }

      Swift = @{
        Executable        = [IO.Path]::Combine((Get-ProjectToolchainBin $BuildConfig $BuildPlatform Stage1Compilers), "swiftc.exe")
        DriverStyle       = [DriverStyle]::Swift
        Flags             = @()
        DebugFlags        = { param([string] $Format)
          @("-g", "-debug-info-format=${Format}")
        }
        AssumeFunctional  = $true
        SourceInfoMapping = $true
      }
    }

    Pinned = @{
      C = @{
        Executable        = Join-Path -Path $Dependencies.PinnedToolchain.ToolsDir -ChildPath "clang-cl.exe"
        DriverStyle       = [DriverStyle]::ClangCL
        Flags             = @("/GS-", "/Gw", "/Gy", "/Oy", "/Oi", "/Zc:inline")
        DebugFlags        = { param([string] $Format)
          if ($Format -eq "dwarf") { @("-clang:-gdwarf") } else { @() }
        }
        AssumeFunctional  = $false
      }

      CXX = @{
        Executable        = Join-Path -Path $Dependencies.PinnedToolchain.ToolsDir -ChildPath "clang-cl.exe"
        DriverStyle       = [DriverStyle]::ClangCL
        Flags             = @("/GS-", "/Gw", "/Gy", "/Oy", "/Oi", "/Zc:inline", "/Zc:__cplusplus")
        DebugFlags        = { param([string] $Format)
          if ($Format -eq "dwarf") { @("-clang:-gdwarf") } else { @() }
        }
        AssumeFunctional  = $false
      }

      Swift = @{
        Executable        = Join-Path -Path $Dependencies.PinnedToolchain.ToolsDir -ChildPath "swiftc.exe"
        DriverStyle       = [DriverStyle]::Swift
        Flags             = @()
        DebugFlags        = { param([string] $Format)
          @("-g", "-debug-info-format=${Format}")
        }
        AssumeFunctional  = $false
        SourceInfoMapping = $false
      }
    }
  }

  $Compilers = $BuildConfig.Compilers
  $Compilers.Host = @{
    C = if ($UseHostToolchain) { $Compilers.MSVC.C } else { $Compilers.Pinned.C }
    CXX = if ($UseHostToolchain) { $Compilers.MSVC.CXX } else { $Compilers.Pinned.CXX }
  }

  $BuildConfig.Assemblers = @{
    MSVC = @{
      Executable        = { param([Hashtable] $BuildConfig, [Hashtable] $Platform)
        if ($Platform.Architecture.VSName -eq "x86") { "ml.exe" } else { "ml64.exe" }
      }
      Dialect           = "ASM_MASM"
      Flags             = { param([Hashtable] $Platform)
        @("/nologo", "/quiet")
      }
      DebugFlags        = { param([string] $Format)
        @()
      }
      AssumeFunctional  = $true
    }

    Pinned = @{
      Executable        = { param([Hashtable] $BuildConfig, [Hashtable] $Platform)
        Join-Path -Path $BuildConfig.Dependencies.PinnedToolchain.ToolsDir -ChildPath "clang-cl.exe"
      }
      Dialect           = "ASM"
      DriverStyle       = [DriverStyle]::ClangCL
      Flags             = { param([Hashtable] $Platform)
        @("--target=$($Platform.Triple)")
      }
      DebugFlags        = { param([string] $Format)
        if ($Format -eq "dwarf") { @("-clang:-gdwarf") } else { @("-clang:-gcodeview") }
      }
      AssumeFunctional  = $false
    }

    Stage1 = @{
      Executable        = { param([Hashtable] $BuildConfig, [Hashtable] $Platform)
        [IO.Path]::Combine((Get-ProjectToolchainBin $BuildConfig $BuildConfig.BuildPlatform Stage1Compilers), "clang-cl.exe")
      }
      Dialect           = "ASM"
      DriverStyle       = [DriverStyle]::ClangCL
      Flags             = { param([Hashtable] $Platform)
        @("--target=$($Platform.Triple)")
      }
      DebugFlags        = { param([string] $Format)
        if ($Format -eq "dwarf") { @("-clang:-gdwarf") } else { @("-clang:-gcodeview") }
      }
      AssumeFunctional  = $true
    }
  }
  $BuildConfig.Assemblers.Host = if ($UseHostToolchain) { $BuildConfig.Assemblers.MSVC } else { $BuildConfig.Assemblers.Pinned }

  return $BuildConfig
}

Export-ModuleMember -Function `
  New-BuildConfig,
  Get-PythonPath, Get-EmbeddedPythonPath, Get-EmbeddedPythonInstallDir, Get-PinnedToolchainSDK,
  Get-InstallDir, Get-WindowsRuntimeInstallRoot, Get-ProjectBinaryCache, Get-ProjectToolchainRoot,
  Get-ProjectToolchainBin, Get-ProjectCMakeModules, Get-ModuleTriple, Get-PlatformRoot, Get-SwiftSDK,
  Get-SDKRuntimeBin, Get-SDKLibexecDir, Get-CMarkBinaryCache, Get-LLVMVersionMajor, Get-LLVMDylibVersion,
  Invoke-VsDevShell, Write-PList, Add-KeyValueIfNew, Invoke-CMakeConfigure, Invoke-CMakeBuild, Invoke-CMakeProject
