<#
.SYNOPSIS
Builds the Swift toolchain.

.DESCRIPTION
Builds one stage of the Swift toolchain, which assumes that the stages before it
were built:
- Stage1 builds the Stage1 toolchain with the pinned toolchain that
  Get-Dependencies downloaded: the tools that run during the build, the Stage1
  compilers, and the macros that the SDKs use. They stay in the binary cache,
  where BuildSDK.ps1 and Stage2 find them.
- Stage2 builds the toolchain with the Stage1 compilers, against the Windows SDK
  that BuildSDK.ps1 built for the host: the compilers, their runtimes for the
  SDK architectures, the macros and the developer tools, which it installs in
  the image.
- Stage2NoAsserts builds the compilers without assertions, and completes their
  toolchain with the other files of the Stage2 toolchain.

FinishToolchain.ps1 then finishes the toolchains in the image.

The Stage1 and Stage2 compilers use different CMake caches,
cmake\caches\Windows-Bootstrap-Stage1-<arch>.cmake and
cmake\caches\Windows-<arch>.cmake.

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

.PARAMETER ObjectStore
The path to the content-addressed object store used for build caching.
Cache is retained as a compatibility alias.
Default: 'S:\ObjectStore'

.PARAMETER Mode
The stage to build: Stage1, Stage2 or Stage2NoAsserts.

.PARAMETER Steps
The steps of the stage to run, in this order, by default all of them.
BuildMulti.ps1 runs some of them at the same time, in separate processes.
With -Mode Stage1:
- BuildTools: CMark, the tools that run during the build, and libxml2.
- EarlySwiftDriver: the swift-driver that the Stage1 compilers use.
- Stage1: the Stage1 compilers and the bootstrap macros.
With -Mode Stage2:
- CMark: CMark, which the compilers and the documentation tools use.
- Compilers: the Stage2 compilers.
- CompilerRuntime: compiler-rt for the SDK architectures.
- Macros: the Foundation and Testing macros.
- Tools: the developer tools that only need the SDK and CMark, including
  swift-driver and swift-build.
- Format: swift-format.
- PackageManager: the makeOptions tool of swift-driver, SwiftPM and
  SourceKit-LSP.
The steps after Compilers need its build tree, and PackageManager and Format
need the Tools step. -Mode Stage2NoAsserts has no steps.

.PARAMETER ConfigureSteps
Steps of -Mode Stage2 whose CMake projects to only configure, before running
-Steps, so that they can be configured before what they depend on is built:
Compilers, which also builds libxml2, and Macros, which only need the Compilers
step to be configured. When the steps run later, their projects are not
configured again, as their configuration did not change.

.PARAMETER EnableCaching
Enable build caching using LLVM CAS to speed up rebuilds.

.PARAMETER ProductVersion
The product version of the toolchain. Default: "0.0.0"

.PARAMETER ToolchainIdentifier
The toolchain version identifier for the toolchain being built.
Default: Uses TOOLCHAIN_VERSION environment variable or "$USERNAME.development"

.PARAMETER HostArchName
The architecture where the toolchain will execute. Valid values: AMD64, ARM64

.PARAMETER UseHostToolchain
Build the Stage1 toolchain with MSVC rather than with the pinned toolchain.

.PARAMETER DebugInfo
Include debug information in the builds.

.PARAMETER LTO
The kind of link time optimization of the compilers: none, full or thin.

.PARAMETER WindowsSDKArchitectures
The architectures of the Windows SDK to build the compiler runtimes for.

.PARAMETER AndroidSDKArchitectures
The architectures of the Android SDK to build the compiler runtimes for.

.PARAMETER AndroidAPILevel
The API Level of the Android SDK. Default: 23

.PARAMETER Summary
Display a build time summary at the end of the build.

.PARAMETER Trace
Write the build timings to build-timings-<name>.json in the binary cache.

.EXAMPLE
PS> .\BuildToolchain.ps1 -Mode Stage1

.EXAMPLE
PS> .\BuildToolchain.ps1 -Mode Stage2 -WindowsSDKArchitectures X64,Arm64
#>
using module .\Utils.psm1
using module .\Dependencies.psm1
using module .\BuildSupport.psm1
using module .\Timing.psm1

[CmdletBinding(PositionalBinding = $false)]
param
(
  [System.IO.FileInfo] $SourceCache = "S:\SourceCache",
  [System.IO.FileInfo] $BinaryCache = "S:\BinaryCache",
  [System.IO.FileInfo] $ArtifactCache = "S:\ArtifactCache",
  [Alias("ImageRoot")]
  [System.IO.FileInfo] $BuildRoot = "S:",
  [Alias("Cache")]
  [System.IO.FileInfo] $ObjectStore = "S:\ObjectStore",

  [Parameter(Mandatory = $true)]
  [ValidateSet("Stage1", "Stage2", "Stage2NoAsserts")]
  [string] $Mode,
  [string[]] $Steps = @(),
  [string[]] $ConfigureSteps = @(),

  [switch] $EnableCaching,

  [string] $ProductVersion = "0.0.0",
  [string] $ToolchainIdentifier = $(if ($env:TOOLCHAIN_VERSION) { $env:TOOLCHAIN_VERSION } else { "$env:USERNAME.development" }),

  # Toolchain Cross-compilation
  [ValidateSet("AMD64", "ARM64")]
  [string] $HostArchName = $(if ($env:PROCESSOR_ARCHITEW6432) { $env:PROCESSOR_ARCHITEW6432 } else { $env:PROCESSOR_ARCHITECTURE }),
  [object] $UseHostToolchain = $true,

  [switch] $DebugInfo,
  [ValidateSet("none", "full", "thin")]
  [string] $LTO = "none",
  [string[]] $WindowsSDKArchitectures = @(),
  [string[]] $AndroidSDKArchitectures = @(),
  [ValidateRange(21, 36)]
  [int] $AndroidAPILevel = 23,

  [switch] $Summary,
  [switch] $Trace
)

$ErrorActionPreference = "Stop"
Set-StrictMode -Version 3.0

# Work around limitations of cmd passing in array arguments via powershell.exe -File
if ($AndroidSDKArchitectures.Length -eq 1) { $AndroidSDKArchitectures = $AndroidSDKArchitectures[0].Split(",") }

if ($WindowsSDKArchitectures.Length -eq 1) { $WindowsSDKArchitectures = $WindowsSDKArchitectures[0].Split(",") }

if ($Steps.Length -eq 1) { $Steps = $Steps[0].Split(",") }

if ($ConfigureSteps.Length -eq 1) { $ConfigureSteps = $ConfigureSteps[0].Split(",") }

$KnownSteps = switch ($Mode) {
  "Stage1" { @("BuildTools", "EarlySwiftDriver", "Stage1") }
  "Stage2" { @("CMark", "Compilers", "CompilerRuntime", "Macros", "Tools", "Format", "PackageManager") }
  default { @() }
}
foreach ($Step in $Steps) {
  if ($Step -notin $KnownSteps) {
    throw "Unknown step '$Step' of $Mode, expected one of: $($KnownSteps -join ", ")"
  }
}

# The steps whose CMake projects -ConfigureSteps can configure ahead.
$ConfigurableSteps = if ($Mode -eq "Stage2") { @("Compilers", "Macros") } else { @() }
foreach ($Step in $ConfigureSteps) {
  if ($Step -notin $ConfigurableSteps) {
    throw "Cannot only configure step '$Step' of $Mode, expected one of: $($ConfigurableSteps -join ", ")"
  }
}

# The steps that Invoke-Steps runs.
$ActiveSteps = @()

# Whether to run a step.
function Test-Step([string] $Name) {
  return $ActiveSteps -contains $Name
}

if ($UseHostToolchain -is [string]) {
  $UseHostToolchain = [System.Convert]::ToBoolean($UseHostToolchain)
}

if ($EnableCaching) {
  $UseHostToolchain = $false
}

Initialize-BuildTimings -Summary:$Summary -Trace:$Trace
$Dependencies = Get-Dependencies -ArtifactCache $ArtifactCache -HostArchName $HostArchName `
  -Android:($AndroidSDKArchitectures.Count -gt 0)
$BuildConfig = New-BuildConfig -Dependencies $Dependencies -SourceCache $SourceCache -BinaryCache $BinaryCache `
  -BuildRoot $BuildRoot -ObjectStore $ObjectStore -ProductVersion $ProductVersion -HostArchName $HostArchName `
  -AndroidAPILevel $AndroidAPILevel -UseHostToolchain $UseHostToolchain -DebugInfo:$DebugInfo `
  -EnableCaching:$EnableCaching
$KnownPlatforms = $BuildConfig.KnownPlatforms
$HostPlatform = $BuildConfig.HostPlatform
$BuildPlatform = $BuildConfig.BuildPlatform

if ($AndroidSDKArchitectures -and ($HostPlatform -ne $KnownPlatforms["WindowsX64"])) {
  throw "Unsupported host architecture for building android SDKs"
}

# The compilers have runtimes for each SDK architecture.
$CompilerRuntimeBuilds = @($WindowsSDKArchitectures | ForEach-Object {
  switch ($_) {
    "X64" { $KnownPlatforms["WindowsX64"] }
    "X86" { $KnownPlatforms["WindowsX86"] }
    "Arm64" { $KnownPlatforms["WindowsArm64"] }
    default { throw "No Windows platform for architecture $_" }
  }
}) + @($AndroidSDKArchitectures | ForEach-Object {
  switch ($_) {
    "aarch64" { $KnownPlatforms["AndroidARM64"] }
    "armv7" { $KnownPlatforms["AndroidARMv7"] }
    "i686" { $KnownPlatforms["AndroidX86"] }
    "x86_64" { $KnownPlatforms["AndroidX64"] }
    default { throw "No Android platform for architecture $_" }
  }
})

$PythonVersion = $Dependencies.Python.Version

function Build-CMark([Hashtable] $Platform) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\cmark `
    -Bin (Get-CMarkBinaryCache $BuildConfig $Platform) `
    -InstallTo "$(Get-InstallDir $BuildConfig $Platform)\Toolchains\$ProductVersion+Asserts\usr" `
    -Platform $Platform `
    -CCompiler "Host.C" `
    -CXXCompiler "Host.CXX" `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      BUILD_TESTING = "NO";
      CMAKE_INSTALL_SYSTEM_RUNTIME_LIBS_SKIP = "YES";
    }
}

function Copy-CMarkRuntimeToToolchain([Hashtable] $Platform, [string] $ToolchainRoot) {
  if ($Platform.OS -ne [OS]::Windows) {
    return
  }

  $BinDir = [IO.Path]::Combine($ToolchainRoot, "usr", "bin")
  New-Item -ItemType Directory -Path $BinDir -Force | Out-Null

  $CMarkBinaryCache = Get-CMarkBinaryCache $BuildConfig $Platform
  foreach ($DLL in @(
    [IO.Path]::Combine($CMarkBinaryCache, "src", "cmark-gfm.dll"),
    [IO.Path]::Combine($CMarkBinaryCache, "extensions", "cmark-gfm-extensions.dll")
  )) {
    if (-not (Test-Path $DLL)) {
      throw "Copy-CMarkRuntimeToToolchain: '$DLL' not found; Build-CMark must run before Build-Compilers."
    }
    Copy-Item -Force -Path $DLL -Destination $BinDir
  }
}

function Copy-WindowsRuntimeToToolchain([Hashtable] $Platform,
                                        [string]    $ToolchainRoot,
                                        [string]    $RuntimeLocation) {
  if ($Platform.OS -ne [OS]::Windows) {
    return
  }

  if (-not (Test-Path $RuntimeLocation)) {
    throw "Copy-WindowsRuntimeToToolchain: '$RuntimeLocation' not found."
  }

  $BinDir = [IO.Path]::Combine($ToolchainRoot, "usr", "bin")
  New-Item -ItemType Directory -Path $BinDir -Force | Out-Null

  $RuntimeFiles = @(
    Get-ChildItem -Path $RuntimeLocation -Directory |
      ForEach-Object {
        $DLL = Join-Path $_.FullName "$($_.Name).dll"
        if (Test-Path $DLL -PathType Leaf) {
          Get-Item $DLL
        }
      } |
      Sort-Object Name
  )
  $DLLCount = @($RuntimeFiles | Where-Object { $_.Extension -ieq ".dll" }).Count
  if ($DLLCount -eq 0) {
    throw "Copy-WindowsRuntimeToToolchain: no DLLs found under '$RuntimeLocation'."
  }

  foreach ($File in $RuntimeFiles) {
    Copy-Item -Force -Path $File.FullName -Destination $BinDir
  }
  Write-Host "Copy-WindowsRuntimeToToolchain: copied $($RuntimeFiles.Count) runtime file(s) from '$RuntimeLocation' to '$BinDir'"
}

function Build-BuildTools([Hashtable] $Platform) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\llvm-project\llvm `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform BuildTools) `
    -Platform $Platform `
    -Assembler "Host" `
    -CCompiler "Host.C" `
    -CXXCompiler "Host.CXX" `
    -BuildTargets llvm-tblgen,clang-tblgen,clang-tidy-confusable-chars-gen,lldb-tblgen,llvm-config,swift-def-to-strings-converter,swift-def-to-swift-converter,swift-serialize-diagnostics,swift-compatibility-symbols `
    -Defines @{
      CMAKE_CROSSCOMPILING = "NO";
      CLANG_ENABLE_LIBXML2 = "NO";
      LLDB_ENABLE_LIBXML2 = "NO";
      LLDB_ENABLE_PYTHON = "NO";
      LLDB_INCLUDE_TESTS = "NO";
      LLDB_ENABLE_SWIFT_SUPPORT = "NO";
      LLVM_ENABLE_ASSERTIONS = "NO";
      LLVM_ENABLE_LIBEDIT = "NO";
      LLVM_ENABLE_LIBXML2 = "NO";
      LLVM_ENABLE_PROJECTS = "clang;clang-tools-extra;lldb";
      LLVM_EXTERNAL_PROJECTS = "swift";
      LLVM_EXTERNAL_SWIFT_SOURCE_DIR = "$SourceCache\swift";
      SWIFT_BUILD_DYNAMIC_SDK_OVERLAY = "NO";
      SWIFT_BUILD_DYNAMIC_STDLIB = "NO";
      SWIFT_BUILD_HOST_DISPATCH = "NO";
      SWIFT_BUILD_LIBEXEC = "NO";
      SWIFT_BUILD_REGEX_PARSER_IN_COMPILER = "NO";
      SWIFT_BUILD_REMOTE_MIRROR = "NO";
      SWIFT_BUILD_SOURCEKIT = "NO";
      SWIFT_BUILD_STATIC_SDK_OVERLAY = "NO";
      SWIFT_BUILD_STATIC_STDLIB = "NO";
      SWIFT_BUILD_SWIFT_SYNTAX = "NO";
      SWIFT_ENABLE_DISPATCH = "NO";
      SWIFT_INCLUDE_APINOTES = "NO";
      SWIFT_INCLUDE_DOCS = "NO";
      SWIFT_INCLUDE_TESTS = "NO";
      "cmark-gfm_DIR" = "$(Get-InstallDir $BuildConfig $Platform)\Toolchains\$ProductVersion+Asserts\usr\lib\cmake";
    }
}

function Build-EarlySwiftDriver([Hashtable] $Platform) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-driver `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform EarlySwiftDriver) `
    -Platform $Platform `
    -CCompiler "Pinned.C" `
    -CXXCompiler "Pinned.CXX" `
    -SwiftCompiler "Pinned.Swift" `
    -SwiftSDK (Get-PinnedToolchainSDK $BuildConfig -OS $Platform.OS) `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      BUILD_TESTING = "NO";
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      # TODO(compnerd) - remove `-Xfrontend -use-static-resource-dir` - this is inferred by the `-static-stdlib`.
      CMAKE_Swift_FLAGS = @("-static-stdlib", "-Xfrontend", "-use-static-resource-dir");
      SWIFT_DRIVER_BUILD_TOOLS = "NO";
      SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
      SQLite3_LIBRARY = "$(Get-ProjectBinaryCache $BuildConfig $Platform EarlySwiftDriverSQLite)\SQLite3.lib";

      # Prevent re-cloning the sources
      FETCHCONTENT_SOURCE_DIR_ARGUMENTPARSER = "$SourceCache\swift-argument-parser";
      FETCHCONTENT_SOURCE_DIR_LLBUILD = "$SourceCache\llbuild";
      FETCHCONTENT_SOURCE_DIR_TOOLSSUPPORTCORE = "$SourceCache\swift-tools-support-core";
    }
}

function Build-XML2([Hashtable] $Platform,
                    [string] $CCompiler,
                    [string] $CXXCompiler,
                    [string]    $Phase) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\libxml2 `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform ([Project]"${Phase}XML2")) `
    -InstallTo "$BinaryCache\$($Platform.Triple)\usr" `
    -Platform $Platform `
    -CCompiler $CCompiler `
    -CXXCompiler $CXXCompiler `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_C_FLAGS = @("-w");
      CMAKE_POSITION_INDEPENDENT_CODE = "YES";
      LIBXML2_WITH_C14N = "NO";
      LIBXML2_WITH_CATALOG = "NO";
      LIBXML2_WITH_DEBUG = "NO";
      LIBXML2_WITH_FTP = "NO";
      LIBXML2_WITH_HTML = "NO";
      LIBXML2_WITH_HTTP = "NO";
      # NOTE(compnerd) this is technically needed for transcoding non-UTF-8 documents.
      LIBXML2_WITH_ICONV = "NO";
      LIBXML2_WITH_ICU = "NO";
      LIBXML2_WITH_ISO8859X = "NO";
      LIBXML2_WITH_LEGACY = "NO";
      LIBXML2_WITH_LZMA = "NO";
      LIBXML2_WITH_MEM_DEBUG = "NO";
      LIBXML2_WITH_MODULES = "NO";
      LIBXML2_WITH_OUTPUT = "YES";
      LIBXML2_WITH_PATTERN = "NO";
      LIBXML2_WITH_PROGRAMS = "NO";
      LIBXML2_WITH_PUSH = "YES";
      LIBXML2_WITH_PYTHON = "NO";
      LIBXML2_WITH_READER = "NO";
      LIBXML2_WITH_REGEXPS = "YES";
      LIBXML2_WITH_SAX1 = "NO";
      LIBXML2_WITH_SCHEMAS = "NO";
      LIBXML2_WITH_SCHEMATRON = "NO";
      LIBXML2_WITH_TESTS = "NO";
      LIBXML2_WITH_THREAD_ALLOC = "NO";
      LIBXML2_WITH_THREADS = "YES";
      LIBXML2_WITH_TREE = "YES";
      LIBXML2_WITH_VALID = "YES";
      LIBXML2_WITH_WRITER = "NO";
      LIBXML2_WITH_XINCLUDE = "NO";
      LIBXML2_WITH_XPATH = "YES";
      LIBXML2_WITH_XPTR = "NO";
      LIBXML2_WITH_XPTR_LOCS = "NO";
      LIBXML2_WITH_ZLIB = "NO";
    }
}

function Get-CompilersDefines([Hashtable] $Platform,
                              [string]    $Variant,
                              [switch]    $Test,
                              [string]    $SwiftSDK = (Get-PinnedToolchainSDK $BuildConfig -OS $Platform.OS),
                              [string]    $DispatchPackage = $null) {
  $BuildTools = [IO.Path]::Combine((Get-ProjectBinaryCache $BuildConfig $BuildPlatform BuildTools), "bin")
  $PythonRoot = [IO.Path]::Combine((Get-PythonPath $BuildConfig $Platform), "tools")
  $PythonLibName = "python{0}{1}" -f ([System.Version]$PythonVersion).Major, ([System.Version]$PythonVersion).Minor

  $TestDefines = if ($Test) {
    @{
      SWIFT_BUILD_DYNAMIC_SDK_OVERLAY = "YES";
      SWIFT_BUILD_DYNAMIC_STDLIB = "YES";
      SWIFT_BUILD_REMOTE_MIRROR = "YES";
      SWIFT_NATIVE_SWIFT_TOOLS_PATH = "";
    }
  } else {
    @{
      SWIFT_BUILD_DYNAMIC_SDK_OVERLAY = "NO";
      SWIFT_BUILD_DYNAMIC_STDLIB = "NO";
      # Pin OFF: a prior Test-Compilers reconfigure can have left this `YES`
      # in CMakeCache.txt.  With SWIFT_BUILD_DYNAMIC_STDLIB=NO the libexec
      # subdir's swift-backtrace target references absent stdlib targets.
      SWIFT_BUILD_LIBEXEC = "NO";
      SWIFT_BUILD_REMOTE_MIRROR = "NO";
      SWIFT_NATIVE_SWIFT_TOOLS_PATH = $BuildTools;
    }
  }

  # If DebugInfo is enabled limit the number of parallel links to avoid OOM.
  $DebugDefines = if ($DebugInfo) {
    @{
      SWIFT_PARALLEL_LINK_JOBS = "2";
      LLVM_PARALLEL_LINK_JOBS = "2";
    }
  } else {
    @{}
  }

  # The C and C++ compilations use as many jobs as there are processors, and
  # ninja runs a few more jobs, so that the long chains of Swift modules, which
  # build with custom commands and link rules, start as soon as they can.
  $PoolDefines = @{ LLVM_PARALLEL_COMPILE_JOBS = "$([Environment]::ProcessorCount)" }

  $DispatchDefines = if ($DispatchPackage) {
    @{ dispatch_DIR = $DispatchPackage }
  } else {
    @{}
  }

  return $TestDefines + $DebugDefines + $PoolDefines + $DispatchDefines + @{
    CLANG_TABLEGEN = (Join-Path -Path $BuildTools -ChildPath "clang-tblgen.exe");
    CLANG_TIDY_CONFUSABLE_CHARS_GEN = (Join-Path -Path $BuildTools -ChildPath "clang-tidy-confusable-chars-gen.exe");
    CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    CMAKE_Swift_COMPILATION_MODE = "wholemodule";
    CMAKE_Swift_FLAGS = if ($LTO -ne "none") { @("-use-ld=lld") } else { @() };
    LibXml2_DIR = "$BinaryCache\$($Platform.Triple)\usr\lib\cmake\libxml2-2.11.5";
    LLDB_LIBXML2_VERSION = "2.11.5";
    LLDB_PYTHON_EXE_RELATIVE_PATH = "python.exe";
    LLDB_PYTHON_EXT_SUFFIX = ".pyd";
    LLDB_PYTHON_RELATIVE_PATH = "lib/site-packages";
    LLDB_PYTHON_DLL_RELATIVE_PATH = "../../../../Python-$PythonVersion/usr/bin";
    LLDB_TABLEGEN = (Join-Path -Path $BuildTools -ChildPath "lldb-tblgen.exe");
    LLDB_TEST_MAKE = "$ArtifactCache\GnuWin32Make-4.4.1\bin\make.exe";
    LLVM_CONFIG_PATH = (Join-Path -Path $BuildTools -ChildPath "llvm-config.exe");
    LLVM_ENABLE_ASSERTIONS = $(if ($Variant -eq "Asserts") { "YES" } else { "NO" })
    LLVM_ENABLE_LTO = $(switch ($LTO) {
      "none" { "OFF" }
      default {
        if ($UseHostToolchain) { throw "LTO is not supported with the host toolchain" }
        "$LTO"
      }
    })
    LLVM_ENABLE_LLD = $(switch ($LTO) {
      "none" { "NO" }
      default { "YES" }
    })
    LLVM_EXTERNAL_SWIFT_SOURCE_DIR = "$SourceCache\swift";
    LLVM_HOST_TRIPLE = $Platform.Triple;
    LLVM_NATIVE_TOOL_DIR = $BuildTools;
    LLVM_TABLEGEN = (Join-Path $BuildTools -ChildPath "llvm-tblgen.exe");
    LLVM_USE_HOST_TOOLS = "NO";
    Python3_EXECUTABLE = $Dependencies.Python.Executable;
    Python3_INCLUDE_DIR = "$PythonRoot\include";
    Python3_LIBRARY = "$PythonRoot\libs\$PythonLibName.lib";
    Python3_ROOT_DIR = $PythonRoot;
    Python3_VERSION = $PythonVersion;
    SWIFT_TOOLCHAIN_VERSION = "${ToolchainIdentifier}";
    SWIFT_BUILD_SWIFT_SYNTAX = "YES";
    SWIFT_CLANG_LOCATION = $Dependencies.PinnedToolchain.ToolsDir;
    SWIFT_EARLY_SWIFT_DRIVER_BUILD = $(if ($Platform -eq $BuildPlatform) { "$(Get-ProjectBinaryCache $BuildConfig $BuildPlatform EarlySwiftDriver)\bin" } else { "" })
    SWIFT_ENABLE_EXPERIMENTAL_CONCURRENCY = "YES";
    SWIFT_ENABLE_EXPERIMENTAL_CXX_INTEROP = "YES";
    SWIFT_ENABLE_EXPERIMENTAL_DIFFERENTIABLE_PROGRAMMING = "YES";
    SWIFT_ENABLE_EXPERIMENTAL_DISTRIBUTED = "YES";
    SWIFT_ENABLE_EXPERIMENTAL_OBSERVATION = "YES";
    SWIFT_ENABLE_EXPERIMENTAL_STRING_PROCESSING = "YES";

    # We can't enable this on Android yet
    # https://github.com/swiftlang/swift/issues/87445
    SWIFT_ENABLE_RUNTIME_MODULE = $(if ($Platform.OS -eq [OS]::Windows) {
        "YES"
      } else {
        "NO"
      });
    SWIFT_ENABLE_BACKTRACING = $(if ($Platform.OS -eq [OS]::Windows -and $Platform.Architecture.ShortName -ne "x86") {
        "YES"
      } else {
        "NO"
      });

    SWIFT_ENABLE_SYNCHRONIZATION = "YES";
    SWIFT_ENABLE_VOLATILE = "YES";
    SWIFT_PATH_TO_LIBDISPATCH_SOURCE = "$SourceCache\swift-corelibs-libdispatch";
    SWIFT_PATH_TO_STRING_PROCESSING_SOURCE = "$SourceCache\swift-experimental-string-processing";
    SWIFT_PATH_TO_SWIFT_SDK = $SwiftSDK;
    SWIFT_PATH_TO_SWIFT_SYNTAX_SOURCE = "$SourceCache\swift-syntax";
    SWIFT_STDLIB_ASSERTIONS = "NO";
    SWIFTSYNTAX_ENABLE_ASSERTIONS = "NO";
    "cmark-gfm_DIR" = "$($Platform.ToolchainInstallRoot)\usr\lib\cmake";
  }
}

function Build-Compilers([Hashtable] $Platform,
                         [string]    $Variant,
                         [Project]   $Project          = [Project]::Compilers,
                         [string] $Assembler        = "Host",
                         [string] $CCompiler        = "Host.C",
                         [string] $CXXCompiler      = "Host.CXX",
                         [string] $SwiftCompiler    = "Pinned.Swift",
                         [string]    $SwiftSDK         = (Get-PinnedToolchainSDK $BuildConfig -OS $Platform.OS),
                         [string]    $ToolchainRoot    = "$(Get-InstallDir $BuildConfig $Platform)\Toolchains\$ProductVersion+$Variant",
                         [string]    $RuntimeLocation  = $null,
                         [string]    $DispatchPackage  = $null,
                         [string]    $CacheScript      = "$SourceCache\swift\cmake\caches\Windows-$($Platform.Architecture.LLVMName).cmake",
                         [switch]    $ConfigureOnly) {
  New-Item -ItemType Directory -Path $BinaryCache\$($HostPlatform.Triple) -ErrorAction Ignore | Out-Null

  $Bin = Get-ProjectBinaryCache $BuildConfig $Platform $Project
  Invoke-CMakeConfigure $BuildConfig `
    -Src $SourceCache\llvm-project\llvm `
    -Bin $Bin `
    -InstallTo "$ToolchainRoot\usr" `
    -Platform $Platform `
    -Assembler $Assembler `
    -CCompiler $CCompiler `
    -CXXCompiler $CXXCompiler `
    -SwiftCompiler $SwiftCompiler `
    -SwiftSDK $SwiftSDK `
    -CacheScript $CacheScript `
    -Defines (Get-CompilersDefines $Platform $Variant -SwiftSDK $SwiftSDK -DispatchPackage $DispatchPackage)
  # -ConfigureSteps only configures the compilers, which build later.
  if ($ConfigureOnly) {
    return
  }

  Invoke-IsolatingEnvVars {
    $env:CMAKE_BUILD_PARALLEL_LEVEL = [Environment]::ProcessorCount + 4
    Invoke-CMakeBuild $BuildConfig -Bin $Bin -Platform $Platform -BuildTargets @("install-distribution")
  }

  Copy-CMarkRuntimeToToolchain $Platform $ToolchainRoot
  if ($RuntimeLocation) {
    Copy-WindowsRuntimeToToolchain $Platform $ToolchainRoot $RuntimeLocation
  }
}

function Build-CompilerRuntime([Hashtable] $Platform,
                               [string] $Assembler,
                               [string] $Compilers) {
  $LLVMBinaryCache = $(Get-ProjectBinaryCache $BuildConfig $HostPlatform Stage2Compilers)

  $LLVMVersionMajor = Get-LLVMVersionMajor $LLVMBinaryCache

  $InstallRoot = "$($HostPlatform.ToolchainInstallRoot)\usr\lib\clang\$LLVMVersionMajor"

  # Pick GNU-style (clang) drivers for non-MSVC targets so the MSVC-style
  # `$Compilers.C.Flags` (e.g. `/GS-`, `/Gw`) aren't passed through to the
  # NDK clang when cross-compiling compiler-rt for Android.
  $C   = if ($Platform.OS -eq [OS]::Windows) { "$Compilers.C"   } else { "$Compilers.GNUC"   }
  $CXX = if ($Platform.OS -eq [OS]::Windows) { "$Compilers.CXX" } else { "$Compilers.GNUCXX" }

  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\llvm-project\compiler-rt\lib\builtins `
    -Bin "$(Get-ProjectBinaryCache $BuildConfig $Platform ClangBuiltins)" `
    -InstallTo $InstallRoot `
    -Platform $Platform `
    -Assembler $Assembler `
    -CCompiler $C `
    -CXXCompiler $CXX `
    -BuildTargets "install-compiler-rt" `
    -Defines @{
      LLVM_DIR = "$LLVMBinaryCache\lib\cmake\llvm";
      LLVM_ENABLE_PER_TARGET_RUNTIME_DIR = "YES";
      COMPILER_RT_DEFAULT_TARGET_ONLY = "YES";
    }

  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\llvm-project\compiler-rt `
    -Bin "$(Get-ProjectBinaryCache $BuildConfig $Platform ClangRuntime)" `
    -InstallTo $InstallRoot `
    -Platform $Platform `
    -Assembler $Assembler `
    -CCompiler $C `
    -CXXCompiler $CXX `
    -BuildTargets "install-compiler-rt" `
    -Defines @{
      LLVM_DIR = "$LLVMBinaryCache\lib\cmake\llvm";
      LLVM_ENABLE_PER_TARGET_RUNTIME_DIR = "YES";
      COMPILER_RT_DEFAULT_TARGET_ONLY = "YES";
      COMPILER_RT_BUILD_BUILTINS = "NO";
      COMPILER_RT_BUILD_CRT = "NO";
      COMPILER_RT_BUILD_LIBFUZZER = "NO";
      COMPILER_RT_BUILD_ORC = "NO";
      COMPILER_RT_BUILD_XRAY = "NO";
      COMPILER_RT_BUILD_PROFILE = "YES";
      COMPILER_RT_BUILD_SANITIZERS = "YES";
    }
}

function Build-FoundationMacros([Hashtable] $Platform,
                                [string] $SwiftCompiler,
                                [string]    $SwiftSDK,
                                [string]    $SwiftSyntax_DIR,
                                [switch]    $ConfigureOnly) {
  $Bin = Get-ProjectBinaryCache $BuildConfig $Platform FoundationMacros
  Invoke-CMakeConfigure $BuildConfig `
    -Src $SourceCache\swift-foundation\Sources\FoundationMacros `
    -Bin $Bin `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -SwiftCompiler $SwiftCompiler `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
    }
  if (-not $ConfigureOnly) {
    Invoke-CMakeBuild $BuildConfig -Bin $Bin -Platform $Platform -BuildTargets @("install")
  }
}

function Build-SQLite([Hashtable] $Platform,
                      [string] $CCompiler,
                      [string]    $Phase) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-toolchain-sqlite `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform ([Project]"${Phase}SQLite")) `
    -Platform $Platform `
    -CCompiler $CCompiler `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
    }
}

function Build-System([Hashtable] $Platform,
                      [string] $Compilers,
                      [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-system `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform System) `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    }
}

function Build-Subprocess([Hashtable] $Platform,
                          [string] $Compilers,
                          [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-subprocess `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform Subprocess) `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      SwiftSystem_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform System);
    }
}

function Build-ToolsProtocols([Hashtable] $Platform,
                              [string] $Compilers,
                              [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-tools-protocols `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform ToolsProtocols) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -CXXCompiler "$Compilers.CXX" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      BUILD_SHARED_LIBS = "YES";
    }
}

function Build-Build([Hashtable] $Platform,
                     [string] $Compilers,
                     [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-build `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform Build) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -CXXCompiler "$Compilers.CXX" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      # FIXME(79740) Use lld to workaround the ARM64 LNK1322 issue
      CMAKE_Swift_FLAGS = if ($Platform -eq $KnownPlatforms["WindowsARM64"]) {
            @("-use-ld=lld-link")
          } else {
            @()
          };
      ArgumentParser_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ArgumentParser);
      LLBuild_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform LLBuild);
      SwiftDriver_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Driver);
      SwiftSystem_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform System);
      SwiftSubprocess_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Subprocess);
      TSC_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ToolsSupportCore);
      SwiftToolsProtocols_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ToolsProtocols);
      SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
      SQLite3_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
            "$(Get-ProjectBinaryCache $BuildConfig $Platform SQLite)\SQLite3.lib"
          } else {
            "$(Get-ProjectBinaryCache $BuildConfig $Platform SQLite)\libsqlite3.lib"
          };
    }
}

function Build-ToolsSupportCore([Hashtable] $Platform,
                                [string] $Compilers,
                                [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-tools-support-core `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform ToolsSupportCore) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      BUILD_SHARED_LIBS = "YES";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";

      Foundation_DIR = $(Get-ProjectCMakeModules $BuildConfig $Platform DynamicFoundation);
      XCTest_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform XCTest);
    }
}

function Build-LLBuild([Hashtable] $Platform,
                       [string] $Compilers,
                       [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\llbuild `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform LLBuild) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CXXCompiler "$Compilers.CXX" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      BUILD_SHARED_LIBS = "YES";
      BUILD_TESTING = "NO";
      LLBUILD_SUPPORT_BINDINGS = "Swift";
      SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
      SQLite3_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
        "$(Get-ProjectBinaryCache $BuildConfig $Platform SQLite)\SQLite3.lib"
      } else {
        "$(Get-ProjectBinaryCache $BuildConfig $Platform SQLite)\libsqlite3.a"
      };
    }
}

function Build-ArgumentParser([Hashtable] $Platform,
                              [string] $Compilers,
                              [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-argument-parser `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform ArgumentParser) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      BUILD_SHARED_LIBS = "YES";
      BUILD_TESTING = "NO";
      BUILD_EXAMPLES = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    }
}

function Build-Driver([Hashtable] $Platform,
                      [string] $Compilers,
                      [string]    $SwiftSDK,
                      [string]    $LLVM_DIR = "",
                      [string]    $Clang_DIR = "",
                      [string]    $Swift_DIR = "") {
  $Defines = @{
    CMAKE_Swift_COMPILATION_MODE = "wholemodule";
    BUILD_SHARED_LIBS = "YES";
    CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    TSC_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ToolsSupportCore);
    LLBuild_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform LLBuild);
    ArgumentParser_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ArgumentParser);
    SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
    SQLite3_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
      "$(Get-ProjectBinaryCache $BuildConfig $Platform SQLite)\SQLite3.lib"
    } else {
      "$(Get-ProjectBinaryCache $BuildConfig $Platform SQLite)\libsqlite3.lib"
    };
    SWIFT_DRIVER_BUILD_TOOLS = "NO";
  }
  # makeOptions uses the headers of the Stage2 compilers, so it only builds
  # with their build tree.
  if ($Swift_DIR) {
    $Defines.SWIFT_DRIVER_BUILD_TOOLS = "YES"
    $Defines += @{
      LLVM_DIR = $LLVM_DIR;
      Clang_DIR = $Clang_DIR;
      Swift_DIR = $Swift_DIR;
    }
  }

  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-driver `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform Driver) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -CXXCompiler "$Compilers.CXX" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines $Defines
}

function Build-Crypto([Hashtable] $Platform,
                      [string] $Assembler,
                      [string] $Compilers,
                      [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-crypto `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform Crypto) `
    -Platform $Platform `
    -Assembler $Assembler `
    -CCompiler "$Compilers.C" `
    -CXXCompiler "$Compilers.CXX" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      SwiftASN1_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ASN1);
    }
}

function Build-Collections([Hashtable] $Platform,
                           [string] $Compilers,
                           [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-collections `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform Collections) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      BUILD_SHARED_LIBS = "YES";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    }
}

function Build-ASN1([Hashtable] $Platform,
                    [string] $Compilers,
                    [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-asn1 `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform ASN1) `
    -Platform $Platform `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    }
}

function Build-Certificates([Hashtable] $Platform,
                            [string] $Compilers,
                            [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-certificates `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform Certificates) `
    -Platform $Platform `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      SwiftCrypto_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Crypto);
      SwiftASN1_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ASN1);
    }
}

function Build-PackageManager([Hashtable] $Platform,
                              [string] $Compilers,
                              [string]    $SwiftSDK,
                              [string]    $SwiftSyntax_DIR) {
  $SrcDir = if (Test-Path -Path "$SourceCache\swift-package-manager" -PathType Container) {
    "$SourceCache\swift-package-manager"
  } else {
    "$SourceCache\swiftpm"
  }

  Invoke-CMakeProject $BuildConfig `
    -Src $SrcDir `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform PackageManager) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      CMAKE_Swift_FLAGS = @("-DCRYPTO_v2");
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      SwiftSystem_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform System);
      SwiftSubprocess_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Subprocess);
      TSC_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ToolsSupportCore);
      LLBuild_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform LLBuild);
      ArgumentParser_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ArgumentParser);
      SwiftDriver_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Driver);
      SwiftBuild_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Build);
      SwiftToolsProtocols_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ToolsProtocols);
      SwiftCrypto_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Crypto);
      SwiftCollections_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Collections);
      SwiftASN1_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ASN1);
      SwiftCertificates_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Certificates);
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
      SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
      SQLite3_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
        "$(Get-ProjectBinaryCache $BuildConfig $Platform SQLite)\SQLite3.lib"
      } else {
        "$(Get-ProjectBinaryCache $BuildConfig $Platform SQLite)\libsqlite3.a"
      };
    }
}

function Build-PackageManagerRuntime([Hashtable] $Platform,
                                     [string] $Compilers,
                                     [string]    $SwiftSDK) {
  $SrcDir = if (Test-Path -Path "$SourceCache\swift-package-manager" -PathType Container) {
    "$SourceCache\swift-package-manager"
  } else {
    "$SourceCache\swiftpm"
  }

  Invoke-CMakeProject $BuildConfig `
    -Src $SrcDir\Sources\Runtimes `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform PackageManagerRuntime) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.GNUC" `
    -CXXCompiler "$Compilers.GNUCXX" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      SwiftPM_ENABLE_RUNTIME = "NO";
    }
}

function Build-Markdown([Hashtable] $Platform,
                        [string] $Compilers,
                        [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-markdown `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform Markdown) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      ArgumentParser_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ArgumentParser);
      "cmark-gfm_DIR" = "$($Platform.ToolchainInstallRoot)\usr\lib\cmake";
    }
}

function Build-Format([Hashtable] $Platform,
                      [string] $Compilers,
                      [string]    $SwiftSDK,
                      [string]    $SwiftSyntax_DIR) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-format `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform Format) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      BUILD_SHARED_LIBS = "YES";
      ArgumentParser_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ArgumentParser);
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
      SwiftMarkdown_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Markdown);
      "cmark-gfm_DIR" = "$($Platform.ToolchainInstallRoot)\usr\lib\cmake";
    }
}

function Build-LMDB([Hashtable] $Platform,
                    [string] $CCompiler) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-lmdb `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform LMDB) `
    -Platform $Platform `
    -CCompiler $CCompiler `
    -BuildTargets default
}

function Build-IndexStoreDB([Hashtable] $Platform,
                            [string] $Compilers,
                            [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\indexstore-db `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform IndexStoreDB) `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -CXXCompiler "$Compilers.CXX" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      CMAKE_C_FLAGS = @("-I$SwiftSDK\usr\include", "-I$SwiftSDK\usr\include\Block");
      CMAKE_CXX_FLAGS = @("-I$SwiftSDK\usr\include", "-I$SwiftSDK\usr\include\Block");
      LMDB_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform LMDB);
    }
}

function Build-SourceKitLSP([Hashtable] $Platform,
                            [string] $Compilers,
                            [string]    $SwiftSDK,
                            [string]    $SwiftSyntax_DIR) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\sourcekit-lsp `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform SourceKitLSP) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
      TSC_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ToolsSupportCore);
      LLBuild_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform LLBuild);
      ArgumentParser_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ArgumentParser);
      SwiftASN1_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ASN1);
      SwiftCrypto_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Crypto);
      SwiftCollections_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Collections);
      SwiftBuild_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Build);
      SwiftPM_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform PackageManager);
      LMDB_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform LMDB);
      IndexStoreDB_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform IndexStoreDB);
      SwiftToolsProtocols_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ToolsProtocols);
    }
}

function Build-BootstrapFoundationMacros([Hashtable] $Platform,
                                         [string] $SwiftCompiler,
                                         [string]    $SwiftSDK,
                                         [string]    $SwiftSyntax_DIR) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-foundation\Sources\FoundationMacros `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform BootstrapFoundationMacros) `
    -BuildTargets default `
    -Platform $Platform `
    -SwiftCompiler $SwiftCompiler `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
    }
}

function Build-BootstrapTestingMacros([Hashtable] $Platform,
                                      [string] $SwiftCompiler,
                                      [string]    $SwiftSDK,
                                      [string]    $SwiftSyntax_DIR) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-testing\Sources\TestingMacros `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform BootstrapTestingMacros) `
    -BuildTargets default `
    -Platform $Platform `
    -SwiftCompiler $SwiftCompiler `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
    }
}

function Build-TestingMacros([Hashtable] $Platform,
                             [string] $SwiftCompiler,
                             [string]    $SwiftSDK,
                             [string]    $SwiftSyntax_DIR,
                             [switch]    $ConfigureOnly) {
  $Bin = Get-ProjectBinaryCache $BuildConfig $Platform TestingMacros
  Invoke-CMakeConfigure $BuildConfig `
    -Src $SourceCache\swift-testing\Sources\TestingMacros `
    -Bin $Bin `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr"  `
    -Platform $Platform `
    -SwiftCompiler $SwiftCompiler `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
    }
  if (-not $ConfigureOnly) {
    Invoke-CMakeBuild $BuildConfig -Bin $Bin -Platform $Platform -BuildTargets @("install")
  }
}

function Build-Inspect([Hashtable] $Platform,
                       [string] $Compilers,
                       [string]    $SwiftSDK) {
  $Defines = @{
    CMAKE_Swift_COMPILATION_MODE = "wholemodule";
    CMAKE_Swift_FLAGS = @(
      "-Xcc", "-I$SwiftSDK\usr\include",
      "-Xcc", "-I$SwiftSDK\usr\lib\swift",
      "-Xcc", "-I$SwiftSDK\usr\include\swift\SwiftRemoteMirror",
      "-L$SwiftSDK\usr\lib\swift\$($Platform.OS.ToString())\$($Platform.Architecture.LLVMName)"
    );
    ArgumentParser_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ArgumentParser);
  }
  $Defines.SwiftOverlay_DIR = "$(Get-ProjectBinaryCache $BuildConfig $Platform DynamicOverlay)\cmake\SwiftOverlay"

  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift\tools\swift-inspect `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform SwiftInspect)`
    -InstallTo "$(Get-PlatformRoot $BuildConfig $Platform.OS)\Developer\Library\$(Get-ModuleTriple $BuildConfig $Platform)" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -CXXCompiler "$Compilers.CXX" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines $Defines
}

function Build-SymbolKit([Hashtable] $Platform,
                         [string] $Compilers,
                         [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-docc-symbolkit `
    -bin (Get-ProjectBinaryCache $BuildConfig $Platform SymbolKit) `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    }
}

function Build-DocC([Hashtable] $Platform,
                    [string] $Compilers,
                    [string]    $SwiftSDK) {
  Invoke-CMakeProject $BuildConfig `
    -Src $SourceCache\swift-docc `
    -Bin (Get-ProjectBinaryCache $BuildConfig $Platform DocC) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler "$Compilers.C" `
    -SwiftCompiler "$Compilers.Swift" `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      CMAKE_Swift_COMPILATION_MODE = "wholemodule";
      # https://gitlab.kitware.com/cmake/cmake/-/work_items/28041
      CMAKE_NINJA_FORCE_RESPONSE_FILE = "YES";
      BUILD_SHARED_LIBS = "YES";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      ArgumentParser_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ArgumentParser);
      SwiftASN1_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform ASN1);
      SwiftCrypto_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Crypto);
      SwiftMarkdown_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform Markdown);
      LMDB_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform LMDB);
      SymbolKit_DIR = (Get-ProjectCMakeModules $BuildConfig $Platform SymbolKit);
      "cmark-gfm_DIR" = "$($Platform.ToolchainInstallRoot)\usr\lib\cmake";
    }
}

#-------------------------------------------------------------------

# Runs the steps in $ActiveSteps, in order. With -ConfigureOnly, the steps,
# which are in $ConfigurableSteps, only configure their CMake projects.
function Invoke-Steps([switch] $ConfigureOnly) {
  if ($Mode -eq "Stage1") {
    # ── Build Tools ───────────────────────────────────────────────────────────
    if (Test-Step "BuildTools") {
      Measure-OperationTime $BuildPlatform Build-CMark { Build-CMark $BuildPlatform }
      Measure-OperationTime $BuildPlatform Build-BuildTools { Build-BuildTools $BuildPlatform }
      Measure-OperationTime $BuildPlatform Build-XML2 -SummaryVariant "Bootstrap" { Build-XML2 $BuildPlatform -CCompiler "Host.C" -CXXCompiler "Host.CXX" -Phase "Bootstrap" }
    }

    # ── Early Swift Driver ────────────────────────────────────────────────────
    if (Test-Step "EarlySwiftDriver") {
      Measure-OperationTime $BuildPlatform Build-SQLite -SummaryVariant "EarlySwiftDriver" { Build-SQLite $BuildPlatform -CCompiler "Host.C" -Phase EarlySwiftDriver }
      Measure-OperationTime $BuildPlatform Build-EarlySwiftDriver { Build-EarlySwiftDriver $BuildPlatform }
    }

    # ── Stage1 Compiler ───────────────────────────────────────────────────────
    if (Test-Step "Stage1") {
      Measure-OperationTime $BuildPlatform Build-Compilers -SummaryVariant "Stage1/Asserts" {
        Build-Compilers $BuildPlatform -Variant "Asserts" -Project Stage1Compilers `
          -CacheScript "$SourceCache\swift\cmake\caches\Windows-Bootstrap-Stage1-$($BuildPlatform.Architecture.LLVMName).cmake" `
          -Assembler "Host" `
          -CCompiler "Host.C" `
          -CXXCompiler "Host.CXX" `
          -SwiftCompiler "Pinned.Swift" `
          -SwiftSDK (Get-PinnedToolchainSDK $BuildConfig -OS $BuildPlatform.OS) `
          -ToolchainRoot (Get-ProjectToolchainRoot $BuildConfig $BuildPlatform Stage1Compilers) `
          -RuntimeLocation $Dependencies.PinnedToolchain.ToolsDir
      }

      # ── Bootstrap Macros ────────────────────────────────────────────────────
      Measure-OperationTime $BuildPlatform Build-BootstrapFoundationMacros {
        Build-BootstrapFoundationMacros $BuildPlatform `
          -SwiftCompiler "Pinned.Swift" `
          -SwiftSDK (Get-PinnedToolchainSDK $BuildConfig -OS $BuildPlatform.OS) `
          -SwiftSyntax_DIR (Get-ProjectCMakeModules $BuildConfig $BuildPlatform Stage1Compilers)
      }
      Measure-OperationTime $BuildPlatform Build-BootstrapTestingMacros {
        Build-BootstrapTestingMacros $BuildPlatform `
          -SwiftCompiler "Pinned.Swift" `
          -SwiftSDK (Get-PinnedToolchainSDK $BuildConfig -OS $BuildPlatform.OS) `
          -SwiftSyntax_DIR (Get-ProjectCMakeModules $BuildConfig $BuildPlatform Stage1Compilers)
      }
    }
  } elseif ($Mode -eq "Stage2") {
    # ── CMark ─────────────────────────────────────────────────────────────────
    # The compilers and the documentation tools use it.
    if (Test-Step "CMark") {
      Measure-OperationTime $HostPlatform Build-CMark { Build-CMark $HostPlatform }
    }

    # ── Stage2 Compiler ───────────────────────────────────────────────────────
    if (Test-Step "Compilers") {
      # Configuring the compilers checks libxml2, so it builds in any case.
      Measure-OperationTime $HostPlatform Build-XML2 -SummaryVariant "Compiler" { Build-XML2 $HostPlatform -CCompiler "Stage1.C" -CXXCompiler "Stage1.CXX" -Phase "Compiler" }

      Measure-OperationTime $HostPlatform Build-Compilers -SummaryVariant "Stage2/Asserts" {
        Build-Compilers $HostPlatform -Variant "Asserts" -Project Stage2Compilers `
          -Assembler "Stage1" `
          -CCompiler "Stage1.C" `
          -CXXCompiler "Stage1.CXX" `
          -SwiftCompiler "Stage1.Swift" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS) `
          -DispatchPackage (Get-ProjectCMakeModules $BuildConfig $HostPlatform DynamicCDispatch) `
          -ConfigureOnly:$ConfigureOnly
      }
    }

    # ── Stage2 Compiler Runtimes ──────────────────────────────────────────────
    if (Test-Step "CompilerRuntime") {
      foreach ($Build in $CompilerRuntimeBuilds) {
        Measure-OperationTime $Build Build-CompilerRuntime { Build-CompilerRuntime $Build -Assembler "Stage1" -Compilers "Stage1" }
      }
    }

    # ── Stage2 Compiler Macros ────────────────────────────────────────────────
    if (Test-Step "Macros") {
      Measure-OperationTime $HostPlatform Build-FoundationMacros {
        Build-FoundationMacros $HostPlatform `
          -SwiftCompiler "Stage1.Swift" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS) `
          -SwiftSyntax_DIR (Get-ProjectCMakeModules $BuildConfig $HostPlatform Stage2Compilers) `
          -ConfigureOnly:$ConfigureOnly
      }
      Measure-OperationTime $HostPlatform Build-TestingMacros {
        Build-TestingMacros $HostPlatform `
          -SwiftCompiler "Stage1.Swift" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS) `
          -SwiftSyntax_DIR (Get-ProjectCMakeModules $BuildConfig $HostPlatform Stage2Compilers) `
          -ConfigureOnly:$ConfigureOnly
      }
    }

    # ── Stage2 Toolchain ──────────────────────────────────────────────────────
    # The developer tools build with the Stage1 compilers. The ones of the Tools
    # step only need the SDK, so they can build at the same time as the Stage2
    # compilers. The others use the swift-syntax or the LLVM CMake modules of the
    # Stage2 build tree.
    if (Test-Step "Tools") {
      Measure-OperationTime $HostPlatform Build-SQLite { Build-SQLite $HostPlatform -CCompiler "Stage1.C" -Phase "" }
      Measure-OperationTime $HostPlatform Build-ToolsSupportCore {
        Build-ToolsSupportCore $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-LLBuild {
        Build-LLBuild $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-ArgumentParser {
        Build-ArgumentParser $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-ASN1 {
        Build-ASN1 $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-Crypto {
        Build-Crypto $HostPlatform `
          -Assembler "Stage1" `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-Collections {
        Build-Collections $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-Certificates {
        Build-Certificates $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-System {
        Build-System $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-Subprocess {
        Build-Subprocess $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-ToolsProtocols {
        Build-ToolsProtocols $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-Markdown {
        Build-Markdown $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-LMDB { Build-LMDB $HostPlatform -CCompiler "Stage1.C" }
      Measure-OperationTime $HostPlatform Build-IndexStoreDB {
        Build-IndexStoreDB $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-SymbolKit {
        Build-SymbolKit $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-DocC {
        Build-DocC $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-Inspect {
        Build-Inspect $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-PackageManagerRuntime {
        Build-PackageManagerRuntime $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-Driver {
        Build-Driver $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
      Measure-OperationTime $HostPlatform Build-Build {
        Build-Build $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS)
      }
    }

    if (Test-Step "Format") {
      Measure-OperationTime $HostPlatform Build-Format {
        Build-Format $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS) `
          -SwiftSyntax_DIR (Get-ProjectCMakeModules $BuildConfig $HostPlatform Stage2Compilers)
      }
    }

    if (Test-Step "PackageManager") {
      # swift-driver builds again with makeOptions, which the Tools step skips.
      Measure-OperationTime $HostPlatform Build-Driver -SummaryVariant "makeOptions" {
        Build-Driver $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS) `
          -LLVM_DIR "$(Get-ProjectBinaryCache $BuildConfig $HostPlatform Stage2Compilers)\lib\cmake\llvm" `
          -Clang_DIR "$(Get-ProjectBinaryCache $BuildConfig $HostPlatform Stage2Compilers)\lib\cmake\clang" `
          -Swift_DIR "$(Get-ProjectBinaryCache $BuildConfig $HostPlatform Stage2Compilers)\tools\swift\lib\cmake\swift"
      }
      Measure-OperationTime $HostPlatform Build-PackageManager {
        Build-PackageManager $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS) `
          -SwiftSyntax_DIR (Get-ProjectCMakeModules $BuildConfig $HostPlatform Stage2Compilers)
      }
      Measure-OperationTime $HostPlatform Build-SourceKitLSP {
        Build-SourceKitLSP $HostPlatform `
          -Compilers "Stage1" `
          -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS) `
          -SwiftSyntax_DIR (Get-ProjectCMakeModules $BuildConfig $HostPlatform Stage2Compilers)
      }
    }
  } else {
    # ── Stage2 NoAsserts Compiler ─────────────────────────────────────────────
    Measure-OperationTime $HostPlatform Build-Compilers -SummaryVariant "Stage2/NoAsserts" {
      Build-Compilers $HostPlatform -Variant "NoAsserts" -Project Stage2CompilersNoAsserts `
        -Assembler "Stage1" `
        -CCompiler "Stage1.C" `
        -CXXCompiler "Stage1.CXX" `
        -SwiftCompiler "Stage1.Swift" `
        -SwiftSDK (Get-SwiftSDK $BuildConfig -OS $HostPlatform.OS) `
        -DispatchPackage (Get-ProjectCMakeModules $BuildConfig $HostPlatform DynamicCDispatch)
    }


    # Only compilers have NoAsserts enabled. Copy the rest of the Toolchain binaries from the Asserts output
    # Use robocopy for efficient copying
    #   /E : Copies subdirectories, including empty ones.
    #   /XC: Excludes existing files with the same timestamp but different file sizes.
    #   /XN: Excludes existing files that are newer than the copy in the source directory.
    #   /XO: Excludes existing files that are older than the copy in the source directory.
    #   /NFL: Do not list copied files in output
    #   /NDL: Do not list directories in output
    #   /NJH: Do not write a job header
    #   /NC: Do not write file classes
    #   /NS: Do not write file sizes
    #   /NP: Do not show progress indicator
    & robocopy $HostPlatform.ToolchainInstallRoot $HostPlatform.NoAssertsToolchainInstallRoot /E /XC /XN /XO /NS /NC /NFL /NDL /NJH
    # robocopy reports copied files with exit codes below 8.
    if ($LastExitCode -ge 8) {
      throw "robocopy failed with exit code $LastExitCode"
    }
    $global:LASTEXITCODE = 0
  }
}

try {

# The projects of -ConfigureSteps are configured first, then -Steps run, all of
# the steps by default.
if ($ConfigureSteps) {
  $ActiveSteps = $ConfigureSteps
  Invoke-Steps -ConfigureOnly
}
if ($Steps -or -not $ConfigureSteps) {
  $ActiveSteps = if ($Steps) { $Steps } else { $KnownSteps }
  Invoke-Steps
}

} catch {
  Write-BuildError $_
  exit 1
} finally {
  Write-BuildTimings "$BinaryCache\build-timings-BuildToolchain-$Mode$(if ($ConfigureSteps -and -not $Steps) { "-Configure-$($ConfigureSteps -join "-")" })$(if ($Steps) { "-$($Steps -join "-")" }).json"
}
