# Copyright 2020 Saleem Abdulrasool <compnerd@compnerd.org>
# Copyright 2023 Tristan Labelle <tristan@thebrowser.company>

<#
.SYNOPSIS
Builds the Swift toolchain, installers, and optionally runs tests.

.DESCRIPTION
This script performs various steps associated with building the Swift toolchain:

- Builds the redistributable, SDK, devtools and toolchain binaries and files
- Builds the msi's and installer executable
- Creates a mock installation under S:\Program Files and S:\Library for local toolchain use
- Optionally runs tests for supported projects
- Optionally stages build artifacts for CI

.PARAMETER SourceCache
The path to a directory where projects contributing to the Swift toolchain have
been cloned.
Default: 'S:\SourceCache'

.PARAMETER BinaryCache
The path to a directory where to write build system files and outputs.
Default: 'S:\b'

.PARAMETER ArtifactCache
The path to a directory containing downloaded build artifacts that can be
shared by multiple build trees.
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

.PARAMETER Stage
The path to a directory where built msi's and the installer executable should be
staged (for CI). Leave empty for local development builds.

.PARAMETER PinnedBuild
The pinned bootstrap Swift toolchain used to build the Swift components with.

.PARAMETER PinnedSHA256
The SHA256 for the pinned toolchain.

.PARAMETER EnableCaching
Enable build caching using LLVM CAS to speed up rebuilds.

.PARAMETER IncludeSBoM
Include Software Bill of Materials generation using syft. Used for compliance
tracking.

.PARAMETER DownloadRetryCount
The number of attempts to make when downloading a dependency before giving up.
Default: 3

.PARAMETER ArtifactLockTimeoutSeconds
The maximum time to wait for another process to release an artifact lock.
Default: 1800

.PARAMETER ProductVersion
The product version to be used when building the installer. Supports semantic
version strings (e.g., "1.0.0"). Default: "0.0.0"

.PARAMETER WindowsSxSAssemblyPublicKeyToken
The public key token to embed in Windows side-by-side assembly manifests.
This is identity metadata only; it does not sign binaries or catalogs.
Default: "0000000000000000"

.PARAMETER ToolchainIdentifier
The toolchain version identifier for the toolchain being built.
Default: Uses TOOLCHAIN_VERSION environment variable or "$USERNAME.development"

.PARAMETER HostArchName
The architecture where the toolchain will execute. Automatically detected from
system.  Valid values: AMD64, ARM64

.PARAMETER DebugInfo
Include debug information in the builds. Useful for debugging the toolchain
itself.
Note: This significantly increases build time and disk usage.

.PARAMETER Android
Build Android SDKs. Requires Android NDK to be available.

.PARAMETER AndroidNDKVersion
The version number of the Android NDK to be used.
Format: r{number}[{letter}][-revision-suffix] (e.g., r28c or r30-beta2)
Default: "r30"

.PARAMETER AndroidAPILevel
The API Level to target when building the Android SDKs. Must be between 21 and 36.
Default: 23

.PARAMETER AndroidSDKArchitectures
An array of architectures for which the Android Swift SDK should be built.
Default: @("aarch64", "armv7", "i686", "x86_64")

.PARAMETER Windows
Build Windows SDKs.

.PARAMETER WinSDKVersion
The version number of the Windows SDK to be used.
Overrides the value resolved by the Visual Studio command prompt.
If no such Windows SDK is installed, it will be downloaded from nuget.

.PARAMETER WindowsSDKArchitectures
An array of architectures for which the Windows Swift SDK should be built.
Default: @("X64","X86","ARM64")

.PARAMETER Clean
Remove selected build outputs before building.

.PARAMETER Toolchain
The parts of the toolchain to build, in this order:
- Bootstrap: the tools that the build uses, the Stage1 compilers, and the SDK of
  the host, which the rest of the toolchain is built against.
- Compilers: the Stage2 compilers.
- Tools: the developer tools that only need the Stage1 compilers and the SDK of
  the host.
- Finish: what needs the Stage2 compilers or the tools: the compiler runtime, the
  macros, the makeOptions tool of swift-driver, SwiftPM, swift-format and
  SourceKit-LSP, then the binding of the executables of the toolchain to the
  runtime.
Stage2 is Compilers, Tools and Finish. All (the default) builds every part, and
Skip none of them, for example to run tests with a toolchain that is built.
$true and $false are All and Skip. The runs that build some of the parts only
build the compiler runtime of the SDKs of -Windows and -Android, and not these
SDKs, which build with All or Skip. BuildMulti.ps1 builds Compilers and Tools
at the same time, in separate runs of this script.

.PARAMETER Package
Build the MSI installers and packaging.

.PARAMETER Test
An array of names of projects to run tests for. Use '*' to run all tests.
Available tests: lld, lldb, lldb-swift, swift, dispatch, foundation, xctest, swift-format, sourcekit-lsp
Use 'swift-prepare' to configure and build everything the Swift test suite needs, without running it
(for example, so that utils\run-test.cmd can be used afterwards). It is not included in '*'.

.PARAMETER TestPhase
What -Test does with the test suites of the compilers (clang, lld, lldb,
lldb-swift, llvm and swift): Build builds what they need, Run runs them without
building them, and All (the default) does both. The suites of the compilers
share the Stage2 build tree, so BuildMulti.ps1 builds what they need once, then
runs them at the same time in separate runs of this script. The other test
suites build and run in their own build trees, with All and Run.

.PARAMETER IncludeDS2
Include the ds2 remote debug server in the SDK.
This component is currently only supported in Android builds.

.PARAMETER IncludeNoAsserts
Build and include the no-assert toolchain variant in the output.

.PARAMETER Summary
Display a build time summary at the end of the build. Helpful for performance analysis.

.PARAMETER Trace
Write the build timings to build-timings.json in the Stage directory (or BinaryCache
if Stage is empty) in the Chrome Trace Event format, which can be viewed in
https://ui.perfetto.dev or chrome://tracing.

.EXAMPLE
PS> .\Build.ps1

.EXAMPLE
PS> .\Build.ps1 -WindowsSDKArchitectures x64 -ProductVersion 1.2.3 -Test foundation,xctest
#>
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

  # (Pinned) Bootstrap Toolchain
  [string] $PinnedBuild = "",
  [ValidatePattern("^([A-Fa-f0-9]{64}|)$")]
  [string] $PinnedSHA256 = "",
  [string] $PinnedVersion = "",

  # Build Caching
  [switch] $EnableCaching,

  # SBoM Support
  [switch] $IncludeSBoM = $false,
  [string] $SyftVersion = "1.40.0",

  # CMake
  [string] $CMakeVersion = "4.4.1",

  # Ninja
  [string] $NinjaVersion = "1.13.2",

  # Dependency Download Retries
  [ValidateRange(1, [int]::MaxValue)]
  [int] $DownloadRetryCount = 3,

  # Artifact Lock Timeout
  [ValidateRange(1, [int]::MaxValue)]
  [int] $ArtifactLockTimeoutSeconds = 1800,

  # Dependencies
  [ValidatePattern('^\d+(\.\d+)*$')]
  [string] $PythonVersion = "3.10.1",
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
  [ValidatePattern("^r(?:[1-9]|[1-9][0-9])(?:[a-z])?(-beta[1-9])?$")]
  [string] $AndroidNDKVersion = "r30",
  [ValidateRange(21, 36)]
  [int] $AndroidAPILevel = 23,
  [string[]] $AndroidSDKArchitectures = @("aarch64", "armv7", "i686", "x86_64"),
  [ValidateSet("dynamic", "static")]
  [string[]] $AndroidSDKLinkModes = @("dynamic", "static"),

  # Windows SDK Options
  [switch] $Windows = $false,
  [ValidatePattern("^\d+\.\d+\.\d+(?:-\w+)?")]
  [string] $WinSDKVersion = "",
  [string[]] $WindowsSDKArchitectures = @("X64","X86","Arm64"),
  [ValidateSet("dynamic", "static")]
  [string[]] $WindowsSDKLinkModes = @("dynamic", "static"),

  # Build Phases
  [object] $Toolchain = "All",
  [switch] $Package = $false,

  # Incremental Build Support
  [switch] $Clean,
  [string[]] $Test = @(),
  [ValidateSet("All", "Build", "Run")]
  [string] $TestPhase = "All",

  [switch] $IncludeDS2 = $false,
  [ValidateSet("none", "full", "thin")]
  [string] $LTO = "none",
  [switch] $IncludeNoAsserts = $false,
  [ValidateSet("debug", "release")]
  [string] $FoundationTestConfiguration = "debug",

  [switch] $Summary,
  [switch] $Trace
)

## Prepare the build environment.

$ErrorActionPreference = "Stop"
Set-StrictMode -Version 3.0
$WindowsSxSAssemblyPublicKeyToken = $WindowsSxSAssemblyPublicKeyToken.ToLowerInvariant()
# Share Clang modules across build phases without using the per-user cache.
$ModuleCache = "$BinaryCache\ModuleCache"
$env:CLANG_MODULE_CACHE_PATH = $ModuleCache

# Avoid being run in a "Developer" shell since this script launches its own sub-shells targeting
# different architectures, and these variables cause confusion.
if ($env:VSCMD_ARG_HOST_ARCH -or $env:VSCMD_ARG_TGT_ARCH) {
  throw "At least one of VSCMD_ARG_HOST_ARCH and VSCMD_ARG_TGT_ARCH is set, which is incompatible with this script. Likely need to run outside of a Developer shell."
}

# Prevent elsewhere-installed swift modules from confusing our builds.
$env:SDKROOT = ""

$CustomWinSDKRoot = $null # Overwritten if we download a Windows SDK from nuget

# Avoid $env:ProgramFiles in case this script is running as x86
$UnixToolsBinDir = "$env:SystemDrive\Program Files\Git\usr\bin"

## Cleanup build arguments.

# Validate that if one is set all are set.
if (($PinnedBuild -or $PinnedSHA256 -or $PinnedVersion) -and -not ($PinnedBuild -and $PinnedSHA256 -and $PinnedVersion)) {
  throw "If any of PinnedBuild, PinnedSHA256, or PinnedVersion is set, all three must be set."
}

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

# -Toolchain was a switch, so $true and $false still work.
$AllToolchainPhases = @("Bootstrap", "Compilers", "Tools", "Finish")
$ToolchainPhases = @(switch -Regex ("$Toolchain") {
  '^(\$?true|All)$' { $AllToolchainPhases }
  '^Stage2$' { @("Compilers", "Tools", "Finish") }
  '^(Bootstrap|Compilers|Tools|Finish)$' { $Matches[1] }
  '^(\$?false|Skip)$' { }
  default { throw "Unknown -Toolchain '$Toolchain', expected All, Bootstrap, Stage2, Compilers, Tools, Finish or Skip" }
})
$BuildSDKs = (-not $ToolchainPhases) -or ($ToolchainPhases.Count -eq $AllToolchainPhases.Count)

## Declare static build and build tool parameters.

$DefaultPinned = @{
  AMD64 = @{
    PinnedBuild = "https://download.swift.org/swift-6.4.x-branch/windows10/swift-6.4.x-DEVELOPMENT-SNAPSHOT-2026-11-09-a/swift-6.4.x-DEVELOPMENT-SNAPSHOT-2026-11-09-a-windows10.exe";
    PinnedSHA256 = "23FC57903FADFF78F6AC89BACFB1EBD79A48274B0DBAD4D705A4A700CD825E52";
    PinnedVersion = "6.4.0";
  };
  ARM64 = @{
    PinnedBuild = "https://download.swift.org/swift-6.4.x-branch/windows10-arm64/swift-6.4.x-DEVELOPMENT-SNAPSHOT-2026-11-09-a/swift-6.4.x-DEVELOPMENT-SNAPSHOT-2026-11-09-a-windows10-arm64.exe"
    PinnedSHA256 = "B3A93EA91AE9FB46F31435B92BF394EE4534161F76EA8E9FE1AB9F21784D1F05";
    PinnedVersion = "6.4.0";
  };
}

enum OS {
  Windows
  Android
}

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

$WiX = @{
  Version = "7.0.0";
  EulaIdentifier = "wix7";
  URL = "https://www.nuget.org/api/v2/package/wix/7.0.0";
  SHA256 = "7f992e57c356dcbda2ea961bf3b348e1bd7d31d96795be4ac391e04cf140536d";
  Path = [IO.Path]::Combine("$ArtifactCache\WiX-7.0.0", "tools", "net8.0", "any");
}

$DotNetRuntime = @{
  Version = "8.0.27";
  Runtimes = @{
    AMD64 = @{
      RuntimeIdentifier = "win-x64";
      URL = "https://builds.dotnet.microsoft.com/dotnet/Runtime/8.0.27/dotnet-runtime-8.0.27-win-x64.zip";
      SHA256 = "0708AEAB018AB9C2BFAAC248AD2F3A2A1046913D96CB9A0A904A107C4CE4A813";
    };
    ARM64 = @{
      RuntimeIdentifier = "win-arm64";
      URL = "https://builds.dotnet.microsoft.com/dotnet/Runtime/8.0.27/dotnet-runtime-8.0.27-win-arm64.zip";
      SHA256 = "6FFBD29E58B71AB1EE7DD02741C420AF172D27A3963098D57F6FE8887FC7BEBF";
    };
  };
}

$KnownPythons = @{
  "3.9.10" = @{
    AMD64 = @{
      URL = "https://www.nuget.org/api/v2/package/python/3.9.10";
      SHA256 = "ac43b491e9488ac926ed31c5594f0c9409a21ecbaf99dc7a93f8c7b24cf85867";
    };
    ARM64 = @{
      URL = "https://www.nuget.org/api/v2/package/pythonarm64/3.9.10";
      SHA256 = "429ada77e7f30e4bd8ff22953a1f35f98b2728e84c9b1d006712561785641f69";
    };
  };
  "3.10.1" = @{
    AMD64 = @{
      URL = "https://www.nuget.org/api/v2/package/python/3.10.1";
      SHA256 = "987a0e446d68900f58297bc47dc7a235ee4640a49dace58bc9f573797d3a8b33";
    };
    AMD64_Embedded = @{
      URL = "https://www.python.org/ftp/python/3.10.1/python-3.10.1-embed-amd64.zip";
      SHA256 = "502670dcdff0083847abf6a33f30be666594e7e5201cd6fccd4a523b577403de";
    };
    ARM64 = @{
      URL = "https://www.nuget.org/api/v2/package/pythonarm64/3.10.1";
      SHA256 = "16becfccedf1269ff0b8695a13c64fac2102a524d66cecf69a8f9229a43b10d3";
    };
    ARM64_Embedded = @{
      URL = "https://www.python.org/ftp/python/3.10.1/python-3.10.1-embed-arm64.zip";
      SHA256 = "1f9e215fe4e8f22a8e8fba1859efb1426437044fb3103ce85794630e3b511bc2";
    };
  };
}

$PythonModules = @{
  # One SHA256 per architecture. Most modules are pinned to an architecture
  # independent source distribution and have the same hashes.
  "packaging" = @{
    Version = "24.1";
    SHA256 = @{
      AMD64 = "026ed72c8ed3fcce5bf8950572258698927fd1dbda10a5e981cdf0ac37f4f002";
      ARM64 = "026ed72c8ed3fcce5bf8950572258698927fd1dbda10a5e981cdf0ac37f4f002";
    };
    Dependencies = @();
  };
  "setuptools" = @{
    Version = "75.1.0";
    SHA256 = @{
      AMD64 = "d59a21b17a275fb872a9c3dae73963160ae079f1049ed956880cd7c09b120538";
      ARM64 = "d59a21b17a275fb872a9c3dae73963160ae079f1049ed956880cd7c09b120538";
    };
    Dependencies = @();
  };
  "psutil" = @{
    Version = "6.1.0";
    SHA256 = @{
      AMD64 = "a8fb3752b491d246034fa4d279ff076501588ce8cbcdbb62c32fd7a377d996be";
      ARM64 = "353815f59a7f64cdaca1c0307ee13558a0512f6db064e92fe833784f08539c7a";
    };
    Dependencies = @();
  };
  "cryptography" = @{
    Version = "46.0.3";
    SHA256 = @{
      AMD64 = "416260257577718c05135c55958b674000baef9a1c7d9e8f306ec60d71db850f";
      ARM64 = "d89c3468de4cdc4f08a57e214384d0471911a3830fcdaf7a8cc587e42a866372";
    };
    Dependencies = @("cffi", "pycparser", "typing_extensions");
  };
  "cffi" = @{
    Version = "2.0.0";
    # There is no cp310 win_arm64 wheel; ARM64 builds from the sdist.
    SHA256 = @{
      AMD64 = "b18a3ed7d5b3bd8d9ef7a8cb226502c6bf8308df1525e1cc676c3680e7176739";
      ARM64 = "44d1b5909021139fe36001ae048dbdde8214afa20200eda0f64c068cac5d5529";
    };
    Dependencies = @();
  };
  "pycparser" = @{
    Version = "2.23";
    SHA256 = @{
      AMD64 = "e5c6e8d3fbad53479cab09ac03729e0a9faf2bee3db8208a550daf5af81a5934";
      ARM64 = "e5c6e8d3fbad53479cab09ac03729e0a9faf2bee3db8208a550daf5af81a5934";
    };
    Dependencies = @();
  };
  "typing_extensions" = @{
    Version = "4.15.0";
    SHA256 = @{
      AMD64 = "f0fa19c6845758ab08074a0cfa8b7aecb71c999ca73d62883bc25cc018c4e548";
      ARM64 = "f0fa19c6845758ab08074a0cfa8b7aecb71c999ca73d62883bc25cc018c4e548";
    };
    Dependencies = @();
  };
  "argparse" = @{
    Version = "1.4.0";
    SHA256 = @{
      AMD64 = "c31647edb69fd3d465a847ea3157d37bed1f95f19760b11a47aa91c04b666314";
      ARM64 = "c31647edb69fd3d465a847ea3157d37bed1f95f19760b11a47aa91c04b666314";
    };
    Dependencies = @();
  };
  "six" = @{
    Version = "1.17.0";
    SHA256 = @{
      AMD64 = "4721f391ed90541fddacab5acf947aa0d3dc7d27b2e1e8eda2be8970586c3274";
      ARM64 = "4721f391ed90541fddacab5acf947aa0d3dc7d27b2e1e8eda2be8970586c3274";
    };
    Dependencies = @();
  };
  "traceback2" = @{
    Version = "1.4.0";
    SHA256 = @{
      AMD64 = "8253cebec4b19094d67cc5ed5af99bf1dba1285292226e98a31929f87a5d6b23";
      ARM64 = "8253cebec4b19094d67cc5ed5af99bf1dba1285292226e98a31929f87a5d6b23";
    };
    Dependencies = @();
  };
  "linecache2" = @{
    Version = "1.0.0";
    SHA256 = @{
      AMD64 = "e78be9c0a0dfcbac712fe04fbf92b96cddae80b1b842f24248214c8496f006ef";
      ARM64 = "e78be9c0a0dfcbac712fe04fbf92b96cddae80b1b842f24248214c8496f006ef";
    };
    Dependencies = @();
  };
}

$KnownNDKs = @{
  r27d = @{
    URL = "https://dl.google.com/android/repository/android-ndk-r27d-windows.zip"
    SHA256 = "82094f53e66a76b6a9ec4fc35a5076091a92de3b91d13c5d4a7cfdb226304c59"
    ClangVersion = 18
  }
  r28c = @{
    URL = "https://dl.google.com/android/repository/android-ndk-r28c-windows.zip"
    SHA256 = "6bec98ac2354d8a919760889a1a41d020132e5e8cfa1b1fe51610a72c36a466b"
    ClangVersion = 19
  }
  r30 = @{
    URL = "https://dl.google.com/android/repository/android-ndk-r30-windows.zip"
    SHA256 = "b830098aaf18b67a42eb831c404e15e5f2990a474f054ac145b0bc957ac6d729"
    ClangVersion = 21
  }
}

$WinFlexBison = @{
  Version = "2.5.25"
  URL = "https://github.com/lexxmark/winflexbison/releases/download/v2.5.25/win_flex_bison-2.5.25.zip"
  SHA256 = "8D324B62BE33604B2C45AD1DD34AB93D722534448F55A16CA7292DE32B6AC135"
}

$KnownSyft = @{
  "1.29.1" = @{
    AMD64 = @{
      Artifact = "syft-1.29.1-windows-amd64"
      URL = "https://github.com/anchore/syft/releases/download/v1.29.1/syft_1.29.1_windows_amd64.zip"
      SHA256 = "3C67CD9AF40CDCC7FFCE041C8349B4A77F33810184820C05DF23440C8E0AA1D7"
      Path = [IO.Path]::Combine("$ArtifactCache\syft-1.29.1-windows-amd64", "syft.exe")
    }
  };
  "1.40.0" = @{
    AMD64 = @{
      Artifact = "syft-1.40.0-windows-amd64"
      URL = "https://github.com/anchore/syft/releases/download/v1.40.0/syft_1.40.0_windows_amd64.zip"
      SHA256 = "3F4021EC098B4BCBAF19BBA7028CF7704FEF12936970778CEC3C6D669B740E6D"
      Path = [IO.Path]::Combine("$ArtifactCache\syft-1.40.0-windows-amd64", "syft.exe")
    };
    ARM64 = @{
      Artifact = "syft-1.40.0-windows-arm64"
      URL = "https://github.com/anchore/syft/releases/download/v1.40.0/syft_1.40.0_windows_arm64.zip"
      SHA256 = "CE7129DBCC39809542C9BC5032B179131DFEE72C68C5B3741E3270A3D9ED46E4"
      Path = [IO.Path]::Combine("$ArtifactCache\syft-1.40.0-windows-arm64", "syft.exe")
    };
  }
}

$KnownCMakes = @{
  "4.4.1" = @{
    AMD64 = @{
      Artifact = "cmake-4.4.1-windows-amd64"
      URL = "https://github.com/Kitware/CMake/releases/download/v4.4.1/cmake-4.4.1-windows-x86_64.zip"
      SHA256 = "091919E1CDE162B69D2D5E0F3B1F5670C973E72133F78126FBB18042947D6F19"
      FileName = "cmake-4.4.1-windows-x86_64.zip"
      CMakeRoot = [IO.Path]::Combine("$ArtifactCache", "cmake-4.4.1-windows-amd64", "cmake-4.4.1-windows-x86_64", "share", "cmake-4.4")
      Path = [IO.Path]::Combine("$ArtifactCache", "cmake-4.4.1-windows-amd64", "cmake-4.4.1-windows-x86_64", "bin", "cmake.exe")
    };
    ARM64 = @{
      Artifact = "cmake-4.4.1-windows-arm64"
      URL = "https://github.com/Kitware/CMake/releases/download/v4.4.1/cmake-4.4.1-windows-arm64.zip"
      SHA256 = "DC59D9F377F891B8DA42EDE22F53717034A9D093092FCEAF6297FEEEC6AFBA29"
      FileName = "cmake-4.4.1-windows-arm64.zip"
      CMakeRoot = [IO.Path]::Combine("$ArtifactCache", "cmake-4.4.1-windows-arm64", "cmake-4.4.1-windows-arm64", "share", "cmake-4.4")
      Path = [IO.Path]::Combine("$ArtifactCache", "cmake-4.4.1-windows-arm64", "cmake-4.4.1-windows-arm64", "bin", "cmake.exe")
    };
  }
}

$KnownNinjas = @{
  "1.13.2" = @{
    AMD64 = @{
      Artifact = "ninja-1.13.2-windows-amd64"
      URL = "https://github.com/ninja-build/ninja/releases/download/v1.13.2/ninja-win.zip"
      SHA256 = "07FC8261B42B20E71D1720B39068C2E14FFCEE6396B76FB7A795FB460B78DC65"
      FileName = "ninja-win.zip"
      Path = [IO.Path]::Combine("$ArtifactCache", "ninja-1.13.2-windows-amd64", "ninja.exe")
    };
    ARM64 = @{
      Artifact = "ninja-1.13.2-windows-arm64"
      URL = "https://github.com/ninja-build/ninja/releases/download/v1.13.2/ninja-winarm64.zip"
      SHA256 = "E52F0BDEF9DFB1003229DBD6508A508C4073FD017247002ADC66E5E806CB0391"
      FileName = "ninja-winarm64.zip"
      Path = [IO.Path]::Combine("$ArtifactCache", "ninja-1.13.2-windows-arm64", "ninja.exe")
    };
  }
}

$BuildArchName = if ($env:PROCESSOR_ARCHITEW6432) { $env:PROCESSOR_ARCHITEW6432 } else { $env:PROCESSOR_ARCHITECTURE }
# TODO: Support other cross-compilation scenarios.
$BuildOS = [OS]::Windows
$HostOS = [OS]::Windows

$vswhere = "${env:ProgramFiles(x86)}\Microsoft Visual Studio\Installer\vswhere.exe"
$VSInstallRoot = & $vswhere -nologo -latest -products "*" -all -prerelease -property installationPath
$msbuild = "$VSInstallRoot\MSBuild\Current\Bin\$BuildArchName\MSBuild.exe"

$NugetRoot = "$ArtifactCache\nuget"

## Select and prepare build tools, platforms, parameters, etc.

if (-not $PinnedBuild) {
  if (-not $DefaultPinned.ContainsKey($BuildArchName)) {
    throw "Default pinned toolchain definition does not contain an entry for '$BuildArchName'."
  }
  $PinnedBuild = $DefaultPinned[$BuildArchName].PinnedBuild
  $PinnedSHA256 = $DefaultPinned[$BuildArchName].PinnedSHA256
  $PinnedVersion = $DefaultPinned[$BuildArchName].PinnedVersion
}

$PinnedToolchain = [IO.Path]::GetFileNameWithoutExtension($PinnedBuild)
# Use a shorter name in paths to avoid going over the path length limit.
$ToolchainVersionIdentifier = $PinnedToolchain -replace 'swift-(.+?)-windows10.*', '$1'

if ($EnableCaching) {
  $UseHostToolchain = $false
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

$IsCrossCompiling = $HostArchName -ne $BuildArchName

if ($Android -and ($HostPlatform -ne $KnownPlatforms["WindowsX64"])) {
  throw "Unsupported host architecture for building android SDKs"
}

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

## Helpers for logging and timing build steps.

# Avoid New-Object: enumerating its [psobject]-wrapped List[object] throws
# "Argument types do not match", see https://github.com/PowerShell/PowerShell/issues/27558
$TimingData = [System.Collections.Generic.List[System.Object]]::new()
$CurrentOperation = $null
$BuildStopwatch = [Diagnostics.Stopwatch]::StartNew()
$RecordTimings = $Summary -or $Trace
$BuildStartTime = [DateTime]::UtcNow
$ExternalTraceEvents = [System.Collections.Generic.List[System.Object]]::new()

if ($RecordTimings) {
  Add-Type -Namespace Win32 -Name Kernel32 -MemberDefinition @"
[DllImport("kernel32.dll")]
public static extern bool GetSystemTimes(out long lpIdleTime, out long lpKernelTime, out long lpUserTime);
"@
}

# Returns the time all processors have spent busy and idle since boot.
function Get-ProcessorTimes {
  $IdleTime = $KernelTime = $UserTime = [long] 0
  $null = [Win32.Kernel32]::GetSystemTimes([ref] $IdleTime, [ref] $KernelTime, [ref] $UserTime)
  # The kernel time includes the idle time.
  return @{ Busy = $KernelTime + $UserTime - $IdleTime; Idle = $IdleTime }
}

$BuildStartProcessorTimes = if ($RecordTimings) { Get-ProcessorTimes } else { $null }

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

function Record-OperationTime {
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

function Flatten-TimingEntry {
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
    Flatten-TimingEntry $Child $TotalTime ($Depth + 1)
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
    Flatten-TimingEntry $RootEntry $TotalTime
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
        Variant = $Entry.Variant
        CPU = [math]::Round($Entry.CPU, 2)
      }
    }
  }

  $Metadata = @(
    [ordered]@{ name = "process_name"; ph = "M"; pid = 0; args = @{ name = "build.ps1" } },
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
  try {
    Invoke-IsolatingEnvVars {
      # lit parses LIT_OPTS with shlex, quote the path to preserve backslashes.
      # Several lit invocations can run concurrently, have each write its own file.
      $env:LIT_OPTS = "$env:LIT_OPTS --time-trace-output='$Directory\lit.json' --use-unique-output-file-name".Trim()
      & $ScriptBlock
    }
  } finally {
    Import-LitTimeTraces $Directory
  }
}

function Get-AndroidNDK {
  $NDK = $KnownNDKs[$AndroidNDKVersion]
  if (-not $NDK) { throw "Unsupported Android NDK version" }
  return $NDK
}

function Get-AndroidNDKPath {
  return Join-Path -Path $ArtifactCache -ChildPath "android-ndk-$AndroidNDKVersion"
}

function Get-FlexExecutable {
  return Join-Path -Path $ArtifactCache -ChildPath "win_flex_bison-$($WinFlexBison.Version)\win_flex.exe"
}

function Get-BisonExecutable {
  return Join-Path -Path $ArtifactCache -ChildPath "win_flex_bison-$($WinFlexBison.Version)\win_bison.exe"
}

function Get-PythonPath([Hashtable] $Platform) {
  return [IO.Path]::Combine("$ArtifactCache\", "Python$($Platform.Architecture.CMakeName)-$PythonVersion")
}

function Get-EmbeddedPythonPath([Hashtable] $Platform) {
  return [IO.Path]::Combine("$ArtifactCache\", "EmbeddedPython$($Platform.Architecture.CMakeName)-$PythonVersion")
}

function Get-PythonExecutable {
  return [IO.Path]::Combine((Get-PythonPath $BuildPlatform), "tools", "python.exe")
}

function Get-EmbeddedPythonInstallDir() {
  return [IO.Path]::Combine("$BuildRoot\", "Program Files", "Swift", "Python-$PythonVersion")
}

function Get-Syft {
  return $KnownSyft[$SyftVersion][$BuildArchName]
}

function Get-CMake {
  return $KnownCMakes[$CMakeVersion][$BuildArchName]
}

function Get-Ninja {
  return $KnownNinjas[$NinjaVersion][$BuildArchName]
}

function Get-InstallDir([Hashtable] $Platform) {
  if ($Platform -eq $HostPlatform) {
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

function Get-WindowsRuntimeInstallRoot([Hashtable] $Platform) {
  return [IO.Path]::Combine((Get-InstallDir $Platform), "Runtimes", $ProductVersion)
}

function Get-WindowsRuntimeBin([Hashtable] $Platform) {
  return [IO.Path]::Combine((Get-WindowsRuntimeInstallRoot $Platform), "usr", "bin")
}

function Get-WindowsRuntimeLibexec([Hashtable] $Platform) {
  return [IO.Path]::Combine((Get-WindowsRuntimeInstallRoot $Platform), "usr", "libexec")
}

# For dev productivity, install the host toolchain directly using CMake.
# This allows iterating on the toolchain using ninja builds.
$HostPlatform.ToolchainInstallRoot = "$(Get-InstallDir $HostPlatform)\Toolchains\$ProductVersion+Asserts"
$HostPlatform.NoAssertsToolchainInstallRoot = "$(Get-InstallDir $HostPlatform)\Toolchains\$ProductVersion+NoAsserts"
$BuildPlatform.ToolchainInstallRoot = "$(Get-InstallDir $BuildPlatform)\Toolchains\$ProductVersion+Asserts"
$BuildPlatform.NoAssertsToolchainInstallRoot = "$(Get-InstallDir $BuildPlatform)\Toolchains\$ProductVersion+NoAsserts"

# Build functions
function Invoke-BuildStep {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position=0, Mandatory)]
    [string] $Name,
    [Parameter(Position=1, Mandatory)]
    [Hashtable] $Platform,
    [Parameter(ValueFromRemainingArguments)]
    [Object[]] $RemainingArgs
  )

  $SplatArgs = @{}
  if ($RemainingArgs) {
    for ($Index = 0; $Index -lt $RemainingArgs.Count; $Index++) {
      $Arg = $RemainingArgs[$Index]
      if ($Arg -is [Hashtable]) {
        $SplatArgs += $Arg
      } elseif ($Arg -is [string] -and $Arg.StartsWith('-')) {
        $ParamName = $Arg.TrimStart('-')
        $HasNextArg = $Index -lt ($RemainingArgs.Count - 1)
        if ($HasNextArg) {
          $NextArg = $RemainingArgs[$Index + 1]
          if (-not ($NextArg -is [string] -and $NextArg.StartsWith('-'))) {
            $SplatArgs[$ParamName] = $NextArg
            $Index++ # Skip NextArg
            continue
          }
        }
        # Must be a flag.
        $SplatArgs[$ParamName] = $true
      } else {
        throw "Positional parameter '$Arg' found. The Invoke-BuildStep function only supports named parameters after the required Name and Platform parameters."
      }
    }
  }

  $SummaryVariant = $SplatArgs["SummaryVariant"]
  $SplatArgs.Remove("SummaryVariant")

  Record-OperationTime $Platform $Name -SummaryVariant $SummaryVariant {
    & $Name $Platform @SplatArgs
  }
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

function Get-ProjectBinaryCache([Hashtable] $Platform, [Project] $Project) {
  return "$([IO.Path]::Combine("$BinaryCache\", $Platform.Triple, $Project.ToString()))"
}

function Get-ProjectToolchainRoot([Hashtable] $Platform, [Project] $Project) {
  return [IO.Path]::Combine((Get-ProjectBinaryCache $Platform $Project), "toolchain")
}

function Get-ProjectToolchainBin([Hashtable] $Platform, [Project] $Project) {
  return [IO.Path]::Combine((Get-ProjectToolchainRoot $Platform $Project), "usr", "bin")
}

function Get-ProjectCMakeModules {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [Hashtable] $Platform,
    [Parameter(Position = 1, Mandatory = $true)]
    [Project] $Project
  )

  return "$([IO.Path]::Combine((Get-ProjectBinaryCache $Platform $Project), "cmake", "modules"))"
}

function Get-TargetInfo([Hashtable] $Platform) {
  # Cache the result of "swiftc -print-target-info" as $Platform.Cache.TargetInfo
  $CacheKey = "TargetInfo"
  if (-not $Platform.Cache.ContainsKey($CacheKey)) {
    $SwiftCompiler = Join-Path (Get-PinnedToolchainToolsDir) "swiftc.exe"
    $TargetInfo = & $SwiftCompiler -target $Platform.Triple -print-target-info
    if ($LastExitCode -ne 0) {
      throw "Unable to print target info for '$($Platform.Triple)'"
    }
    $TargetInfo = $TargetInfo | ConvertFrom-JSON
    $Platform.Cache[$CacheKey] = $TargetInfo.target
  }
  return $Platform.Cache[$CacheKey]
}

function Get-ModuleTriple([Hashtable] $Platform) {
  return (Get-TargetInfo $Platform).moduleTriple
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
    # Destination already exists — merge source files in rather than replacing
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

function ConvertTo-ThickLayout([Hashtable] $Platform, [string] $Resources, [string[]] $Filter) {
  Get-ChildItem "${Resources}\*" -File -Include ${Filter} -ErrorAction Ignore | ForEach-Object {
    Write-Host -BackgroundColor DarkRed -ForegroundColor White "$($_.FullName) is not nested in an architecture directory"
    Move-Item -Force $_.FullName "$Resources\$($Platform.Architecture.LLVMName)\" | Out-Null
  }
}

# Windows SxS requires `<assemblyIdentity version=...>` to be `a.b.c.d`.
# Match the WiX product-version normalization, then pad to four components.
function ConvertTo-FourPartVersion([string] $Version) {
  $Numeric = [regex]::Replace($Version, "[-+].*", "")
  $Parts = @($Numeric.Split('.'))
  while ($Parts.Count -lt 4) { $Parts += "0" }
  return ($Parts[0..3] -join ".")
}

function Set-WindowsAssemblyManifest([string] $ImagePath,
                                     [string] $AssemblyVersion,
                                     [string] $ProcessorArchitecture,
                                     [string] $PublicKeyToken,
                                     [string] $LogPrefix) {
  if (-not (Test-Path $ImagePath)) {
    throw "${LogPrefix}: '$ImagePath' does not exist"
  }
  if ($AssemblyVersion -notmatch '^\d+\.\d+\.\d+\.\d+$') {
    throw "${LogPrefix}: AssemblyVersion '$AssemblyVersion' is not in the required 4-part 'a.b.c.d' form"
  }

  $ManifestPath = Join-Path ([IO.Path]::GetTempPath()) `
    "swift-sxs-assembly-$([guid]::NewGuid().Guid).manifest"
  $AssemblyName = [IO.Path]::GetFileNameWithoutExtension($ImagePath)
  $FileName = [IO.Path]::GetFileName($ImagePath)

  try {
    $ManifestXml = @"
<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0">
  <assemblyIdentity
      name="$AssemblyName"
      processorArchitecture="$ProcessorArchitecture"
      publicKeyToken="$PublicKeyToken"
      type="win32"
      version="$AssemblyVersion" />
  <file name="$FileName"/>
</assembly>
"@
    Set-Content -Path $ManifestPath -Value $ManifestXml -Encoding UTF8 -ErrorAction Stop

    Write-Host "${LogPrefix}: embedding assembly manifest into '$ImagePath'"
    $Output = & "mt.exe" -nologo -manifest $ManifestPath "-outputresource:$ImagePath;#1" 2>&1
    $ExitCode = $LASTEXITCODE
    if ($Output) { $Output | ForEach-Object { Write-Host "${LogPrefix}:   mt: $_" } }
    if ($ExitCode -ne 0) {
      throw "${LogPrefix}: mt failed for '$ImagePath' (exit $ExitCode)"
    }
  } finally {
    Remove-Item -Path $ManifestPath -Force -ErrorAction SilentlyContinue
  }
}

function Test-WindowsAssemblyManifestMatchesImage([string] $ManifestPath,
                                                  [string] $ImagePath,
                                                  [string] $AssemblyVersion,
                                                  [string] $ProcessorArchitecture,
                                                  [string] $PublicKeyToken) {
  $Doc = New-Object System.Xml.XmlDocument
  $Doc.Load($ManifestPath)

  $Assembly = $Doc.SelectSingleNode("/*[local-name()='assembly']")
  if ($null -eq $Assembly) { return $false }

  $AssemblyIdentity =
    $Assembly.SelectSingleNode("*[local-name()='assemblyIdentity']")
  if ($null -eq $AssemblyIdentity) { return $false }

  $File = $Assembly.SelectSingleNode("*[local-name()='file']")
  if ($null -eq $File) { return $false }

  $AssemblyName = [IO.Path]::GetFileNameWithoutExtension($ImagePath)
  $FileName = [IO.Path]::GetFileName($ImagePath)

  return (
    ($AssemblyIdentity.GetAttribute("type") -ieq "win32") -and
    ($AssemblyIdentity.GetAttribute("name") -eq $AssemblyName) -and
    ($AssemblyIdentity.GetAttribute("version") -eq $AssemblyVersion) -and
    ($AssemblyIdentity.GetAttribute("processorArchitecture") -ieq $ProcessorArchitecture) -and
    ($AssemblyIdentity.GetAttribute("publicKeyToken") -ieq $PublicKeyToken) -and
    ($File.GetAttribute("name") -eq $FileName)
  )
}

function Ensure-WindowsAssemblyManifest([string] $ImagePath,
                                        [string] $AssemblyVersion,
                                        [string] $ProcessorArchitecture,
                                        [string] $PublicKeyToken,
                                        [string] $LogPrefix) {
  if (-not (Test-Path $ImagePath)) {
    throw "${LogPrefix}: '$ImagePath' does not exist"
  }

  $ExistingManifestPath = Join-Path ([IO.Path]::GetTempPath()) `
    "swift-sxs-existing-$([guid]::NewGuid().Guid).manifest"
  $KeepExistingManifest = $false

  try {
    & "mt.exe" -nologo "-inputresource:$ImagePath;#1" -out:$ExistingManifestPath 2>&1 | Out-Null
    if (Test-Path $ExistingManifestPath) {
      try {
        $Matches = Test-WindowsAssemblyManifestMatchesImage `
          -ManifestPath           $ExistingManifestPath `
          -ImagePath              $ImagePath `
          -AssemblyVersion        $AssemblyVersion `
          -ProcessorArchitecture  $ProcessorArchitecture `
          -PublicKeyToken         $PublicKeyToken
      } catch {
        $KeepExistingManifest = $true
        throw "${LogPrefix}: '$ImagePath' has an unparsable RT_MANIFEST #1 (extracted to '$ExistingManifestPath')"
      }

      if ($Matches) {
        Write-Host "${LogPrefix}: '$ImagePath' already has the expected assembly manifest"
        return
      }

      $KeepExistingManifest = $true
      $Message = "{0}: '{1}' has RT_MANIFEST #1, but it is not the " +
                 "expected SxS assembly manifest (extracted to '{2}'); " +
                 "rebuild the producer without a linker-generated manifest " +
                 "instead of overwriting it"
      throw ($Message -f $LogPrefix, $ImagePath, $ExistingManifestPath)
    }

    Set-WindowsAssemblyManifest `
      -ImagePath              $ImagePath `
      -AssemblyVersion        $AssemblyVersion `
      -ProcessorArchitecture  $ProcessorArchitecture `
      -PublicKeyToken         $PublicKeyToken `
      -LogPrefix              $LogPrefix
  } finally {
    if (-not $KeepExistingManifest) {
      Remove-Item -Path $ExistingManifestPath -Force -ErrorAction SilentlyContinue
    }
  }
}

function New-WindowsManifestDependency([string] $Name,
                                       [string] $AssemblyVersion,
                                       [string] $ProcessorArchitecture,
                                       [string] $PublicKeyToken) {
  return [pscustomobject]@{
    Name                  = $Name
    Version               = $AssemblyVersion
    ProcessorArchitecture = $ProcessorArchitecture
    PublicKeyToken        = $PublicKeyToken
  }
}

function Set-WindowsExecutableManifestDependencies([string] $ToolPath,
                                                   [object[]] $Dependencies,
                                                   [string] $LogPrefix) {
  if (-not $Dependencies -or $Dependencies.Count -eq 0) {
    throw "${LogPrefix}: no manifest dependencies provided for '$ToolPath'"
  }

  $AsmNS = "urn:schemas-microsoft-com:asm.v1"
  $ExistingManifestPath = Join-Path ([IO.Path]::GetTempPath()) `
    "swift-sxs-existing-$([guid]::NewGuid().Guid).manifest"
  $MergedManifestPath = Join-Path ([IO.Path]::GetTempPath()) `
    "swift-sxs-merged-$([guid]::NewGuid().Guid).manifest"
  $KeepMergedManifest = $false

  try {
    & "mt.exe" -nologo -inputresource:"$ToolPath;#1" -out:$ExistingManifestPath 2>&1 | Out-Null

    $Doc = New-Object System.Xml.XmlDocument
    if (Test-Path $ExistingManifestPath) {
      try { $Doc.Load($ExistingManifestPath) }
      catch {
        Write-Warning "${LogPrefix}: existing manifest in '$ToolPath' is unparsable ($($_.Exception.Message)); replacing it"
        $Doc = New-Object System.Xml.XmlDocument
      }
    }
    if (-not $Doc.DocumentElement) {
      [void]$Doc.AppendChild($Doc.CreateXmlDeclaration("1.0", "UTF-8", "yes"))
      $Root = $Doc.CreateElement("assembly", $AsmNS)
      $Root.SetAttribute("manifestVersion", "1.0")
      [void]$Doc.AppendChild($Root)
    }
    $Root = $Doc.DocumentElement

    $NSMgr = New-Object System.Xml.XmlNamespaceManager($Doc.NameTable)
    $NSMgr.AddNamespace("a", $AsmNS)
    if (-not $Root.SelectSingleNode("a:assemblyIdentity", $NSMgr)) {
      $AsmId = $Doc.CreateElement("assemblyIdentity", $AsmNS)
      $AsmId.SetAttribute("type", "win32")
      $AsmId.SetAttribute("name", [IO.Path]::GetFileNameWithoutExtension($ToolPath))
      $AsmId.SetAttribute("version", $Dependencies[0].Version)
      $AsmId.SetAttribute("processorArchitecture", $Dependencies[0].ProcessorArchitecture)
      [void]$Root.PrependChild($AsmId)
    }

    foreach ($Node in @($Root.SelectNodes("a:dependency", $NSMgr))) {
      [void]$Root.RemoveChild($Node)
    }

    foreach ($Dependency in $Dependencies) {
      $Dep = $Doc.CreateElement("dependency", $AsmNS)
      $DepAsm = $Doc.CreateElement("dependentAssembly", $AsmNS)
      $AsmId  = $Doc.CreateElement("assemblyIdentity", $AsmNS)
      $AsmId.SetAttribute("type", "win32")
      $AsmId.SetAttribute("name", $Dependency.Name)
      $AsmId.SetAttribute("version", $Dependency.Version)
      $AsmId.SetAttribute("processorArchitecture", $Dependency.ProcessorArchitecture)
      $AsmId.SetAttribute("publicKeyToken", $Dependency.PublicKeyToken)
      $AsmId.SetAttribute("language", "*")
      [void]$DepAsm.AppendChild($AsmId)
      [void]$Dep.AppendChild($DepAsm)
      [void]$Root.AppendChild($Dep)
    }

    $Doc.Save($MergedManifestPath)
    $Output = & "mt.exe" -nologo -manifest $MergedManifestPath "-outputresource:$ToolPath;#1" 2>&1
    $ExitCode = $LASTEXITCODE
    if ($Output) { $Output | ForEach-Object { Write-Host "${LogPrefix}:   mt: $_" } }
    if ($ExitCode -ne 0) {
      $KeepMergedManifest = $true
      throw "${LogPrefix}: mt failed for '$ToolPath' (exit $ExitCode). Merged manifest preserved at '$MergedManifestPath'."
    }
  } finally {
    Remove-Item -Path $ExistingManifestPath -Force -ErrorAction SilentlyContinue
    if (-not $KeepMergedManifest) {
      Remove-Item -Path $MergedManifestPath -Force -ErrorAction SilentlyContinue
    }
  }
}

function Get-WindowsManifestResourceIDs([string] $ImagePath,
                                        [string] $LogPrefix) {
  $ReadObj = Join-Path -Path (Get-PinnedToolchainToolsDir) -ChildPath "llvm-readobj.exe"
  if (-not (Test-Path $ReadObj)) {
    throw "${LogPrefix}: pinned 'llvm-readobj.exe' not found at '$ReadObj'"
  }

  $Output = & $ReadObj --coff-resources $ImagePath 2>&1
  $ExitCode = $LASTEXITCODE
  if ($ExitCode -ne 0) {
    throw "${LogPrefix}: llvm-readobj failed to inspect resources in '$ImagePath' (exit $ExitCode): $($Output -join "`n")"
  }

  $CandidateIDs = [System.Collections.Generic.HashSet[int]]::new()
  $InManifestType = $false
  foreach ($Line in $Output) {
    if ($Line -match '^\s*Type:\s*(?:RT_MANIFEST\b.*|.*\(ID\s+24\)|24\b)') {
      $InManifestType = $true
      continue
    }
    if ($Line -match '^\s*Type:') {
      $InManifestType = $false
    }

    if ($InManifestType -and
        ($Line -match '^\s*Name:\s*(?:\(ID\s*)?#?([0-9]+)\)?' -or
         $Line -match '^\s*Name:.*\(ID\s+([0-9]+)\)')) {
      [void]$CandidateIDs.Add([int]$Matches[1])
    }
  }

  # llvm-readobj reports the resource tree, but resource names such as #2 can
  # occur under other resource types, e.g. RT_VERSION.  Confirm candidates with
  # mt.exe, where `;#N` is explicitly an RT_MANIFEST resource name.
  foreach ($ResourceID in 1..16) {
    [void]$CandidateIDs.Add($ResourceID)
  }

  $ManifestIDs = [System.Collections.Generic.HashSet[int]]::new()
  foreach ($ResourceID in ($CandidateIDs | Sort-Object)) {
    $ManifestPath = Join-Path ([IO.Path]::GetTempPath()) `
      "swift-sxs-probe-$([IO.Path]::GetFileName($ImagePath))-#$ResourceID-$([guid]::NewGuid().Guid).manifest"

    try {
      & "mt.exe" -nologo "-inputresource:$ImagePath;#$ResourceID" -out:$ManifestPath 2>&1 | Out-Null
      if ($LASTEXITCODE -eq 0 -and (Test-Path $ManifestPath)) {
        [void]$ManifestIDs.Add([int]$ResourceID)
      }
    } finally {
      Remove-Item -Path $ManifestPath -Force -ErrorAction SilentlyContinue
    }
  }

  return @($ManifestIDs | Sort-Object)
}

function Export-WindowsManifestResource([string] $ImagePath,
                                        [int] $ResourceID,
                                        [string] $LogPrefix) {
  $ManifestPath = Join-Path ([IO.Path]::GetTempPath()) `
    "swift-sxs-$([IO.Path]::GetFileName($ImagePath))-#$ResourceID-$([guid]::NewGuid().Guid).manifest"

  & "mt.exe" -nologo "-inputresource:$ImagePath;#$ResourceID" -out:$ManifestPath 2>&1 | Out-Null
  if ($LASTEXITCODE -ne 0 -or -not (Test-Path $ManifestPath)) {
    throw "${LogPrefix}: failed to extract RT_MANIFEST resource #$ResourceID from '$ImagePath'"
  }
  return $ManifestPath
}

function Test-WindowsManifestHasExecutionLevel([string] $ManifestPath) {
  $Doc = New-Object System.Xml.XmlDocument
  $Doc.Load($ManifestPath)
  return ([bool]$Doc.SelectSingleNode("//*[local-name()='trustInfo' or local-name()='requestedPrivileges' or local-name()='requestedExecutionLevel']"))
}

function Assert-WindowsManifestResourcesAreSxSSafe([string] $ImagePath,
                                                   [string] $LogPrefix) {
  $ResourceIDs = @(Get-WindowsManifestResourceIDs $ImagePath $LogPrefix)
  $ReservedResourceIDs = @($ResourceIDs | Where-Object { $_ -ge 1 -and $_ -le 16 })
  $UnexpectedReservedResourceIDs = @($ReservedResourceIDs | Where-Object { $_ -ne 1 })
  if ($UnexpectedReservedResourceIDs.Count -gt 0) {
    $UnexpectedList = "#$($UnexpectedReservedResourceIDs -join ', #')"
    $Message = "{0}: '{1}' has unexpected reserved RT_MANIFEST resources " +
               "({2}); Windows reserves IDs 1..16, and this layout uses " +
               "RT_MANIFEST #1 for SxS manifests"
    throw ($Message -f $LogPrefix, $ImagePath, $UnexpectedList)
  }

  foreach ($ResourceID in $ResourceIDs) {
    $ManifestPath = Export-WindowsManifestResource $ImagePath $ResourceID $LogPrefix
    $KeepManifest = $false

    try {
      try {
        $HasExecutionLevel = Test-WindowsManifestHasExecutionLevel $ManifestPath
      } catch {
        $KeepManifest = $true
        throw "${LogPrefix}: '$ImagePath' has an unparsable RT_MANIFEST resource #$ResourceID (extracted to '$ManifestPath')"
      }

      if ($HasExecutionLevel) {
        $KeepManifest = $true
        throw "${LogPrefix}: '$ImagePath' has RT_MANIFEST resource #$ResourceID with UAC execution-level metadata (extracted to '$ManifestPath')"
      }
    } finally {
      if (-not $KeepManifest) {
        Remove-Item -Path $ManifestPath -Force -ErrorAction SilentlyContinue
      }
    }
  }
}

function Invoke-Program() {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [string] $Executable,
    [switch] $Silent,
    [switch] $OutNull,
    [string] $OutFile = "",
    [string] $ErrorFile = "",
    [Parameter(Position = 1, ValueFromRemainingArguments)]
    [string[]] $ExecutableArgs
  )

  if ($OutNull) {
    & $Executable @ExecutableArgs | Out-Null
  } elseif ($Silent) {
    & $Executable @ExecutableArgs | Out-Null 2>&1| Out-Null
  } elseif ($OutFile -and $ErrorFile) {
    & $Executable @ExecutableArgs | Out-File -FilePath $OutFile -Encoding UTF8 2>&1| Out-File -FilePath $ErrorFile -Encoding UTF8
  } elseif ($OutFile) {
    & $Executable @ExecutableArgs | Out-File -FilePath $OutFile -Encoding UTF8
  } elseif ($ErrorFile) {
    & $Executable @ExecutableArgs 2>&1| Out-File -FilePath $ErrorFile -Encoding UTF8
  } else {
    & $Executable @ExecutableArgs
  }

  if ($LastExitCode -ne 0) {
    $ErrorMessage = "Error: $([IO.Path]::GetFileName($Executable)) exited with code $($LastExitCode).`n"

    $ErrorMessage += "Invocation:`n"
    $ErrorMessage += "  $Executable $ExecutableArgs`n"

    $ErrorMessage += "Call stack:`n"
    foreach ($Frame in @(Get-PSCallStack)) {
      $ErrorMessage += "  $Frame`n"
    }

    throw $ErrorMessage
  }
}

function Get-DotNetRuntime() {
  if (-not $DotNetRuntime.Runtimes.ContainsKey($BuildArchName)) {
    throw "Unsupported .NET runtime host architecture '$BuildArchName'"
  }

  return $DotNetRuntime.Runtimes[$BuildArchName]
}

function Get-DotNetRuntimeRoot() {
  $Runtime = Get-DotNetRuntime
  return [IO.Path]::Combine("$ArtifactCache", "dotnet-runtime-$($DotNetRuntime.Version)-$($Runtime.RuntimeIdentifier)")
}

function Get-DotNet() {
  return [IO.Path]::Combine((Get-DotNetRuntimeRoot), "dotnet.exe")
}

function Invoke-WithDotNetRuntime([scriptblock] $Body) {
  Invoke-IsolatingEnvVars {
    $DotNetRuntimeRoot = Get-DotNetRuntimeRoot
    $env:DOTNET_ROOT = $DotNetRuntimeRoot
    $env:DOTNET_HOST_PATH = Get-DotNet
    $env:DOTNET_MULTILEVEL_LOOKUP = "0"

    & $Body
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

# Runs $Block while no other run of this script runs a block with this name, as
# BuildMulti.ps1 runs several of them at the same time.
function Invoke-Exclusively([string] $Name, [ScriptBlock] $Block) {
  $Mutex = New-Object System.Threading.Mutex($false, "Global\swift-build-$Name")
  try {
    try {
      [void]$Mutex.WaitOne()
    } catch [System.Threading.AbandonedMutexException] {
      # The previous owner died; the mutex is ours now.
    }
    & $Block
  } finally {
    $Mutex.ReleaseMutex()
    $Mutex.Dispose()
  }
}

# Enter-VsDevShell runs VsDevCmd.bat, which starts many processes and takes
# long when the processors are busy, so the changes that it makes to the
# environment are reused for the next calls with the same arguments, and by the
# runs of this script that BuildMulti.ps1 starts, through files in a directory
# that the first run creates.
$VsDevShellChanges = @{}
$OwnVsDevShellCache = -not $env:SWIFT_BUILD_VSDEVSHELL_CACHE
if ($OwnVsDevShellCache) {
  $env:SWIFT_BUILD_VSDEVSHELL_CACHE = [IO.Path]::Combine([IO.Path]::GetTempPath(), "swift-vsdevshell-$([Guid]::NewGuid())")
}

function Get-EnvironmentVariables {
  $Variables = @{}
  foreach ($Variable in [Environment]::GetEnvironmentVariables().GetEnumerator()) {
    $Variables[$Variable.Key] = $Variable.Value
  }
  return $Variables
}

function Invoke-VsDevShell([Hashtable] $Platform) {
  if (($Platform.OS -ne [OS]::Windows) -or ($BuildPlatform.OS -ne [OS]::Windows)) {
    Write-Warning "Invoke-VsDevShell called on non-Windows platform."
    return
  }

  $DevCmdArguments = "-no_logo -host_arch=$($BuildPlatform.Architecture.VSName) -arch=$($Platform.Architecture.VSName)"
  if ($CustomWinSDKRoot) {
    $DevCmdArguments += " -winsdk=none"
  } elseif ($WinSDKVersion) {
    $DevCmdArguments += " -winsdk=$WinSDKVersion"
  }

  # This dll path is valid for VS2019 and VS2022, but it was under a vsdevcmd subfolder in VS2017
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

    # Written to another file first, as other runs may read it at any time.
    # The first run to write it wins.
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

function Get-Dependencies {
  Record-OperationTime $BuildPlatform "Get-Dependencies" {
    function Write-Success([string] $Description) {
      $SuccessTag = @{
        Object = "[OK]"
        ForegroundColor = 'DarkGreen'
        NoNewLine = $true
      }
      Write-Host @SuccessTag
      Write-Host " $Description"
    }

    $Stopwatch = [Diagnostics.Stopwatch]::StartNew()
    Write-Host "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] Get-Dependencies ..." -ForegroundColor Cyan
    $ProgressPreference = "SilentlyContinue"

    $WebClient = New-Object Net.WebClient

    function DownloadAndVerify($URL, $Destination, $Hash) {
      if (Test-Path $Destination) { return }

      New-Item -ItemType Directory (Split-Path -Path $Destination -Parent) -ErrorAction Ignore | Out-Null

      for ($Attempt = 1; $Attempt -le $DownloadRetryCount; $Attempt++) {
        $TemporaryDestination = "$Destination.$PID.$([Guid]::NewGuid()).tmp"
        try {
          $WebClient.DownloadFile($URL, $TemporaryDestination)
          $SHA256 = Get-FileHash -Path $TemporaryDestination -Algorithm SHA256
          if ($SHA256.Hash -ne $Hash) {
            throw "SHA256 mismatch ($($SHA256.Hash) vs $Hash)"
          }

          try {
            [IO.File]::Move($TemporaryDestination, $Destination)
          } catch {
            if (-not (Test-Path $Destination)) { throw }
          }
          return
        } catch {
          if ($Attempt -eq $DownloadRetryCount) {
            throw
          }
          Write-Warning "Download of $URL failed (attempt $Attempt/$DownloadRetryCount): $_"
          Start-Sleep -Seconds ([Math]::Pow(2, $Attempt))
        } finally {
          Remove-Item -LiteralPath $TemporaryDestination -ErrorAction Ignore
        }
      }
    }

    function Expand-ArtifactZip([string] $ZipFileName,
                                [string] $ExtractPath,
                                [string] $ArchiveRoot = "") {
      $Source = Join-Path -Path $ArtifactCache -ChildPath $ZipFileName
      $Destination = Join-Path -Path $ArtifactCache -ChildPath $ExtractPath
      if (Test-Path $Destination) { return }

      $TemporaryDestination = Join-Path -Path $ArtifactCache -ChildPath ".$ExtractPath.$PID.$([Guid]::NewGuid()).tmp"
      try {
        # Expand-Archive is several times slower on Windows PowerShell 5.1.
        Add-Type -AssemblyName System.IO.Compression.FileSystem
        [IO.Compression.ZipFile]::ExtractToDirectory($Source, $TemporaryDestination)
        $PublishedSource = if ($ArchiveRoot) {
          Join-Path -Path $TemporaryDestination -ChildPath $ArchiveRoot
        } else {
          $TemporaryDestination
        }
        try {
          [IO.Directory]::Move($PublishedSource, $Destination)
        } catch {
          if (-not (Test-Path $Destination)) { throw }
        }
      } finally {
        Remove-Item -LiteralPath $TemporaryDestination -Recurse -Force -ErrorAction Ignore
      }
    }

    function Invoke-WithArtifactLock([string] $Name, [ScriptBlock] $ScriptBlock) {
      $LockRoot = Join-Path -Path $ArtifactCache -ChildPath ".locks"
      New-Item -ItemType Directory -Path $LockRoot -ErrorAction Ignore | Out-Null
      $LockPath = Join-Path -Path $LockRoot -ChildPath "$Name.lock"

      $Lock = $null
      $Stopwatch = [Diagnostics.Stopwatch]::StartNew()
      while (-not $Lock) {
        try {
          $Lock = [IO.File]::Open($LockPath, [IO.FileMode]::OpenOrCreate,
                                  [IO.FileAccess]::ReadWrite, [IO.FileShare]::None)
        } catch [IO.IOException] {
          $ErrorCode = $_.Exception.HResult -band 0xffff
          if ($ErrorCode -notin 32, 33) { throw }
          if ($Stopwatch.Elapsed.TotalSeconds -ge $ArtifactLockTimeoutSeconds) {
            throw "Timed out after $ArtifactLockTimeoutSeconds seconds waiting for artifact lock '$LockPath'"
          }
          Start-Sleep -Milliseconds 100
        }
      }
      $Stopwatch.Stop()

      try {
        & $ScriptBlock
      } finally {
        $Lock.Dispose()
      }
    }

    function Extract-Toolchain {
      param
      (
          [string]$InstallerExeName,
          [string]$ToolchainName
      )

      $source = Join-Path -Path $ArtifactCache -ChildPath $InstallerExeName
      $ToolchainRoot = Join-Path -Path $ArtifactCache -ChildPath "toolchains"
      $destination = Join-Path -Path $ToolchainRoot -ChildPath $ToolchainName
      if (Test-Path $destination) { return }

      New-Item -ItemType Directory -Path $ToolchainRoot -ErrorAction Ignore | Out-Null
      $TemporaryRoot = Join-Path -Path $ToolchainRoot -ChildPath ".$ToolchainName.$PID.$([Guid]::NewGuid()).tmp"
      $BundleRoot = Join-Path -Path $TemporaryRoot -ChildPath "bundle"
      $InstallRoot = Join-Path -Path $TemporaryRoot -ChildPath "root"
      New-Item -ItemType Directory -Path $InstallRoot | Out-Null

      $RuntimePath = "LocalApp\Programs\Swift\Runtimes\$PinnedVersion\usr\bin"
      $RuntimeDestination = Join-Path -Path $InstallRoot -ChildPath $RuntimePath
      $RuntimeTarget = [IO.Path]::Combine("X:\", $RuntimePath)
      New-Item -ItemType Directory -Path $RuntimeDestination -Force | Out-Null
      $DriveMapped = $false
      try {
        Invoke-WithDotNetRuntime {
          Invoke-Program (Get-DotNet) "$($WiX.Path)\wix.dll" -- burn extract -acceptEula $WiX.EulaIdentifier $source -out $BundleRoot -outba $BundleRoot
        }

        Invoke-Program -OutNull subst.exe X: "$InstallRoot"
        $DriveMapped = $true
        # The build only uses the compilers with assertions, the SDKs and the
        # runtime of the pinned toolchain.
        Get-ChildItem $BundleRoot -Filter "*.msi" -Recurse | Where-Object {
          $_.Name -notmatch "noasserts|^(dbg|ide|python)\." -and ($Android -or $_.Name -ne "android.msi")
        } | ForEach-Object {
          $LogFile = [System.IO.Path]::ChangeExtension($_.Name, "log")
          # Administrative installs do not run rtl.msi's SetDirectory actions.
          $TargetDirectory = if ($_.Name -eq "rtl.msi") { $RuntimeTarget } else { "X:\" }
          Invoke-Program -OutNull msiexec.exe /lvx! $TemporaryRoot\$LogFile /qn /a $_.FullName ALLUSERS=0 TARGETDIR=$TargetDirectory
        }

        subst.exe /d X: | Out-Null
        $DriveMapped = $false
        [IO.Directory]::Move($InstallRoot, $destination)
      } finally {
        if ($DriveMapped) {
          subst.exe /d X: | Out-Null
        }
        Remove-Item -LiteralPath $TemporaryRoot -Recurse -Force -ErrorAction Ignore
      }
    }

    if ($IncludeSBoM) {
      $syft = Get-Syft
      DownloadAndVerify $syft.URL "$ArtifactCache\$($syft.Artifact).zip" $syft.SHA256
      Expand-ArtifactZip "$($syft.Artifact).zip" $syft.Artifact
      Write-Success "syft $SyftVersion"
    }

    function Get-KnownPython([string] $ArchName, [bool] $EmbeddedPython = $false) {
      if (-not $KnownPythons.ContainsKey($PythonVersion)) {
        throw "Unknown python version: $PythonVersion"
      }
      $Key = $(if ($EmbeddedPython) { "${ArchName}_Embedded" } else { $ArchName })
      return $KnownPythons[$PythonVersion][$Key]
    }

    function Install-Python([string] $ArchName, [bool] $EmbeddedPython = $false) {
      $Python = Get-KnownPython $ArchName $EmbeddedPython
      $FileName = $(if ($EmbeddedPython) { "EmbeddedPython$ArchName-$PythonVersion" } else { "Python$ArchName-$PythonVersion" })
      DownloadAndVerify $Python.URL "$ArtifactCache\$FileName.zip" $Python.SHA256
      Expand-ArtifactZip "$FileName.zip" $FileName
      Write-Success "$ArchName Python $PythonVersion"
    }

    function Install-PIPIfNeeded {
      try {
        Invoke-Program -Silent "$(Get-PythonExecutable)" -m pip
      } catch {
        Invoke-Program -OutNull "$(Get-PythonExecutable)" '-I' -m ensurepip -U --default-pip
      } finally {
        Write-Success "pip"
      }
    }

    function Test-PythonModuleInstalled([string] $ModuleName) {
      # Also check the dependencies so that caches populated before one was
      # pinned get repaired.
      $Modules = @($ModuleName) + $PythonModules[$ModuleName].Dependencies
      try {
        Invoke-Program -Silent "$(Get-PythonExecutable)" -c "import importlib.util, sys; sys.exit(0 if all(importlib.util.find_spec(m) for m in sys.argv[1:]) else 1)" @Modules
        return $true
      } catch {
        return $false
      }
    }

    function Install-PythonModule([string] $ModuleName) {
      if (Test-PythonModuleInstalled $ModuleName) {
        # Write-Output "$ModuleName already installed."
        return
      }

      $TempRequirementsTxt = New-TemporaryFile
      $ArchName = $BuildPlatform.Architecture.CMakeName

      $Module = $PythonModules[$ModuleName]
      "$ModuleName==$($Module.Version) --hash=`"sha256:$($Module.SHA256[$ArchName])`"" | Out-File -FilePath $TempRequirementsTxt -Append -Encoding utf8
      foreach ($Dependency in $Module.Dependencies) {
        $DependencyModule = $PythonModules[$Dependency]
        "$Dependency==$($DependencyModule.Version) --hash=`"sha256:$($DependencyModule.SHA256[$ArchName])`"" | Out-File -FilePath $TempRequirementsTxt -Append -Encoding utf8
      }

      # Dependencies are pinned above; --require-hashes rejects anything else
      # pip would resolve on its own.
      Invoke-Program -OutNull "$(Get-PythonExecutable)" '-I' -m pip install -r $TempRequirementsTxt --require-hashes --disable-pip-version-check

      Write-Success "$ModuleName"
    }

    function Install-PythonModules {
      Install-PIPIfNeeded
      Install-PythonModule "packaging"  # For building LLVM 18+
      Install-PythonModule "setuptools" # Required for SWIG support
      if ($Test -contains "swift" -or $Test -contains "swift-prepare" -or $Test -contains "lldb" -or $Test -contains "lldb-swift") {
        Install-PythonModule "psutil"       # Required for lit per-test timeouts, and for testing LLDB
      }
      if ($Test -contains "lldb" -or $Test -contains "lldb-swift") {
        Install-PythonModule "cryptography" # Required for testing LLDB
      }
    }

    # Ensure Python modules that are required as host build tools
    Install-Python $HostArchName
    Install-Python $HostArchName $true
    if ($IsCrossCompiling) {
      Install-Python $BuildArchName
      Install-Python $BuildArchName $true
    }
    Invoke-WithArtifactLock (Split-Path -Leaf (Get-PythonPath $BuildPlatform)) {
      Install-PythonModules
    }

    # WiX is needed both for packaging and for extracting the pinned toolchain
    # installer that bootstraps toolchain builds.
    if ($ToolchainPhases -or $Package) {
      $DotNetRuntimeInfo = Get-DotNetRuntime
      $DotNetArchive = "dotnet-runtime-$($DotNetRuntime.Version)-$($DotNetRuntimeInfo.RuntimeIdentifier).zip"
      DownloadAndVerify $DotNetRuntimeInfo.URL "$ArtifactCache\$DotNetArchive" $DotNetRuntimeInfo.SHA256
      Expand-ArtifactZip $DotNetArchive "dotnet-runtime-$($DotNetRuntime.Version)-$($DotNetRuntimeInfo.RuntimeIdentifier)"
      Write-Success ".NET Runtime $($DotNetRuntime.Version) ($($DotNetRuntimeInfo.RuntimeIdentifier))"

      DownloadAndVerify $WiX.URL "$ArtifactCache\WiX-$($WiX.Version).zip" $WiX.SHA256
      Expand-ArtifactZip "WiX-$($WiX.Version).zip" "WiX-$($WiX.Version)"
      Write-Success "WiX $($WiX.Version)"
    }

    if ($Test -contains "lldb" -or $Test -contains "lldb-swift") {
      # The make tool isn't part of MSYS
      $GnuWin32MakeURL = "https://downloads.sourceforge.net/project/ezwinports/make-4.4.1-without-guile-w32-bin.zip"
      $GnuWin32MakeHash = "fb66a02b530f7466f6222ce53c0b602c5288e601547a034e4156a512dd895ee7"
      DownloadAndVerify $GnuWin32MakeURL "$ArtifactCache\GnuWin32Make-4.4.1.zip" $GnuWin32MakeHash
      Expand-ArtifactZip GnuWin32Make-4.4.1.zip GnuWin32Make-4.4.1
      Write-Success "GNUWin32 make 4.4.1"
    }

    if (-not $ToolchainPhases) { return }

    DownloadAndVerify $PinnedBuild "$ArtifactCache\$PinnedToolchain.exe" $PinnedSHA256

    $ToolchainArtifact = "$ToolchainVersionIdentifier-$($BuildArchName.ToLowerInvariant())"
    Invoke-WithArtifactLock "SwiftToolchainExtraction" {
      Extract-Toolchain "$PinnedToolchain.exe" -ToolchainName $ToolchainArtifact
    }
    Write-Success "Swift Toolchain $PinnedVersion"

    # Install CMake.
    $CMake = Get-CMake
    DownloadAndVerify $CMake.URL "$ArtifactCache\$($CMake.FileName)" $CMake.SHA256
    Expand-ArtifactZip $CMake.FileName $CMake.Artifact
    Write-Success "CMake $CMakeVersion"

    # Install Ninja.
    $Ninja = Get-Ninja
    DownloadAndVerify $Ninja.URL "$ArtifactCache\$($Ninja.FileName)" $Ninja.SHA256
    Expand-ArtifactZip $Ninja.FileName $Ninja.Artifact
    Write-Success "Ninja $NinjaVersion"

    if ($Android) {
      $NDK = Get-AndroidNDK
      DownloadAndVerify $NDK.URL "$ArtifactCache\android-ndk-$AndroidNDKVersion-windows.zip" $NDK.SHA256
      Expand-ArtifactZip "android-ndk-$AndroidNDKVersion-windows.zip" "android-ndk-$AndroidNDKVersion" "android-ndk-$AndroidNDKVersion"
      Write-Success "Android NDK $AndroidNDKVersion"
    }

    if ($IncludeDS2) {
      $Artifact = "win_flex_bison-$($WinFlexBison.Version)"
      DownloadAndVerify $WinFlexBison.URL "$ArtifactCache\$Artifact.zip" $WinFlexBison.SHA256
      Expand-ArtifactZip "$Artifact.zip" $Artifact
      Write-Success "flex/bison $($WinFlexBison.Version)"
    }

    if ($WinSDKVersion) {
      try {
        # Check whether VsDevShell can already resolve the requested Windows SDK Version
        Invoke-IsolatingEnvVars { Invoke-VsDevShell $HostPlatform }
      } catch {
        Write-Output "Windows SDK $WinSDKVersion not found. Downloading from nuget.org ..."
        Invoke-WithArtifactLock "WindowsSDK-$WinSDKVersion" {
          Invoke-Program nuget install Microsoft.Windows.SDK.CPP -Version $WinSDKVersion -OutputDirectory $NugetRoot

          # Set to script scope so Invoke-VsDevShell can read it.
          $script:CustomWinSDKRoot = "$NugetRoot\Microsoft.Windows.SDK.CPP.$WinSDKVersion\c"

          # Install each required architecture package and move files under the base /lib directory.
          $Builds = $WindowsSDKBuilds.Clone()
          if (-not ($HostPlatform -in $Builds)) {
            $Builds += $HostPlatform
          }

          foreach ($Build in $Builds) {
            Invoke-Program nuget install Microsoft.Windows.SDK.CPP.$($Build.Architecture.ShortName) -Version $WinSDKVersion -OutputDirectory $NugetRoot
            Copy-Directory "$NugetRoot\Microsoft.Windows.SDK.CPP.$($Build.Architecture.ShortName).$WinSDKVersion\c\*" "$CustomWinSDKRoot\lib\$WinSDKVersion"
          }
        }
      }
    }

    Write-Host -ForegroundColor Cyan "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] Get-Dependencies took $($Stopwatch.Elapsed)"
    Write-Host ""
  }
}

function Get-PinnedToolchainToolsDir() {
  $ToolchainArtifact = "$ToolchainVersionIdentifier-$($BuildArchName.ToLowerInvariant())"
  return [IO.Path]::Combine("$ArtifactCache\toolchains", $ToolchainArtifact,
    "LocalApp", "Programs", "Swift", "Toolchains", "$PinnedVersion+Asserts",
    "usr", "bin")
}

function Get-PinnedToolchainSDK([OS] $OS = $BuildPlatform.OS, [string] $Identifier = $OS.ToString()) {
  $ToolchainArtifact = "$ToolchainVersionIdentifier-$($BuildArchName.ToLowerInvariant())"
  return [IO.Path]::Combine("$ArtifactCache", "toolchains", $ToolchainArtifact,
    "LocalApp", "Programs", "Swift", "Platforms", $PinnedVersion,
    "$($OS.ToString()).platform", "Developer", "SDKs", "$Identifier.sdk")
}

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

function Get-PlatformRoot([OS] $OS) {
  return ([IO.Path]::Combine((Get-InstallDir $HostPlatform), "Platforms", "$($OS.ToString()).platform"))
}

function Get-SwiftSDK([OS] $OS, [string] $Identifier = $OS.ToString()) {
  return ([IO.Path]::Combine((Get-PlatformRoot $OS), "Developer", "SDKs", "$Identifier.sdk"))
}

function Get-SDKRuntimeBin([Hashtable] $Platform, [string] $SDKRoot, [bool] $InstallRuntimeToStage = $true) {
  # The Windows runtime is installed beside the architecture-specific toolchain
  # image for staged SDK builds. Bootstrap and non-Windows SDKs keep their
  # runtime payloads in the SDK root.
  if ($Platform.OS -eq [OS]::Windows -and $InstallRuntimeToStage) {
    return Get-WindowsRuntimeBin $Platform
  }
  return [IO.Path]::Combine($SDKRoot, "usr", "bin")
}

function Get-SDKLibexecDir([Hashtable] $Platform, [string] $SDKRoot, [bool] $InstallRuntimeToStage = $true) {
  # See Get-SDKRuntimeBin for the Windows-only install layout split.
  if ($Platform.OS -eq [OS]::Windows -and $InstallRuntimeToStage) {
    return Get-WindowsRuntimeLibexec $Platform
  }
  return [IO.Path]::Combine($SDKRoot, "usr", "libexec")
}

enum DriverStyle {
  CL
  ClangCL
  GNU
  Swift
}

# Compiler Configurations
$Compilers = @{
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

  Pinned = @{
    C = @{
      Executable        = Join-Path -Path (Get-PinnedToolchainToolsDir) -ChildPath "clang-cl.exe"
      DriverStyle       = [DriverStyle]::ClangCL
      Flags             = @("/GS-", "/Gw", "/Gy", "/Oy", "/Oi", "/Zc:inline")
      DebugFlags        = { param([string] $Format)
        if ($Format -eq "dwarf") { @("-clang:-gdwarf") } else { @() }
      }
      AssumeFunctional  = $false
    }

    CXX = @{
      Executable        = Join-Path -Path (Get-PinnedToolchainToolsDir) -ChildPath "clang-cl.exe"
      DriverStyle       = [DriverStyle]::ClangCL
      Flags             = @("/GS-", "/Gw", "/Gy", "/Oy", "/Oi", "/Zc:inline", "/Zc:__cplusplus")
      DebugFlags        = { param([string] $Format)
        if ($Format -eq "dwarf") { @("-clang:-gdwarf") } else { @() }
      }
      AssumeFunctional  = $false
    }

    Swift = @{
      Executable        = Join-Path -Path (Get-PinnedToolchainToolsDir) -ChildPath "swiftc.exe"
      DriverStyle       = [DriverStyle]::Swift
      Flags             = @()
      DebugFlags        = { param([string] $Format)
        @("-g", "-debug-info-format=${Format}")
      }
      AssumeFunctional  = $false
      SourceInfoMapping = $false
    }
  }

  Stage1 = @{
    C = @{
      Executable        = [IO.Path]::Combine((Get-ProjectToolchainBin $BuildPlatform Stage1Compilers), "clang-cl.exe")
      DriverStyle       = [DriverStyle]::ClangCL
      Flags             = @("/GS-", "/Gw", "/Gy", "/Oy", "/Oi", "/Zc:inline")
      DebugFlags        = { param([string] $Format)
        if ($Format -eq "dwarf") { @("-clang:-gdwarf") } else { @() }
      }
      AssumeFunctional  = $true
    }

    CXX = @{
      Executable        = [IO.Path]::Combine((Get-ProjectToolchainBin $BuildPlatform Stage1Compilers), "clang-cl.exe")
      DriverStyle       = [DriverStyle]::ClangCL
      Flags             = @("/GS-", "/Gw", "/Gy", "/Oy", "/Oi", "/Zc:inline", "/Zc:__cplusplus")
      DebugFlags        = { param([string] $Format)
        if ($Format -eq "dwarf") { @("-clang:-gdwarf") } else { @() }
      }
      AssumeFunctional  = $true
    }

    GNUC = @{
      Executable        = [IO.Path]::Combine((Get-ProjectToolchainBin $BuildPlatform Stage1Compilers), "clang.exe")
      DriverStyle       = [DriverStyle]::GNU
      Flags             = @("-fno-stack-protector", "-ffunction-sections", "-fdata-sections", "-fomit-frame-pointer", "-finline-functions")
      DebugFlags        = { param([string] $Format)
        if ($Format -eq "dwarf") { @("-gdwarf") } else { @("-gcodeview") }
      }
      AssumeFunctional  = $true
    }

    GNUCXX = @{
      Executable        = [IO.Path]::Combine((Get-ProjectToolchainBin $BuildPlatform Stage1Compilers), "clang++.exe")
      DriverStyle       = [DriverStyle]::GNU
      Flags             = @("-fno-stack-protector", "-ffunction-sections", "-fdata-sections", "-fomit-frame-pointer", "-finline-functions")
      DebugFlags        = { param([string] $Format)
        if ($Format -eq "dwarf") { @("-gdwarf") } else { @("-gcodeview") }
      }
      AssumeFunctional  = $true
    }

    Swift = @{
      Executable        = [IO.Path]::Combine((Get-ProjectToolchainBin $BuildPlatform Stage1Compilers), "swiftc.exe")
      DriverStyle       = [DriverStyle]::Swift
      Flags             = @()
      DebugFlags        = { param([string] $Format)
        @("-g", "-debug-info-format=${Format}")
      }
      AssumeFunctional  = $true
      SourceInfoMapping = $true
    }
  }
}

$Compilers.Host = @{
  C = if ($UseHostToolchain) { $Compilers.MSVC.C } else { $Compilers.Pinned.C }
  CXX = if ($UseHostToolchain) { $Compilers.MSVC.CXX } else { $Compilers.Pinned.CXX }
}

$Assemblers = @{
  MSVC = @{
    Executable        = { param([Hashtable] $Platform)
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
    Executable        = { param([Hashtable] $Platform)
      Join-Path -Path (Get-PinnedToolchainToolsDir) -ChildPath "clang-cl.exe"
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
    Executable        = { param([Hashtable] $Platform)
      [IO.Path]::Combine((Get-ProjectToolchainBin $BuildPlatform Stage1Compilers), "clang-cl.exe")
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

$Assemblers.Host = if ($UseHostToolchain) { $Assemblers.MSVC } else { $Assemblers.Pinned }

# Build-CMakeProject configures the projects before building them, unless this is
# "Build" and they are configured.
$CMakeMode = "All"

function Build-CMakeProject {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [string] $Src,
    [string] $Bin,
    [string] $InstallTo = "",
    [hashtable] $Platform,
    [string] $Generator = "Ninja",
    [string] $CacheScript = "",
    [Hashtable] $Assembler = $null,
    [Hashtable] $CCompiler = $null,
    [Hashtable] $CXXCompiler = $null,
    [Hashtable] $SwiftCompiler = $null,
    [switch] $AddAndroidCMakeEnv = $false,
    [string] $SwiftSDK = $null,
    [hashtable] $Defines = @{}, # Values are either single strings or arrays of flags
    [string[]] $BuildTargets = @()
  )

  Write-Host -ForegroundColor Cyan "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] Building '$Src' to '$Bin' ..."

  $Stopwatch = [Diagnostics.Stopwatch]::StartNew()

  Invoke-IsolatingEnvVars {
    if ($Platform.OS -eq [OS]::Windows) {
      Invoke-VsDevShell $Platform
    }

    if ($AddAndroidCMakeEnv) {
      # Set generic android options if we need to build an Android runtime component
      # while building the compiler. Use an environment variable to pass it, to
      # ensure that it can be accessed from the cmake cache file.
      $env:NDKPATH = Get-AndroidNDKPath
    }

    $UseASM = $Assembler -ne $null
    $UseC = $CCompiler -ne $null
    $UseCXX = $CXXCompiler -ne $null
    $UseSwift = $SwiftCompiler -ne $null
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
    $env:CMAKE_ROOT = (Get-CMake).CMakeRoot
    $CMakeBin = (Get-CMake).Path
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
          $ASMDialect = $Assembler.Dialect

          Add-KeyValueIfNew $Defines "CMAKE_${ASMDialect}_COMPILER" (& $Assembler.Executable $Platform)
          Add-KeyValueIfNew $Defines "CMAKE_${ASMDialect}_FLAGS" (& $Assembler.Flags $Platform)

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
                $(& $Assembler.DebugFlags $PlatformDebugFormat)
            }
          }
        }

        if ($UseC) {
          Add-KeyValueIfNew $Defines CMAKE_C_COMPILER $CCompiler.Executable
          Add-KeyValueIfNew $Defines CMAKE_C_COMPILER_TARGET $Platform.Triple
          Add-FlagsDefine $Defines CMAKE_C_FLAGS $CCompiler.Flags

          if ($DebugInfo) {
            Add-FlagsDefine $Defines CMAKE_C_FLAGS $(& $CCompiler.DebugFlags $PlatformDebugFormat)
          }
        }

        if ($UseCXX) {
          Add-KeyValueIfNew $Defines CMAKE_CXX_COMPILER $CXXCompiler.Executable
          Add-KeyValueIfNew $Defines CMAKE_CXX_COMPILER_TARGET $Platform.Triple
          Add-FlagsDefine $Defines CMAKE_CXX_FLAGS $CXXCompiler.Flags

          # With clang-cl, CMake generates MSVC-style archive rules (/nologo /out:...).
          # If llvm-lib.exe is not found next to clang-cl.exe, CMake can fall back to
          # whatever 'ar' is on PATH (e.g. the installed toolchain's POSIX ar.exe),
          # causing a flags mismatch.  Explicitly pin CMAKE_AR to llvm-lib.exe from
          # the compiler bin directory so the right tool is always selected.
          if ($CXXCompiler.DriverStyle -eq [DriverStyle]::ClangCL) {
            $librarian = [IO.Path]::Combine([IO.Path]::GetDirectoryName($CXXCompiler.Executable), "llvm-lib.exe")
            if (Test-Path $librarian) {
              Add-KeyValueIfNew $Defines CMAKE_AR $librarian
            }
          }

          if ($DebugInfo) {
            Add-FlagsDefine $Defines CMAKE_CXX_FLAGS $(& $CXXCompiler.DebugFlags $PlatformDebugFormat)
          }
        }

        if ($UseSwift) {
          if ($SwiftCompiler.AssumeFunctional) {
            Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_WORKS "YES"
          }

          Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER $SwiftCompiler.Executable
          Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_TARGET $Platform.Triple
          # Skip compiler ID detection: avoids compiling+scanning a multi-MB test binary on every configure.
          Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_ID "Apple"

          Add-FlagsDefine $Defines CMAKE_Swift_FLAGS $SwiftCompiler.Flags
          if ($SwiftSDK) {
            Add-FlagsDefine $Defines CMAKE_Swift_FLAGS @("-sdk", $SwiftSDK)
          }
          if ($DebugInfo) {
            Add-FlagsDefine $Defines CMAKE_Swift_FLAGS $(& $SwiftCompiler.DebugFlags $PlatformDebugFormat)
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
          "$SourceCache\swift\utils\windows-clang-overrides.cmake"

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
        $AndroidNDKPath = Get-AndroidNDKPath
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
          Add-FlagsDefine $Defines CMAKE_C_FLAGS $CCompiler.Flags
          if ($DebugInfo) {
            Add-FlagsDefine $Defines CMAKE_C_FLAGS $(& $CCompiler.DebugFlags $PlatformDebugFormat)
          }
        }

        if ($UseCXX) {
          Add-KeyValueIfNew $Defines CMAKE_CXX_COMPILER_TARGET $Platform.Triple
          Add-FlagsDefine $Defines CMAKE_CXX_FLAGS $CXXCompiler.Flags
          if ($DebugInfo) {
            Add-FlagsDefine $Defines CMAKE_CXX_FLAGS $(& $CXXCompiler.DebugFlags $PlatformDebugFormat)
          }
        }

        if ($UseSwift) {
          if ($SwiftCompiler.AssumeFunctional) {
            Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_WORKS "YES"
          }

          # FIXME(compnerd) remove this once the old runtimes build path is removed.
          Add-KeyValueIfNew $Defines SWIFT_ANDROID_NDK_PATH "$AndroidNDKPath"

          Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER $SwiftCompiler.Executable
          Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_TARGET $Platform.Triple
          # Skip compiler ID detection: avoids compiling+scanning a multi-MB test binary on every configure.
          Add-KeyValueIfNew $Defines CMAKE_Swift_COMPILER_ID "Apple"

          Add-FlagsDefine $Defines CMAKE_Swift_FLAGS $SwiftCompiler.Flags
          if ($SwiftSDK) {
            # TODO: CMake does not yet have support for passing `CMAKE_SYSROOT`
            # to the Swift compiler yet.  Once we have that, we can drop
            # `-sysroot $AndroidSysroot` here.
            Add-FlagsDefine $Defines CMAKE_Swift_FLAGS @("-sdk", $SwiftSDK, "-sysroot", $AndroidSysroot)
          }
          if ($DebugInfo) {
            Add-FlagsDefine $Defines CMAKE_Swift_FLAGS $(& $SwiftCompiler.DebugFlags $PlatformDebugFormat)
          } else {
            Add-FlagsDefine $Defines CMAKE_Swift_FLAGS @("-gnone")
          }

          Add-FlagsDefine $Defines CMAKE_Swift_FLAGS @(
            "-Xclang-linker", "-target", "-Xclang-linker", $Platform.Triple,
            "-Xclang-linker", "--sysroot", "-Xclang-linker", $AndroidSysroot,
            "-Xclang-linker", "-resource-dir", "-Xclang-linker", "${AndroidPrebuiltRoot}\lib\clang\$($(Get-AndroidNDK).ClangVersion)"
          )
        }

        if (($UseASM -and $Assembler.AssumeFunctional) -or ($UseC -and $CCompiler.AssumeFunctional) -or ($UseCXX -and $CXXCompiler.AssumeFunctional)) {
          # Use a built lld linker as the Android's NDK linker might be too old
          # and not support all required relocations needed by the Swift
          # runtime.
          $Executable = if ($UseC) {
            $CCompiler.Executable
          } elseif ($UseCXX) {
            $CXXCompiler.Executable
          } elseif ($UseASM) {
            (& $Assembler.Executable $Platform)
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
            Add-KeyValueIfNew $Defines CMAKE_PROJECT_INCLUDE "$SourceCache\swift\utils\android-overrides.cmake"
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
      $env:LLVM_CACHE_CAS_PATH = "$ObjectStore"
      $SyntheticSourceCache = '\\swift\SourceCache$'
      $SyntheticBinaryCache = '\\swift\BinaryCache$'
      $CASPrefixMappings = [ordered]@{
        [IO.Path]::GetFullPath($SourceCache.FullName) = $SyntheticSourceCache;
        [IO.Path]::GetFullPath($BinaryCache.FullName) = $SyntheticBinaryCache;
      }
      $env:LLVM_CACHE_PREFIX_MAPS = ($CASPrefixMappings.GetEnumerator() | ForEach-Object {
        "$($_.Key)=$($_.Value)"
      }) -join ";"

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

      if ($LauncherSafe -and $UseC -and $CCompiler.DriverStyle -ne [DriverStyle]::CL) {
        Add-FlagsDefine $Defines CMAKE_C_FLAGS $ClangCachingFlags
        Add-KeyValueIfNew $Defines CMAKE_C_COMPILER_LAUNCHER `
            (Join-Path -Path (Split-Path $CCompiler.Executable) -ChildPath "clang-cache.exe")
      }

      if ($LauncherSafe -and $UseCXX -and $CXXCompiler.DriverStyle -ne [DriverStyle]::CL) {
        Add-FlagsDefine $Defines CMAKE_CXX_FLAGS $ClangCachingFlags
        Add-KeyValueIfNew $Defines CMAKE_CXX_COMPILER_LAUNCHER `
            (Join-Path -Path (Split-Path $CXXCompiler.Executable) -ChildPath "clang-cache.exe")
      }

      if ($UseSwift) {
        $SwiftCachingFlags = @(
          "-explicit-module-build",
          "-cache-compile-job",
          "-cas-path", $ObjectStore,
          "-incremental-dependency-scan",
          "-file-compilation-dir", $SyntheticBinaryCache
        )

        if ($SwiftCompiler.SourceInfoMapping) {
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

    Add-KeyValueIfNew $Defines CMAKE_MAKE_PROGRAM "$((Get-Ninja).Path)"

    # Generate the project
    $cmakeGenerateArgs = @("-B", $Bin, "-S", $Src, "-G", $Generator)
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

    if ($CMakeMode -ne "Build" -or -not (Test-Path "$Bin\CMakeCache.txt")) {
      Write-Host "$CMakeBin $cmakeGenerateArgs"
      Invoke-Program $CMakeBin @cmakeGenerateArgs
    } else {
      Write-Host "Using the configuration of '$Bin'"
    }

    # Build all requested targets in one invocation. Test targets such as
    # ExperimentalTest do not depend on the default target, so build it first.
    if ($BuildTargets -contains "default") {
      Invoke-Program $CMakeBin --build $Bin
    }
    $Targets = @($BuildTargets | Where-Object { $_ -ne "default" })
    if ($Targets.Length -gt 0) {
      Invoke-Program $CMakeBin --build $Bin --target @Targets
    }

    if ($BuildTargets.Length -eq 0 -and $InstallTo) {
      Invoke-Program $CMakeBin --build $Bin --target install
    }
  }

  Write-Host -ForegroundColor Cyan "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] Finished building '$Src' to '$Bin' in $($Stopwatch.Elapsed)"
  Write-Host ""
}

enum SPMBuildAction {
  # 'swift build'
  Build
  # 'swift test'
  Test
  # 'swift test --parallel'
  TestParallel
}

function Build-SPMProject {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [SPMBuildAction] $Action,
    [string] $Src,
    [string] $Bin,
    [hashtable] $Platform,
    [string] $Configuration = "release",
    [Parameter(ValueFromRemainingArguments)]
    [string[]] $AdditionalArguments
  )

  $ActionForOutput = switch ($Action) {
    Build { "Building" }
    Test { "Testing" }
    TestParallel { "Testing" }
  }

  Write-Host -ForegroundColor Cyan "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] $ActionForOutput '$Src' to '$Bin' ..."

  $Stopwatch = [Diagnostics.Stopwatch]::StartNew()

  Invoke-IsolatingEnvVars {

    $HostSDKRoot = Get-SwiftSDK -OS $HostPlatform.OS
    $HostRuntimeBin = Get-SDKRuntimeBin $HostPlatform $HostSDKRoot
    $env:Path = "$HostRuntimeBin;$($HostPlatform.ToolchainInstallRoot)\usr\bin;${env:Path}"
    $env:SDKROOT = $HostSDKRoot
    $env:SWIFTCI_USE_LOCAL_DEPS = "1"

    $Arguments = @(
      "--scratch-path", $Bin,
      "--package-path", $Src,
      "-c", $Configuration
    )
    if ($DebugInfo) {
      $Arguments += @("-debug-info-format", $Platform.DebugFormat)
    } else {
      $Arguments += @("-debug-info-format", "none")
    }

    switch ($Action) {
      Build {
        $ActionName = "build"
      }
      Test {
        $ActionName = "test"
      }
      TestParallel {
        $ActionName = "test"
        $Arguments += @("--parallel")
      }
    }

    Invoke-Program swift $ActionName @Arguments @AdditionalArguments
  }

  Write-Host -ForegroundColor Cyan "[$([DateTime]::Now.ToString("yyyy-MM-dd HH:mm:ss"))] Finished building '$Src' to '$Bin' in $($Stopwatch.Elapsed)"
  Write-Host ""
}

function Build-WiXProject() {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Position = 0, Mandatory = $true)]
    [string]$FileName,
    [Parameter(Mandatory = $true)]
    [hashtable]$Platform,
    [switch]$Bundle,
    [hashtable]$Properties = @{}
  )

  $ProductVersionArg = $ProductVersion
  if (-not $Bundle) {
    # WiX accepts a semantic version string for Bundles, but Packages still
    # require a purely numerical version number,
    # so trim any semantic versioning suffixes
    $ProductVersionArg = [regex]::Replace($ProductVersion, "[-+].*", "")
  }

  $Properties = $Properties.Clone()
  Add-KeyValueIfNew $Properties Configuration Release
  Add-KeyValueIfNew $Properties BaseOutputPath "$BinaryCache\$($Platform.Triple)\installer\"
  Add-KeyValueIfNew $Properties ProductArchitecture $Platform.Architecture.VSName
  Add-KeyValueIfNew $Properties ProductVersion $ProductVersionArg
  Add-KeyValueIfNew $Properties AcceptEula $WiX.EulaIdentifier

  $MSBuildArgs = @( "-noLogo", "-maxCpuCount", "-restore", "$SourceCache\swift-installer-scripts\platforms\Windows\$FileName" )
  foreach ($Property in $Properties.GetEnumerator()) {
    if ($Property.Value -is [string] -and $Property.Value.Contains(" ")) {
      $MSBuildArgs += "-p:$($Property.Key)=$($Property.Value.Replace('\', '\\'))"
    } else {
      $MSBuildArgs += "-p:$($Property.Key)=$($Property.Value)"
    }
  }
  $MSBuildArgs += "-binaryLogger:$BinaryCache\$($Platform.Triple)\msi\$($Platform.Architecture.VSName)-$([System.IO.Path]::GetFileNameWithoutExtension($FileName)).binlog"
  $MSBuildArgs += "-detailedSummary:False"

  Invoke-WithDotNetRuntime {
    Write-Host "$msbuild $MSBuildArgs"
    Invoke-Program $msbuild @MSBuildArgs
  }
}

# TODO(compnerd): replace this with Get-{Build,Host,Target}ProjectBinaryCache
function Get-CMarkBinaryCache([Hashtable] $Platform) {
  return "$BinaryCache\$($Platform.Triple)\cmark-gfm-0.29.0.gfm.13"
}

function Build-CMark([Hashtable] $Platform) {
  Build-CMakeProject `
    -Src $SourceCache\cmark `
    -Bin (Get-CMarkBinaryCache $Platform) `
    -InstallTo "$(Get-InstallDir $Platform)\Toolchains\$ProductVersion+Asserts\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.Host.C `
    -CXXCompiler $Compilers.Host.CXX `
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

  $CMarkBinaryCache = Get-CMarkBinaryCache $Platform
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
  Build-CMakeProject `
    -Src $SourceCache\llvm-project\llvm `
    -Bin (Get-ProjectBinaryCache $Platform BuildTools) `
    -Platform $Platform `
    -Assembler $Assemblers.Host `
    -CCompiler $Compilers.Host.C `
    -CXXCompiler $Compilers.Host.CXX `
    -BuildTargets llvm-tblgen,clang-tblgen,clang-tidy-confusable-chars-gen,lldb-tblgen,llvm-config,swift-def-to-strings-converter,swift-serialize-diagnostics,swift-compatibility-symbols `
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
      "cmark-gfm_DIR" = "$(Get-InstallDir $Platform)\Toolchains\$ProductVersion+Asserts\usr\lib\cmake";
    }
}

function Build-EarlySwiftDriver([Hashtable] $Platform) {
  Build-CMakeProject `
    -Src $SourceCache\swift-driver `
    -Bin (Get-ProjectBinaryCache $Platform EarlySwiftDriver) `
    -Platform $Platform `
    -CCompiler $Compilers.Pinned.C `
    -CXXCompiler $Compilers.Pinned.CXX `
    -SwiftCompiler $Compilers.Pinned.Swift `
    -SwiftSDK (Get-PinnedToolchainSDK -OS $Platform.OS) `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      BUILD_TESTING = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      # TODO(compnerd) - remove `-Xfrontend -use-static-resource-dir` - this is inferred by the `-static-stdlib`.
      CMAKE_Swift_FLAGS = @("-static-stdlib", "-Xfrontend", "-use-static-resource-dir");
      SWIFT_DRIVER_BUILD_TOOLS = "NO";
      SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
      SQLite3_LIBRARY = "$(Get-ProjectBinaryCache $Platform EarlySwiftDriverSQLite)\SQLite3.lib";

      # Prevent re-cloning the sources
      FETCHCONTENT_SOURCE_DIR_ARGUMENTPARSER = "$SourceCache\swift-argument-parser";
      FETCHCONTENT_SOURCE_DIR_LLBUILD = "$SourceCache\llbuild";
      FETCHCONTENT_SOURCE_DIR_TOOLSSUPPORTCORE = "$SourceCache\swift-tools-support-core";
    }
}

function Write-PList {
  [CmdletBinding(PositionalBinding = $false)]
  param
  (
    [Parameter(Mandatory = $true)]
    [PSCustomObject] $Settings,
    [Parameter(Mandatory = $true)]
    [string] $Path
  )

  Invoke-Program "$(Get-PythonExecutable)" -c "import plistlib; print(str(plistlib.dumps($(($Settings | ConvertTo-JSON -Compress) -replace '"', "'")), encoding='utf-8'))" `
      -OutFile $Path
}

function Load-LitTestOverrides($Filename) {
  function Select-LitTestOverrides($Prefix) {
    $MatchingLines = Get-Content $Filename | Select-String -Pattern "`^${Prefix}.*$"
    return $MatchingLines | ForEach-Object { ($_ -replace $Prefix,"").Trim() }
  }

  $TestsToXFail = Select-LitTestOverrides "xfail"
  Write-Host "TestsToXFail=$TestsToXFail"
  if ($TestsToXFail -and $TestsToXFail.Length -ne 0) {
    $env:LIT_XFAIL = $TestsToXFail -join ";"
  }
  $TestsToSkip = Select-LitTestOverrides "skip"
  Write-Host "TestsToSkip=$TestsToSkip"
  if ($TestsToSkip -and $TestsToSkip.Length -gt 0) {
    $env:LIT_FILTER_OUT = "($($TestsToSkip -join '|'))"
  }
}

function Build-CDispatch([Hashtable] $Platform,
                         [Hashtable] $CCompiler,
                         [Hashtable] $CXXCompiler,
                         [string]    $Phase,
                         [switch]    $Static = $false) {
  Build-CMakeProject `
    -Src $SourceCache\swift-corelibs-libdispatch `
    -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Phase}CDispatch")) `
    -BuildTargets default `
    -Platform $Platform `
    -CCompiler $CCompiler `
    -CXXCompiler $CXXCompiler `
    -Defines (@{
      BUILD_SHARED_LIBS = $(if ($Static) { "NO" } else { "YES" });
      BUILD_TESTING = "NO";
      ENABLE_SWIFT = "NO";
    } + $(if ($Platform.OS -eq [OS]::Android) {
      # libdispatch doesn't use libc++, but with the shared C++ runtime it would
      # take `__emutls_get_address` from it and depend on libc++_shared.so.
      @{ CMAKE_ANDROID_STL_TYPE = "c++_static" }
    } else {
      @{}
    }))
}

function Get-CompilersDefines([Hashtable] $Platform,
                              [string]    $Variant,
                              [switch]    $Test,
                              [string]    $SwiftSDK = (Get-PinnedToolchainSDK -OS $Platform.OS),
                              [string]    $DispatchPackage = $null) {
  $BuildTools = [IO.Path]::Combine((Get-ProjectBinaryCache $BuildPlatform BuildTools), "bin")
  $PythonRoot = [IO.Path]::Combine((Get-PythonPath $Platform), "tools")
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
    Python3_EXECUTABLE = (Get-PythonExecutable);
    Python3_INCLUDE_DIR = "$PythonRoot\include";
    Python3_LIBRARY = "$PythonRoot\libs\$PythonLibName.lib";
    Python3_ROOT_DIR = $PythonRoot;
    Python3_VERSION = $PythonVersion;
    SWIFT_TOOLCHAIN_VERSION = "${ToolchainIdentifier}";
    SWIFT_BUILD_SWIFT_SYNTAX = "YES";
    SWIFT_CLANG_LOCATION = (Get-PinnedToolchainToolsDir);
    SWIFT_EARLY_SWIFT_DRIVER_BUILD = $(if ($Platform -eq $BuildPlatform) { "$(Get-ProjectBinaryCache $BuildPlatform EarlySwiftDriver)\bin" } else { "" })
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
                         [Hashtable] $Assembler        = $Assemblers.Host,
                         [Hashtable] $CCompiler        = $Compilers.Host.C,
                         [Hashtable] $CXXCompiler      = $Compilers.Host.CXX,
                         [Hashtable] $SwiftCompiler    = $Compilers.Pinned.Swift,
                         [string]    $SwiftSDK         = (Get-PinnedToolchainSDK -OS $Platform.OS),
                         [string]    $ToolchainRoot    = "$(Get-InstallDir $Platform)\Toolchains\$ProductVersion+$Variant",
                         [string]    $RuntimeLocation  = $null,
                         [string]    $DispatchPackage  = $null,
                         [string]    $CacheScript      = "$SourceCache\swift\cmake\caches\Windows-$($Platform.Architecture.LLVMName).cmake") {
  New-Item -ItemType Directory -Path $BinaryCache\$($HostPlatform.Triple) -ErrorAction Ignore | Out-Null

  Invoke-IsolatingEnvVars {
    $env:CMAKE_BUILD_PARALLEL_LEVEL = [Environment]::ProcessorCount + 4
    Build-CMakeProject `
      -Src $SourceCache\llvm-project\llvm `
      -Bin (Get-ProjectBinaryCache $Platform $Project) `
      -InstallTo "$ToolchainRoot\usr" `
      -Platform $Platform `
      -Assembler $Assembler `
      -CCompiler $CCompiler `
      -CXXCompiler $CXXCompiler `
      -SwiftCompiler $SwiftCompiler `
      -SwiftSDK $SwiftSDK `
      -BuildTargets @("install-distribution") `
      -CacheScript $CacheScript `
      -Defines (Get-CompilersDefines $Platform $Variant -SwiftSDK $SwiftSDK -DispatchPackage $DispatchPackage)
  }

  Copy-CMarkRuntimeToToolchain $Platform $ToolchainRoot
  if ($RuntimeLocation) {
    Copy-WindowsRuntimeToToolchain $Platform $ToolchainRoot $RuntimeLocation
  }
}

function Write-ToolchainInfo([Hashtable] $Platform,
                             [string]    $Variant       = "Asserts",
                             [string]    $ToolchainRoot = $(if ($Variant -eq "NoAsserts") { $Platform.NoAssertsToolchainInstallRoot } else { $Platform.ToolchainInstallRoot })) {
  $Settings = @{
    FallbackLibrarySearchPaths = @("usr/bin")
    Identifier = "${ToolchainIdentifier}.${Variant}"
    Version = "${ProductVersion}"
  }
  Write-PList -Settings $Settings -Path "$ToolchainRoot\ToolchainInfo.plist"
}

function Get-WindowsSxSRuntimeDLLs([string] $RuntimeSourceDir) {
  $DeveloperDLLs = [System.Collections.Generic.HashSet[string]]::new(
    [System.StringComparer]::OrdinalIgnoreCase
  )
  foreach ($DLL in @(
    "Testing",
    "_Testing_Foundation",
    "_Testing_WinSDK",
    "_TestingInterop",
    "XCTest"
  )) {
    [void]$DeveloperDLLs.Add($DLL)
  }

  Get-ChildItem -Path $RuntimeSourceDir -Filter "*.dll" -File |
    Where-Object {
      -not $DeveloperDLLs.Contains([IO.Path]::GetFileNameWithoutExtension($_.Name))
    } |
    Sort-Object Name
}

# Bind Windows toolchain executables to the Swift runtime they were linked
# against, instead of whichever runtime DLLs happen to sit next to them.
# In-process plugins inherit the EXE activation context and use the same
# private SxS bundle.  The build-tree test phase must use the bundle form:
# swift-test-stdlib later produces a flat runtime layout in bin\, which would
# overwrite or shadow per-DLL private assembly directories.
function Set-WindowsSxSToolchainRuntime {
  [CmdletBinding()]
  param(
    [Parameter(Mandatory)] [string]   $BinaryDir,
    [Parameter(Mandatory)] [string]   $RuntimeSourceDir,
    [Parameter(Mandatory)] [string[]] $Tools,
    # Keep this distinct from every DLL basename in $BinaryDir; SxS probes
    # `<assemblyName>.dll` before `<assemblyName>\`.
    [string]                          $AssemblyName          = "swiftToolchainRuntime",
    # Windows SxS requires the canonical four-part `a.b.c.d` form.
    [string]                          $AssemblyVersion       = "1.0.0.0",
    [Parameter(Mandatory)] [string]   $ProcessorArchitecture,
    [string]                          $PublicKeyToken        = $WindowsSxSAssemblyPublicKeyToken
  )

  if (-not (Test-Path $BinaryDir)) {
    throw "Set-WindowsSxSToolchainRuntime: BinaryDir '$BinaryDir' does not exist"
  }
  if (-not (Test-Path $RuntimeSourceDir)) {
    # Running without -Toolchain may happen before the runtime is installed.
    Write-Warning "Set-WindowsSxSToolchainRuntime: RuntimeSourceDir '$RuntimeSourceDir' does not exist; skipping SxS bind"
    return
  }

  if ($AssemblyVersion -notmatch '^\d+\.\d+\.\d+\.\d+$') {
    throw "Set-WindowsSxSToolchainRuntime: AssemblyVersion '$AssemblyVersion' is not in the required 4-part 'a.b.c.d' form (Windows SxS rejects any other shape)."
  }

  Write-Host "Set-WindowsSxSToolchainRuntime: source            = '$RuntimeSourceDir'"
  Write-Host "Set-WindowsSxSToolchainRuntime: destination       = '$BinaryDir'"
  Write-Host "Set-WindowsSxSToolchainRuntime: assembly name     = $AssemblyName"
  Write-Host "Set-WindowsSxSToolchainRuntime: assembly version  = $AssemblyVersion"
  Write-Host "Set-WindowsSxSToolchainRuntime: architecture      = $ProcessorArchitecture"

  $DLLItems = @(Get-WindowsSxSRuntimeDLLs $RuntimeSourceDir)
  if (-not $DLLItems) {
    Write-Warning "Set-WindowsSxSToolchainRuntime: no *.dll found under '$RuntimeSourceDir'; skipping SxS bind"
    return
  }
  Write-Host "Set-WindowsSxSToolchainRuntime: globbed $($DLLItems.Count) *.dll from source"

  # Use one bundle assembly so the later flat runtime DLLs can coexist with the
  # test tool binding.  A per-DLL private layout is correct for the final
  # install image, but it is not stable while the build tree is still producing
  # flat runtime DLLs in bin\.
  $AssemblyDir = Join-Path $BinaryDir $AssemblyName
  New-Item -ItemType Directory -Path $AssemblyDir -Force | Out-Null

  Write-Host "Set-WindowsSxSToolchainRuntime: staging $($DLLItems.Count) DLLs into bundle assembly '$AssemblyName':"
  $StagedFiles = New-Object System.Collections.Generic.List[string]
  foreach ($DLL in $DLLItems) {
    $StagedDLL = Join-Path $AssemblyDir $DLL.Name
    Copy-Item -Path $DLL.FullName -Destination $StagedDLL -Force
    Write-Host ("  [{0,-32}]  {1,10:N0}b  ->  {2}" -f $DLL.Name, $DLL.Length, $StagedDLL)
    [void]$StagedFiles.Add($DLL.Name)
  }

  $FilesXml = ($StagedFiles | ForEach-Object { "  <file name=`"$_`"/>" }) -join "`r`n"
  $BundleManifest = @"
<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0">
  <assemblyIdentity
      name="$AssemblyName"
      processorArchitecture="$ProcessorArchitecture"
      publicKeyToken="$PublicKeyToken"
      type="win32"
      version="$AssemblyVersion" />
$FilesXml
</assembly>
"@
  $BundleManifestPath = Join-Path $AssemblyDir "$AssemblyName.manifest"
  Set-Content -Path $BundleManifestPath -Value $BundleManifest -Encoding UTF8
  Write-Host "Set-WindowsSxSToolchainRuntime: wrote bundle assembly manifest -> '$BundleManifestPath'"

  $Dependency = [pscustomobject]@{
    Name                  = $AssemblyName
    Version               = $AssemblyVersion
    ProcessorArchitecture = $ProcessorArchitecture
    PublicKeyToken        = $PublicKeyToken
  }
  foreach ($Tool in $Tools) {
    $ToolPath = if ([System.IO.Path]::IsPathRooted($Tool)) {
      $Tool
    } else {
      Join-Path $BinaryDir $Tool
    }
    if (-not (Test-Path $ToolPath)) {
      Write-Warning "Set-WindowsSxSToolchainRuntime: tool '$ToolPath' does not exist; skipping"
      continue
    }

    Write-Host "Set-WindowsSxSToolchainRuntime: binding '$ToolPath' to assembly '$AssemblyName' v$AssemblyVersion"
    Set-WindowsExecutableManifestDependencies $ToolPath @($Dependency) "Set-WindowsSxSToolchainRuntime"
  }
}

# Return the imported DLL names from a PE file.  Use the pinned host toolchain
# so this also works while cross-compiling a non-host Windows toolchain.
function Get-DLLImports([string] $Path) {
  if (-not (Test-Path $Path)) {
    throw "Get-DLLImports: '$Path' does not exist"
  }
  $ReadObj = Join-Path -Path (Get-PinnedToolchainToolsDir) -ChildPath "llvm-readobj.exe"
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
    Ensure-WindowsAssemblyManifest `
      -ImagePath              $StagedDLL `
      -AssemblyVersion        $AssemblyVersion `
      -ProcessorArchitecture  $ProcessorArchitecture `
      -PublicKeyToken         $PublicKeyToken `
      -LogPrefix              "Set-WindowsSxSToolchainRuntimePerDLL"
    Assert-WindowsManifestResourcesAreSxSSafe $StagedDLL "Set-WindowsSxSToolchainRuntimePerDLL"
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

# The test suites of the compilers, with the targets that build what they need
# and the targets that run them.
$CompilerTestSuites = [ordered]@{
  "llvm"       = @{ Depends = @("llvm-test-depends");  Target = "check-llvm" };
  "clang"      = @{ Depends = @("clang-test-depends"); Target = "check-clang" };
  "lld"        = @{ Depends = @("lld-test-depends");   Target = "check-lld" };
  # check-swift does not depend on SwiftCompilerPlugin, but the macro tests need it.
  "swift"      = @{ Depends = @("SwiftCompilerPlugin", "swift-test-depends"); Target = "check-swift" };
  "lldb"       = @{ Depends = @("lldb-api-test-deps", "lldb-shell-test-deps", "lldb-unit-test-deps"); Target = "check-lldb" };
  "lldb-swift" = @{ Depends = @("lldb-test-deps", "lldb-unit-test-deps"); Target = "check-lldb-swift" };
}

# Runs the lit command of a check target, without building what it depends on.
# Ninja runs these commands one at a time, so running them directly lets the
# suites of one build tree run at the same time. With $Paths, the command runs
# these tests instead of the test directories of the target.
function Invoke-LitTarget([string] $Bin, [string] $Target, [string[]] $Paths = @()) {
  $Ninja = (Get-Ninja).Path

  # Follow the phony targets of CMake to the custom command that runs lit.
  $Nodes = New-Object System.Collections.Queue
  $Nodes.Enqueue($Target)
  $Commands = @()
  while ($Nodes.Count -gt 0) {
    $Node = $Nodes.Dequeue()
    $Query = @(& $Ninja -C $Bin -t query $Node)
    if ($LastExitCode -ne 0) {
      throw "ninja could not find '$Node' in '$Bin'"
    }
    $Rule = ""
    $Inputs = @()
    foreach ($Line in $Query) {
      if ($Line -match "^  input: (.+)$") {
        $Rule = $Matches[1]
      } elseif ($Line -match "^  outputs:") {
        break
      } elseif ($Line -match "^    ([^|].*)$") {
        $Inputs += $Matches[1]
      }
    }
    if ($Rule -eq "phony") {
      foreach ($InputNode in $Inputs) {
        if ($InputNode -match "/CMakeFiles/|(^|/)check-[^/]*$") {
          $Nodes.Enqueue($InputNode)
        }
      }
    } elseif ($Rule) {
      $Commands += @(& $Ninja -C $Bin -t commands -s $Node | Where-Object { $_ -match "lit" })
    }
  }
  if ($Commands.Count -ne 1) {
    throw "Expected one command for '$Target', found $($Commands.Count)."
  }

  $Command = $Commands[0]
  if ($Paths) {
    # The command ends with the test directories, in the build tree.
    $Pattern = '^(.*?)((?:\s+' + [Regex]::Escape($Bin.Replace("\", "/")) + '/[^\s"]*)+)("?)$'
    if ($Command -notmatch $Pattern) {
      throw "Cannot find the test directories in the command of '$Target': $Command"
    }
    $QuotedPaths = @($Paths | ForEach-Object { '"' + $_ + '"' }) -join " "
    $Command = $Matches[1] + " " + $QuotedPaths + $Matches[3]
  }

  # Run the command line as ninja would.
  if ($Command -notmatch '^("[^"]+"|\S+)\s+(.*)$') {
    throw "Cannot parse the command of '$Target': $Command"
  }
  Write-Host $Command
  $Process = Start-Process -FilePath $Matches[1].Trim('"') -ArgumentList $Matches[2] -NoNewWindow -PassThru
  # Windows PowerShell only reports the exit code after the handle was opened.
  $null = $Process.Handle
  $Process.WaitForExit()
  if ($Process.ExitCode -ne 0) {
    throw "$Target failed with exit code $($Process.ExitCode)"
  }
}

function Test-Compilers([Hashtable] $Platform, [string[]] $Suites, [switch] $Build, [switch] $Run) {
  Invoke-IsolatingEnvVars {
    $SwiftSDK = Get-SwiftSDK -OS $Platform.OS
    $SwiftRuntime = Get-SDKRuntimeBin $Platform $SwiftSDK
    $Stage2BinDir = [IO.Path]::Combine((Get-ProjectBinaryCache $Platform Stage2Compilers), "bin")
    $CDispatchBinaryCache = Get-ProjectBinaryCache $Platform DynamicCDispatch
    $env:Path = "$SwiftRuntime;$Stage2BinDir;$CDispatchBinaryCache;$CDispatchBinaryCache\bin;$(Get-CMarkBinaryCache $Platform)\src;$env:Path;$VSInstallRoot\DIA SDK\bin\$($HostPlatform.Architecture.VSName);$UnixToolsBinDir"
    $env:PYTHONUTF8 = "1"
    # lit writes the tests that failed to stdout and its warnings to stderr, which
    # BuildMulti.ps1 logs to the same file, so they must not be buffered.
    $env:PYTHONUNBUFFERED = "1"
    $CompilerCache = Get-ProjectBinaryCache $Platform Stage2Compilers

    if ($Build) {
      # CMake keeps the configuration of the toolchain build, and only changes
      # what the tests need.
      $TestingDefines = @{
        # The NoAsserts compilers of -IncludeNoAsserts build in this tree too.
        LLVM_ENABLE_ASSERTIONS = "YES";
        SWIFT_BUILD_DYNAMIC_SDK_OVERLAY = "YES";
        SWIFT_BUILD_DYNAMIC_STDLIB = "YES";
        SWIFT_BUILD_REMOTE_MIRROR = "YES";
        # Stage2 tests must use the freshly-built native tools, not Stage1.
        SWIFT_NATIVE_SWIFT_TOOLS_PATH = $Stage2BinDir;
        # check-swift depends on swift-backtrace-${SDK}; build the libexec helpers
        # with the rest of the test targets.
        SWIFT_BUILD_LIBEXEC = "YES";
        # Keep %host-build-swift on the same platform SDK that Stage2 uses.
        SWIFT_HOST_SDKROOT = $SwiftSDK;
      }

      if ($Suites -contains "lldb" -or $Suites -contains "lldb-swift") {
        $SwiftRTSubdir = "lib\swift\windows"

        # Transitive dependency closure of _lldb.pyd.
        $LLDBSitePackages = "$CompilerCache\lib\site-packages\lldb"
        New-Item -ItemType Directory -Force $LLDBSitePackages | Out-Null
        foreach ($RuntimeDLL in @(Get-WindowsSxSRuntimeDLLs $SwiftRuntime)) {
          Copy-Item -Path $RuntimeDLL.FullName -Destination $LLDBSitePackages -Force
        }
        $LLDBRuntimeDLLs = @(Get-ChildItem -Path "$CompilerCache\bin" -Filter "_CompilerSwift*.dll" -File)
        $LLDBRuntimeDLLs += Get-Item "$(Get-CMarkBinaryCache $Platform)\src\cmark-gfm.dll"
        # In the LLVM DLL build, liblldb.dll (and so _lldb.pyd) imports LLVM-<version>.dll.
        $LLDBRuntimeDLLs += Get-Item "$CompilerCache\bin\LLVM-$(Get-LLVMDylibVersion $CompilerCache).dll"
        foreach ($RuntimeDLL in $LLDBRuntimeDLLs) {
          Copy-Item -Path $RuntimeDLL.FullName -Destination $LLDBSitePackages -Force
        }

        # Runtime dependencies of repl_swift.exe.  The Stage2-compiled swiftCore.dll
        # already lives in $CompilerCache\bin and is what repl_swift.exe is linked
        # against, so only swiftrt.obj needs to be staged from the SDK here.
        New-Item -ItemType Directory -Force "$CompilerCache\$SwiftRTSubdir" | Out-Null
        Write-Host "Copying '$SwiftSDK\usr\$SwiftRTSubdir\$($Platform.Architecture.LLVMName)\swiftrt.obj' to '$CompilerCache\$SwiftRTSubdir'"
        Copy-Item `
          -Path "$SwiftSDK\usr\$SwiftRTSubdir\$($Platform.Architecture.LLVMName)\swiftrt.obj" `
          -Destination "$CompilerCache\$SwiftRTSubdir"
        $TestingDefines += @{
          LLDB_INCLUDE_TESTS = "YES";
          # Check for required Python modules in CMake
          LLDB_ENFORCE_STRICT_TEST_REQUIREMENTS = "YES";
          # No watchpoint support on windows: https://github.com/llvm/llvm-project/issues/24820
          LLDB_TEST_USER_ARGS = "--skip-category=watchpoint;--sysroot=$SwiftSDK";
          LLDB_TEST_SWIFT_DRIVER_EXTRA_FLAGS = "-sdk '$SwiftSDK'"
          LLDB_TEST_INFERIOR_RUNTIME_BIN = "$SwiftRuntime";
          # gtest sharding breaks llvm-lit's --xfail and LIT_XFAIL inputs: https://github.com/llvm/llvm-project/issues/102264
          LLVM_LIT_ARGS = "-v --no-gtest-sharding --time-tests";
          # LLDB Unit tests link against this library
          LLVM_UNITTEST_LINK_FLAGS = "$SwiftSDK\usr\lib\swift\windows\$($Platform.Architecture.LLVMName)\swiftCore.lib";
        }
      }

      # Build and bind the runtime-loading tools before swift-test-stdlib can
      # repopulate bin\ with freshly-built runtime DLLs.  This path intentionally
      # uses the bundle SxS helper rather than the per-DLL install-layout helper
      # because the test build keeps producing flat runtime DLLs in bin\.  Reuse
      # the same configure arguments for the final build so ninja does not relink
      # away the manifests.
      $BuildCMakeArgs = @{
        Src           = [IO.Path]::Combine($SourceCache, "llvm-project", "llvm")
        Bin           = (Get-ProjectBinaryCache $Platform Stage2Compilers)
        InstallTo     = "$($Platform.ToolchainInstallRoot)\usr"
        Platform      = $Platform
        CCompiler     = $Compilers.Stage1.C
        CXXCompiler   = $Compilers.Stage1.CXX
        CacheScript   = [IO.Path]::Combine($SourceCache, "swift", "cmake", "caches", "Windows-$($Platform.Architecture.LLVMName).cmake")
        Defines       = $TestingDefines
      }

      Build-CMakeProject @BuildCMakeArgs -BuildTargets @(
        "swift-frontend",
        "sourcekitd-test",
        "swift-refactor",
        "swift-ide-test",
        "swift-plugin-server"
      )

      # Prefer the platform SDK runtime.  The pre-staged bundle fallback keeps
      # running without -Toolchain usable when the install image is absent.
      $Stage2LibexecSwiftDir = [IO.Path]::Combine($BuildCMakeArgs.Bin, "libexec", "swift")
      $RuntimeSourceCandidates = @(
        $SwiftRuntime,
        (Join-Path $Stage2BinDir "swiftToolchainRuntime")
      )
      Write-Host "SxS bind: searching for toolchain runtime source dir:"
      $RuntimeSource = $null
      foreach ($Candidate in $RuntimeSourceCandidates) {
        $Exists = Test-Path $Candidate
        $DllCount = if ($Exists) { (Get-ChildItem $Candidate -Filter '*.dll' -File -ErrorAction SilentlyContinue).Count } else { 0 }
        $Marker = if ($RuntimeSource) { "skip" } elseif ($Exists -and $DllCount -gt 0) { "USE" } else { "miss" }
        Write-Host ("  [{0,-4}] {1} ({2} dlls)" -f $Marker, $Candidate, $DllCount)
        if (-not $RuntimeSource -and $Exists -and $DllCount -gt 0) { $RuntimeSource = $Candidate }
      }
      if (-not $RuntimeSource) {
        throw "Test-Compilers: no Swift runtime DLLs found in any candidate ($($RuntimeSourceCandidates -join ', ')). The platform SDK runtime was not staged; build the toolchain/SDK (e.g. with -Toolchain) before running the test phase."
      }

      Invoke-IsolatingEnvVars {
        # Test-time tools execute on the build host.
        # TODO(Steelskin): `repl_swift.exe` is explicitly excluded here because
        # the test reconfigure here makes lldb compile expressions against the in-
        # tree resilient stdlib, which breaks SwiftREPL tests if `repl_swift.exe`
        # uses the shipped runtime instead.
        # See https://github.com/swiftlang/swift/issues/91537 for details.
        Invoke-VsDevShell $BuildPlatform
        Set-WindowsSxSToolchainRuntime `
          -BinaryDir              $Stage2BinDir `
          -RuntimeSourceDir       $RuntimeSource `
          -ProcessorArchitecture  $BuildPlatform.Architecture.VSName `
          -Tools                  @(
                                     "swift.exe",
                                     "swiftc.exe",
                                     "swift-driver.exe",
                                     "swift-frontend.exe",
                                     "swift-synthesize-interface.exe",
                                     "sil-opt.exe",
                                     "sourcekitd-test.exe",
                                     "swift-refactor.exe",
                                     "swift-ide-test.exe",
                                     "swift-plugin-server.exe",
                                     "swiftc-legacy-driver.exe",
                                     "lldb.exe"
                                   )
        # SxS only probes the EXE's own directory for the named assembly.
        if (Test-Path (Join-Path $Stage2LibexecSwiftDir "swift-backtrace.exe")) {
          Set-WindowsSxSToolchainRuntime `
            -BinaryDir              $Stage2LibexecSwiftDir `
            -RuntimeSourceDir       $RuntimeSource `
            -ProcessorArchitecture  $BuildPlatform.Architecture.VSName `
            -Tools                  @("swift-backtrace.exe")
        } else {
          Write-Warning "SxS bind: '$Stage2LibexecSwiftDir\swift-backtrace.exe' not present; skipping backtracer bind (Build-TestBacktrace did not run or failed)"
        }
      }

      # TODO(roman-bcny): Workaround for https://github.com/swiftlang/swift/issues/87970
      # Stdlib DLLs must be fully linked before swift-frontend compilations
      # that load them, otherwise the linker races with memory-mapped DLLs
      # causing LNK1104. Build swift-test-stdlib first to enforce ordering.
      # Some tests run Stage2 tools with a scrubbed PATH, so cmark's DLLs can't
      # be found via the PATH set above; put them beside the executables.
      foreach ($DLL in @("src\cmark-gfm.dll", "extensions\cmark-gfm-extensions.dll")) {
        $CMarkDLL = Join-Path (Get-CMarkBinaryCache $Platform) $DLL
        if (Test-Path $CMarkDLL) {
          Copy-Item -Force -Path $CMarkDLL -Destination $Stage2BinDir
        }
      }

      # The configuration is the same, so CMake does not run again. The suites
      # other than swift only build C++ before they run, which does not load the
      # stdlib DLLs, so it builds while the stdlib builds one module at a time.
      $CMakeMode = "Build"
      $OtherDepends = @($Suites | Where-Object { $_ -ne "swift" } | ForEach-Object { $CompilerTestSuites[$_].Depends })
      Build-CMakeProject @BuildCMakeArgs -BuildTargets (@("swift-test-stdlib") + $OtherDepends)
      if ($Suites -contains "swift") {
        Build-CMakeProject @BuildCMakeArgs -BuildTargets $CompilerTestSuites["swift"].Depends
      }
    }

    if ($Run) {
      foreach ($Suite in $Suites) {
        Record-OperationTime $Platform $CompilerTestSuites[$Suite].Target {
          Invoke-IsolatingEnvVars {
            # The tests build C and C++ code, as when ninja runs them.
            Invoke-VsDevShell $Platform
            if ($Suite -eq "lldb" -or $Suite -eq "lldb-swift") {
              # Override test filter for known issues in downstream LLDB
              Load-LitTestOverrides ([IO.Path]::GetFullPath([IO.Path]::Combine($PSScriptRoot, "..", "..", "llvm-project", "lldb", "test", "windows-swift-llvm-lit-test-overrides.txt")))
              $env:SDKROOT = $SwiftSDK
              # These runs exclude tests, which lit fails to write traces for.
              Invoke-LitTarget $CompilerCache $CompilerTestSuites[$Suite].Target
            } else {
              # The suites of a build tree can run at the same time, so each one
              # writes its traces to its own directory.
              Invoke-WithLitTimeTraces "$CompilerCache\lit-time-traces\$Suite" {
                Invoke-LitTarget $CompilerCache $CompilerTestSuites[$Suite].Target
              }
            }
          }
        }
      }
    }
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
    Build-CMakeProject `
      -Src "$SourceCache\mimalloc" `
      -Bin $MimallocBinaryCache `
      -InstallTo "$ToolchainRoot\usr" `
      -Platform $Platform `
      -CCompiler $Compilers.MSVC.C `
      -CXXCompiler $Compilers.MSVC.CXX `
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

      Copy-Item -Force -LiteralPath $Binary -Destination $PatchBinary
      Invoke-Program $minject "-f" "-i" "$PatchBinary"
      Copy-Item -Force -LiteralPath $PatchBinary -Destination $Binary

      # Log the import table
      $LogFile = "$BinaryCache\$($Platform.Triple)\mimalloc\minject-log-$Name.txt"
      $ErrorFile = "$BinaryCache\$($Platform.Triple)\mimalloc\minject-log-$Name-error.txt"
      Invoke-Program "$minject" "-l" "$Binary" -OutFile $LogFile -ErrorFile $ErrorFile

      # Verify patching
      $Found = Select-String -Path $LogFile -Pattern "mimalloc"
      if (-not $Found) {
        Get-Content $ErrorFile
        throw "Failed to patch mimalloc for $Name"
      }
    }
  } finally {
    if (Test-Path -LiteralPath $PatchBinary) {
      Remove-Item -Force -LiteralPath $PatchBinary
    }
  }
}

function Build-CompilerRuntime([Hashtable] $Platform,
                               [Hashtable] $Assembler,
                               [Hashtable] $Compilers) {
  $LLVMBinaryCache = $(Get-ProjectBinaryCache $HostPlatform Stage2Compilers)

  $LLVMVersionMajor = Get-LLVMVersionMajor $LLVMBinaryCache

  $InstallRoot = "$($HostPlatform.ToolchainInstallRoot)\usr\lib\clang\$LLVMVersionMajor"

  # Pick GNU-style (clang) drivers for non-MSVC targets so the MSVC-style
  # `$Compilers.C.Flags` (e.g. `/GS-`, `/Gw`) aren't passed through to the
  # NDK clang when cross-compiling compiler-rt for Android.
  $C   = if ($Platform.OS -eq [OS]::Windows) { $Compilers.C   } else { $Compilers.GNUC   }
  $CXX = if ($Platform.OS -eq [OS]::Windows) { $Compilers.CXX } else { $Compilers.GNUCXX }

  Build-CMakeProject `
    -Src $SourceCache\llvm-project\compiler-rt\lib\builtins `
    -Bin "$(Get-ProjectBinaryCache $Platform ClangBuiltins)" `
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

  Build-CMakeProject `
    -Src $SourceCache\llvm-project\compiler-rt `
    -Bin "$(Get-ProjectBinaryCache $Platform ClangRuntime)" `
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

function Build-Brotli([Hashtable] $Platform,
                      [Hashtable] $CCompiler) {
  Build-CMakeProject `
    -Src $SourceCache\brotli `
    -Bin (Get-ProjectBinaryCache $Platform Brotli) `
    -Platform $Platform `
    -CCompiler $CCompiler `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_POSITION_INDEPENDENT_CODE = "YES";
      BROTLI_BUILD_TOOLS = "NO";
    }
}


function Build-ZLib([Hashtable] $Platform,
                    [Hashtable] $CCompiler) {
  Build-CMakeProject `
    -Src $SourceCache\zlib `
    -Bin (Get-ProjectBinaryCache $Platform ZLib) `
    -InstallTo "$BinaryCache\$($Platform.Triple)\usr" `
    -Platform $Platform `
    -CCompiler $CCompiler `
    -Defines @{
      CMAKE_POSITION_INDEPENDENT_CODE = "YES";
      ZLIB_BUILD_MINIZIP = "NO";
      ZLIB_BUILD_SHARED = "NO";
      ZLIB_BUILD_STATIC = "YES";
      ZLIB_BUILD_TESTING = "NO";
    }
}

function Build-XML2([Hashtable] $Platform,
                    [Hashtable] $CCompiler,
                    [Hashtable] $CXXCompiler,
                    [string]    $Phase) {
  Build-CMakeProject `
    -Src $SourceCache\libxml2 `
    -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Phase}XML2")) `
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

function Build-RegsGen2([Hashtable] $Platform) {
  Build-CMakeProject `
    -Src $SourceCache\ds2\Tools\RegsGen2 `
    -Bin (Get-ProjectBinaryCache $Platform RegsGen2) `
    -Platform $Platform `
    -BuildTargets default `
    -CCompiler $Compilers.Host.C `
    -CXXCompiler $Compilers.Host.CXX `
    -Defines @{
      BISON_EXECUTABLE = "$(Get-BisonExecutable)";
      FLEX_EXECUTABLE = "$(Get-FlexExecutable)";
    }
}

function Build-DS2([Hashtable] $Platform) {
  Build-CMakeProject `
    -Src "$SourceCache\ds2" `
    -Bin "$BinaryCache\$($Platform.Triple)\ds2" `
    -InstallTo "$(Get-PlatformRoot $Platform.OS)\Developer\Library\ds2\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.Host.C `
    -CXXCompiler $Compilers.Host.CXX `
    -Defines (@{
      DS2_REGSGEN2 = "$(Get-ProjectBinaryCache $BuildPlatform RegsGen2)/regsgen2.exe";
      DS2_PROGRAM_PREFIX = "$(Get-ModuleTriple $Platform)-";
      BISON_EXECUTABLE = "$(Get-BisonExecutable)";
      FLEX_EXECUTABLE = "$(Get-FlexExecutable)";
    } + $(if ($Platform.OS -eq [OS]::Android) {
      # ds2 is a standalone executable, so keep the static C++ runtime.
      @{ CMAKE_ANDROID_STL_TYPE = "c++_static" }
    } else {
      @{}
    }))
}

function Build-BoringSSL([Hashtable] $Platform,
                         [Hashtable] $Assembler,
                         [Hashtable] $CCompiler,
                         [Hashtable] $CXXCompiler) {
  Build-CMakeProject `
    -Src $SourceCache\boringssl `
    -Bin (Get-ProjectBinaryCache $Platform BoringSSL) `
    -InstallTo "$BinaryCache\$($Platform.Triple)\usr" `
    -Platform $Platform `
    -Assembler $Assembler `
    -CCompiler $CCompiler `
    -CXXCompiler $CXXCompiler `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      BUILD_TESTING = "NO";
      CMAKE_POSITION_INDEPENDENT_CODE = "YES";
      INSTALL_ENABLED = "YES";
      OPENSSL_NO_ASM = "NO";
      RUST_BINDINGS = "NO";
    }
}

function Build-CURL([Hashtable] $Platform,
                    [Hashtable] $CCompiler) {
  $PlatformDefines = @{}
  if ($Platform.OS -eq [OS]::Android) {
    $PlatformDefines += @{
      HAVE_FSEEKO = "0";
    }
  }

  Build-CMakeProject `
    -Src $SourceCache\curl `
    -Bin (Get-ProjectBinaryCache $Platform CURL) `
    -InstallTo "$BinaryCache\$($Platform.Triple)\usr" `
    -Platform $Platform `
    -CCompiler $CCompiler `
    -Defines ($PlatformDefines + @{
      BUILD_SHARED_LIBS = "NO";
      BUILD_TESTING = "NO";
      CMAKE_POSITION_INDEPENDENT_CODE = "YES";
      BROTLI_INCLUDE_DIR = "$SourceCache\brotli\c\include";
      BROTLICOMMON_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
        "$(Get-ProjectBinaryCache $Platform Brotli)\brotlicommon.lib"
      } else {
        "$(Get-ProjectBinaryCache $Platform Brotli)\libbrotlicommon.a"
      };
      BROTLIDEC_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
        "$(Get-ProjectBinaryCache $Platform Brotli)\brotlidec.lib"
      } else {
        "$(Get-ProjectBinaryCache $Platform Brotli)\libbrotlidec.a"
      }
      BUILD_CURL_EXE = "NO";
      BUILD_EXAMPLES = "NO";
      BUILD_LIBCURL_DOCS = "NO";
      BUILD_MISC_DOCS = "NO";
      BUILD_STATIC_LIBS = "YES";
      CURL_BROTLI = "YES";
      CURL_BUILD_EVERYTHING = "NO";
      CURL_CA_BUNDLE = "none";
      CURL_CA_EMBED = "";
      CURL_CA_FALLBACK = "NO";
      CURL_CA_PATH = "none";
      CURL_CA_SEARCH_SAFE = "NO";
      CURL_CLANG_TIDY = "NO";
      CURL_CODE_COVERAGE = "NO";
      CURL_DEBUG_GLOBAL_MEM = "NO";
      CURL_DEFAULT_SSL_BACKEND = if ($Platform.OS -eq [OS]::Windows) { "schannel" } else { "openssl" };
      CURL_DISABLE_ALTSVC = "NO";
      CURL_DISABLE_AWS = "YES";
      CURL_DISABLE_BASIC_AUTH = "NO";
      CURL_DISABLE_BEARER_AUTH = "NO";
      CURL_DISABLE_BINDLOCAL = "NO";
      CURL_DISABLE_CA_SEARCH = "YES";
      CURL_DISABLE_COOKIES = "NO";
      CURL_DISABLE_DICT = "YES";
      CURL_DISABLE_DIGEST_AUTH = "NO";
      CURL_DISABLE_DOH = "NO";
      CURL_DISABLE_FILE = "YES";
      CURL_DISABLE_FORM_API = "NO";
      CURL_DISABLE_FTP = "YES";
      CURL_DISABLE_GETOPTIONS = "NO";
      CURL_DISABLE_GOPHER = "YES";
      CURL_DISABLE_HEADERS_API = "YES";
      CURL_DISABLE_HSTS = "NO";
      CURL_DISABLE_HTTP = "NO";
      CURL_DISABLE_HTTP_AUTH = "NO";
      CURL_DISABLE_IMAP = "YES";
      CURL_DISABLE_INSTALL = "NO";
      CURL_DISABLE_IPFS = "YES";
      CURL_DISABLE_KERBEROS_AUTH = "NO";
      CURL_DISABLE_LDAP = "YES";
      CURL_DISABLE_LDAPS = "YES";
      CURL_DISABLE_MIME = "NO";
      CURL_DISABLE_MQTT = "YES";
      CURL_DISABLE_NEGOTIATE_AUTH = "NO";
      CURL_DISABLE_NETRC = "NO";
      CURL_DISABLE_OPENSSL_AUTO_LOAD_CONFIG = "YES";
      CURL_DISABLE_PARSEDATE = "NO";
      CURL_DISABLE_POP3 = "YES";
      CURL_DISABLE_PROGRESS_METER = "YES";
      CURL_DISABLE_PROXY = "NO";
      CURL_DISABLE_RTSP = "YES";
      CURL_DISABLE_SHA512_256 = "NO";
      CURL_DISABLE_SHUFFLE_DNS = "YES";
      CURL_DISABLE_SMTP = "YES";
      CURL_DISABLE_SOCKETPAIR = "YES";
      CURL_DISABLE_SRP = "NO";
      CURL_DISABLE_TELNET = "YES";
      CURL_DISABLE_TFTP = "YES";
      CURL_DISABLE_TYPECHECK = "YES";
      CURL_DISABLE_VERBOSE_STRINGS = "NO";
      CURL_DISABLE_WEBSOCKETS = "NO";
      CURL_DROP_UNUSED = "YES";
      CURL_ENABLE_EXPORT_TARGET = "YES";
      CURL_ENABLE_NTLM = "NO";
      CURL_ENABLE_SMB = "NO";
      CURL_ENABLE_SSL = "YES";
      CURL_GCC_ANALYZER = "NO";
      CURL_LTO = "NO";
      CURL_NATIVE_CA = "YES";
      CURL_STATIC_CRT = "NO";
      CURL_USE_CMAKECONFIG = "YES";
      CURL_USE_GNUTLS = "NO";
      CURL_USE_GSASL = "NO";
      CURL_USE_GSSAPI = "NO";
      CURL_USE_LIBBACKTRACE = "NO";
      CURL_USE_LIBPSL = "NO";
      CURL_USE_LIBSSH = "NO";
      CURL_USE_LIBSSH2 = "NO";
      CURL_USE_LIBUV = "NO";
      CURL_USE_MBEDTLS = "NO";
      CURL_USE_OPENSSL = if ($Platform.OS -eq [OS]::Windows) { "NO" } else { "YES" };
      CURL_USE_PKGCONFIG = "NO";
      CURL_USE_RUSTLS = "NO";
      CURL_USE_SCHANNEL = if ($Platform.OS -eq [OS]::Windows) { "YES" } else { "NO" };
      CURL_WINDOWS_SSPI = if ($Platform.OS -eq [OS]::Windows) { "YES" } else { "NO" };
      CURL_ZLIB = "YES";
      CURL_ZSTD = "NO";
      ENABLE_ARES = "NO";
      ENABLE_CURL_MANUAL = "NO";
      ENABLE_DEBUG = "NO";
      ENABLE_IPV6 = "YES";
      ENABLE_THREADED_RESOLVER = "NO";
      ENABLE_UNICODE = "YES";
      ENABLE_UNIX_SOCKETS = "NO";
      HAVE_POLL_FINE = "NO";
      OPENSSL_ROOT_DIR = "$BinaryCache\$($Platform.Triple)\usr\lib\cmake";
      OPENSSL_CRYPTO_LIBRARY = "$BinaryCache\$($Platform.Triple)\usr\lib\libcrypto.a"
      OPENSSL_INCLUDE_DIR = "$BinaryCache\$($Platform.Triple)\usr\include";
      OPENSSL_SSL_LIBRARY = "$BinaryCache\$($Platform.Triple)\usr\lib\libssl.a"
      OPENSSL_USE_STATIC_LIBS = "YES";
      USE_APPLE_IDN = "NO";
      USE_APPLE_SECTRUST = "NO";
      USE_ECH = "NO";
      USE_HTTPSRR = "NO";
      USE_IDN2 = "NO";
      USE_IPV6 = "YES";
      USE_NGHTTP2 = "NO";
      USE_NGTCP2 = "NO";
      USE_QUICHE = "NO";
      USE_OPENSSL = if ($Platform.OS -eq [OS]::Windows) { "NO" } else { "YES" };
      USE_SSLS_EXPORT = "NO";
      USE_WIN32_IDN = if ($Platform.OS -eq [OS]::Windows) { "YES" } else { "NO" };
      USE_WIN32_LARGE_FILES = if ($Platform.OS -eq [OS]::Windows) { "YES" } else { "NO" };
      USE_WIN32_LDAP = "NO";
      USE_WINDOWS_SSPI = if ($Platform.OS -eq [OS]::Windows) { "YES" } else { "NO" };
      ZLIB_INCLUDE_DIR = "$BinaryCache\$($Platform.Triple)\usr\include";
      ZLIB_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
        "$BinaryCache\$($Platform.Triple)\usr\lib\libzs.lib"
      } else {
        "$BinaryCache\$($Platform.Triple)\usr\lib\libz.a"
      };
    })
}

function Write-SDKSettings([OS] $OS, [string] $Identifier = $OS.ToString()) {
  $SDKSettings = @{
    CanonicalName = $Identifier.ToLowerInvariant()
    DisplayName = $OS.ToString()
    IsBaseSDK = "YES"
    Version = "${ProductVersion}"
    VersionMap = @{}
    HeaderSearchPaths = @( "usr/include" );
    LibrarySearchPaths = @();
    DefaultProperties = @{
      PLATFORM_NAME = $OS.ToString().ToLowerInvariant()
    }
    SupportedTargets = @{
      $OS.ToString().ToLowerInvariant() = @{
        PlatformFamilyDisplayName = $OS.ToString()
        PlatformFamilyName = $OS.ToString()
      }
    }
  }
  switch ($OS) {
    Windows {
      $SDKSettings.DefaultProperties.DEFAULT_USE_RUNTIME = "MD"
      $SDKSettings.SupportedTargets.windows.LLVMTargetVendor = "unknown"
      $SDKSettings.SupportedTargets.windows.LLVMTargetSys = "windows"
      $SDKSettings.SupportedTargets.windows.LLVMTargetTripleEnvironment = "msvc"
      # BuildMulti.ps1 builds the SDKs of the other architectures in other runs,
      # and installs them before the run that builds the SDK of the host.
      $InstalledArchs = @("WindowsX64", "WindowsX86", "WindowsArm64") | ForEach-Object { $KnownPlatforms[$_].Architecture.LLVMName } | Where-Object {
        Test-Path "$(Get-SwiftSDK -OS $OS -Identifier $Identifier)\usr\lib\swift\windows\$_"
      }
      $SDKSettings.SupportedTargets.windows.Archs = @($WindowsSDKBuilds | ForEach-Object { $_.Architecture.LLVMName }) + @($InstalledArchs) | Sort-Object -Unique
    }
    Android {
      $SDKSettings.SupportedTargets.android.LLVMTargetVendor = "unknown"
      $SDKSettings.SupportedTargets.android.LLVMTargetSys = "linux"
      $SDKSettings.SupportedTargets.android.LLVMTargetTripleEnvironment = "android${AndroidAPILevel}"
      $SDKSettings.SupportedTargets.android.Archs = $AndroidSDKBuilds | ForEach-Object { $_.Architecture.LLVMName } | Sort-Object
    }
  }
  $SDKSettings | ConvertTo-JSON -Depth 4 | Out-FIle -FilePath "$(Get-SwiftSDK -OS $OS -Identifier $Identifier)\SDKSettings.json"
  Write-PList -Settings $SDKSettings -Path "$(Get-SwiftSDK -OS $OS -Identifier $Identifier)\SDKSettings.plist"
}

function Test-Dispatch {
  Invoke-IsolatingEnvVars {
    $env:CTEST_OUTPUT_ON_FAILURE = "YES"

    Build-CMakeProject `
      -Src $SourceCache\swift-corelibs-libdispatch `
      -Bin (Get-ProjectBinaryCache $BuildPlatform DynamicDispatch) `
      -Platform $BuildPlatform `
      -CCompiler $Compilers.Stage1.C `
      -CXXCompiler $Compilers.Stage1.CXX `
      -SwiftCompiler $Compilers.Stage1.Swift `
      -SwiftSDK (Get-SwiftSDK -OS $BuildPlatform.OS) `
      -BuildTargets default,ExperimentalTest `
      -Defines @{
        BUILD_TESTING = "YES";
        ENABLE_SWIFT = "YES";
      }
  }
}

function Test-Foundation {
  $ScratchPath = "$BinaryCache\$($HostPlatform.Triple)\FoundationTests"

  # Foundation tests build via swiftpm rather than CMake
  Build-SPMProject `
    -Action Test `
    -Src $SourceCache\swift-foundation `
    -Bin "$ScratchPath" `
    -Platform $HostPlatform `
    -Configuration $FoundationTestConfiguration `
    --multiroot-data-file "$SourceCache\swift\utils\build_swift\resources\SwiftPM-Unified-Build.xcworkspace" `
    --test-product swift-foundationPackageTests

  Invoke-IsolatingEnvVars {
    $env:DISPATCH_INCLUDE_PATH="$(Get-SwiftSDK -OS $HostPlatform.OS)/usr/include"
    $env:LIBXML_LIBRARY_PATH="$BinaryCache/$($HostPlatform.Triple)/usr/lib"
    $env:LIBXML_INCLUDE_PATH="$BinaryCache/$($HostPlatform.Triple)/usr/include/libxml2"
    $env:ZLIB_LIBRARY_PATH="$BinaryCache/$($HostPlatform.Triple)/usr/lib"
    $env:BROTLI_LIBRARY_PATH="$(Get-ProjectBinaryCache $HostPlatform brotli)"
    $env:CURL_LIBRARY_PATH="$BinaryCache/$($HostPlatform.Triple)/usr/lib"
    $env:CURL_INCLUDE_PATH="$BinaryCache/$($HostPlatform.Triple)/usr/include"
    Build-SPMProject `
      -Action Test `
      -Src $SourceCache\swift-corelibs-foundation `
      -Bin "$ScratchPath" `
      -Platform $HostPlatform `
      -Configuration $FoundationTestConfiguration `
      --multiroot-data-file "$SourceCache\swift\utils\build_swift\resources\SwiftPM-Unified-Build.xcworkspace" `
      --test-product swift-corelibs-foundationPackageTests
  }
}

function Build-FoundationMacros([Hashtable] $Platform,
                                [Hashtable] $SwiftCompiler,
                                [string]    $SwiftSDK,
                                [string]    $SwiftSyntax_DIR) {
  Build-CMakeProject `
    -Src $SourceCache\swift-foundation\Sources\FoundationMacros `
    -Bin (Get-ProjectBinaryCache $Platform FoundationMacros) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -SwiftCompiler $SwiftCompiler `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
    }
}

function Build-XCTest([Hashtable] $Platform,
                      [Hashtable] $Compilers,
                      [string]    $SwiftSDK) {
  $SwiftFlags = if ($Platform.OS -eq [OS]::Windows) {
    @();
  } else {
    @("-I$(Get-SwiftSDK -OS $Platform.OS)\usr\include");
  }

  Build-CMakeProject `
    -Src $SourceCache\swift-corelibs-xctest `
    -Bin (Get-ProjectBinaryCache $Platform XCTest) `
    -InstallTo "$([IO.Path]::Combine((Get-PlatformRoot $Platform.OS), "Developer", "Library", "XCTest-$ProductVersion", "usr"))" `
    -Platform $Platform `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      CMAKE_INSTALL_BINDIR = $Platform.BinaryDir;
      CMAKE_Swift_FLAGS = $SwiftFlags;
      ENABLE_TESTING = "NO";
      XCTest_INSTALL_NESTED_SUBDIR = "YES";
      SwiftTesting_DIR = (Get-ProjectCMakeModules $Platform Testing);
      SwiftTestingMacros_DIR = (Get-ProjectCMakeModules $Platform BootstrapTestingMacros);
    }
}

function Test-XCTest {
  Invoke-IsolatingEnvVars {
    $SwiftRuntime          = [IO.Path]::Combine((Get-InstallDir $HostPlatform), "Runtimes", "$ProductVersion")
    $DispatchBinaryCache   = Get-ProjectBinaryCache $HostPlatform DynamicDispatch
    $FoundationBinaryCache = Get-ProjectBinaryCache $HostPlatform DynamicFoundation

    $env:Path = "$(Get-ProjectBinaryCache $HostPlatform XCTest);$(Get-ProjectBinaryCache $BuildPlatform Testing)\bin;${FoundationBinaryCache}\bin;${DispatchBinaryCache};${SwiftRuntime}\usr\bin;${env:Path};$UnixToolsBinDir"
    $env:SDKROOT = Get-SwiftSDK -OS $HostPlatform.OS

    Build-CMakeProject `
      -Src $SourceCache\swift-corelibs-xctest `
      -Bin (Get-ProjectBinaryCache $HostPlatform XCTest) `
      -Platform $HostPlatform `
      -CCompiler $Compilers.Stage1.C `
      -CXXCompiler $Compilers.Stage1.CXX `
      -SwiftCompiler $Compilers.Stage1.Swift `
      -SwiftSDK (Get-SwiftSDK -OS $HostPlatform.OS) `
      -BuildTargets default,check-xctest `
      -Defines @{
        ENABLE_TESTING = "YES";
        LLVM_DIR = "$(Get-ProjectBinaryCache $HostPlatform Stage2Compilers)\lib\cmake\llvm";
        XCTEST_PATH_TO_FOUNDATION_BUILD = $FoundationBinaryCache;
        XCTEST_PATH_TO_LIBDISPATCH_BUILD = $DispatchBinaryCache;
        XCTEST_PATH_TO_LIBDISPATCH_SOURCE = "$SourceCache\swift-corelibs-libdispatch";
      }
  }
}

function Build-Testing([Hashtable] $Platform,
                       [Hashtable] $Compilers,
                       [string]    $SwiftSDK) {
  $SwiftFlags = if ($Platform.OS -eq [OS]::Windows) {
    @();
  } else {
    @("-I$(Get-SwiftSDK -OS $Platform.OS)\usr\include");
  }

  # `$Compilers.CXX` is clang-cl with MSVC-style flags; for Android pick the
  # GNU driver so the NDK clang doesn't reject `/GS-` etc.
  $CXX = if ($Platform.OS -eq [OS]::Windows) { $Compilers.CXX } else { $Compilers.GNUCXX }

  Build-CMakeProject `
    -Src $SourceCache\swift-testing `
    -Bin (Get-ProjectBinaryCache $Platform Testing) `
    -InstallTo "$([IO.Path]::Combine((Get-PlatformRoot $Platform.OS), "Developer", "Library", "Testing-$ProductVersion", "usr"))" `
    -Platform $Platform `
    -CXXCompiler $CXX `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      CMAKE_INSTALL_BINDIR = $Platform.BinaryDir;
      CMAKE_Swift_FLAGS = $SwiftFlags;
      SwiftTesting_MACRO = "$(Get-ProjectBinaryCache $BuildPlatform BootstrapTestingMacros)\TestingMacros.dll";
      SwiftTesting_INSTALL_NESTED_SUBDIR = "YES";
    }
}

function Test-Testing {
  throw "testing Testing is not supported"
}

function Write-PlatformInfoPlist($PlatformOrOS) {
  $OS = if ($PlatformOrOS -is [Hashtable]) { $PlatformOrOS.OS } else { [OS]$PlatformOrOS }
  $Settings = @{
    DefaultProperties = @{
      SWIFT_TESTING_VERSION = "$ProductVersion"
      XCTEST_VERSION = "$ProductVersion"
    }
  }
  if ($OS -eq [OS]::Windows) {
    $Settings.DefaultProperties.SWIFTC_FLAGS = @( "-use-ld=lld" )
  }

  Write-PList -Settings $Settings -Path "$(Get-PlatformRoot $OS)\Info.plist"
}

function Get-SelectedSDKBuilds() {
  $Builds = @()
  if ($Windows) { $Builds += $WindowsSDKBuilds }
  if ($Android) { $Builds += $AndroidSDKBuilds }
  return $Builds
}

# Promotes C module header directories that libdispatch and Foundation install
# under usr/lib/swift[_static]/<Module>/ into usr/include/ so that SDK-based
# consumers can locate the corresponding module maps via the standard include
# search path. CMake consumers receive a -vfsoverlay from the target's PUBLIC
# interface; SDK consumers do not and therefore need the physical headers.
function Repair-SDKHeaders([string] $SDKRoot) {
  foreach ($Module in ("Block", "dispatch", "os", "_foundation_unicode", "_FoundationCShims")) {
    foreach ($ResourceType in ("swift", "swift_static")) {
      $ModuleDirectory = "$SDKRoot\usr\lib\$ResourceType\$Module"
      if (Test-Path $ModuleDirectory) {
        Move-Directory $ModuleDirectory "$SDKRoot\usr\include\"
      }
    }
  }
}

# Completes the SDK layout after all architecture slices have been installed.
# This reshapes Swift modules and mirrors resources whose CMake install rules
# do not distinguish between dynamic and static resource trees.
function Install-SDK([Hashtable[]] $Platforms, [OS] $OS = $Platforms[0].OS, [string] $Identifier = $OS.ToString()) {
  $SDKRoot = Get-SwiftSDK -OS $OS -Identifier $Identifier
  Repair-SDKHeaders $SDKRoot

  # Copy files from the arch subdirectory, including "*.swiftmodule" which need restructuring
  foreach ($Platform in $Platforms) {
    foreach ($ResourceType in ("swift", "swift_static")) {
      $PlatformResources = "$(Get-SwiftSDK -OS $OS -Identifier $Identifier)\usr\lib\$ResourceType\$($OS.ToString().ToLowerInvariant())"
      Get-ChildItem -ErrorAction SilentlyContinue -Recurse "$PlatformResources\$($Platform.Architecture.LLVMName)" | ForEach-Object {
        if (".swiftmodule", ".swiftdoc", ".swiftinterface" -contains $_.Extension) {
          Write-Host -BackgroundColor DarkRed -ForegroundColor White "$($_.FullName) is not in a thick module layout"
          Copy-File $_.FullName "$PlatformResources\$($_.BaseName).swiftmodule\$(Get-ModuleTriple $Platform)$($_.Extension)"
        }
      }
    }
  }

  $StaticPlatforms = @($Platforms | Where-Object { $_.LinkModes.Contains("static") })
  if ($OS -eq [OS]::Android -and $StaticPlatforms.Count -gt 0) {
    $DynamicResources = "$SDKRoot\usr\lib\swift"
    $StaticResources = "$SDKRoot\usr\lib\swift_static"

    # SwiftBuild currently passes the NDK sysroot as both -sdk and -sysroot,
    # while using Android.sdk only for the static -resource-dir. Unlike a direct
    # swiftc invocation, it cannot keep Android.sdk as -sdk and the NDK as
    # -sysroot, so these SDK resources must be copied into the static tree.
    Copy-Directory "$DynamicResources\shims\*" "$StaticResources\shims"
    foreach ($File in ("libcxxshim.h", "libcxxshim.modulemap", "libcxxstdlibshim.h")) {
      Copy-File "$DynamicResources\android\$File" "$StaticResources\android\$File"
    }

    foreach ($Platform in $StaticPlatforms) {
      $Architecture = $Platform.Architecture.LLVMName
      $DynamicArchitectureResources = "$DynamicResources\android\$Architecture"
      $StaticArchitectureResources = "$StaticResources\android\$Architecture"

      # The Android Clang overlay also has a fixed dynamic-resource install
      # destination. Keep the architecture-specific copies together until
      # swiftlang/swift#80293 allows the overlay to be shared by all slices.
      foreach ($File in ("android.modulemap", "SwiftAndroidNDK.h", "SwiftBionic.h")) {
        Copy-File "$DynamicArchitectureResources\$File" "$StaticArchitectureResources\$File"
      }
    }
  }
}

function Build-SDKDependencies([Hashtable[]] $ArchitectureSlices,
                               [Hashtable]   $Compilers) {
  foreach ($Slice in $ArchitectureSlices) {
    # `$Compilers.C/.CXX` are clang-cl drivers configured with MSVC-style
    # flags (`/GS-`, `/Gw`, ...).  For non-Windows targets the NDK clang
    # rejects those — pick the GNU drivers (`-fno-stack-protector`, ...).
    $C   = if ($Slice.OS -eq [OS]::Windows) { $Compilers.C   } else { $Compilers.GNUC   }
    $CXX = if ($Slice.OS -eq [OS]::Windows) { $Compilers.CXX } else { $Compilers.GNUCXX }
    if ($IncludeDS2) { Invoke-BuildStep Build-DS2 $Slice }
    Invoke-BuildStep Build-ZLib $Slice -CCompiler $C
    Invoke-BuildStep Build-Brotli $Slice -CCompiler $C
    Invoke-BuildStep Build-XML2 $Slice -CCompiler $C -CXXCompiler $CXX -Phase ""
    if ($Slice.OS -ne [OS]::Windows) {
      Invoke-BuildStep Build-BoringSSL $Slice -Assembler $Assemblers.Stage1 -CCompiler $C -CXXCompiler $CXX
    }
    Invoke-BuildStep Build-CURL $Slice -CCompiler $C
  }
}

# TODO(compnerd): remove this Build-SDK repair once libdispatch and
# Foundation embed their Windows assembly manifests in their own builds.
function Repair-WindowsSDKAssemblyManifests([Hashtable] $Platform, [string] $RuntimeBin) {
  $Targets = New-Object System.Collections.Generic.List[string]

  foreach ($DLL in @(
    "BlocksRuntime",
    "dispatch",
    "swiftDispatch",
    "Foundation",
    "FoundationEssentials",
    "FoundationInternationalization",
    "FoundationNetworking",
    "FoundationXML",
    "_FoundationICU"
  )) {
    $Path = Join-Path $RuntimeBin "$DLL.dll"
    if (Test-Path $Path) { [void]$Targets.Add($Path) }
  }

  if ($Targets.Count -eq 0) {
    return
  }

  Invoke-IsolatingEnvVars {
    Invoke-VsDevShell $Platform
    foreach ($Path in ($Targets | Sort-Object -Unique)) {
      Ensure-WindowsAssemblyManifest `
        -ImagePath              $Path `
        -AssemblyVersion        (ConvertTo-FourPartVersion $ProductVersion) `
        -ProcessorArchitecture  $Platform.Architecture.VSName `
        -PublicKeyToken         $WindowsSxSAssemblyPublicKeyToken `
        -LogPrefix              "Repair-WindowsSDKAssemblyManifests"
      Assert-WindowsManifestResourcesAreSxSSafe $Path "Repair-WindowsSDKAssemblyManifests"
    }
  }
}

$SDKSupplementalRuntimes = @(
  "StringProcessing",
  "Synchronization",
  "Distributed",
  "Observation",
  "Differentiation",
  "Volatile",
  "Runtime"
)

function Build-SDK([Hashtable] $Platform, [Hashtable] $Context) {
  $SDKIdentifier         = $Context.SDKIdentifier
  $Variant               = $Context.Variant
  $Compilers             = $Context.Compilers
  $Static                = [bool]$Context.Static
  $BuildFoundation       = [bool]$Context.BuildFoundation
  $SupplementalRuntimes  = @($Context.SupplementalRuntimes)
  $InstallRuntimeToStage = $Platform.OS -eq [OS]::Windows
  if ($Context.ContainsKey("InstallRuntimeToStage")) {
    $InstallRuntimeToStage = [bool]$Context.InstallRuntimeToStage
  }
  $SDKRoot               = Get-SwiftSDK -OS $Platform.OS -Identifier $SDKIdentifier
  $SDKRuntimeBin         = Get-SDKRuntimeBin $Platform $SDKRoot $InstallRuntimeToStage
  $SDKLibexecDir         = Get-SDKLibexecDir $Platform $SDKRoot $InstallRuntimeToStage
  # Windows SDK builds can redirect runtime install destinations out of the SDK
  # root. Bootstrap disables that through InstallRuntimeToStage.
  $SDKInstallDefines     = @{}
  if ($Platform.OS -eq [OS]::Windows) {
    $SDKInstallDefines.CMAKE_INSTALL_BINDIR = $SDKRuntimeBin
    $SDKInstallDefines.CMAKE_INSTALL_LIBEXECDIR = $SDKLibexecDir
  }
  $BUILD_SHARED_LIBS     = if ($Static) { "NO" } else { "YES" }
  $RuntimeBinaryCache    = Get-ProjectBinaryCache $Platform ([Project]"${Variant}Runtime")
  $OverlayBinaryCache    = Get-ProjectBinaryCache $Platform ([Project]"${Variant}Overlay")

  # TODO: remove this once the migration is completed. Resync writes into the
  # source tree, which the runs that build other architectures share.
  Invoke-Exclusively "Resync" {
    Invoke-IsolatingEnvVars {
      Invoke-VsDevShell $BuildPlatform

      Push-Location "${SourceCache}\swift\Runtimes"
      $env:CMAKE_ROOT = (Get-CMake).CMakeRoot
      $CMakeBin = (Get-CMake).Path
      Start-Process -Wait -WindowStyle Hidden -FilePath $CMakeBin -ArgumentList @("-P", "Resync.cmake")
      Pop-Location
    }
  }

  Invoke-IsolatingEnvVars {
    # TODO(compnerd) build statically for static builds
    # Match Build-SDKDependencies: pick GNU drivers for non-Windows targets.
    $CDispatchC   = if ($Platform.OS -eq [OS]::Windows) { $Compilers.C   } else { $Compilers.GNUC   }
    $CDispatchCXX = if ($Platform.OS -eq [OS]::Windows) { $Compilers.CXX } else { $Compilers.GNUCXX }
    Build-CDispatch $Platform -CCompiler $CDispatchC -CXXCompiler $CDispatchCXX -Phase $Variant
    if ($BuildFoundation) {
      Build-SDKDependencies @($Platform) -Compilers $Compilers
    }

    # ── Core ──────────────────────────────────────────────────────────────────
    Record-OperationTime $Platform "Build-${Variant}Runtime" {
      Build-CMakeProject `
        -Src $SourceCache\swift\Runtimes\Core `
        -Bin $RuntimeBinaryCache `
        -InstallTo "$SDKRoot\usr" `
        -Platform $Platform `
        -CCompiler $Compilers.GNUC `
        -CXXCompiler $Compilers.GNUCXX `
        -SwiftCompiler $Compilers.Swift `
        -SwiftSDK $null `
        -Defines ($SDKInstallDefines + @{
          BUILD_SHARED_LIBS = $BUILD_SHARED_LIBS;
          CMAKE_NINJA_FORCE_RESPONSE_FILE = "YES";
          CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
          SWIFT_ASSEMBLY_VERSION = "$ProductVersion";
          SWIFT_PUBLIC_KEY_TOKEN = "$WindowsSxSAssemblyPublicKeyToken";

          dispatch_DIR = (Get-ProjectCMakeModules $Platform ([Project]"${Variant}CDispatch"));

          # FIXME(hjyamauchi) Should dynamic to libdispatch https://github.com/swiftlang/swift/issues/87548
          CMAKE_CXX_FLAGS   = if ($Static) { @("-Ddispatch_STATIC") } else { @() };
          CMAKE_Swift_FLAGS = $(if ($Static) { @("-Xcc", "-static-libclosure") } else { @() });

          # FIXME(carlpeto) remove this once the default option is flipped to `ON`.
          SwiftCore_ENABLE_ENVIRONMENT       = "YES";
          # FIXME(compnerd) remove this once the default option is flipped to `ON`.
          SwiftCore_ENABLE_BACKTRACING       = "YES";
          # FIXME(compnerd) remove this once the default option is flipped to `ON`.
          SwiftCore_ENABLE_CONCURRENCY       = "YES";
          # FIXME(compnerd) remove this once the default option is flipped to `ON`.
          SwiftCore_ENABLE_REMOTE_MIRROR     = "YES";
          # FIXME(compnerd) this currently causes a build failure on Windows, but
          # this should be enabled when building the dynamic runtime.
          SwiftCore_ENABLE_LIBRARY_EVOLUTION = "NO";
        })
    }

    # ── Overlay ────────────────────────────────────────────────────────────────
    Record-OperationTime $Platform "Build-${Variant}Overlay" {
      Build-CMakeProject `
        -Src $SourceCache\swift\Runtimes\Overlay `
        -Bin $OverlayBinaryCache `
        -InstallTo "$SDKRoot\usr" `
        -Platform $Platform `
        -CCompiler $Compilers.GNUC `
        -CXXCompiler $Compilers.GNUCXX `
        -SwiftCompiler $Compilers.Swift `
        -SwiftSDK $null `
        -Defines ($SDKInstallDefines + @{
          BUILD_SHARED_LIBS = $BUILD_SHARED_LIBS;
          CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
          SWIFT_ASSEMBLY_VERSION = "$ProductVersion";
          SWIFT_PUBLIC_KEY_TOKEN = "$WindowsSxSAssemblyPublicKeyToken";

          SwiftCore_DIR = "$RuntimeBinaryCache\cmake\SwiftCore";

          SwiftOverlay_ENABLE_CXX_INTEROP = "YES";
          # FIXME(compnerd) this currently causes a build failure on Windows, but
          # this should be enabled when building the dynamic runtime.
          SwiftOverlay_ENABLE_LIBRARY_EVOLUTION = "NO";
        })
    }


    if ($SupplementalRuntimes -contains "StringProcessing") {
      Record-OperationTime $Platform "Build-${Variant}StringProcessing" {
        Build-CMakeProject `
          -Src $SourceCache\swift\Runtimes\Supplemental\StringProcessing `
          -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Variant}StringProcessing")) `
          -InstallTo "$SDKRoot\usr" `
          -Platform $Platform `
          -CCompiler $Compilers.GNUC `
          -CXXCompiler $Compilers.GNUCXX `
          -SwiftCompiler $Compilers.Swift `
          -SwiftSDK $null `
          -Defines ($SDKInstallDefines + @{
            BUILD_SHARED_LIBS = $BUILD_SHARED_LIBS;
            CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
            SWIFT_ASSEMBLY_VERSION = "$ProductVersion";
            SWIFT_PUBLIC_KEY_TOKEN = "$WindowsSxSAssemblyPublicKeyToken";

            SwiftCore_DIR = "$RuntimeBinaryCache\cmake\SwiftCore";

            # FIXME(compnerd) this currently causes a build failure on Windows, but
            # this should be enabled when building the dynamic runtime.
            SwiftStringProcessing_ENABLE_LIBRARY_EVOLUTION = "NO";
          })
      }
    }

    # ── Supplementals ─────────────────────────────────────────────────────────
    if ($SupplementalRuntimes -contains "Synchronization") {
      Record-OperationTime $Platform "Build-${Variant}Synchronization" {
        Build-CMakeProject `
          -Src $SourceCache\swift\Runtimes\Supplemental\Synchronization `
          -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Variant}Synchronization")) `
          -InstallTo "$SDKRoot\usr" `
          -Platform $Platform `
          -CCompiler $Compilers.GNUC `
          -SwiftCompiler $Compilers.Swift `
          -SwiftSDK $null `
          -Defines ($SDKInstallDefines + @{
            BUILD_SHARED_LIBS = $BUILD_SHARED_LIBS;
            CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
            SWIFT_ASSEMBLY_VERSION = "$ProductVersion";
            SWIFT_PUBLIC_KEY_TOKEN = "$WindowsSxSAssemblyPublicKeyToken";

            SwiftCore_DIR    = "$RuntimeBinaryCache\cmake\SwiftCore";
            SwiftOverlay_DIR = "$OverlayBinaryCache\cmake\SwiftOverlay";

            # FIXME(compnerd) this currently causes a build failure on Windows, but
            # this should be enabled when building the dynamic runtime.
            SwiftSynchronization_ENABLE_LIBRARY_EVOLUTION = "NO";
          })
      }
    }

    if ($SupplementalRuntimes -contains "Distributed") {
      Record-OperationTime $Platform "Build-${Variant}Distributed" {
        Build-CMakeProject `
          -Src $SourceCache\swift\Runtimes\Supplemental\Distributed `
          -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Variant}Distributed")) `
          -InstallTo "$SDKRoot\usr" `
          -Platform $Platform `
          -CCompiler $Compilers.GNUC `
          -CXXCompiler $Compilers.GNUCXX `
          -SwiftCompiler $Compilers.Swift `
          -SwiftSDK $null `
          -Defines ($SDKInstallDefines + @{
            BUILD_SHARED_LIBS = $BUILD_SHARED_LIBS;
            # FIXME(#83449): avoid using `SwiftCMakeConfig.h`
            CMAKE_CXX_FLAGS = @("-I$RuntimeBinaryCache\include");
            CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
            SWIFT_ASSEMBLY_VERSION = "$ProductVersion";
            SWIFT_PUBLIC_KEY_TOKEN = "$WindowsSxSAssemblyPublicKeyToken";

            SwiftCore_DIR    = "$RuntimeBinaryCache\cmake\SwiftCore";
            SwiftOverlay_DIR = "$OverlayBinaryCache\cmake\SwiftOverlay";

            # FIXME(compnerd) this currently causes a build failure on Windows, but
            # this should be enabled when building the dynamic runtime.
            SwiftDistributed_ENABLE_LIBRARY_EVOLUTION = "NO";
          })
      }
    }

    if ($SupplementalRuntimes -contains "Observation") {
      Record-OperationTime $Platform "Build-${Variant}Observation" {
        Build-CMakeProject `
          -Src $SourceCache\swift\Runtimes\Supplemental\Observation `
          -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Variant}Observation")) `
          -InstallTo "$SDKRoot\usr" `
          -Platform $Platform `
          -CXXCompiler $Compilers.GNUCXX `
          -SwiftCompiler $Compilers.Swift `
          -SwiftSDK $null `
          -Defines ($SDKInstallDefines + @{
            BUILD_SHARED_LIBS = $BUILD_SHARED_LIBS;
            # FIXME(#83449): avoid using `SwiftCMakeConfig.h`
            CMAKE_CXX_FLAGS = @("-I$RuntimeBinaryCache\include");
            CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
            SWIFT_ASSEMBLY_VERSION = "$ProductVersion";
            SWIFT_PUBLIC_KEY_TOKEN = "$WindowsSxSAssemblyPublicKeyToken";

            SwiftCore_DIR    = "$RuntimeBinaryCache\cmake\SwiftCore";
            SwiftOverlay_DIR = "$OverlayBinaryCache\cmake\SwiftOverlay";

            # FIXME(compnerd) this currently causes a build failure on Windows, but
            # this should be enabled when building the dynamic runtime.
            SwiftObservation_ENABLE_LIBRARY_EVOLUTION = "NO";
          })
      }
    }

    if ($SupplementalRuntimes -contains "Differentiation") {
      Record-OperationTime $Platform "Build-${Variant}Differentiation" {
        Build-CMakeProject `
          -Src $SourceCache\swift\Runtimes\Supplemental\Differentiation `
          -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Variant}Differentiation")) `
          -InstallTo "$SDKRoot\usr" `
          -Platform $Platform `
          -CCompiler $Compilers.GNUC `
          -CXXCompiler $Compilers.GNUCXX `
          -SwiftCompiler $Compilers.Swift `
          -SwiftSDK $null `
          -Defines ($SDKInstallDefines + @{
            BUILD_SHARED_LIBS = $BUILD_SHARED_LIBS;
            CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
            SWIFT_ASSEMBLY_VERSION = "$ProductVersion";
            SWIFT_PUBLIC_KEY_TOKEN = "$WindowsSxSAssemblyPublicKeyToken";

            SwiftCore_DIR    = "$RuntimeBinaryCache\cmake\SwiftCore";
            SwiftOverlay_DIR = "$OverlayBinaryCache\cmake\SwiftOverlay";

            # FIXME(compnerd) this currently causes a build failure on Windows, but
            # this should be enabled when building the dynamic runtime.
            SwiftDifferentiation_ENABLE_LIBRARY_EVOLUTION = "NO";
          })
      }
    }

    if ($SupplementalRuntimes -contains "Volatile") {
      Record-OperationTime $Platform "Build-${Variant}Volatile" {
        Build-CMakeProject `
          -Src $SourceCache\swift\Runtimes\Supplemental\Volatile `
          -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Variant}Volatile")) `
          -InstallTo "$SDKRoot\usr" `
          -Platform $Platform `
          -CCompiler $Compilers.GNUC `
          -SwiftCompiler $Compilers.Swift `
          -SwiftSDK $null `
          -Defines ($SDKInstallDefines + @{
            BUILD_SHARED_LIBS = $BUILD_SHARED_LIBS;
            CMAKE_FIND_PACKAGE_PREFER_CONFIG = "YES";
            CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
            SWIFT_ASSEMBLY_VERSION = "$ProductVersion";
            SWIFT_PUBLIC_KEY_TOKEN = "$WindowsSxSAssemblyPublicKeyToken";

            SwiftCore_DIR    = "$RuntimeBinaryCache\cmake\SwiftCore";
            SwiftOverlay_DIR = "$OverlayBinaryCache\cmake\SwiftOverlay";

            # FIXME(compnerd) this currently causes a build failure on Windows, but
            # this should be enabled when building the dynamic runtime.
            SwiftVolatile_ENABLE_LIBRARY_EVOLUTION = "NO";
          })
      }
    }

    if ($SupplementalRuntimes -contains "Runtime" -and $Platform.OS -ne [OS]::Android) {
      Record-OperationTime $Platform "Build-${Variant}RuntimeModule" {
        Build-CMakeProject `
          -Src $SourceCache\swift\Runtimes\Supplemental\Runtime `
          -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Variant}RuntimeModule")) `
          -InstallTo "$SDKRoot\usr" `
          -Platform $Platform `
          -CCompiler $Compilers.GNUC `
          -CXXCompiler $Compilers.GNUCXX `
          -SwiftCompiler $Compilers.Swift `
          -SwiftSDK $null `
          -Defines ($SDKInstallDefines + @{
            BUILD_SHARED_LIBS = $BUILD_SHARED_LIBS;
            CMAKE_FIND_PACKAGE_PREFER_CONFIG = "YES";
            CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
            SWIFT_ASSEMBLY_VERSION = "$ProductVersion";
            SWIFT_PUBLIC_KEY_TOKEN = "$WindowsSxSAssemblyPublicKeyToken";

            SwiftCore_DIR       = "$RuntimeBinaryCache\cmake\SwiftCore";
            SwiftOverlay_DIR    = "$OverlayBinaryCache\cmake\SwiftOverlay";
            SwiftCxxOverlay_DIR = "$OverlayBinaryCache\Cxx\cmake\SwiftCxxOverlay";

            # FIXME(compnerd) this currently causes a build failure on Windows, but
            # this should be enabled when building the dynamic runtime.
            SwiftRuntime_ENABLE_LIBRARY_EVOLUTION = "NO";

            SwiftRuntime_ENABLE_BACKTRACING = "YES";
          })
      }
    }

    # ── Dispatch ──────────────────────────────────────────────────────────────
    Record-OperationTime $Platform "Build-${Variant}Dispatch" {
      $DispatchDefines = @{
        BUILD_TESTING                     = "NO";
        BUILD_SHARED_LIBS                 = $BUILD_SHARED_LIBS;
        CMAKE_FIND_PACKAGE_PREFER_CONFIG  = "YES";
        CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
        CMAKE_Swift_FLAGS                 = if ($Static) {
                                              @("-static-stdlib", "-Xfrontend", "-use-static-resource-dir")
                                            } else {
                                              @()
                                            };
        ENABLE_SWIFT                      = "YES";
        dispatch_INSTALL_ARCH_SUBDIR      = "YES";
      }
      $DispatchDefines = $SDKInstallDefines + $DispatchDefines
      if ($Platform.OS -eq [OS]::Android) {
        # libdispatch doesn't use libc++, but with the shared C++ runtime it
        # would take `__emutls_get_address` from it and depend on
        # libc++_shared.so.
        $DispatchDefines.CMAKE_ANDROID_STL_TYPE = "c++_static"
      }

      Build-CMakeProject `
        -Src $SourceCache\swift-corelibs-libdispatch `
        -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Variant}Dispatch")) `
        -InstallTo "$SDKRoot\usr" `
        -Platform $Platform `
        -CCompiler $Compilers.GNUC `
        -CXXCompiler $Compilers.GNUCXX `
        -SwiftCompiler $Compilers.Swift `
        -SwiftSDK $SDKRoot `
        -Defines $DispatchDefines
    }

    Repair-SDKHeaders $SDKRoot

    # ── Pre-Foundation SDK header repair ──────────────────────────────────────
    # Redirect the dispatch VFS overlay so the virtual module-map path recorded
    # in Dispatch.swiftmodule (at dispatch compile time) and swiftc's automatic
    # -isystem search both resolve to the same physical installed file.  This
    # prevents "cannot load underlying module for 'Dispatch'" on fresh builds
    # (no module.modulemap at the source-tree virtual path) and "redefinition of
    # module 'Dispatch'" on incremental builds (two copies otherwise found).
    $DispatchVFS = "$(Get-ProjectBinaryCache $Platform ([Project]"${Variant}Dispatch"))\dispatch-vfs-overlay.yaml"
    if (Test-Path $DispatchVFS) {
      $DispatchSrc  = "$SourceCache\swift-corelibs-libdispatch\dispatch".Replace('\', '/')
      $InstalledMap = "$SDKRoot\usr\include\dispatch\module.modulemap".Replace('\', '/')
      Set-Content -Path $DispatchVFS -Encoding UTF8 -Value @"
---
version: 0
case-sensitive: false
use-external-names: false
roots:
  - name: '$DispatchSrc'
    type: directory
    contents:
      - name: module.modulemap
        type: file
        external-contents: '$InstalledMap'
"@
    }

    if ($BuildFoundation) {
      # ── Foundation ────────────────────────────────────────────────────────────
      Record-OperationTime $Platform "Build-${Variant}Foundation" {
        $FoundationDefines = @{
          BUILD_SHARED_LIBS                 = $BUILD_SHARED_LIBS;
          CMAKE_FIND_PACKAGE_PREFER_CONFIG  = "YES";
          CMAKE_NINJA_FORCE_RESPONSE_FILE   = "YES";
          CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
          CMAKE_Swift_FLAGS                 = if ($Static) {
                                                @("-static-stdlib", "-Xfrontend", "-use-static-resource-dir")
                                              } else {
                                                @()
                                              };
          ENABLE_TESTING                    = "NO";
          BROTLI_INCLUDE_DIR                = "$SourceCache\brotli\c\include";
          BROTLICOMMON_LIBRARY              = if ($Platform.OS -eq [OS]::Windows) {
                                                "$(Get-ProjectBinaryCache $Platform Brotli)\brotlicommon.lib";
                                              } else {
                                                "$(Get-ProjectBinaryCache $Platform Brotli)\libbrotlicommon.a";
                                              };
          BROTLIDEC_LIBRARY                 = if ($Platform.OS -eq [OS]::Windows) {
                                                "$(Get-ProjectBinaryCache $Platform Brotli)\brotlidec.lib";
                                              } else {
                                                "$(Get-ProjectBinaryCache $Platform Brotli)\libbrotlidec.a";
                                              };
          FOUNDATION_BUILD_TOOLS            = if ($Platform.OS -eq [OS]::Windows) { "YES" } else { "NO" };
          CURL_DIR                          = "$BinaryCache\$($Platform.Triple)\usr\lib\cmake\CURL";
          LibXml2_DIR                       = "$BinaryCache\$($Platform.Triple)\usr\lib\cmake\libxml2-2.11.5";
          ZLIB_LIBRARY                      = if ($Platform.OS -eq [OS]::Windows) {
                                                "$BinaryCache\$($Platform.Triple)\usr\lib\libzs.lib"
                                              } else {
                                                "$BinaryCache\$($Platform.Triple)\usr\lib\libz.a"
                                              };
          ZLIB_INCLUDE_DIR                  = "$BinaryCache\$($Platform.Triple)\usr\include";
          dispatch_DIR                      = Get-ProjectCMakeModules $Platform ([Project]"${Variant}Dispatch");
          _SwiftFoundation_SourceDIR        = "$SourceCache\swift-foundation";
          _SwiftFoundationICU_SourceDIR     = "$SourceCache\swift-foundation-icu";
          _SwiftCollections_SourceDIR       = "$SourceCache\swift-collections";
          SwiftFoundation_MACRO             = "$(Get-ProjectBinaryCache $BuildPlatform BootstrapFoundationMacros)\bin";
        }
        $PlatformDefines = if ($Platform.OS -eq [OS]::Windows) {
          @{};
        } else {
          @{
            OPENSSL_ROOT_DIR        = "$BinaryCache\$($Platform.Triple)\usr\lib\cmake";
            OPENSSL_CRYPTO_LIBRARY  = "$BinaryCache\$($Platform.Triple)\usr\lib\libcrypto.a"
            OPENSSL_INCLUDE_DIR     = "$BinaryCache\$($Platform.Triple)\usr\include";
            OPENSSL_SSL_LIBRARY     = "$BinaryCache\$($Platform.Triple)\usr\lib\libssl.a"
            OPENSSL_USE_STATIC_LIBS = "YES";
          };
        }
        $FoundationDefines = $SDKInstallDefines + $FoundationDefines + $PlatformDefines

        Build-CMakeProject `
          -Src $SourceCache\swift-corelibs-foundation `
          -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Variant}Foundation")) `
          -InstallTo "$SDKRoot\usr" `
          -Platform $Platform `
          -CCompiler $Compilers.GNUC `
          -CXXCompiler $Compilers.GNUCXX `
          -SwiftCompiler $Compilers.Swift `
          -SwiftSDK $SDKRoot `
          -Defines $FoundationDefines
      }
    }

    # ── Backtrace (static Windows 64-bit only) ────────────────────────────────
    if ($Static -and $Platform.OS -eq [OS]::Windows -and $Platform.Architecture.ShortName -ne "x86") {
      Record-OperationTime $Platform "Build-Backtrace" {
        Build-CMakeProject `
          -Src $SourceCache\swift\Runtimes\Supplemental\StackWalker `
          -Bin (Get-ProjectBinaryCache $Platform ([Project]::Backtrace)) `
          -InstallTo "${SDKRoot}\usr" `
          -Platform $Platform `
          -CXXCompiler $Compilers.GNUCXX `
          -SwiftCompiler $Compilers.Swift `
          -SwiftSDK $null `
          -Defines ($SDKInstallDefines + @{
            CMAKE_Swift_FLAGS   = @("-static-stdlib");
            SwiftCore_DIR       = "$(Get-ProjectBinaryCache $Platform ([Project]"${Variant}Runtime"))\cmake\SwiftCore";
            SwiftCxxOverlay_DIR = "$(Get-ProjectBinaryCache $Platform ([Project]"${Variant}Overlay"))\Cxx\cmake\SwiftCxxOverlay";
            SwiftOverlay_DIR    = "$(Get-ProjectBinaryCache $Platform ([Project]"${Variant}Overlay"))\cmake\SwiftOverlay";
            SwiftRuntime_DIR    = "$(Get-ProjectBinaryCache $Platform ([Project]"${Variant}RuntimeModule"))\cmake\SwiftRuntime";
          })
      }
    }

    # ── SDK metadata ──────────────────────────────────────────────────────────
    Repair-SDKHeaders $SDKRoot
    Write-SDKSettings $Platform.OS -Identifier $SDKIdentifier

    # ── Testing frameworks ────────────────────────────────────────────────────
    # Skipped for the Bootstrap variant: BootstrapTestingMacros (which produces
    # TestingMacros.dll) is built after the Bootstrap SDK in the top-level
    # sequence, so the macro plugin is not available yet at this point.
    if (-not $Static -and $BuildFoundation -and $Variant -ne "Bootstrap") {
      Invoke-BuildStep Build-Testing $Platform -Compilers $Compilers -SwiftSDK (Get-SwiftSDK -OS $Platform.OS -Identifier $SDKIdentifier)
      Invoke-BuildStep Build-XCTest $Platform -Compilers $Compilers -SwiftSDK (Get-SwiftSDK -OS $Platform.OS -Identifier $SDKIdentifier)
    }

    if ($Platform.OS -eq [OS]::Windows -and -not $Static) {
      # TODO(compnerd): remove once these runtime projects embed their Windows
      # assembly manifests in their own builds.
      Repair-WindowsSDKAssemblyManifests $Platform $SDKRuntimeBin
    }

  }
}

function Build-SQLite([Hashtable] $Platform,
                      [Hashtable] $CCompiler,
                      [string]    $Phase) {
  Build-CMakeProject `
    -Src $SourceCache\swift-toolchain-sqlite `
    -Bin (Get-ProjectBinaryCache $Platform ([Project]"${Phase}SQLite")) `
    -Platform $Platform `
    -CCompiler $CCompiler `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
    }
}

function Build-System([Hashtable] $Platform,
                      [Hashtable] $Compilers,
                      [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-system `
    -Bin (Get-ProjectBinaryCache $Platform System) `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    }
}

function Build-Subprocess([Hashtable] $Platform,
                          [Hashtable] $Compilers,
                          [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-subprocess `
    -Bin (Get-ProjectBinaryCache $Platform Subprocess) `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      SwiftSystem_DIR = (Get-ProjectCMakeModules $Platform System);
    }
}

function Build-ToolsProtocols([Hashtable] $Platform,
                              [Hashtable] $Compilers,
                              [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-tools-protocols `
    -Bin (Get-ProjectBinaryCache $Platform ToolsProtocols) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -CXXCompiler $Compilers.CXX `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
    }
}

function Build-Build([Hashtable] $Platform,
                     [Hashtable] $Compilers,
                     [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-build `
    -Bin (Get-ProjectBinaryCache $Platform Build) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -CXXCompiler $Compilers.CXX `
    -SwiftCompiler $Compilers.Swift `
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
      ArgumentParser_DIR = (Get-ProjectCMakeModules $Platform ArgumentParser);
      LLBuild_DIR = (Get-ProjectCMakeModules $Platform LLBuild);
      SwiftDriver_DIR = (Get-ProjectCMakeModules $Platform Driver);
      SwiftSystem_DIR = (Get-ProjectCMakeModules $Platform System);
      SwiftSubprocess_DIR = (Get-ProjectCMakeModules $Platform Subprocess);
      TSC_DIR = (Get-ProjectCMakeModules $Platform ToolsSupportCore);
      SwiftToolsProtocols_DIR = (Get-ProjectCMakeModules $Platform ToolsProtocols);
      SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
      SQLite3_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
            "$(Get-ProjectBinaryCache $Platform SQLite)\SQLite3.lib"
          } else {
            "$(Get-ProjectBinaryCache $Platform SQLite)\libsqlite3.lib"
          };
    }
}

function Build-ToolsSupportCore([Hashtable] $Platform,
                                [Hashtable] $Compilers,
                                [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-tools-support-core `
    -Bin (Get-ProjectBinaryCache $Platform ToolsSupportCore) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";

      Foundation_DIR = $(Get-ProjectCMakeModules $Platform DynamicFoundation);
      XCTest_DIR = (Get-ProjectCMakeModules $Platform XCTest);
    }
}

function Build-LLBuild([Hashtable] $Platform,
                       [Hashtable] $Compilers,
                       [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\llbuild `
    -Bin (Get-ProjectBinaryCache $Platform LLBuild) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CXXCompiler $Compilers.CXX `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      BUILD_TESTING = "NO";
      LLBUILD_SUPPORT_BINDINGS = "Swift";
      SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
      SQLite3_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
        "$(Get-ProjectBinaryCache $Platform SQLite)\SQLite3.lib"
      } else {
        "$(Get-ProjectBinaryCache $Platform SQLite)\libsqlite3.a"
      };
    }
}

function Test-LLBuild([Hashtable] $Platform) {
  # Build additional llvm executables needed by tests
  Invoke-IsolatingEnvVars {
    Invoke-VsDevShell $BuildPlatform
    Invoke-Program (Get-Ninja).Path -C (Get-ProjectBinaryCache $BuildPlatform BuildTools) FileCheck not
  }

  Invoke-IsolatingEnvVars {
    $env:Path = "$env:Path;$UnixToolsBinDir"
    $Stage1BinDir = Get-ProjectToolchainBin $BuildPlatform Stage1Compilers
    $env:AR = [IO.Path]::Combine($Stage1BinDir, "llvm-ar.exe")
    $env:CLANG = [IO.Path]::Combine($Stage1BinDir, "clang.exe")

    Build-CMakeProject `
      -Src $SourceCache\llbuild `
      -Bin (Get-ProjectBinaryCache $BuildPlatform LLBuild) `
      -Platform $Platform `
      -CXXCompiler $Compilers.Stage1.CXX `
      -SwiftCompiler $Compilers.Stage1.Swift `
      -SwiftSDK (Get-SwiftSDK -OS $BuildPlatform.OS) `
      -BuildTargets default,test-llbuild `
      -Defines @{
        BUILD_SHARED_LIBS = "YES";
        # Build-LLBuild configures this same directory with BUILD_TESTING=NO,
        # which drops the tests subdirectory and the test-llbuild target.
        BUILD_TESTING = "YES";
        FILECHECK_EXECUTABLE = ([IO.Path]::Combine((Get-ProjectBinaryCache $BuildPlatform BuildTools), "bin", "FileCheck.exe"));
        LIT_EXECUTABLE = "$SourceCache\llvm-project\llvm\utils\lit\lit.py";
        LLBUILD_SUPPORT_BINDINGS = "Swift";
        SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
        SQLite3_LIBRARY = "$(Get-ProjectBinaryCache $Platform SQLite)\SQLite3.lib";
      }
  }
}

function Build-ArgumentParser([Hashtable] $Platform,
                              [Hashtable] $Compilers,
                              [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-argument-parser `
    -Bin (Get-ProjectBinaryCache $Platform ArgumentParser) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      BUILD_TESTING = "NO";
      BUILD_EXAMPLES = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    }
}

function Build-Driver([Hashtable] $Platform,
                      [Hashtable] $Compilers,
                      [string]    $SwiftSDK,
                      [string]    $LLVM_DIR,
                      [string]    $Clang_DIR,
                      [string]    $Swift_DIR) {
  $Defines = @{
    BUILD_SHARED_LIBS = "YES";
    CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    TSC_DIR = (Get-ProjectCMakeModules $Platform ToolsSupportCore);
    LLBuild_DIR = (Get-ProjectCMakeModules $Platform LLBuild);
    ArgumentParser_DIR = (Get-ProjectCMakeModules $Platform ArgumentParser);
    SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
    SQLite3_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
      "$(Get-ProjectBinaryCache $Platform SQLite)\SQLite3.lib"
    } else {
      "$(Get-ProjectBinaryCache $Platform SQLite)\libsqlite3.lib"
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

  Build-CMakeProject `
    -Src $SourceCache\swift-driver `
    -Bin (Get-ProjectBinaryCache $Platform Driver) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -CXXCompiler $Compilers.CXX `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines $Defines
}

function Build-Crypto([Hashtable] $Platform,
                      [Hashtable] $Assembler,
                      [Hashtable] $Compilers,
                      [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-crypto `
    -Bin (Get-ProjectBinaryCache $Platform Crypto) `
    -Platform $Platform `
    -Assembler $Assembler `
    -CCompiler $Compilers.C `
    -CXXCompiler $Compilers.CXX `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      SwiftASN1_DIR = (Get-ProjectCMakeModules $Platform ASN1);
    }
}

function Build-Collections([Hashtable] $Platform,
                           [Hashtable] $Compilers,
                           [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-collections `
    -Bin (Get-ProjectBinaryCache $Platform Collections) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    }
}

function Build-ASN1([Hashtable] $Platform,
                    [Hashtable] $Compilers,
                    [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-asn1 `
    -Bin (Get-ProjectBinaryCache $Platform ASN1) `
    -Platform $Platform `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    }
}

function Build-Certificates([Hashtable] $Platform,
                            [Hashtable] $Compilers,
                            [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-certificates `
    -Bin (Get-ProjectBinaryCache $Platform Certificates) `
    -Platform $Platform `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      SwiftCrypto_DIR = (Get-ProjectCMakeModules $Platform Crypto);
      SwiftASN1_DIR = (Get-ProjectCMakeModules $Platform ASN1);
    }
}

function Build-PackageManager([Hashtable] $Platform,
                              [Hashtable] $Compilers,
                              [string]    $SwiftSDK,
                              [string]    $SwiftSyntax_DIR) {
  $SrcDir = if (Test-Path -Path "$SourceCache\swift-package-manager" -PathType Container) {
    "$SourceCache\swift-package-manager"
  } else {
    "$SourceCache\swiftpm"
  }

  Build-CMakeProject `
    -Src $SrcDir `
    -Bin (Get-ProjectBinaryCache $Platform PackageManager) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      CMAKE_Swift_FLAGS = @("-DCRYPTO_v2");
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      SwiftSystem_DIR = (Get-ProjectCMakeModules $Platform System);
      SwiftSubprocess_DIR = (Get-ProjectCMakeModules $Platform Subprocess);
      TSC_DIR = (Get-ProjectCMakeModules $Platform ToolsSupportCore);
      LLBuild_DIR = (Get-ProjectCMakeModules $Platform LLBuild);
      ArgumentParser_DIR = (Get-ProjectCMakeModules $Platform ArgumentParser);
      SwiftDriver_DIR = (Get-ProjectCMakeModules $Platform Driver);
      SwiftBuild_DIR = (Get-ProjectCMakeModules $Platform Build);
      SwiftToolsProtocols_DIR = (Get-ProjectCMakeModules $Platform ToolsProtocols);
      SwiftCrypto_DIR = (Get-ProjectCMakeModules $Platform Crypto);
      SwiftCollections_DIR = (Get-ProjectCMakeModules $Platform Collections);
      SwiftASN1_DIR = (Get-ProjectCMakeModules $Platform ASN1);
      SwiftCertificates_DIR = (Get-ProjectCMakeModules $Platform Certificates);
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
      SQLite3_INCLUDE_DIR = "$SourceCache\swift-toolchain-sqlite\Sources\CSQLite\include";
      SQLite3_LIBRARY = if ($Platform.OS -eq [OS]::Windows) {
        "$(Get-ProjectBinaryCache $Platform SQLite)\SQLite3.lib"
      } else {
        "$(Get-ProjectBinaryCache $Platform SQLite)\libsqlite3.a"
      };
    }
}

function Build-PackageManagerRuntime([Hashtable] $Platform,
                                     [Hashtable] $Compilers,
                                     [string]    $SwiftSDK) {
  $SrcDir = if (Test-Path -Path "$SourceCache\swift-package-manager" -PathType Container) {
    "$SourceCache\swift-package-manager"
  } else {
    "$SourceCache\swiftpm"
  }

  Build-CMakeProject `
    -Src $SrcDir\Sources\Runtimes `
    -Bin (Get-ProjectBinaryCache $Platform PackageManagerRuntime) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.GNUC `
    -CXXCompiler $Compilers.GNUCXX `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      SwiftPM_ENABLE_RUNTIME = "NO";
    }
}

function Build-Markdown([Hashtable] $Platform,
                        [Hashtable] $Compilers,
                        [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-markdown `
    -Bin (Get-ProjectBinaryCache $Platform Markdown) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      ArgumentParser_DIR = (Get-ProjectCMakeModules $Platform ArgumentParser);
      "cmark-gfm_DIR" = "$($Platform.ToolchainInstallRoot)\usr\lib\cmake";
    }
}

function Build-Format([Hashtable] $Platform,
                      [Hashtable] $Compilers,
                      [string]    $SwiftSDK,
                      [string]    $SwiftSyntax_DIR) {
  Build-CMakeProject `
    -Src $SourceCache\swift-format `
    -Bin (Get-ProjectBinaryCache $Platform Format) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      ArgumentParser_DIR = (Get-ProjectCMakeModules $Platform ArgumentParser);
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
      SwiftMarkdown_DIR = (Get-ProjectCMakeModules $Platform Markdown);
      "cmark-gfm_DIR" = "$($Platform.ToolchainInstallRoot)\usr\lib\cmake";
    }
}

function Test-Format {
  $SwiftSyntaxHostLibraries = [IO.Path]::Combine(
    (Get-ProjectBinaryCache $BuildPlatform Stage2Compilers),
    "lib",
    "swift",
    "host"
  )

  $SwiftPMArguments = @(
    # swift-syntax
    "-Xswiftc", "-I$SwiftSyntaxHostLibraries",
    "-Xswiftc", "-L$SwiftSyntaxHostLibraries",
    # swift-argument-parser
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform ArgumentParser)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform ArgumentParser)\lib",
    # swift-cmark
    "-Xswiftc", "-I$SourceCache\cmark\src\include",
    "-Xswiftc", "-I$SourceCache\cmark\extensions\include",
    "-Xlinker", "-I$SourceCache\cmark\extensions\include",
    "-Xlinker", "$(Get-CMarkBinaryCache $HostPlatform)\src\cmark-gfm.lib",
    "-Xlinker", "$(Get-CMarkBinaryCache $HostPlatform)\extensions\cmark-gfm-extensions.lib",
    # swift-markdown
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform Markdown)\lib\CAtomic.lib",
    "-Xswiftc", "-I$SourceCache\swift-markdown\Sources\CAtomic\include",
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform Markdown)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform Markdown)\lib",
    # swift-format
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform Format)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform Format)\lib"
  )

  Invoke-IsolatingEnvVars {
    $env:SWIFTFORMAT_BUILD_ONLY_TESTS=1
    # Testing swift-format is faster in serial mode than in parallel mode, probably because parallel test execution
    # launches a process for every test class and the process launching overhead on Windows is greater than any
    # gains from parallel test execution.
    Build-SPMProject `
      -Action Test `
      -Src "$SourceCache\swift-format" `
      -Bin "$BinaryCache\$($HostPlatform.Triple)\FormatTests" `
      -Platform $BuildPlatform `
      @SwiftPMArguments
  }
}

function Build-LMDB([Hashtable] $Platform,
                    [Hashtable] $CCompiler) {
  Build-CMakeProject `
    -Src $SourceCache\swift-lmdb `
    -Bin (Get-ProjectBinaryCache $Platform LMDB) `
    -Platform $Platform `
    -CCompiler $CCompiler `
    -BuildTargets default
}

function Build-IndexStoreDB([Hashtable] $Platform,
                            [Hashtable] $Compilers,
                            [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\indexstore-db `
    -Bin (Get-ProjectBinaryCache $Platform IndexStoreDB) `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -CXXCompiler $Compilers.CXX `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      CMAKE_C_FLAGS = @("-I$SwiftSDK\usr\include", "-I$SwiftSDK\usr\include\Block");
      CMAKE_CXX_FLAGS = @("-I$SwiftSDK\usr\include", "-I$SwiftSDK\usr\include\Block");
      LMDB_DIR = (Get-ProjectCMakeModules $Platform LMDB);
    }
}

function Build-SourceKitLSP([Hashtable] $Platform,
                            [Hashtable] $Compilers,
                            [string]    $SwiftSDK,
                            [string]    $SwiftSyntax_DIR) {
  Build-CMakeProject `
    -Src $SourceCache\sourcekit-lsp `
    -Bin (Get-ProjectBinaryCache $Platform SourceKitLSP) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
      TSC_DIR = (Get-ProjectCMakeModules $Platform ToolsSupportCore);
      LLBuild_DIR = (Get-ProjectCMakeModules $Platform LLBuild);
      ArgumentParser_DIR = (Get-ProjectCMakeModules $Platform ArgumentParser);
      SwiftASN1_DIR = (Get-ProjectCMakeModules $Platform ASN1);
      SwiftCrypto_DIR = (Get-ProjectCMakeModules $Platform Crypto);
      SwiftCollections_DIR = (Get-ProjectCMakeModules $Platform Collections);
      SwiftBuild_DIR = (Get-ProjectCMakeModules $Platform Build);
      SwiftPM_DIR = (Get-ProjectCMakeModules $Platform PackageManager);
      LMDB_DIR = (Get-ProjectCMakeModules $Platform LMDB);
      IndexStoreDB_DIR = (Get-ProjectCMakeModules $Platform IndexStoreDB);
      SwiftToolsProtocols_DIR = (Get-ProjectCMakeModules $Platform ToolsProtocols);
    }
}

function Test-SourceKitLSP {
  $SwiftSyntaxHostLibraries = [IO.Path]::Combine(
    (Get-ProjectBinaryCache $BuildPlatform Stage2Compilers),
    "lib",
    "swift",
    "host"
  )

  $SwiftPMArguments = @(
    # dispatch
    "-Xcc", "-I$SourceCache\swift-corelibs-libdispatch",
    "-Xcc", "-I$SourceCache\swift-corelibs-libdispatch\src\BlocksRuntime",
    # swift-syntax
    "-Xswiftc", "-I$SwiftSyntaxHostLibraries",
    "-Xswiftc", "-L$SwiftSyntaxHostLibraries",
    # swift-cmark
    "-Xswiftc", "-I$SourceCache\cmark\src\include",
    "-Xswiftc", "-I$SourceCache\cmark\extensions\include",
    "-Xlinker", "-I$SourceCache\cmark\extensions\include",
    "-Xlinker", "$(Get-CMarkBinaryCache $HostPlatform)\src\cmark-gfm.lib",
    "-Xlinker", "$(Get-CMarkBinaryCache $HostPlatform)\extensions\cmark-gfm-extensions.lib",
    # swift-system
    "-Xswiftc", "-I$SourceCache\swift-system\Sources\CSystem\include",
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform System)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform System)\lib",
    # swift-tools-support-core
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform ToolsSupportCore)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform ToolsSupportCore)\lib",
    # swift-llbuild
    "-Xswiftc", "-I$SourceCache\llbuild\products\libllbuild\include",
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform LLBuild)\products\llbuildSwift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform LLBuild)\lib",
    # swift-argument-parser
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform ArgumentParser)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform ArgumentParser)\lib",
    # swift-crypto
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform Crypto)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform Crypto)\lib",
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform Crypto)\lib\libCCryptoBoringSSL.lib",
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform Crypto)\lib\libCCryptoBoringSSLShims.lib",
    # swift-asn1
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform ASN1)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform ASN1)\lib",
    # swift-certificates
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform Certificates)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform Certificates)\lib",
    # swift-package-manager
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform PackageManager)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform PackageManager)\lib",
    # swift-markdown
    "-Xswiftc", "-I$SourceCache\swift-markdown\Sources\CAtomic\include",
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform Markdown)\lib\CAtomic.lib",
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform Markdown)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform Markdown)\lib",
    # swift-format
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform Format)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform Format)\lib",
    # indexstore-db
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform IndexStoreDB)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform IndexStoreDB)\Sources\IndexStoreDB",
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform IndexStoreDB)\Sources\IndexStoreDB_CIndexStoreDB\CIndexStoreDB.lib",
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform IndexStoreDB)\Sources\IndexStoreDB_Core\Core.lib",
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform IndexStoreDB)\Sources\IndexStoreDB_Database\Database.lib",
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform IndexStoreDB)\Sources\IndexStoreDB_Index\Index.lib",
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform IndexStoreDB)\Sources\IndexStoreDB_LLVMSupport\LLVMSupport.lib",
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform IndexStoreDB)\Sources\IndexStoreDB_Support\Support.lib",
    # swift-tools-protocols
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform ToolsProtocols)\swift",
    "-Xswiftc", "-I$SourceCache\swift-tools-protocols\Sources\ToolsProtocolsCAtomics\include",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform ToolsProtocols)\lib",
    # LMDB
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform LMDB)\lib\CLMDB.lib",
    # sourcekit-lsp
    "-Xswiftc", "-I$SourceCache\sourcekit-lsp\Sources\CAtomics\include",
    "-Xswiftc", "-I$SourceCache\sourcekit-lsp\Sources\CSourcekitd\include",
    "-Xlinker", "$(Get-ProjectBinaryCache $BuildPlatform SourceKitLSP)\lib\CSourcekitd.lib",
    "-Xswiftc", "-I$SourceCache\sourcekit-lsp\Sources\CCompletionScoring\include",
    "-Xswiftc", "-I$(Get-ProjectBinaryCache $BuildPlatform SourceKitLSP)\swift",
    "-Xlinker", "-L$(Get-ProjectBinaryCache $BuildPlatform SourceKitLSP)\lib"
  )

  Invoke-IsolatingEnvVars {
    $env:SOURCEKIT_LSP_BUILD_ONLY_TESTS=1

    # CI doesn't contain any sensitive information. Log everything.
    $env:SOURCEKIT_LSP_LOG_PRIVACY_LEVEL="sensitive"

    # Log with the highest log level to simplify debugging of CI failures.
    $env:SOURCEKIT_LSP_LOG_LEVEL="debug"

    # The Windows build doesn't build the SourceKit plugins into the SwiftPM build directory (it builds them using CMake).
    # Tell the tests where to find the just-built plugins.
    $env:SOURCEKIT_LSP_TEST_PLUGIN_PATHS="$($HostPlatform.ToolchainInstallRoot)\usr\lib"

    # The tests wait for the background indexing, which runs at the lowest
    # priority, so they wait longer when other tests run at the same time.
    if (-not $env:SOURCEKIT_LSP_TEST_TIMEOUT) {
      $env:SOURCEKIT_LSP_TEST_TIMEOUT = "600"
    }

    Build-SPMProject `
      -Action TestParallel `
      -Src "$SourceCache\sourcekit-lsp" `
      -Bin "$BinaryCache\$($HostPlatform.Triple)\SourceKitLSPTests" `
      -Platform $BuildPlatform `
      @SwiftPMArguments
  }
}

function Build-BootstrapFoundationMacros([Hashtable] $Platform,
                                         [Hashtable] $SwiftCompiler,
                                         [string]    $SwiftSDK,
                                         [string]    $SwiftSyntax_DIR) {
  Build-CMakeProject `
    -Src $SourceCache\swift-foundation\Sources\FoundationMacros `
    -Bin (Get-ProjectBinaryCache $Platform BootstrapFoundationMacros) `
    -BuildTargets default `
    -Platform $Platform `
    -SwiftCompiler $SwiftCompiler `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
    }
}

function Build-BootstrapTestingMacros([Hashtable] $Platform,
                                      [Hashtable] $SwiftCompiler,
                                      [string]    $SwiftSDK,
                                      [string]    $SwiftSyntax_DIR) {
  Build-CMakeProject `
    -Src $SourceCache\swift-testing\Sources\TestingMacros `
    -Bin (Get-ProjectBinaryCache $Platform BootstrapTestingMacros) `
    -BuildTargets default `
    -Platform $Platform `
    -SwiftCompiler $SwiftCompiler `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
    }
}

function Build-TestingMacros([Hashtable] $Platform,
                             [Hashtable] $SwiftCompiler,
                             [string]    $SwiftSDK,
                             [string]    $SwiftSyntax_DIR) {
  Build-CMakeProject `
    -Src $SourceCache\swift-testing\Sources\TestingMacros `
    -Bin (Get-ProjectBinaryCache $Platform TestingMacros) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr"  `
    -Platform $Platform `
    -SwiftCompiler $SwiftCompiler `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      SwiftSyntax_DIR = $SwiftSyntax_DIR;
    }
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
  $SwiftDriver = ([IO.Path]::Combine((Get-ProjectBinaryCache $HostPlatform Driver), "bin", "swift-driver.exe"))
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
    -Path ([IO.Path]::Combine((Get-ProjectBinaryCache $HostPlatform Driver), "bin", "swift-help.exe")) `
    -Destination "$ToolchainInstallRoot\usr\bin\swift-help.exe"

  # Copy swift-inspect tools.
  Copy-Item -Force `
    -Path "$(Get-PlatformRoot $HostPlatform.OS)\Developer\Library\$(Get-ModuleTriple $HostPlatform)\bin\swift-inspect.exe" `
    -Destination "$ToolchainInstallRoot\usr\bin\swift-inspect.exe"
  Copy-Item -Force `
    -Path "$(Get-PlatformRoot $HostPlatform.OS)\Developer\Library\$(Get-ModuleTriple $HostPlatform)\bin\SwiftInspectClient.dll" `
    -Destination "$ToolchainInstallRoot\usr\bin\SwiftInspectClient.dll"

  # Copy embeddable Python
  New-Item -ItemType Directory -Path "$(Get-EmbeddedPythonInstallDir)" -ErrorAction Ignore | Out-Null
  Copy-Item -Force -Recurse `
    -Path "$(Get-EmbeddedPythonPath $HostPlatform)\*" `
    -Destination "$(Get-EmbeddedPythonInstallDir)"
}

function Build-Inspect([Hashtable] $Platform,
                       [Hashtable] $Compilers,
                       [string]    $SwiftSDK) {
  $Defines = @{
    CMAKE_Swift_FLAGS = @(
      "-Xcc", "-I$SwiftSDK\usr\include",
      "-Xcc", "-I$SwiftSDK\usr\lib\swift",
      "-Xcc", "-I$SwiftSDK\usr\include\swift\SwiftRemoteMirror",
      "-L$SwiftSDK\usr\lib\swift\$($Platform.OS.ToString())\$($Platform.Architecture.LLVMName)"
    );
    ArgumentParser_DIR = (Get-ProjectCMakeModules $Platform ArgumentParser);
  }
  $Defines.SwiftOverlay_DIR = "$(Get-ProjectBinaryCache $Platform DynamicOverlay)\cmake\SwiftOverlay"

  Build-CMakeProject `
    -Src $SourceCache\swift\tools\swift-inspect `
    -Bin (Get-ProjectBinaryCache $Platform SwiftInspect)`
    -InstallTo "$(Get-PlatformRoot $Platform.OS)\Developer\Library\$(Get-ModuleTriple $Platform)" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -CXXCompiler $Compilers.CXX `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines $Defines
}

function Build-SymbolKit([Hashtable] $Platform,
                         [Hashtable] $Compilers,
                         [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-docc-symbolkit `
    -bin (Get-ProjectBinaryCache $Platform SymbolKit) `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -BuildTargets default `
    -Defines @{
      BUILD_SHARED_LIBS = "NO";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
    }
}

function Build-DocC([Hashtable] $Platform,
                    [Hashtable] $Compilers,
                    [string]    $SwiftSDK) {
  Build-CMakeProject `
    -Src $SourceCache\swift-docc `
    -Bin (Get-ProjectBinaryCache $Platform DocC) `
    -InstallTo "$($Platform.ToolchainInstallRoot)\usr" `
    -Platform $Platform `
    -CCompiler $Compilers.C `
    -SwiftCompiler $Compilers.Swift `
    -SwiftSDK $SwiftSDK `
    -Defines @{
      BUILD_SHARED_LIBS = "YES";
      CMAKE_STATIC_LIBRARY_PREFIX_Swift = "lib";
      ArgumentParser_DIR = (Get-ProjectCMakeModules $Platform ArgumentParser);
      SwiftASN1_DIR = (Get-ProjectCMakeModules $Platform ASN1);
      SwiftCrypto_DIR = (Get-ProjectCMakeModules $Platform Crypto);
      SwiftMarkdown_DIR = (Get-ProjectCMakeModules $Platform Markdown);
      LMDB_DIR = (Get-ProjectCMakeModules $Platform LMDB);
      SymbolKit_DIR = (Get-ProjectCMakeModules $Platform SymbolKit);
      "cmark-gfm_DIR" = "$($Platform.ToolchainInstallRoot)\usr\lib\cmake";
    }
}

function Test-PackageManager() {
  $SrcDir = if (Test-Path -Path "$SourceCache\swift-package-manager" -PathType Container) {
    "$SourceCache\swift-package-manager"
  } else {
    "$SourceCache\swiftpm"
  }

  Build-SPMProject `
    -Action Test `
    -Src $SrcDir `
    -Bin "$BinaryCache\$($HostPlatform.Triple)\PackageManagerTests" `
    -Platform $HostPlatform `
    -Xcc "-I$(Get-InstallDir $HostPlatform)\Toolchains\$ProductVersion+Asserts\usr\include" `
    -Xlinker "-L$(Get-InstallDir $HostPlatform)\Toolchains\$ProductVersion+Asserts\usr\lib"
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
    Invoke-VsDevShell $Platform
    Set-WindowsSxSToolchainRuntimePerDLL `
      -BinaryDir              $BinDir `
      -RuntimeSourceDir       $RuntimeLocation `
      -EXEDependencies        $EXEDependencies `
      -DLLsToInject           $DLLsToInject `
      -AssemblyVersion        (ConvertTo-FourPartVersion $ProductVersion) `
      -ProcessorArchitecture  $Platform.Architecture.VSName
  }
}

function Build-Installer([Hashtable] $Platform) {
  # TODO(hjyamauchi) Re-enable the swift-inspect and swift-docc builds
  # when cross-compiling https://github.com/apple/swift/issues/71655
  $INCLUDE_SWIFT_DOCC = if ($IsCrossCompiling) { "False" } else { "True" }

  $Properties = @{
    BundleFlavor = "offline";
    ImageRoot = "$(Get-InstallDir $Platform)\";
    INCLUDE_SWIFT_DOCC = $INCLUDE_SWIFT_DOCC;
    SWIFT_DOCC_BUILD = "$(Get-ProjectBinaryCache $HostPlatform DocC)\release";
    SWIFT_DOCC_RENDER_ARTIFACT_ROOT = "${SourceCache}\swift-docc-render-artifact";
    PythonVersion = $PythonVersion;
    # The toolchain ships LLVM-<version>.dll (LLVM_BUILD_LLVM_DYLIB in the Windows caches).
    IncludeLLVMDLL = "True";
    LLVMVersion = Get-LLVMDylibVersion (Get-ProjectBinaryCache $HostPlatform Stage2Compilers)
  }

  Invoke-IsolatingEnvVars {
    Invoke-VsDevShell $Platform
    # Avoid hard-coding the VC tools version number
    $VCRedistDir = (Get-ChildItem "${env:VCToolsRedistDir}\$($HostPlatform.Architecture.ShortName)" -Filter "Microsoft.VC*.CRT").FullName
    if ($VCRedistDir) {
      $Properties["VCRedistDir"] = "$VCRedistDir\"
    }
  }

  $Properties["Platforms"] = "`"$(
    @(
      if ($Windows) { "windows" }
      if ($Android) { "android" }
    ) -Join ";"
  )`"";
  $Properties["AndroidArchitectures"] = "`"$(($AndroidSDKBuilds | ForEach-Object { $_.Architecture.LLVMName }) -Join ";")`""
  $Properties["WindowsArchitectures"] = "`"$(($WindowsSDKBuilds | ForEach-Object { $_.Architecture.LLVMName }) -Join ";")`""
  $Properties["ToolchainVariants"] = "`"asserts$(if ($IncludeNoAsserts) { ";noasserts" })`"";
  foreach ($Build in $WindowsSDKBuilds) {
    $Properties["WindowsRuntime$($Build.Architecture.ShortName.ToUpperInvariant())"] = Get-WindowsRuntimeInstallRoot $Build
  }

  Build-WiXProject bundle\installer.wixproj -Platform $Platform -Bundle -Properties $Properties
}

function Copy-BuildArtifactsToStage([Hashtable] $Platform) {
  # Save the installer binary log
  if (-not $Package) { return }
  Copy-File "$BinaryCache\$($Platform.Triple)\msi\$($Platform.Architecture.VSName)-$([System.IO.Path]::GetFileNameWithoutExtension("bundle\installer.wixproj")).binlog" $Stage
  Copy-File "$BinaryCache\$($Platform.Triple)\installer\Release\$($Platform.Architecture.VSName)\*.cab" $Stage
  Copy-File "$BinaryCache\$($Platform.Triple)\installer\Release\$($Platform.Architecture.VSName)\*.msi" $Stage
  # Needed by the swift.org code-signing pipeline, which re-links the bundle
  # from pre-built artifacts without rebuilding project references.
  Copy-File "$BinaryCache\$($Platform.Triple)\installer\Release\$($Platform.Architecture.VSName)\baf.dll" $Stage
  foreach ($Build in $WindowsSDKBuilds) {
    Copy-File "$BinaryCache\$($Platform.Triple)\installer\Release\$($Build.Architecture.VSName)\*.msm" $Stage
  }
  Copy-File "$BinaryCache\$($Platform.Triple)\installer\Release\$($Platform.Architecture.VSName)\installer.exe" $Stage
  # Extract installer engine to ease code-signing on swift.org CI
  New-Item -ItemType Directory -Path "$BinaryCache\$($Platform.Triple)\installer\$($Platform.Architecture.VSName)" -ErrorAction Ignore | Out-Null
  Invoke-WithDotNetRuntime {
    Invoke-Program (Get-DotNet) "$($WiX.Path)\wix.dll" -- burn detach -acceptEula $WiX.EulaIdentifier "$BinaryCache\$($Platform.Triple)\installer\Release\$($Platform.Architecture.VSName)\installer.exe" -engine "$Stage\installer-engine.exe" -intermediateFolder "$BinaryCache\$($Platform.Triple)\installer\$($Platform.Architecture.VSName)\"
  }
}

#-------------------------------------------------------------------

try {

Get-Dependencies

if ($DependenciesOnly) {
  exit 0;
}

if ($Clean) {
  # Fail instead of leaving a partially-cleaned tree behind.
  function Clean-Path([string] $Path) {
    if (-not (Test-Path -LiteralPath $Path)) { return }
    try {
      [System.IO.Directory]::Delete("\\?\$Path", $true)
    } catch {
      throw "Failed to clean '$Path': $_"
    }
  }

  Clean-Path "$BinaryCache\$($BuildPlatform.Triple)"
  Clean-Path "$BinaryCache\$($HostPlatform.Triple)"
  foreach ($Build in $WindowsSDKBuilds) {
    Clean-Path "$BinaryCache\$($Build.Triple)"
  }
  foreach ($Build in $AndroidSDKBuilds) {
    Clean-Path "$BinaryCache\$($Build.Triple)"
  }
  Clean-Path "$BinaryCache\1"
  Clean-Path "$BinaryCache\5"
  Clean-Path (Get-InstallDir $HostPlatform)

  Get-SelectedSDKBuilds | ForEach-Object {
    Clean-Path (Get-ProjectBinaryCache $_ ClangBuiltins)
    Clean-Path (Get-ProjectBinaryCache $_ ClangRuntime)
  }
}

if ($ToolchainPhases -contains "Bootstrap") {
  Remove-Item -Force -Recurse ([IO.Path]::Combine((Get-InstallDir $HostPlatform), "Platforms")) -ErrorAction Ignore
  if ($HostPlatform.OS -eq [OS]::Windows) {
    (@($HostPlatform) + @($WindowsSDKBuilds)) | ForEach-Object {
      Remove-Item -Force -Recurse (Get-WindowsRuntimeInstallRoot $_) -ErrorAction Ignore
    }
  }

  # ── Build Tools ───────────────────────────────────────────────────────────
  Invoke-BuildStep Build-CMark $BuildPlatform
  Invoke-BuildStep Build-BuildTools $BuildPlatform

  # ── Early Swift Driver ────────────────────────────────────────────────────
  Invoke-BuildStep Build-SQLite $BuildPlatform -CCompiler $Compilers.Host.C -Phase EarlySwiftDriver -SummaryVariant "EarlySwiftDriver"
  Invoke-BuildStep Build-EarlySwiftDriver $BuildPlatform

  # ── Stage1 Compiler ───────────────────────────────────────────────────────
  Invoke-BuildStep Build-XML2 $BuildPlatform -CCompiler $Compilers.Host.C -CXXCompiler $Compilers.Host.CXX -Phase "Bootstrap" -SummaryVariant "Bootstrap"
  Invoke-BuildStep Build-Compilers $BuildPlatform -Variant "Asserts" -Project Stage1Compilers -SummaryVariant "Stage1/Asserts" @{
    CacheScript     = "$SourceCache\swift\cmake\caches\Windows-Bootstrap-Stage1-$($BuildPlatform.Architecture.LLVMName).cmake";
    Assembler       = $Assemblers.Host;
    CCompiler       = $Compilers.Host.C;
    CXXCompiler     = $Compilers.Host.CXX;
    SwiftCompiler   = $Compilers.Pinned.Swift;
    SwiftSDK        = Get-PinnedToolchainSDK -OS $BuildPlatform.OS;
    ToolchainRoot   = Get-ProjectToolchainRoot $BuildPlatform Stage1Compilers;
    RuntimeLocation = Get-PinnedToolchainToolsDir;
  }

  # ── Host Platform SDK ─────────────────────────────────────────────────────
  Invoke-BuildStep Build-BootstrapFoundationMacros $BuildPlatform @{
    SwiftCompiler   = $Compilers.Pinned.Swift;
    SwiftSDK        = Get-PinnedToolchainSDK -OS $BuildPlatform.OS;
    SwiftSyntax_DIR = (Get-ProjectCMakeModules $BuildPlatform Stage1Compilers);
  }
  Invoke-BuildStep Build-BootstrapTestingMacros $BuildPlatform @{
    SwiftCompiler   = $Compilers.Pinned.Swift;
    SwiftSDK        = Get-PinnedToolchainSDK -OS $BuildPlatform.OS;
    SwiftSyntax_DIR = (Get-ProjectCMakeModules $BuildPlatform Stage1Compilers);
  }

  Invoke-BuildStep Build-SDK $HostPlatform -SummaryVariant "Dynamic" -Context @{
    SDKIdentifier        = $HostPlatform.OS.ToString();
    Variant              = "Dynamic";
    Compilers            = $Compilers.Stage1;
    Static               = $false;
    BuildFoundation      = $true;
    SupplementalRuntimes = $SDKSupplementalRuntimes;
  }

  # The Stage2 compilers and the tools use these too.
  Invoke-BuildStep Build-CMark $HostPlatform
  Invoke-BuildStep Build-XML2 $HostPlatform -CCompiler $Compilers.Stage1.C -CXXCompiler $Compilers.Stage1.CXX -Phase "Compiler" -SummaryVariant "Compiler"
}

if ($ToolchainPhases -contains "Compilers") {
  # ── Stage2 Compiler ───────────────────────────────────────────────────────
  Invoke-BuildStep Build-Compilers $HostPlatform -Variant "Asserts" -Project Stage2Compilers -SummaryVariant "Stage2/Asserts" @{
    Assembler       = $Assemblers.Stage1;
    CCompiler       = $Compilers.Stage1.C;
    CXXCompiler     = $Compilers.Stage1.CXX;
    SwiftCompiler   = $Compilers.Stage1.Swift;
    SwiftSDK        = Get-SwiftSDK -OS $HostPlatform.OS;
    DispatchPackage = Get-ProjectCMakeModules $HostPlatform DynamicCDispatch;
  }
  Invoke-BuildStep Write-ToolchainInfo $HostPlatform -Variant "Asserts" -SummaryVariant "Asserts"
  Invoke-BuildStep Write-PlatformInfoPlist $HostPlatform
}

if ($ToolchainPhases -contains "Tools") {
  # ── Stage2 Toolchain ──────────────────────────────────────────────────────
  Invoke-BuildStep Build-SQLite $HostPlatform -CCompiler $Compilers.Stage1.C -Phase ""
  Invoke-BuildStep Build-ToolsSupportCore $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-LLBuild $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-ArgumentParser $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-Driver $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-ASN1 $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-Crypto $HostPlatform @{
    Assembler = $Assemblers.Stage1;
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-Collections $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-Certificates $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-System $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-Subprocess $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-ToolsProtocols $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-Build $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-Markdown $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-LMDB $HostPlatform -CCompiler $Compilers.Stage1.C
  Invoke-BuildStep Build-IndexStoreDB $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-SymbolKit $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-DocC $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK = Get-SwiftSDK -OS $HostPlatform.OS;
  }
  Invoke-BuildStep Build-Inspect $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
  }
}

if ($ToolchainPhases -contains "Finish") {
  # ── Stage2 Compiler Runtimes ──────────────────────────────────────────────
  Get-SelectedSDKBuilds | ForEach-Object {
    Invoke-BuildStep Build-CompilerRuntime $_ -Assembler $Assemblers.Stage1 -Compilers $Compilers.Stage1
  }

  # ── Stage2 Compiler Macros ────────────────────────────────────────────────
  Invoke-BuildStep Build-FoundationMacros $HostPlatform @{
    SwiftCompiler   = $Compilers.Stage1.Swift;
    SwiftSDK        = Get-SwiftSDK -OS $HostPlatform.OS;
    SwiftSyntax_DIR = Get-ProjectCMakeModules $HostPlatform Stage2Compilers;
  }
  Invoke-BuildStep Build-TestingMacros $HostPlatform @{
    SwiftCompiler   = $Compilers.Stage1.Swift;
    SwiftSDK        = Get-SwiftSDK -OS $HostPlatform.OS;
    SwiftSyntax_DIR = Get-ProjectCMakeModules $HostPlatform Stage2Compilers;
  }

  # ── Stage2 Tools ──────────────────────────────────────────────────────────
  # swift-driver again, with its makeOptions tool.
  Invoke-BuildStep Build-Driver $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;

    LLVM_DIR  = "$(Get-ProjectBinaryCache $HostPlatform Stage2Compilers)\lib\cmake\llvm";
    Clang_DIR = "$(Get-ProjectBinaryCache $HostPlatform Stage2Compilers)\lib\cmake\clang";
    Swift_DIR = "$(Get-ProjectBinaryCache $HostPlatform Stage2Compilers)\tools\swift\lib\cmake\swift";
  }
  Invoke-BuildStep Build-PackageManager $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
    SwiftSyntax_DIR = Get-ProjectCMakeModules $HostPlatform Stage2Compilers;
  }
  Invoke-BuildStep Build-Format $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
    SwiftSyntax_DIR = Get-ProjectCMakeModules $HostPlatform Stage2Compilers;
  }
  Invoke-BuildStep Build-SourceKitLSP $HostPlatform @{
    Compilers = $Compilers.Stage1;
    SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
    SwiftSyntax_DIR = Get-ProjectCMakeModules $HostPlatform Stage2Compilers;
  }

  Repair-Toolchain $HostPlatform.ToolchainInstallRoot

  # ── Stage2 NoAsserts Compiler ─────────────────────────────────────────────
  if ($IncludeNoAsserts) {
    Invoke-BuildStep Build-Compilers $HostPlatform -Variant "NoAsserts" -Project Stage2CompilersNoAsserts -SummaryVariant "Stage2/NoAsserts" @{
      Assembler       = $Assemblers.Stage1;
      CCompiler       = $Compilers.Stage1.C;
      CXXCompiler     = $Compilers.Stage1.CXX;
      SwiftCompiler   = $Compilers.Stage1.Swift;
      SwiftSDK        = Get-SwiftSDK -OS $HostPlatform.OS;
      DispatchPackage = Get-ProjectCMakeModules $HostPlatform DynamicCDispatch;
    }

    Repair-Toolchain $HostPlatform.NoAssertsToolchainInstallRoot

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
    Invoke-BuildStep Write-ToolchainInfo $HostPlatform -Variant "NoAsserts" -SummaryVariant "NoAsserts"
  }

  if ($HostPlatform.OS -eq [OS]::Windows) {
    $HostSDKRoot = Get-SwiftSDK -OS $HostPlatform.OS
    $HostRuntimeBin = Get-SDKRuntimeBin $HostPlatform $HostSDKRoot
    Invoke-BuildStep Stage-WindowsToolchainSxS $HostPlatform -SummaryVariant "Asserts" @{
      ToolchainRoot   = $HostPlatform.ToolchainInstallRoot;
      RuntimeLocation = $HostRuntimeBin;
    }
    if ($IncludeNoAsserts) {
      Invoke-BuildStep Stage-WindowsToolchainSxS $HostPlatform -SummaryVariant "NoAsserts" @{
        ToolchainRoot   = $HostPlatform.NoAssertsToolchainInstallRoot;
        RuntimeLocation = $HostRuntimeBin;
      }
    }
  }
}

if ($IncludeDS2 -and $BuildSDKs) {
  # The runs that build the SDKs of other platforms share its build tree.
  Invoke-Exclusively "RegsGen2" { Invoke-BuildStep Build-RegsGen2 $BuildPlatform }
}

if ($Windows -and $BuildSDKs) {
  Build-SDKDependencies $WindowsSDKBuilds -Compilers $Compilers.Stage1

  $SDKROOT = Get-SwiftSDK -OS Windows
  foreach ($Build in $WindowsSDKBuilds) {
    if ($Build.LinkModes.contains("dynamic")) {
      Invoke-BuildStep Build-SDK $Build -SummaryVariant "Dynamic" -Context @{
        SDKIdentifier        = "Windows";
        Variant              = "Dynamic";
        Compilers            = $Compilers.Stage1;
        Static               = $false;
        BuildFoundation      = $true;
        SupplementalRuntimes = $SDKSupplementalRuntimes;
      }
    }

    if ($Build.LinkModes.contains("static")) {
      Invoke-BuildStep Build-SDK $Build -SummaryVariant "Static" -Context @{
        SDKIdentifier        = "Windows";
        Variant              = "Static";
        Compilers            = $Compilers.Stage1;
        Static               = $true;
        BuildFoundation      = $true;
        SupplementalRuntimes = $SDKSupplementalRuntimes;
      }
    }

    ConvertTo-ThickLayout -Platform $Build -Resources "${SDKROOT}\usr\lib\swift\windows"        -Filter @("*.lib")
    ConvertTo-ThickLayout -Platform $Build -Resources "${SDKROOT}\usr\lib\swift_static\windows" -Filter @("*.lib")

  }

  Install-SDK $WindowsSDKBuilds
  Write-SDKSettings Windows

  Write-PlatformInfoPlist Windows

  # It builds against the SDK of the host, which BuildMulti.ps1 does not build
  # with the SDKs of the other architectures.
  if ($WindowsSDKBuilds -contains $HostPlatform) {
    Invoke-BuildStep Build-PackageManagerRuntime $HostPlatform @{
      Compilers = $Compilers.Stage1;
      SwiftSDK  = Get-SwiftSDK -OS $HostPlatform.OS;
    }
  }

  # Copy static dependencies
  foreach ($Build in $WindowsSDKBuilds) {
    if (-not $Build.LinkModes.Contains("static")) { continue }

    $SwiftResourceDir = "${SDKROOT}\usr\lib\swift_static\$($Build.OS.ToString().ToLowerInvariant())\$($Build.Architecture.LLVMName)"
    Copy-Item -Force -Path "$(Get-ProjectBinaryCache $Build brotli)\brotlicommon.lib" -Destination "${SwiftResourceDir}\brotlicommon.lib" | Out-Null
    Copy-Item -Force -Path "$(Get-ProjectBinaryCache $Build brotli)\brotlidec.lib" -Destination "${SwiftResourceDir}\brotlidec.lib" | Out-Null
    Copy-Item -Force -Path "$(Get-ProjectBinaryCache $Build CURL)\lib\libcurl.lib" -Destination "${SwiftResourceDir}\libcurl.lib" | Out-Null
    Copy-Item -Force -Path "$(Get-ProjectBinaryCache $Build XML2)\libxml2s.lib" -Destination "${SwiftResourceDir}\libxml2s.lib" | Out-Null
    Copy-Item -Force -Path "$(Get-ProjectBinaryCache $Build ZLib)\libzs.lib" -Destination "${SwiftResourceDir}\libzs.lib" | Out-Null
  }

  $RebuiltHostDynamicRuntime = @(
    $WindowsSDKBuilds | Where-Object {
      $_ -eq $HostPlatform -and $_.LinkModes.Contains("dynamic")
    }
  ).Count -gt 0
  # If -Windows rebuilds the host dynamic runtime, refresh the private SxS
  # copies after the final runtime image is in place.
  if (($ToolchainPhases -contains "Finish") -and $RebuiltHostDynamicRuntime) {
    $HostSDKRoot = Get-SwiftSDK -OS $HostPlatform.OS
    $HostRuntimeBin = Get-SDKRuntimeBin $HostPlatform $HostSDKRoot
    Invoke-BuildStep Stage-WindowsToolchainSxS $HostPlatform -SummaryVariant "Asserts" @{
      ToolchainRoot   = $HostPlatform.ToolchainInstallRoot;
      RuntimeLocation = $HostRuntimeBin;
    }
    if ($IncludeNoAsserts) {
      Invoke-BuildStep Stage-WindowsToolchainSxS $HostPlatform -SummaryVariant "NoAsserts" @{
        ToolchainRoot   = $HostPlatform.NoAssertsToolchainInstallRoot;
        RuntimeLocation = $HostRuntimeBin;
      }
    }
  }
}

if ($Android -and $BuildSDKs) {
  Build-SDKDependencies $AndroidSDKBuilds -Compilers $Compilers.Stage1

  $SDKROOT = Get-SwiftSDK -OS Android
  foreach ($Build in $AndroidSDKBuilds) {
    if ($Build.LinkModes.contains("dynamic")) {
      Invoke-BuildStep Build-SDK $Build -SummaryVariant "Dynamic" -Context @{
        SDKIdentifier        = "Android";
        Variant              = "Dynamic";
        Compilers            = $Compilers.Stage1;
        Static               = $false;
        BuildFoundation      = $true;
        SupplementalRuntimes = $SDKSupplementalRuntimes;
      }
    }

    if ($Build.LinkModes.contains("static")) {
      Invoke-BuildStep Build-SDK $Build -SummaryVariant "Static" -Context @{
        SDKIdentifier        = "Android";
        Variant              = "Static";
        Compilers            = $Compilers.Stage1;
        Static               = $true;
        BuildFoundation      = $true;
        SupplementalRuntimes = $SDKSupplementalRuntimes;
      }
    }

    ConvertTo-ThickLayout -Platform $Build -Resources "${SDKROOT}\usr\lib\swift\android"        -Filter @("*.a", "*.so")
    ConvertTo-ThickLayout -Platform $Build -Resources "${SDKROOT}\usr\lib\swift_static\android" -Filter @("*.a", "*.so")
  }

  Install-SDK $AndroidSDKBuilds
  Write-SDKSettings Android

  Write-PlatformInfoPlist Android

  # Android swift-inspect only supports 64-bit platforms.
  $AndroidSDKBuilds | Where-Object { @("arm64-v8a", "x86_64") -contains $_.Architecture.ABI } | ForEach-Object {
    # Build-Inspect's `-CCompiler/-CXXCompiler $Compilers.C/.CXX` would feed
    # MSVC-style flags to the NDK clang; swap in a target-aware view of the
    # compiler hashtable that exposes GNU drivers under .C/.CXX.
    $InspectCompilers = @{
      C     = $Compilers.Stage1.GNUC
      CXX   = $Compilers.Stage1.GNUCXX
      Swift = $Compilers.Stage1.Swift
    }
    Invoke-BuildStep Build-Inspect $_ @{
      Compilers = $InspectCompilers;
      SwiftSDK  = Get-SwiftSDK -OS Android;
    }
  }

  # Copy static dependencies
  foreach ($Build in $AndroidSDKBuilds) {
    if (-not $Build.LinkModes.Contains("static")) { continue }

    $SwiftResourceDir = "${SDKROOT}\usr\lib\swift_static\$($Build.OS.ToString().ToLowerInvariant())\$($Build.Architecture.LLVMName)"
    Copy-Item -Force -Path "$(Get-ProjectBinaryCache $Build brotli)\libbrotlicommon.a" -Destination "${SwiftResourceDir}\libbrotlicommon.a" | Out-Null
    Copy-Item -Force -Path "$(Get-ProjectBinaryCache $Build brotli)\libbrotlidec.a" -Destination "${SwiftResourceDir}\libbrotlidec.a" | Out-Null
    Copy-Item -Force -Path "$(Get-ProjectBinaryCache $Build CURL)\lib\libcurl.a" -Destination "${SwiftResourceDir}\libcurl.a" | Out-Null
    Copy-Item -Force -Path "$(Get-ProjectBinaryCache $Build XML2)\libxml2.a" -Destination "${SwiftResourceDir}\libxml2.a" | Out-Null
    Copy-Item -Force -Path "$(Get-ProjectBinaryCache $Build ZLib)\libz.a" -Destination "${SwiftResourceDir}\libz.a" | Out-Null
  }
}

if ($Package) {
  Invoke-BuildStep Build-mimalloc $HostPlatform
  Invoke-BuildStep Patch-mimalloc $HostPlatform
  Invoke-BuildStep Build-Installer $HostPlatform
}

if ($Stage) {
  Copy-BuildArtifactsToStage $HostPlatform
}

if (-not $IsCrossCompiling) {
  if (($ToolchainPhases -notcontains "Finish") -and $HostPlatform.OS -eq [OS]::Windows -and $Test.Count -gt 0 -and $TestPhase -ne "Run") {
    $HostSDKRoot = Get-SwiftSDK -OS $HostPlatform.OS
    $HostRuntimeBin = Get-SDKRuntimeBin $HostPlatform $HostSDKRoot
    Invoke-BuildStep Stage-WindowsToolchainSxS $HostPlatform -SummaryVariant "Asserts" @{
      ToolchainRoot   = $HostPlatform.ToolchainInstallRoot;
      RuntimeLocation = $HostRuntimeBin;
    }
  }

  # The suites of the compilers build what they need in the Stage2 build tree
  # once, and then their lit commands can run at the same time.
  $CompilerSuites = @($CompilerTestSuites.Keys | Where-Object { $Test -contains $_ })
  # check-lldb includes the tests of check-lldb-swift.
  if ($CompilerSuites -contains "lldb") {
    $CompilerSuites = @($CompilerSuites | Where-Object { $_ -ne "lldb-swift" })
  }
  # swift-prepare builds what check-swift needs, without running it.
  $BuildSuites = @($CompilerSuites + @(if ($Test -contains "swift-prepare" -and $CompilerSuites -notcontains "swift") { "swift" }))
  if ($BuildSuites -and $TestPhase -ne "Run") {
    Invoke-BuildStep Test-Compilers $HostPlatform -Suites $BuildSuites -Build -SummaryVariant "Build"
  }
  if ($CompilerSuites -and $TestPhase -ne "Build") {
    Invoke-BuildStep Test-Compilers $HostPlatform -Suites $CompilerSuites -Run -SummaryVariant "Run"
  }

  if ($TestPhase -ne "Build") {
    # FIXME(jeffdav): Invoke-BuildStep needs a platform dictionary, even though the Test-
    # functions hardcode their platform needs.
    if ($Test -contains "dispatch") { Invoke-BuildStep Test-Dispatch $BuildPlatform }
    if ($Test -contains "foundation") { Invoke-BuildStep Test-Foundation $BuildPlatform }
    if ($Test -contains "xctest") { Invoke-BuildStep Test-XCTest $BuildPlatform }
    if ($Test -contains "testing") { Invoke-BuildStep Test-Testing $BuildPlatform }
    if ($Test -contains "llbuild") { Invoke-BuildStep Test-LLBuild $BuildPlatform }
    if ($Test -contains "swiftpm") { Invoke-BuildStep Test-PackageManager $BuildPlatform }
    if ($Test -contains "swift-format") { Invoke-BuildStep Test-Format $BuildPlatform }
    if ($Test -contains "sourcekit-lsp") { Invoke-BuildStep Test-SourceKitLSP $BuildPlatform}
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

if ($IncludeSBoM) {
  Invoke-IsolatingEnvVars {
    $env:SYFT_FILE_METADATA_SELECTION = "all"
    $env:SYFT_FILE_CONTENT_GLOBS = "**\*.h"
    $env:SYFT_FILE_METADATA_DIGESTS = "sha256"
    Invoke-Program (Get-Syft).Path -- `
        --base-path $BinaryCache `
        --source-name Swift `
        --source-version $ProductVersion `
        -o spdx-json=$ToolchainIdentifier-sbom.spdx.json `
        -o syft-json=$ToolchainIdentifier-sbom.syft.json `
        -o cyclonedx-xml=$ToolchainIdentifier-sbom.cyclone.xml `
        -o syft-table `
        dir:$(Get-InstallDir $HostPlatform)

    if ($Stage) {
      Copy-File $ToolchainIdentifier-sbom.spdx.json $Stage
      Copy-File $ToolchainIdentifier-sbom.syft.json $Stage
      Copy-File $ToolchainIdentifier-sbom.cyclone.xml $Stage
    }
  }
}

# Custom exception printing for more detailed exception information
} catch {
  function Write-ErrorLines($Text, $Indent = 0) {
    $IndentString = " " * $Indent
    $Text.Replace("`r", "") -split "`n" | ForEach-Object {
      Write-Host "$IndentString$_" -ForegroundColor Red
    }
  }

  Write-ErrorLines "Error: $_"
  Write-ErrorLines $_.ScriptStackTrace -Indent 4

  # Walk the .NET inner exception chain to print all messages and stack traces
  $Exception = $_.Exception
  $Indent = 2
  while ($Exception -is [Exception]) {
      Write-ErrorLines "From $($Exception.GetType().FullName): $($Exception.Message)" -Indent $Indent
      if ($null -ne $Exception.StackTrace) {
          # .NET exceptions stack traces are already indented by 3 spaces
          Write-ErrorLines $Exception.StackTrace -Indent ($Indent + 1)
      }
      $Exception = $Exception.InnerException
      $Indent += 2
  }

  exit 1
} finally {
  if ($Summary) {
    Write-Summary
  }
  if ($Trace) {
    # Stage the trace with the other CI artifacts so that it can be downloaded.
    $TimingTraceDir = if ($Stage) { $Stage } else { $BinaryCache }
    Write-TimingTrace "$TimingTraceDir\build-timings.json"
  }
  if ($OwnVsDevShellCache) {
    Remove-Item -Recurse -Force $env:SWIFT_BUILD_VSDEVSHELL_CACHE -ErrorAction Ignore
  }
}

# BuildMulti.ps1 reads the exit code, which a native command could have set.
exit 0
