# Makes the runtime DLLs side-by-side assemblies, binds the toolchain's programs
# to them with manifests, and checks the manifests.

Set-StrictMode -Version 3.0
$ErrorActionPreference = "Stop"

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

function Update-WindowsAssemblyManifest([string] $ImagePath,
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
                                        [string] $LogPrefix,
                                        [string] $ReadObj) {
  if (-not (Test-Path $ReadObj)) {
    throw "${LogPrefix}: 'llvm-readobj.exe' not found at '$ReadObj'"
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
                                                   [string] $LogPrefix,
                                                   [string] $ReadObj) {
  $ResourceIDs = @(Get-WindowsManifestResourceIDs $ImagePath $LogPrefix $ReadObj)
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

Export-ModuleMember -Function `
  ConvertTo-FourPartVersion, Update-WindowsAssemblyManifest, New-WindowsManifestDependency,
  Set-WindowsExecutableManifestDependencies, Assert-WindowsManifestResourcesAreSxSSafe, Get-WindowsSxSRuntimeDLLs
