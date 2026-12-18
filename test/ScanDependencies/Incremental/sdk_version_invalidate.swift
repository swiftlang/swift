// Test that updating the SDK in place invalidates the serialized scanner cache,
// even when no headers change, as the Clang module validation keys change.
// REQUIRES: OS=macosx

// RUN: %empty-directory(%t)
// RUN: %empty-directory(%t/module-cache)
// RUN: split-file %s %t
// RUN: mkdir -p %t/sdk/System/Library/CoreServices
// RUN: cp %t/v1.plist %t/sdk/System/Library/CoreServices/SystemVersion.plist

// RUN: %target-swift-frontend -scan-dependencies -scanner-module-validation -module-load-mode prefer-interface -Rdependency-scan-cache -load-dependency-scan-cache -validate-prior-dependency-scan-cache -serialize-dependency-scan-cache -dependency-scan-cache-path %t/cache.moddepcache -module-cache-path %t/module-cache %t/main.swift -o %t/deps.json -I %S/../Inputs/CHeaders -sdk %t/sdk -module-name Test &> %t/initial.txt
// RUN: %FileCheck %s -check-prefix=REJECT < %t/initial.txt

// RUN: %target-swift-frontend -scan-dependencies -scanner-module-validation -module-load-mode prefer-interface -Rdependency-scan-cache -load-dependency-scan-cache -validate-prior-dependency-scan-cache -serialize-dependency-scan-cache -dependency-scan-cache-path %t/cache.moddepcache -module-cache-path %t/module-cache %t/main.swift -o %t/deps.json -I %S/../Inputs/CHeaders -sdk %t/sdk -module-name Test &> %t/rescan.txt
// RUN: %FileCheck %s -check-prefix=REUSE < %t/rescan.txt

// RUN: cp %t/v2.plist %t/sdk/System/Library/CoreServices/SystemVersion.plist
// RUN: %target-swift-frontend -scan-dependencies -scanner-module-validation -module-load-mode prefer-interface -Rdependency-scan-cache -load-dependency-scan-cache -validate-prior-dependency-scan-cache -serialize-dependency-scan-cache -dependency-scan-cache-path %t/cache.moddepcache -module-cache-path %t/module-cache %t/main.swift -o %t/deps.json -I %S/../Inputs/CHeaders -sdk %t/sdk -module-name Test &> %t/updated.txt
// RUN: %FileCheck %s -check-prefix=REJECT < %t/updated.txt

// RUN: %target-swift-frontend -scan-dependencies -scanner-module-validation -module-load-mode prefer-interface -Rdependency-scan-cache -load-dependency-scan-cache -validate-prior-dependency-scan-cache -serialize-dependency-scan-cache -dependency-scan-cache-path %t/cache.moddepcache -module-cache-path %t/module-cache %t/main.swift -o %t/deps.json -I %S/../Inputs/CHeaders -sdk %t/sdk -module-name Test &> %t/updated_rescan.txt
// RUN: %FileCheck %s -check-prefix=REUSE < %t/updated_rescan.txt

// REJECT: remark: Incremental module scan: Failed to load module scanning dependency cache from: {{.*}}cache.moddepcache
// REJECT: remark: Incremental module scan: Serializing module scanning dependency cache to: {{.*}}cache.moddepcache

// REUSE: remark: Incremental module scan: Re-using serialized module scanning dependency cache from: {{.*}}cache.moddepcache
// REUSE-NOT: Failed to load module scanning dependency cache
// REUSE-NOT: invalidated

//--- main.swift
import X

//--- v1.plist
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
	<key>ProductBuildVersion</key>
	<string>23A344</string>
	<key>ProductName</key>
	<string>macOS</string>
	<key>ProductVersion</key>
	<string>14.0</string>
</dict>
</plist>

//--- v2.plist
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
	<key>ProductBuildVersion</key>
	<string>23B74</string>
	<key>ProductName</key>
	<string>macOS</string>
	<key>ProductVersion</key>
	<string>14.1</string>
</dict>
</plist>
