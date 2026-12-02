# swift_build_support/products/toolchaincasplugin.py -------*- python -*-
#
# This source file is part of the Swift.org open source project
#
# Copyright (c) 2026 Apple Inc. and the Swift project authors
# Licensed under Apache License v2.0 with Runtime Library Exception
#
# See https://swift.org/LICENSE.txt for license information
# See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
#
# ----------------------------------------------------------------------------

import os

from . import cmark
from . import foundation
from . import libcxx
from . import libdispatch
from . import llbuild
from . import llvm
from . import product
from . import swift
from . import swift_testing
from . import swiftpm
from . import xctest
from .. import shell


class ToolchainCASPlugin(product.Product):
    """
    A product for swift-toolchain-cas-plugin, a dynamic library implementing
    the LLVM CAS plugin API which is installed into the toolchain's
    usr/lib/swift/host directory.
    """

    PACKAGE_PRODUCT_NAME = 'ToolchainCASPlugin'

    @classmethod
    def product_source_name(cls):
        return "swift-toolchain-cas-plugin"

    @classmethod
    def is_build_script_impl_product(cls):
        return False

    @classmethod
    def is_before_build_script_impl_product(cls):
        return False

    def configuration(self):
        return 'release' if self.is_release() else 'debug'

    def should_build(self, host_target):
        return True

    def build(self, host_target):
        self.run_swiftpm('build', host_target)

    def should_test(self, host_target):
        return self.args.test_toolchain_cas_plugin

    def test(self, host_target):
        self.run_swiftpm('test', host_target)

    def should_install(self, host_target):
        return self.args.install_toolchain_cas_plugin

    def install(self, host_target):
        build_args = self.run_swiftpm('build', host_target,
                                      set_installation_rpath=True)

        lib_name = self.library_file_name(host_target)
        if shell.dry_run:
            bin_dir_path = self.build_dir
        else:
            bin_dir_path = shell.capture(
                build_args + ['--show-bin-path'],
                dry_run=False, echo=False).rstrip()

        install_destdir = self.host_install_destdir(host_target)
        install_dir = os.path.join(
            install_destdir + self.args.install_prefix, 'lib', 'swift', 'host')
        shell.makedirs(install_dir, exist_ok=True)
        shell.copy(os.path.join(bin_dir_path, lib_name),
                   os.path.join(install_dir, lib_name))

    def library_file_name(self, host_target):
        if self.is_darwin_host(host_target):
            return 'lib%s.dylib' % self.PACKAGE_PRODUCT_NAME
        elif host_target.startswith('windows'):
            return '%s.dll' % self.PACKAGE_PRODUCT_NAME
        else:
            return 'lib%s.so' % self.PACKAGE_PRODUCT_NAME

    def swiftpm_tool_path(self, host_target, tool):
        tool_path = os.path.join(
            self.install_toolchain_path(host_target), 'bin', tool)
        if not os.path.exists(tool_path) or \
                self.args.build_runtime_with_host_compiler:
            print(
                f"WARNING: build-script's {os.path.basename(__file__)} is "
                "running local development code path, don't use these "
                "build artifacts for deployment!"
            )
            tool_path = self.toolchain.find_tool(tool)
        return tool_path

    def run_swiftpm(self, action, host_target, set_installation_rpath=False):
        cmd = [
            self.swiftpm_tool_path(host_target, 'swift-' + action),
            '--package-path', self.source_dir,
            '--scratch-path', self.build_dir,
            '--configuration', self.configuration(),
            '-j', str(self.args.build_jobs),
        ]

        if action == 'build':
            cmd += ['--product', self.PACKAGE_PRODUCT_NAME]

            if self.is_darwin_host(host_target):
                # Build a universal library when cross compiling macOS hosts.
                archs = [host_target.split('-')[1]] + [
                    cross_compile_host.split('-')[1]
                    for cross_compile_host in self.args.cross_compile_hosts
                    if cross_compile_host.startswith('macosx')
                ]
                for arch in archs:
                    cmd += ['--arch', arch]
            elif set_installation_rpath:
                # The library is installed into lib/swift/host, so find the
                # Swift runtime libraries in the sibling lib/swift/<os>
                # directory of the toolchain rather than the build toolchain.
                build_os = host_target.split('-')[0]
                cmd += [
                    '--disable-local-rpath',
                    '-Xswiftc', '-no-toolchain-stdlib-rpath',
                    '-Xlinker', '-rpath', '-Xlinker', '$ORIGIN/../' + build_os,
                ]

        if self.args.verbose_build:
            cmd.append('--verbose')

        shell.call(cmd, env={'SWIFTCI_USE_LOCAL_DEPS': '1'})
        return cmd

    @classmethod
    def get_dependencies(cls):
        return [cmark.CMark,
                llvm.LLVM,
                libcxx.LibCXX,
                swift.Swift,
                libdispatch.LibDispatch,
                foundation.Foundation,
                xctest.XCTest,
                llbuild.LLBuild,
                swift_testing.SwiftTesting,
                swiftpm.SwiftPM]
