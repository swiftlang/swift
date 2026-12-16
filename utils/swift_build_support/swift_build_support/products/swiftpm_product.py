# swift_build_support/products/swiftpm_product.py ---------------*- python -*-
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
import posixpath

from . import product
from .. import shell


class SwiftPMProduct(product.Product):
    @classmethod
    def is_build_script_impl_product(cls):
        return False

    def swiftpm_configuration(self):
        return 'release' if self.is_release() else 'debug'

    def swiftpm_extra_args(self, action, host_target):
        return []

    def swiftpm_tool_path(self, host_target, action):
        tool = 'swift-' + action
        tool_path = os.path.join(
            self.install_toolchain_path(host_target), 'bin', tool)
        if not os.path.exists(tool_path) or \
                self.args.build_runtime_with_host_compiler:
            print(
                f"WARNING: build-script's {type(self).__name__} product is "
                "running local development code path, don't use these "
                "build artifacts for deployment!"
            )
            tool_path = self.toolchain.find_tool(tool)
        return tool_path

    def swiftpm_command(self, action, host_target, package_product=None,
                        install_dir=None):
        cmd = [
            self.swiftpm_tool_path(host_target, action),
            '--package-path', self.source_dir,
            '--scratch-path', self.build_dir,
            '--configuration', self.swiftpm_configuration(),
            '-j', str(self.args.build_jobs),
        ]

        if package_product is not None:
            cmd += ['--product', package_product]

        if action == 'build' and host_target.startswith('macosx'):
            archs = [host_target.split('-')[1]] + [
                cross_compile_host.split('-')[1]
                for cross_compile_host in self.args.cross_compile_hosts
                if cross_compile_host.startswith('macosx')
            ]
            for arch in archs:
                cmd += ['--arch', arch]
        elif install_dir is not None and \
                not self.is_darwin_host(host_target) and \
                not host_target.startswith('windows'):
            build_os = host_target.split('-')[0]
            runtime_dir = posixpath.relpath(
                posixpath.join('lib', 'swift', build_os), install_dir)
            cmd += [
                '--disable-local-rpath',
                '-Xswiftc', '-no-toolchain-stdlib-rpath',
                '-Xlinker', '-rpath', '-Xlinker', '$ORIGIN/' + runtime_dir,
            ]

        cmd += self.swiftpm_extra_args(action, host_target)

        if self.args.verbose_build:
            cmd.append('--verbose')

        return cmd

    def run_swiftpm(self, action, host_target, **kwargs):
        cmd = self.swiftpm_command(action, host_target, **kwargs)
        shell.call(cmd, env={'SWIFTCI_USE_LOCAL_DEPS': '1'})
        return cmd

    def swiftpm_bin_path(self, build_cmd):
        if shell.dry_run:
            return self.build_dir
        return shell.capture(build_cmd + ['--show-bin-path'],
                             dry_run=False, echo=False).rstrip()
