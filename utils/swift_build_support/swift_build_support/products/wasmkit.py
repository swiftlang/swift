# swift_build_support/products/wasmkit.py ------------------------------------
#
# This source file is part of the Swift.org open source project
#
# Copyright (c) 2014 - 2024 Apple Inc. and the Swift project authors
# Licensed under Apache License v2.0 with Runtime Library Exception
#
# See https://swift.org/LICENSE.txt for license information
# See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
#
# ----------------------------------------------------------------------------

import os

from . import swiftpm
from . import swiftpm_product
from .. import shell


class WasmKit(swiftpm_product.SwiftPMProduct):
    """
    A product for WasmKit, which is a WebAssembly runtime implementation
    written in Swift.
    """

    PACKAGE_PRODUCT_NAME = 'wasmkit-cli'

    @classmethod
    def product_source_name(cls):
        return "wasmkit"

    @classmethod
    def is_before_build_script_impl_product(cls):
        return True

    @classmethod
    def get_dependencies(cls):
        return [swiftpm.SwiftPM]

    def swiftpm_configuration(self):
        return 'release'

    def swiftpm_extra_args(self, action, host_target):
        return ['--traits', 'default,WasmDebuggingSupport']

    def should_build(self, host_target):
        return self.args.build_wasmkit

    def should_test(self, host_target):
        return False

    def should_install(self, host_target):
        return self.args.install_wasmkit

    def install(self, host_target):
        """
        Install WasmKit to the target location
        """
        install_destdir = self.host_install_destdir(host_target)
        build_toolchain_path = install_destdir + self.args.install_prefix + '/bin'
        bin_path = self.build_cli(host_target, install_dir='bin')
        shell.copy(bin_path, build_toolchain_path + '/wasmkit')

    def build(self, host_target):
        bin_path = self.build_cli(host_target)
        print("Built wasmkit-cli at: " + bin_path, flush=True)
        # Copy the built binary to ./bin
        dest_bin_path = self.__class__.cli_file_path(self.build_dir)
        print("Copying wasmkit-cli to: " + dest_bin_path, flush=True)
        shell.makedirs(os.path.dirname(dest_bin_path), exist_ok=True)
        shell.copy(bin_path, dest_bin_path)

    def build_cli(self, host_target, install_dir=None):
        build_cmd = self.run_swiftpm('build', host_target,
                                     package_product=self.PACKAGE_PRODUCT_NAME,
                                     install_dir=install_dir)
        return os.path.join(self.swiftpm_bin_path(build_cmd),
                            self.PACKAGE_PRODUCT_NAME)

    @classmethod
    def cli_file_path(cls, build_dir):
        return os.path.join(build_dir, 'bin', 'wasmkit')
