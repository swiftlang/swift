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
from . import swift
from . import swift_testing
from . import swiftpm
from . import swiftpm_product
from . import xctest
from .. import shell


class ToolchainCASPlugin(swiftpm_product.SwiftPMProduct):
    """
    A product for swift-toolchain-cas-plugin, a dynamic library implementing
    the LLVM CAS plugin API.
    """

    PACKAGE_PRODUCT_NAME = 'ToolchainCASPlugin'
    INSTALL_DIR = os.path.join('lib', 'swift', 'host')

    @classmethod
    def product_source_name(cls):
        return "swift-toolchain-cas-plugin"

    @classmethod
    def is_before_build_script_impl_product(cls):
        return False

    def should_build(self, host_target):
        return True

    def build(self, host_target):
        self.run_swiftpm('build', host_target,
                         package_product=self.PACKAGE_PRODUCT_NAME)

    def should_test(self, host_target):
        return self.args.test_toolchain_cas_plugin

    def test(self, host_target):
        self.run_swiftpm('test', host_target)

    def should_install(self, host_target):
        return self.args.install_toolchain_cas_plugin

    def install(self, host_target):
        build_cmd = self.run_swiftpm('build', host_target,
                                     package_product=self.PACKAGE_PRODUCT_NAME,
                                     install_dir=self.INSTALL_DIR)

        lib_name = self.library_file_name(host_target)
        install_dir = os.path.join(
            self.host_install_destdir(host_target) + self.args.install_prefix,
            self.INSTALL_DIR)
        shell.makedirs(install_dir, exist_ok=True)
        shell.copy(os.path.join(self.swiftpm_bin_path(build_cmd), lib_name),
                   os.path.join(install_dir, lib_name))

    def library_file_name(self, host_target):
        if self.is_darwin_host(host_target):
            return 'lib%s.dylib' % self.PACKAGE_PRODUCT_NAME
        elif host_target.startswith('windows'):
            return '%s.dll' % self.PACKAGE_PRODUCT_NAME
        else:
            return 'lib%s.so' % self.PACKAGE_PRODUCT_NAME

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
