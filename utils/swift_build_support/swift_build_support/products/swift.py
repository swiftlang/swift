# swift_build_support/products/swift.py -------------------------*- python -*-
#
# This source file is part of the Swift.org open source project
#
# Copyright (c) 2014 - 2017 Apple Inc. and the Swift project authors
# Licensed under Apache License v2.0 with Runtime Library Exception
#
# See https://swift.org/LICENSE.txt for license information
# See https://swift.org/CONTRIBUTORS.txt for the list of Swift project authors
#
# ----------------------------------------------------------------------------

import os

from build_swift.build_swift.constants import SWIFT_REPO_NAME

from . import cmark
from . import earlyswiftdriver
from . import libcxx
from . import llvm
from . import product
from . import staticswiftlinux
from ..cmake import CMakeOptions


class Swift(product.Product):

    def __init__(self, args, toolchain, source_dir, build_dir):
        product.Product.__init__(self, args, toolchain, source_dir,
                                 build_dir)
        # Add any runtime sanitizer arguments.
        self.cmake_options.extend(self._runtime_sanitizer_flags)

        # Add any compiler vendor cmake flags.
        self.cmake_options.extend(self._compiler_vendor_flags)

        # Add any swift version related cmake flags.
        self.cmake_options.extend(self._version_flags)

        # Add benchmark specific flags.
        self.cmake_options.extend(self._benchmark_flags)

        # Generate the compile db.
        self.cmake_options.extend(self._compile_db_flags)

        # Add the flag if we are supposed to force the typechecker to compile
        # with optimization.
        self.cmake_options.extend(self._force_optimized_typechecker_flags)

        # Add any exclusivity checking flags for stdlibcore.
        self.cmake_options.extend(self._stdlibcore_exclusivity_checking_flags)

        # Add experimental differentiable programming flag.
        self.cmake_options.extend(
            self._enable_experimental_differentiable_programming)

        # Add experimental concurrency flag.
        self.cmake_options.extend(self._enable_experimental_concurrency)

        # Add experimental cxx interop flags.
        self.cmake_options.extend(self._enable_experimental_cxx_interop)

        # Add experimental distributed flag.
        self.cmake_options.extend(self._enable_experimental_distributed)

        # Add backtracing flag.
        self.cmake_options.extend(self._enable_backtracing)

        # Add experimental observation flag.
        self.cmake_options.extend(self._enable_experimental_observation)

        # Add synchronization flag.
        self.cmake_options.extend(self._enable_synchronization)

        # Add volatile flag.
        self.cmake_options.extend(self._enable_volatile)

        # Add platform executors flags.
        self.cmake_options.extend(self._enable_platform_executors)
        self.cmake_options.extend(
            self._enable_experimental_platform_executors_io)
        self.cmake_options.extend(self._enable_experimental_platform_executors_io_uring)

        # Add runtime module flag.
        self.cmake_options.extend(self._enable_runtime_module)

        # Add static vprintf flag
        self.cmake_options.extend(self._enable_stdlib_static_vprintf)

        # Add freestanding related flags.
        self.cmake_options.extend(self._freestanding_is_darwin)

        self.cmake_options.extend(self._build_swift_private_stdlib)

        self.cmake_options.extend(self._enable_stdlib_unicode_data)

        self.cmake_options.extend(self._enable_embedded_stdlib)

        self.cmake_options.extend(self._enable_embedded_stdlib_cross_compiling)

        self.cmake_options.extend(self._enable_stdlib_symbol_graphs)

        # Add pedantic diagnostics flag.
        self.cmake_options.extend(self._swift_pedantic_diagnostics)

        self.cmake_options.extend(
            self._swift_tools_ld64_lto_codegen_only_for_supporting_targets)

        self.cmake_options.extend(
            self._enable_experimental_parser_validation)

        self._handle_swift_debuginfo_non_lto_args()

        self.cmake_options.extend(self._enable_wasm_plugins)

        self.cmake_options.extend(
            self._enable_new_runtime_build)

        self.cmake_options.extend(
            self._darwin_test_deployment_versions)

        self.cmake_options.extend(self._caching_flags)

        self.cmake_options.extend_raw(self.args.extra_swift_cmake_options)

    @classmethod
    def product_source_name(cls):
        """product_source_name() -> str

        The name of the source code directory of this product.
        """
        return SWIFT_REPO_NAME

    @classmethod
    def is_build_script_impl_product(cls):
        """is_build_script_impl_product -> bool

        Whether this product is produced by build-script-impl.
        """
        return True

    @classmethod
    def is_before_build_script_impl_product(cls):
        return False

    @property
    def _runtime_sanitizer_flags(self):
        sanitizer_list = []
        if self.args.enable_tsan_runtime:
            sanitizer_list += ['Thread']
        if len(sanitizer_list) == 0:
            return []
        return [('SWIFT_RUNTIME_USE_SANITIZERS', ';'.join(sanitizer_list))]

    @property
    def _compiler_vendor_flags(self):
        if self.args.compiler_vendor == "none":
            return []

        if self.args.compiler_vendor != "apple":
            raise RuntimeError("Unknown compiler vendor?! Was build-script \
updated without updating swift.py?")

        swift_compiler_version = ""
        if self.args.swift_compiler_version is not None:
            swift_compiler_version = self.args.swift_compiler_version

        return [
            ('SWIFT_VENDOR', 'Apple'),
            ('SWIFT_VENDOR_UTI', 'com.apple.compilers.llvm.swift'),

            # This has a default of 3.0, so it should be safe to use here.
            ('SWIFT_VERSION', str(self.args.swift_user_visible_version)),

            # FIXME: We are matching build-script-impl here. But it seems like
            # bit rot since this flag is specified in another place with the
            # exact same value in build-script-impl.
            ('SWIFT_COMPILER_VERSION', str(swift_compiler_version)),
        ]

    @property
    def _version_flags(self):
        r = CMakeOptions()
        if self.args.swift_compiler_version is not None:
            swift_compiler_version = str(self.args.swift_compiler_version)
            r.define('SWIFT_COMPILER_VERSION', swift_compiler_version)
            r.define('SWIFT_TOOLCHAIN_VERSION', "swiftlang-" + swift_compiler_version)
        else:
            toolchain_version = os.environ.get('TOOLCHAIN_VERSION')
            if toolchain_version:
                r.define('SWIFT_TOOLCHAIN_VERSION', toolchain_version)

        if self.args.clang_compiler_version is not None:
            clang_compiler_version = self.args.clang_compiler_version
            r.define('CLANG_COMPILER_VERSION', str(clang_compiler_version))

        return r

    @property
    def _benchmark_flags(self):
        if not self.args.benchmark:
            return []

        onone_iters = self.args.benchmark_num_onone_iterations
        o_iters = self.args.benchmark_num_o_iterations
        return [
            ('SWIFT_BENCHMARK_NUM_ONONE_ITERATIONS', onone_iters),
            ('SWIFT_BENCHMARK_NUM_O_ITERATIONS', o_iters)
        ]

    @property
    def _compile_db_flags(self):
        return [('CMAKE_EXPORT_COMPILE_COMMANDS', True)]

    @property
    def _force_optimized_typechecker_flags(self):
        return [('SWIFT_FORCE_OPTIMIZED_TYPECHECKER:BOOL',
                 self.args.force_optimized_typechecker)]

    @property
    def _stdlibcore_exclusivity_checking_flags(self):
        return [('SWIFT_STDLIB_ENABLE_STDLIBCORE_EXCLUSIVITY_CHECKING:BOOL',
                 self.args.enable_stdlibcore_exclusivity_checking)]

    @property
    def _enable_experimental_differentiable_programming(self):
        return [('SWIFT_ENABLE_EXPERIMENTAL_DIFFERENTIABLE_PROGRAMMING:BOOL',
                 self.args.enable_experimental_differentiable_programming)]

    @property
    def _enable_experimental_concurrency(self):
        return [('SWIFT_ENABLE_EXPERIMENTAL_CONCURRENCY:BOOL',
                 self.args.enable_experimental_concurrency)]

    @property
    def _enable_experimental_cxx_interop(self):
        return [('SWIFT_ENABLE_EXPERIMENTAL_CXX_INTEROP:BOOL',
                 self.args.enable_experimental_cxx_interop)]

    @property
    def _enable_experimental_distributed(self):
        return [('SWIFT_ENABLE_EXPERIMENTAL_DISTRIBUTED:BOOL',
                 self.args.enable_experimental_distributed)]

    @property
    def _enable_backtracing(self):
        return [('SWIFT_ENABLE_BACKTRACING:BOOL',
                 self.args.swift_enable_backtracing)]

    @property
    def _enable_experimental_observation(self):
        return [('SWIFT_ENABLE_EXPERIMENTAL_OBSERVATION:BOOL',
                 self.args.enable_experimental_observation)]

    @property
    def _enable_synchronization(self):
        return [('SWIFT_ENABLE_SYNCHRONIZATION:BOOL',
                 self.args.enable_synchronization)]

    @property
    def _enable_volatile(self):
        return [('SWIFT_ENABLE_VOLATILE:BOOL',
                 self.args.enable_volatile)]

    @property
    def _enable_platform_executors(self):
        return [('SWIFT_ENABLE_PLATFORM_EXECUTORS:BOOL',
                 self.args.enable_platform_executors)]

    @property
    def _enable_experimental_platform_executors_io(self):
        return [('SWIFT_ENABLE_EXPERIMENTAL_PLATFORM_EXECUTORS_IO:BOOL',
                 self.args.enable_experimental_platform_executors_io)]

    @property
    def _enable_experimental_platform_executors_io_uring(self):
        return [('SWIFT_ENABLE_EXPERIMENTAL_PLATFORM_EXECUTORS_IO_URING:BOOL',
                 self.args.enable_experimental_platform_executors_io_uring)]

    @property
    def _enable_runtime_module(self):
        return [('SWIFT_ENABLE_RUNTIME_MODULE:BOOL',
                 self.args.enable_runtime_module)]

    @property
    def _enable_stdlib_static_vprintf(self):
        return [('SWIFT_STDLIB_STATIC_PRINT',
                 self.args.build_swift_stdlib_static_print)]

    @property
    def _enable_stdlib_unicode_data(self):
        return [('SWIFT_STDLIB_ENABLE_UNICODE_DATA',
                 self.args.build_swift_stdlib_unicode_data)]

    @property
    def _freestanding_is_darwin(self):
        return [('SWIFT_FREESTANDING_IS_DARWIN:BOOL',
                 self.args.swift_freestanding_is_darwin)]

    @property
    def _build_swift_private_stdlib(self):
        return [('SWIFT_STDLIB_BUILD_PRIVATE:BOOL',
                 self.args.build_swift_private_stdlib)]

    @property
    def _swift_tools_ld64_lto_codegen_only_for_supporting_targets(self):
        return [('SWIFT_TOOLS_LD64_LTO_CODEGEN_ONLY_FOR_SUPPORTING_TARGETS:BOOL',
                 self.args.swift_tools_ld64_lto_codegen_only_for_supporting_targets)]

    @property
    def _enable_experimental_parser_validation(self):
        return [('SWIFT_ENABLE_EXPERIMENTAL_PARSER_VALIDATION:BOOL',
                 self.args.enable_experimental_parser_validation)]

    @property
    def _enable_embedded_stdlib(self):
        return [('SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB',
                 self.args.build_embedded_stdlib)]

    @property
    def _enable_embedded_stdlib_cross_compiling(self):
        return [('SWIFT_SHOULD_BUILD_EMBEDDED_STDLIB_CROSS_COMPILING',
                 self.args.build_embedded_stdlib_cross_compiling)]

    @property
    def _enable_stdlib_symbol_graphs(self):
        return [('SWIFT_STDLIB_BUILD_SYMBOL_GRAPHS:BOOL',
                 self.args.build_stdlib_docs)]

    @property
    def _enable_new_runtime_build(self):
        return [('SWIFT_ENABLE_NEW_RUNTIME_BUILD:BOOL',
                 self.args.enable_new_runtime_build)]

    @property
    def _swift_pedantic_diagnostics(self):
        return [('SWIFT_PEDANTIC_DIAGNOSTICS:BOOL',
                  self.args.swift_pedantic_diagnostics)]

    @property
    def _darwin_test_deployment_versions(self):
        return [('SWIFT_DARWIN_TEST_DEPLOYMENT_VERSION_OSX:STRING',
                 self.args.darwin_test_deployment_version_osx),
                 ('SWIFT_DARWIN_TEST_DEPLOYMENT_VERSION_IOS:STRING',
                   self.args.darwin_test_deployment_version_ios),
                 ('SWIFT_DARWIN_TEST_DEPLOYMENT_VERSION_TVOS:STRING',
                   self.args.darwin_test_deployment_version_tvos),
                 ('SWIFT_DARWIN_TEST_DEPLOYMENT_VERSION_WATCHOS:STRING',
                   self.args.darwin_test_deployment_version_watchos),
                 ('SWIFT_DARWIN_TEST_DEPLOYMENT_VERSION_XROS:STRING',
                   self.args.darwin_test_deployment_version_xros)]

    def _handle_swift_debuginfo_non_lto_args(self):
        if ('swift_debuginfo_non_lto_args' not in self.args
                or self.args.swift_debuginfo_non_lto_args is None):
            # Ensure the final value of the variable is determined
            # by the build-script invocation, and not by any value present
            # in CMakeCache.txt (e.g. as a result of previous incremental builds)
            self.cmake_options.undefine('SWIFT_DEBUGINFO_NON_LTO_ARGS')
        else:
            self.cmake_options.extend(
                [('SWIFT_DEBUGINFO_NON_LTO_ARGS:STRING',
                 ";".join(self.args.swift_debuginfo_non_lto_args))])

    @property
    def _enable_wasm_plugins(self):
        return [('SWIFT_ENABLE_WASM_PLUGINS:BOOL',
                 self.args.swift_enable_wasm_plugins)]

    @property
    def _caching_flags(self):
        if not self.args.enable_caching:
            return []
        cas_path = self.args.caching_cas_path
        if cas_path is None:
            return []
        result = [
            ('SWIFT_CACHING_BUILD:BOOL', True),
            ('SWIFT_CACHING_BUILD_CAS_PATH:PATH', cas_path),
        ]
        if self.args.caching_plugin_path:
            result.append(
                ('SWIFT_CACHING_BUILD_PLUGIN_PATH:PATH',
                 self.args.caching_plugin_path))
        if self.args.caching_plugin_option:
            result.append(
                ('SWIFT_CACHING_BUILD_PLUGIN_OPTIONS:STRING',
                 ':'.join(self.args.caching_plugin_option)))
        if self.args.caching_prefix_map:
            from build_swift.build_swift.constants import SWIFT_SOURCE_ROOT
            result.append(('SWIFT_CACHING_BUILD_PREFIX_MAP:BOOL', True))
            result.append(
                ('SWIFT_CACHING_BUILD_SOURCE_ROOT:PATH',
                 SWIFT_SOURCE_ROOT))
            developer_dir = getattr(self.args, 'caching_developer_dir', None)
            if developer_dir:
                result.append(
                    ('SWIFT_CACHING_BUILD_DEVELOPER_DIR:PATH', developer_dir))
        if getattr(self.args, 'caching_enable_mccas', False):
            result.append(('SWIFT_CACHING_BUILD_ENABLE_MCCAS:BOOL', True))
        return result

    @classmethod
    def get_dependencies(cls):
        return [cmark.CMark,
                earlyswiftdriver.EarlySwiftDriver,
                llvm.LLVM,
                staticswiftlinux.StaticSwiftLinuxConfig,
                libcxx.LibCXX]
