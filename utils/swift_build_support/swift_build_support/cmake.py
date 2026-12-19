# swift_build_support/cmake.py - Detect host machine's CMake -*- python -*-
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
#
# Find the path to a CMake executable on the host machine.
#
# ----------------------------------------------------------------------------


import multiprocessing
import os
import platform
import re
from numbers import Number

from . import shell


class CMakeOptions(object):
    """List like object used to define cmake options
    """

    def __init__(self, initial_options=None):
        self._options = []
        if initial_options is not None:
            self.extend(initial_options)

    def define(self, var, value):
        """Utility to define cmake options in this object.

        opts.define("FOO", "BAR")       # -> -DFOO=BAR
        opts.define("FLAG:BOOL", True)  # -> -FLAG:BOOL=TRUE
        """
        if var.endswith(':BOOL') or isinstance(value, bool):
            value = self.true_false(value)
        if value is None:
            value = ""
        elif not isinstance(value, (str, Number)):
            raise ValueError('define: invalid value for key %s: %s (%s)' %
                             (var, value, type(value)))
        self._options.append('-D%s=%s' % (var, value))

    def undefine(self, var):
        """Utility to undefine cmake options in this object.

        opts.undefine("FOO")       # -> -UFOO
        """
        self._options.append('-U%s' % var)

    def extend(self, tuples_or_options):
        if isinstance(tuples_or_options, CMakeOptions):
            self += tuples_or_options
        else:
            for (variable, value) in tuples_or_options:
                self.define(variable, value)

    def extend_raw(self, option_strings):
        self._options.extend(option_strings)

    @staticmethod
    def true_false(value):
        if hasattr(value, 'lower'):
            value = value.lower()
        if value in [True, 1, 'true', 'yes', '1']:
            return 'TRUE'
        if value in [False, 0, 'false', 'no', '0']:
            return 'FALSE'
        raise ValueError("true_false: invalid value: %s" % value)

    def __len__(self):
        return self._options.__len__()

    def __iter__(self):
        return self._options.__iter__()

    def __contains__(self, item):
        return self._options.__contains__(item)

    def __add__(self, other):
        ret = CMakeOptions()
        ret._options += self._options
        ret._options += list(other)
        return ret

    def __iadd__(self, other):
        self._options += list(other)
        return self


class CMake(object):

    def __init__(self, args, toolchain, prefer_native_toolchain=False):
        """If prefer_native_toolchain is set to True, we set the clang, clang++,
        and Swift compilers from the toolchain explicitly specified by the
        native-*-tools-path options or just installed toolchain if the options
        are not specified. If prefer_native_toolchain is set to False, we use
        system defaults.
        """
        self.args = args
        self.toolchain = toolchain
        self.prefer_native_toolchain = prefer_native_toolchain

    def common_options(self, product=None):
        """Return options used for all products, including LLVM/Clang
        """
        args = self.args
        toolchain = self.toolchain
        options = CMakeOptions()
        define = options.define

        options += ['-G', args.cmake_generator]

        sanitizers = []
        if args.enable_asan:
            sanitizers.append('Address')
        if args.enable_ubsan:
            sanitizers.append('Undefined')
        if args.enable_tsan:
            sanitizers.append('Thread')
        if args.enable_lsan:
            sanitizers.append('Leaks')
        if sanitizers:
            define("LLVM_USE_SANITIZER", ";".join(sanitizers))

        if args.enable_sanitize_coverage:
            define("LLVM_USE_SANITIZE_COVERAGE", "ON")

        if args.export_compile_commands:
            define("CMAKE_EXPORT_COMPILE_COMMANDS", "ON")

        if args.distcc:
            define("CMAKE_C_COMPILER_LAUNCHER:PATH", toolchain.distcc)
            define("CMAKE_CXX_COMPILER_LAUNCHER:PATH", toolchain.distcc)

        if args.sccache:
            define("CMAKE_C_COMPILER_LAUNCHER:PATH", toolchain.sccache)
            define("CMAKE_CXX_COMPILER_LAUNCHER:PATH", toolchain.sccache)

        if args.enable_caching:
            cc_dir = os.path.dirname(toolchain.cc)
            clang_cache_path = os.path.join(cc_dir, 'clang-cache')
            define("CMAKE_C_COMPILER_LAUNCHER:PATH", clang_cache_path)
            define("CMAKE_CXX_COMPILER_LAUNCHER:PATH", clang_cache_path)

        if args.cmake_c_launcher:
            define("CMAKE_C_COMPILER_LAUNCHER:PATH", args.cmake_c_launcher)
        if args.cmake_cxx_launcher:
            define("CMAKE_CXX_COMPILER_LAUNCHER:PATH", args.cmake_cxx_launcher)

        if self.prefer_native_toolchain and product:
            clang_tools_path = product.native_clang_tools_path(args.host_target)
            define("CMAKE_C_COMPILER:PATH", os.path.join(clang_tools_path,
                                                         'bin', 'clang'))
            define("CMAKE_CXX_COMPILER:PATH", os.path.join(clang_tools_path,
                                                           'bin', 'clang++'))

            toolchain_path = product.native_toolchain_path(args.host_target)
            cmake_swiftc_path = os.getenv('CMAKE_Swift_COMPILER',
                                          os.path.join(toolchain_path, 'bin', 'swiftc'))
            define("CMAKE_Swift_COMPILER:PATH", cmake_swiftc_path)
        else:
            cmake_swiftc_path = os.getenv('CMAKE_Swift_COMPILER', toolchain.swiftc)
            define("CMAKE_C_COMPILER:PATH", toolchain.cc)
            define("CMAKE_CXX_COMPILER:PATH", toolchain.cxx)
            define("CMAKE_Swift_COMPILER:PATH", cmake_swiftc_path)
        define("CMAKE_LIBTOOL:PATH", toolchain.libtool)
        define("CMAKE_AR:PATH", toolchain.ar)
        define("CMAKE_RANLIB:PATH", toolchain.ranlib)
        define("CMAKE_Swift_COMPILATION_MODE", "$<IF:$<CONFIG:Debug>,incremental,wholemodule>")

        if args.clang_user_visible_version:
            major, minor, patch = \
                args.clang_user_visible_version.components[0:3]
            define("LLVM_VERSION_MAJOR:STRING", major)
            define("LLVM_VERSION_MINOR:STRING", minor)
            define("LLVM_VERSION_PATCH:STRING", patch)
            define("CLANG_VERSION_MAJOR:STRING", major)
            define("CLANG_VERSION_MINOR:STRING", minor)
            define("CLANG_VERSION_PATCH:STRING", patch)

        if args.build_ninja and args.cmake_generator == 'Ninja':
            define('CMAKE_MAKE_PROGRAM', toolchain.ninja)
        elif args.cmake_generator == 'Ninja' and toolchain.ninja is not None:
            define('CMAKE_MAKE_PROGRAM', toolchain.ninja)

        return options

    def build_args(self):
        """Return arguments to the build tool used for all products
        """
        args = self.args
        toolchain = self.toolchain
        jobs = args.build_jobs
        if args.distcc:
            jobs = shell.capture([toolchain.distcc, '-j'],
                                 dry_run=False, echo=False).rstrip()

        build_args = list(args.build_args)

        if args.cmake_generator == 'Ninja':
            build_args += ['-j%s' % jobs]
            if args.verbose_build:
                build_args += ['-v']

        elif args.cmake_generator == 'Unix Makefiles':
            build_args += ['-j%s' % jobs]
            if args.verbose_build:
                build_args += ['VERBOSE=1']

        return build_args

    # Determine the version of the installed CMake binary.
    def installed_cmake_version(self, cmake_binary):
        version = shell.capture([cmake_binary, '--version'], dry_run=False,
                                echo=True, optional=True)
        (c_major, c_minor, c_patch) = (0, 0, 0)
        if version is not None:
            print(version)
            x = re.findall(r'cmake version (\d+)\.(\d+)\.(\d+)',
                           version.rstrip())
            if len(x) == 1:
                (c_major, c_minor, c_patch) = map(int, x[0])

        return (c_major, c_minor, c_patch)

    # Determine the version of the checked out CMake source.
    def cmake_source_version(self, cmake_source_dir):
        cmake_version_file = os.path.join(cmake_source_dir, 'Source',
                                          'CMakeVersion.cmake')
        major = -1
        minor = -1
        patch = -1

        file = open(cmake_version_file, "r")
        for line in file.readlines():
            m = re.findall(r'set\(CMake_VERSION_MAJOR (\d+)\)', line)
            if len(m) == 1:
                major = int(m[0])
                continue

            m = re.findall(r'set\(CMake_VERSION_MINOR (\d+)\)', line)
            if len(m) == 1:
                minor = int(m[0])
                continue

            m = re.findall(r'set\(CMake_VERSION_PATCH (\d+)\)', line)
            if len(m) == 1:
                patch = int(m[0])
                continue

        if major == -1 or minor == -1 or patch == -1:
            raise RuntimeError("Cant determine CMake version from %s"
                               % cmake_version_file)

        return (major, minor, patch)

    # Build CMake from source.
    def build_cmake(self, source_root, build_root):
        cmake_bootstrap = os.path.join(source_root, 'cmake', 'bootstrap')

        if hasattr(self.args, 'build_script_impl_args'):
            for opt in self.args.build_script_impl_args:
                m = re.findall('--build-dir=(.*)', opt)
                if len(m) == 1:
                    build_root = m[0]

        cmake_build_dir = os.path.join(build_root, 'cmake-%s' %
                                       self.args.host_target)
        if not os.path.isdir(cmake_build_dir):
            os.makedirs(cmake_build_dir)

        print("--- Bootstrap Local CMake ---", flush=True)
        from swift_build_support.swift_build_support.utils \
            import log_time_in_scope
        with log_time_in_scope("Bootstrap Local CMake"):
            cwd = os.getcwd()
            os.chdir(cmake_build_dir)
            build_jobs = self.args.build_jobs or multiprocessing.cpu_count()
            shell.call_without_sleeping([cmake_bootstrap, '--no-qt-gui',
                                         '--parallel=%s' % build_jobs, '--',
                                         '-DCMAKE_USE_OPENSSL=OFF'], echo=True)
            shell.call_without_sleeping(['make', '-j%s' % build_jobs],
                                        echo=True)
        os.chdir(cwd)
        return os.path.join(cmake_build_dir, 'bin', 'cmake')

    # Get the path to CMake to use for the build, this builds CMake if a new enough
    # version is not available.
    def get_cmake_path(self, source_root, build_root, dry_run):
        cmake_source_dir = os.path.join(source_root, 'cmake')
        if not os.path.isdir(cmake_source_dir):
            return self.toolchain.cmake

        cmake_required_version = self.cmake_source_version(cmake_source_dir)

        # If we have already built a CMake, see if that is new enough. If it is,
        # we don't need to build it again. This is a good indication that the
        # system either doesn't have a CMake installed or it wasn't new enough
        # so prefer our built CMake first.
        cmake_built_path = os.path.join(build_root,
                                        f'cmake-{self.args.host_target}',
                                        'bin', 'cmake')
        if os.path.isfile(cmake_built_path):
            cmake_built_version = self.installed_cmake_version(cmake_built_path)
            if cmake_built_version >= cmake_required_version:
                return cmake_built_path

        # If we already have a new enough CMake installed on the system, use it
        if self.toolchain.cmake is not None:
            cmake_installed_version = self.installed_cmake_version(self.toolchain.cmake)
            if cmake_installed_version >= cmake_required_version:
                return self.toolchain.cmake

        if dry_run:
            return cmake_built_path
        else:
            # The pre-installed CMake isn't new enough. Build one from our sources
            # and return the path to that.
            return self.build_cmake(source_root, build_root)
