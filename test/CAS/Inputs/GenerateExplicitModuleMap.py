#!/usr/bin/env python3
#
# Usage: GenerateExplicitModuleMap.py [--include-sidecars] file.json

import json
import sys

args = sys.argv[1:]
include_sidecars = False
if args and args[0] == "--include-sidecars":
    include_sidecars = True
    args = args[1:]

input_json = args[0]

modules = []

with open(input_json, "r") as file:
    deps = json.load(file)
    main_module_name = deps["mainModuleName"]
    module_names = deps["modules"][::2]
    module_details = deps["modules"][1::2]
    # add all modules other than the main module into the module map.
    for name, detail in zip(module_names, module_details):
        kind, name = list(name.items())[0]
        if name == main_module_name:
            continue

        module = {}
        module["moduleName"] = name
        module["isFramework"] = False
        if kind == "clang":
            module["clangModulePath"] = detail["modulePath"]
            if "moduleCacheKey" in detail["details"][kind]:
                module["clangModuleCacheKey"] = detail["details"][kind][
                    "moduleCacheKey"
                ]
        else:
            module["modulePath"] = detail["modulePath"]
            if "moduleCacheKey" in detail["details"][kind]:
                module["moduleCacheKey"] = detail["details"][kind]["moduleCacheKey"]
            if include_sidecars:
                for src_key, dst_key in [
                    ("moduleDocPath", "docPath"),
                    ("moduleSourceInfoPath", "sourceInfoPath"),
                    ("moduleDocCacheKey", "moduleDocCacheKey"),
                    ("moduleSourceInfoCacheKey", "moduleSourceInfoCacheKey"),
                ]:
                    if src_key in detail["details"][kind]:
                        module[dst_key] = detail["details"][kind][src_key]

        if "libraryLevel" in detail:
            module["libraryLevel"] = detail["libraryLevel"]

        modules.append(module)


json.dump(modules, sys.stdout, indent=2)
