# Updates the mtime of every object file under OBJECT_DIR. Used by
# _swift_syntax_workaround_stale_outputs in AddPureSwift.cmake.
#
# Usage: cmake -DOBJECT_DIR=<dir> -P TouchSwiftObjectFiles.cmake
file(GLOB_RECURSE object_files "${OBJECT_DIR}/*.o" "${OBJECT_DIR}/*.obj")
if(object_files)
  file(TOUCH_NOCREATE ${object_files})
endif()
