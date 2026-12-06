# Load with CMAKE_PROJECT_TOP_LEVEL_INCLUDES when configuring a CMake project.
function(dotfiles_enable_worktree_sccache)
  if(NOT CMAKE_GENERATOR MATCHES "Ninja|Makefiles")
    return()
  endif()
  find_program(_git NAMES git NO_CACHE)
  find_program(_sccache NAMES sccache NO_CACHE)
  if(NOT _git OR NOT _sccache)
    return()
  endif()
  execute_process(COMMAND "${_sccache}" --version
                  RESULT_VARIABLE _status OUTPUT_VARIABLE _version ERROR_QUIET)
  if(NOT _status EQUAL 0 OR NOT _version MATCHES "sccache ([0-9]+\\.[0-9]+\\.[0-9]+)"
     OR CMAKE_MATCH_1 VERSION_LESS 0.21)
    return()
  endif()
  execute_process(COMMAND "${_git}" -C "${CMAKE_SOURCE_DIR}" rev-parse --show-toplevel
                  RESULT_VARIABLE _status OUTPUT_VARIABLE _checkout ERROR_QUIET
                  OUTPUT_STRIP_TRAILING_WHITESPACE ENCODING UTF-8)
  if(NOT _status EQUAL 0)
    return()
  endif()

  file(REAL_PATH "${_checkout}" _real_checkout)
  file(REAL_PATH "${CMAKE_BINARY_DIR}" _real_build)
  set(_roots "${_checkout}" "${CMAKE_BINARY_DIR}" "${_real_checkout}" "${_real_build}")
  list(REMOVE_DUPLICATES _roots)
  set(_launcher "${CMAKE_COMMAND}" -E env --unset=SCCACHE_BASEDIRS --unset=CARGO_INCREMENTAL
                SCCACHE_DIRECT=false)
  foreach(_root IN LISTS _roots)
    list(APPEND _launcher --modify "SCCACHE_BASEDIRS=path_list_append:${_root}")
  endforeach()
  list(APPEND _launcher -- "${_sccache}")
  foreach(_language C CXX OBJC OBJCXX)
    if(NOT DEFINED CMAKE_${_language}_COMPILER_LAUNCHER
       AND NOT DEFINED ENV{CMAKE_${_language}_COMPILER_LAUNCHER})
      set(CMAKE_${_language}_COMPILER_LAUNCHER "${_launcher}" PARENT_SCOPE)
    endif()
  endforeach()
endfunction()

dotfiles_enable_worktree_sccache()
