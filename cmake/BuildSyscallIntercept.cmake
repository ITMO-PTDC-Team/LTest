include(ExternalProject)

set(syscall_intercept_source_dir "${PROJECT_SOURCE_DIR}/third_party/syscall_intercept")
set(syscall_intercept_build_dir "${PROJECT_BINARY_DIR}/third_party/syscall_intercept")
set(syscall_intercept_library_dir "${syscall_intercept_build_dir}/lib")
set(syscall_intercept_library
    "${syscall_intercept_library_dir}/${CMAKE_SHARED_LIBRARY_PREFIX}syscall_intercept${CMAKE_SHARED_LIBRARY_SUFFIX}")

if(NOT EXISTS "${syscall_intercept_source_dir}/CMakeLists.txt")
    message(FATAL_ERROR "Initialize syscall_intercept with: git submodule update --init -- third_party/syscall_intercept")
endif()

ExternalProject_Add(syscall_intercept_build
    SOURCE_DIR "${syscall_intercept_source_dir}"
    BINARY_DIR "${syscall_intercept_build_dir}"
    CMAKE_ARGS
        "-DCMAKE_C_COMPILER:FILEPATH=${CMAKE_C_COMPILER}"
        "-DCMAKE_CXX_COMPILER:FILEPATH=${CMAKE_CXX_COMPILER}"
        -DCMAKE_BUILD_TYPE:STRING=Release
        "-DCMAKE_LIBRARY_OUTPUT_DIRECTORY_RELEASE:PATH=${syscall_intercept_library_dir}"
        -DCMAKE_POLICY_VERSION_MINIMUM:STRING=3.5
        -DBUILD_TESTS:BOOL=OFF
        -DBUILD_EXAMPLES:BOOL=OFF
        -DPERFORM_STYLE_CHECKS:BOOL=OFF
    BUILD_COMMAND "${CMAKE_COMMAND}" --build <BINARY_DIR> --config Release --target syscall_intercept_shared
    BUILD_BYPRODUCTS "${syscall_intercept_library}"
    BUILD_ALWAYS ON
    INSTALL_COMMAND "")

add_library(syscall_intercept SHARED IMPORTED GLOBAL)
set_target_properties(syscall_intercept PROPERTIES
    IMPORTED_LOCATION "${syscall_intercept_library}"
    INTERFACE_INCLUDE_DIRECTORIES "${syscall_intercept_source_dir}/include")
add_dependencies(syscall_intercept syscall_intercept_build)
