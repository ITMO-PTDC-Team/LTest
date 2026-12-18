include_directories(lib)
include_directories(specs)

set (PASS YieldPass)
set (PASS_PATH ${CMAKE_BINARY_DIR}/codegen/lib${PASS}.so)

set(EXTERNAL_PASS YieldPassExternal)
set(EXTERNAL_PASS_PATH ${CMAKE_BINARY_DIR}/codegen/lib${EXTERNAL_PASS}.so)

set (COPASS CoYieldPass)
set (COPASS_PATH ${CMAKE_BINARY_DIR}/codegen/lib${COPASS}.so)

function(verify_target_without_plugin target)
    add_executable(${target} ${source_name})
    add_dependencies(${target} runtime preload)
    target_include_directories(${target} PRIVATE ${CMAKE_SOURCE_DIR} ${CMAKE_SOURCE_DIR}/third_party)
    target_link_options(${target} PRIVATE ${CMAKE_ASAN_FLAGS})
    target_compile_options(${target} PRIVATE ${CMAKE_ASAN_FLAGS})
    target_link_libraries(${target} PRIVATE runtime ${PASS} gflags)
endfunction()

function(verify_target target)
    verify_target_without_plugin(${target})
    add_dependencies(${target} runtime plugin_pass)
    target_link_options(${target} PRIVATE ${CMAKE_ASAN_FLAGS})
    target_compile_options(${target} PRIVATE -fpass-plugin=${PASS_PATH} ${CMAKE_ASAN_FLAGS})
endfunction()

function(verify_external_target target)
    verify_target_without_plugin(${target} ${ARGN})
    add_dependencies(${target} runtime external_plugin_pass preload_with_main)
    target_link_options(${target} PRIVATE ${CMAKE_ASAN_FLAGS})
    target_compile_options(${target} PRIVATE -fpass-plugin=${EXTERNAL_PASS_PATH} ${CMAKE_ASAN_FLAGS})
    #almost always we rely here only on assertions
    target_compile_options(${target} PRIVATE -UNDEBUG)
    target_link_options(${target} PRIVATE
            "-Wl,--export-dynamic"
    )
endfunction()

function(verify_cotarget target)
    verify_target_without_plugin(${target})
    add_dependencies(${target} runtime coplugin_pass)
    target_compile_options(${target} PRIVATE
#    -fpass-plugin=${COPASS_PATH} -mllvm -coroutine-file=${CMAKE_CURRENT_SOURCE_DIR}/${target}.yml
     ${CMAKE_ASAN_FLAGS})
    target_link_options(${target} PRIVATE ${CMAKE_ASAN_FLAGS})
endfunction()

function(add_integration_test test_name label fail)
    set(full_name "${label}_${test_name}")
    set(test_command ${ARGN})
    if(fail)
        list(APPEND test_command --expect_failure)
    endif()
    add_test(
        NAME "${full_name}"
        COMMAND ${test_command}
    )
    set_tests_properties("${full_name}"
        PROPERTIES
        LABELS "${label}"
        ENVIRONMENT "LD_BIND_NOW=1"
        ENVIRONMENT_MODIFICATION "LD_PRELOAD=string_append:${CMAKE_BINARY_DIR}/syscall_intercept/libpreload.so"
)
endfunction()

function(add_external_integration_test test_name label fail target)
    set(full_name "${label}_${test_name}")
    set(ltest_options)
    if(fail)
        list(APPEND ltest_options --expect_failure)
    endif()
    add_test(
            NAME "${full_name}"
            COMMAND ${target} ${ltest_options} -- ${ARGN}
    )
    set_tests_properties("${full_name}"
            PROPERTIES
            LABELS "${label}"
            ENVIRONMENT "LD_BIND_NOW=1"
            ENVIRONMENT_MODIFICATION "LD_PRELOAD=string_prepend:$<TARGET_FILE:preload_with_main>:"
    )
endfunction()

add_subdirectory(targets)
#add_subdirectory(cpp-concurrent)
add_subdirectory(dual)
add_subdirectory(blocking)
