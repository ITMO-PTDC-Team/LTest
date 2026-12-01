add_library(preload SHARED hook.cpp pthread.cpp)
add_library(preload_with_main SHARED hook.cpp pthread.cpp main.cpp)


set(PRELOAD_LIBS preload preload_with_main)

foreach(lib IN LISTS PRELOAD_LIBS)
    target_sources(${lib} PRIVATE malloc.cpp)
    target_compile_options(${lib} PRIVATE "-fpic")
    target_link_libraries(${lib} PRIVATE syscall_intercept runtime ${CMAKE_DL_LIBS})
    target_include_directories(${lib} PRIVATE ${CMAKE_SOURCE_DIR})
endforeach()
