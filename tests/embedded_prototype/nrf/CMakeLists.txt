cmake_minimum_required(VERSION 3.20)
find_package(Zephyr REQUIRED HINTS $ENV{ZEPHYR_BASE})
project(embedded_probe C)

include("${CMAKE_CURRENT_LIST_DIR}/../archive.cmake")
target_link_libraries(embedded_library PRIVATE zephyr_interface)

target_sources(app PRIVATE ../probe.c)
target_link_libraries(app PRIVATE embedded_library)
