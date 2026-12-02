cmake_minimum_required(VERSION 3.21)
set(PICO_NO_PICOTOOL 1)
include("$ENV{PICO_SDK_PATH}/pico_sdk_init.cmake")

project(embedded_probe C CXX ASM)
pico_sdk_init()

include("${CMAKE_CURRENT_LIST_DIR}/../archive.cmake")

add_executable(embedded_probe ../probe.c)
set_target_properties(embedded_probe PROPERTIES LINKER_LANGUAGE C)
target_link_libraries(embedded_probe PRIVATE embedded_library pico_stdlib)
pico_enable_stdio_uart(embedded_probe 1)
pico_enable_stdio_usb(embedded_probe 0)
pico_add_extra_outputs(embedded_probe)
