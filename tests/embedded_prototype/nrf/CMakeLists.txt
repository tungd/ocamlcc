cmake_minimum_required(VERSION 3.20)
find_package(Zephyr REQUIRED HINTS $ENV{ZEPHYR_BASE})
project(embedded_probe C)

add_library(embedded_score STATIC ../arc.c "${SCORE_SOURCE}")
target_include_directories(embedded_score PUBLIC ..)
target_link_libraries(embedded_score PRIVATE zephyr_interface)

target_sources(app PRIVATE ../probe.c)
target_link_libraries(app PRIVATE embedded_score)
