set(EMBEDDED_RUNTIME_DIR "${CMAKE_CURRENT_LIST_DIR}/../../runtime/embedded"
    CACHE PATH "Embedded runtime sources")

add_library(embedded_library STATIC
    "${EMBEDDED_RUNTIME_DIR}/ocamlcc_embedded.c"
    "${CMAKE_CURRENT_LIST_DIR}/filter.c"
    "${GENERATED_DIR}/score_generated.c"
    "${GENERATED_DIR}/filter_generated.c")
target_include_directories(embedded_library PUBLIC
    "${CMAKE_CURRENT_LIST_DIR}" "${EMBEDDED_RUNTIME_DIR}" "${GENERATED_DIR}")
