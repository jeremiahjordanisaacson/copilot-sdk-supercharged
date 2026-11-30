cmake_minimum_required(VERSION 3.16)
project(copilot-sdk-supercharged VERSION 3.1.1 LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

# Fetch nlohmann/json as a header-only dependency
include(FetchContent)
FetchContent_Declare(
    json
    GIT_REPOSITORY https://github.com/nlohmann/json.git
    GIT_TAG        v3.11.3
    GIT_SHALLOW    TRUE
)
FetchContent_MakeAvailable(json)

# SDK library
add_library(copilot_sdk
    src/json_rpc_client.cpp
    src/client.cpp
    src/session.cpp
)

target_include_directories(copilot_sdk PUBLIC
    ${CMAKE_CURRENT_SOURCE_DIR}/include
)

target_link_libraries(copilot_sdk PUBLIC nlohmann_json::nlohmann_json)

# Platform-specific link libraries
if(WIN32)
    target_link_libraries(copilot_sdk PUBLIC ws2_32)
endif()

# Threads
find_package(Threads REQUIRED)
target_link_libraries(copilot_sdk PUBLIC Threads::Threads)

# Examples
option(COPILOT_SDK_BUILD_EXAMPLES "Build example programs" ON)
if(COPILOT_SDK_BUILD_EXAMPLES)
    add_executable(basic_example examples/basic_example.cpp)
    target_link_libraries(basic_example PRIVATE copilot_sdk)
endif()

if(CMAKE_SOURCE_DIR STREQUAL CMAKE_CURRENT_SOURCE_DIR)
    set(COPILOT_SDK_IS_TOP_LEVEL ON)
else()
    set(COPILOT_SDK_IS_TOP_LEVEL OFF)
endif()

# Unit tests: `ctest --test-dir build --output-on-failure` runs them against
# tests/fake_cli.cpp, a scripted stand-in for the Copilot CLI.
option(COPILOT_SDK_BUILD_TESTS "Build the unit tests" ${COPILOT_SDK_IS_TOP_LEVEL})
if(COPILOT_SDK_BUILD_TESTS)
    enable_testing()
    add_executable(copilot_fake_cli tests/fake_cli.cpp)
    target_link_libraries(copilot_fake_cli PRIVATE nlohmann_json::nlohmann_json)
    add_executable(copilot_unit_tests tests/unit_tests.cpp)
    target_link_libraries(copilot_unit_tests PRIVATE copilot_sdk)
    add_test(NAME copilot_unit_tests COMMAND copilot_unit_tests $<TARGET_FILE:copilot_fake_cli>)
    set_tests_properties(copilot_unit_tests PROPERTIES TIMEOUT 180)
endif()

# Real-CLI conformance client (conformance/README.md), built by conformance/build.sh.
option(COPILOT_SDK_BUILD_CONFORMANCE "Build the conformance client" OFF)
if(COPILOT_SDK_BUILD_CONFORMANCE)
    add_executable(copilot_conformance_client conformance/conformance_client.cpp)
    target_link_libraries(copilot_conformance_client PRIVATE copilot_sdk)
endif()
