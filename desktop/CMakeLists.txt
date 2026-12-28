cmake_minimum_required(VERSION 3.21)
project(samefold-desktop LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_AUTOMOC ON)
set(CMAKE_AUTORCC ON)
if(NOT CMAKE_BUILD_TYPE)
  set(CMAKE_BUILD_TYPE Release)
endif()

find_package(Qt6 REQUIRED COMPONENTS Core Gui Network Qml Quick QuickControls2 DBus Svg Test)

add_library(app_core STATIC src/service.cpp src/service.h src/theme.cpp src/theme.h src/window.h)
target_include_directories(app_core PUBLIC src)
target_link_libraries(app_core PUBLIC Qt6::Core Qt6::Gui Qt6::Network Qt6::Qml Qt6::Quick Qt6::QuickControls2 Qt6::DBus)
target_compile_options(app_core PUBLIC -Wall -Wextra)

add_executable(samefold-desktop src/main.cpp src/resources.qrc)
target_link_libraries(samefold-desktop PRIVATE app_core)

# The tests load the real window, so they carry the resources too.
enable_testing()
add_executable(app_tests tests/app_tests.cpp src/resources.qrc)
target_link_libraries(app_tests PRIVATE app_core Qt6::Test)
target_compile_definitions(app_tests PRIVATE PROGRAM="${CMAKE_SOURCE_DIR}/../build/samefold")
add_test(NAME app_tests COMMAND app_tests)
set_tests_properties(app_tests PROPERTIES ENVIRONMENT "QT_QPA_PLATFORM=offscreen;QT_FORCE_STDERR_LOGGING=1")

# `cmake --install build --prefix ~/.local` puts the app in the launcher and the
# background program beside it.
include(GNUInstallDirs)
install(TARGETS samefold-desktop RUNTIME DESTINATION ${CMAKE_INSTALL_BINDIR})
install(PROGRAMS ../build/samefold DESTINATION ${CMAKE_INSTALL_BINDIR})
install(CODE "configure_file(\"${CMAKE_CURRENT_SOURCE_DIR}/share/samefold-desktop.desktop.in\"
                             \"${CMAKE_CURRENT_BINARY_DIR}/samefold-desktop.desktop\" @ONLY)
              configure_file(\"${CMAKE_CURRENT_SOURCE_DIR}/share/samefold.service.in\"
                             \"${CMAKE_CURRENT_BINARY_DIR}/samefold.service\" @ONLY)")
install(FILES ${CMAKE_CURRENT_BINARY_DIR}/samefold-desktop.desktop DESTINATION ${CMAKE_INSTALL_DATADIR}/applications)
install(FILES ${CMAKE_CURRENT_BINARY_DIR}/samefold.service DESTINATION ${CMAKE_INSTALL_DATADIR}/systemd/user)
install(FILES share/samefold.svg DESTINATION ${CMAKE_INSTALL_DATADIR}/icons/hicolor/scalable/apps RENAME samefold-desktop.svg)
install(FILES ../LICENSE LICENSE.omarchy src/fonts/manrope-OFL.txt src/fonts/space-grotesk-OFL.txt src/fonts/ibm-plex-mono-OFL.txt
        DESTINATION ${CMAKE_INSTALL_DATADIR}/licenses/samefold)
