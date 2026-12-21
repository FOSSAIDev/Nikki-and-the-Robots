cmake_minimum_required(VERSION 3.16)

project(qtRendering LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 11)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)
set(CMAKE_AUTOMOC ON)

find_package(Qt5 REQUIRED COMPONENTS Core Gui Widgets OpenGL)

set(CLASS_HEADERS
    MainWindow.h
    GLContext.h
    FallbackContext.h
)
set(SRCS
    utils.cpp
    MainWindow.cpp
    GLContext.cpp
    FallbackContext.cpp
    qtwrapper.cpp
    ${CLASS_HEADERS}
)
set(NIKKI_QT_LIBRARIES
    Qt5::Core
    Qt5::Gui
    Qt5::Widgets
    Qt5::OpenGL
)

add_library(qtwrapper STATIC ${SRCS})
target_link_libraries(qtwrapper PUBLIC ${NIKKI_QT_LIBRARIES})

add_library(qtwrapperShared SHARED ${SRCS})
target_link_libraries(qtwrapperShared PUBLIC ${NIKKI_QT_LIBRARIES})

add_custom_command(TARGET qtwrapper POST_BUILD
                   COMMAND touch ../../Main.hs
                   COMMENT "Force Haskell relinking after rebuilding qtwrapper")
