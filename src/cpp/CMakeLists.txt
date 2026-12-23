cmake_minimum_required(VERSION 3.16)

project(qtRendering LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)
set(CMAKE_AUTOMOC ON)

find_package(Qt6 REQUIRED COMPONENTS Core Gui Widgets OpenGL OpenGLWidgets)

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
    Qt6::Core
    Qt6::Gui
    Qt6::Widgets
    Qt6::OpenGL
    Qt6::OpenGLWidgets
)

add_library(qtwrapper STATIC ${SRCS})
target_link_libraries(qtwrapper PUBLIC ${NIKKI_QT_LIBRARIES})

add_library(qtwrapperShared SHARED ${SRCS})
target_link_libraries(qtwrapperShared PUBLIC ${NIKKI_QT_LIBRARIES})

add_custom_command(TARGET qtwrapper POST_BUILD
                   COMMAND touch ../../Main.hs
                   COMMENT "Force Haskell relinking after rebuilding qtwrapper")
