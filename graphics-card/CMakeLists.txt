# pico6502: the 6502 computer's graphics card (Pico 2).
# Built from the JJ6502 console firmware; see vga_core.c for the wiring.

cmake_minimum_required(VERSION 3.13)

set(CMAKE_C_STANDARD 11)
set(CMAKE_CXX_STANDARD 17)
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

# == DO NOT EDIT THE FOLLOWING LINES for the Raspberry Pi Pico VS Code Extension to work ==
if(WIN32)
    set(USERHOME $ENV{USERPROFILE})
else()
    set(USERHOME $ENV{HOME})
endif()
set(sdkVersion 2.3.0)
set(toolchainVersion 14_2_Rel1)
set(picotoolVersion 2.3.0)
set(picoVscode ${USERHOME}/.pico-sdk/cmake/pico-vscode.cmake)
if (EXISTS ${picoVscode})
    include(${picoVscode})
endif()
# ====================================================================================
set(PICO_BOARD pico2 CACHE STRING "Board type")

# Pull in Raspberry Pi Pico SDK (must be before project)
include(pico_sdk_import.cmake)

project(pico6502 C CXX ASM)

pico_sdk_init()

add_compile_options(-Wall
        -Wno-format          # int != int32_t as far as the compiler is concerned
        -Wno-unused-function
        -Wno-maybe-uninitialized
        )

# vga_core.c includes vga_fonts.c, vga_graphics.c and escape_seq.c itself.
add_executable(pico6502 main.c vga_core.c videochip.c)

pico_set_program_name(pico6502 "pico6502")
pico_set_program_version(pico6502 "2.1")

# The pins are all in use: no stdio over UART. USB stdio is free.
pico_enable_stdio_uart(pico6502 0)
pico_enable_stdio_usb(pico6502 1)   # nothing is printed; a host can reset it to BOOTSEL

pico_generate_pio_header(pico6502 ${CMAKE_CURRENT_LIST_DIR}/hsync.pio)
pico_generate_pio_header(pico6502 ${CMAKE_CURRENT_LIST_DIR}/vsync.pio)
pico_generate_pio_header(pico6502 ${CMAKE_CURRENT_LIST_DIR}/tvsync.pio)
pico_generate_pio_header(pico6502 ${CMAKE_CURRENT_LIST_DIR}/scanline.pio)
pico_generate_pio_header(pico6502 ${CMAKE_CURRENT_LIST_DIR}/memin.pio)

# VC_PICO: videochip.c runs from RAM. VC_OUT_RGB333: 9 colour pins.
target_compile_definitions(pico6502 PRIVATE VC_PICO=1 VC_OUT_RGB333=1)

target_include_directories(pico6502 PRIVATE ${CMAKE_CURRENT_LIST_DIR})

target_link_libraries(pico6502
        pico_stdlib
        hardware_pio
        hardware_dma
        hardware_irq
        pico_multicore)

pico_add_extra_outputs(pico6502)
