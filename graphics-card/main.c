/**
 * MIT License
 * Copyright (c) 2021-2024 Jim Jagielski
 * Video chip changes: see FIRMWARE_PLAN.md.
 */
/**
 * Pico 2 video chip for a 6502: the JJ6502 console on register 0, plus the
 * video chip registers 1-3 (docs/graphics-card in the 6502 project).
 * Wiring and resources: see the top of vga_core.c. VGA or TV (SCART RGB)
 * output is chosen with a jumper at power-on.
 *
 * Core 0: reads the 6502's writes and runs the console and chip registers.
 * Core 1: draws the picture, line by line (videoCore in vga_core.c).
 */
#include <stdio.h>
#include <stdlib.h>
#include "pico/stdlib.h"
#include "pico/multicore.h"
#include "hardware/clocks.h"
#include "vga_core.h"
#include "videochip.h"

#define LED_PIN 25   // the Pico 2's on-board LED

int main() {
    // 250 MHz, as the earlier console firmware ran on this board. 300 MHz
    // (even with 1.2 V and the flash at a third) gave a black screen: the
    // flash read timing would need tuning too.
    set_sys_clock_khz(250000, true);
    stdio_init_all();                    // USB serial: lets a host reset it to BOOTSEL (1200 baud)

    // The Pico 2's LED stays on while the firmware runs.
    gpio_init(LED_PIN);
    gpio_set_dir(LED_PIN, GPIO_OUT);
    gpio_put(LED_PIN, 1);

    vc_init();
    initVGA(videoReadJumpers());
    multicore_launch_core1(videoCore);

    // Power-on screen: blue, empty, the cursor top left.
    setFont(0);
    setTextSize(1);                      // must be set: it starts at 0, which draws nothing
    setTextColor2(WHITE, BLUE);
    vgaFillScreen(BLUE);
    setTxtCursor(0, 0);
    enableCurs(true);

    while (true)
        conInTask();
}
