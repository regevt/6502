
speaker_beep:
    SEI
    LDA VIA_PORTA_2
    ORA %00000001
    STA VIA_PORTA_2

    JSR SPK_DELAY

    LDA VIA_PORTA_2
    AND %11111110
    STA VIA_PORTA_2
    CLI
    RTS


SPK_DELAY:
        PHA
        PHY
        LDY     #$60
SPK_DELAY_OUTER_LOOP:
        LDA     #$FF           ; Initialize delay loop.
SPK_DELAY_LOOP:  
        DEC                    ; Decrement A.
        BNE     SPK_DELAY_LOOP ; Until A gets to 0.
        DEY
        BNE     SPK_DELAY_OUTER_LOOP
        PLY                    ; Restore Y.
        PLA                    ; Restore A.
        RTS                    ; Return.

