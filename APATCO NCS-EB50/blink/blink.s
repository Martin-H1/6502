; NCS-EB50 bring-up: blink an LED on VIA PB0
; 65C02 code; also runs on the 65C816 (resets into emulation mode).
; Uses no RAM and no stack, so it only needs CPU, ROM, VIA and decode.

        .setcpu "65C02"

VIA_BASE = $7F00            ; VIA 1 (the second VIA is at $7F20)
VIA_ORB  = VIA_BASE + $0
VIA_DDRB = VIA_BASE + $2
LED      = $01              ; PB0

        .segment "CODE"
reset:  sei
        cld
        lda #LED
        sta VIA_DDRB        ; PB0 output, all other pins inputs

loop:   lda VIA_ORB
        eor #LED
        sta VIA_ORB

        lda #2              ; about 0.33 s at 2 MHz, 0.66 s at 1 MHz
        ldx #0
        ldy #0
delay:  dex
        bne delay
        dey
        bne delay
        dec a
        bne delay
        bra loop

stub:   rti

        .segment "VECTORS"
        .word stub          ; $FFFA NMI
        .word reset         ; $FFFC RESET
        .word stub          ; $FFFE IRQ/BRK
