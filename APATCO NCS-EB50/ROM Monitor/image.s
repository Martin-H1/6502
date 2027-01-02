; da65 V2.19 - Git 357f64e
; Created:    2027-01-01 20:48:01
; Input file: image.65p
; Page:       1


        .setcpu "W65C02"

; ----------------------------------------------------------------------------
SAVE_A          := $00C1
SAVE_X          := $00C2
SAVE_Y          := $00C3
SAVE_SR         := $00C4
SAVE_SP         := $00C5
SAVE_PC         := $00C8
ADDR_PTR        := $00CE
CMD_BUF         := $00D0
KB_LEDS         := $00E2
MUL_SQL         := $00EA
MUL_SQH         := $00EC
MUL_NEGL        := $00EE
MUL_NEGH        := $00F0
MENU_PAGE       := $00F3
PORTB_BASE      := $00F4
STR_PTR         := $00F6
DATA_CTRL       := $00F8
LCD_PAGE        := $00FA
FONT_PTR        := $00FB
BOUT_BYTE       := $00FD
SQ_LO           := $0200
SQ_HI           := $0400
NEGSQ_LO        := $0600
NEGSQ_HI        := $0800
CTX_A           := $7E00
CTX_X           := $7E02
CTX_Y           := $7E04
CTX_PC          := $7E06
CTX_SP          := $7E0A
CTX_SR          := $7E0C
CPU_TYPE        := $7E10
SAVE_PCR        := $7E14
WR_FLAG         := $7E1A                        ; Tested by write cmd; apparently never set
UNUSED_7E1B     := $7E1B                        ; Cleared on context save
IRQ_VEC         := $7E70
NMI_VEC         := $7E72
SHADOW_VECS     := $7EFA
VIA_PORTB       := $7F00
VIA_PORTA       := $7F01
VIA_DDRB        := $7F02
VIA_DDRA        := $7F03
VIA_T2CL        := $7F08
VIA_SR          := $7F0A
VIA_ACR         := $7F0B
USB_PORTB       := $7F20
USB_PORTA       := $7F21
USB_DDRB        := $7F22
USB_DDRA        := $7F23
USB_PCR         := $7F2C
; ----------------------------------------------------------------------------
Header: .byte   "WDC"                           ; 8000 57 44 43
        .byte   $FF                             ; 8003 FF
        .byte   "L"                             ; 8004 4C
        .byte   $15,$81,$FF                     ; 8005 15 81 FF
        .byte   "WDC65c02SK WDCMON Version =  2."; 8008 57 44 43 36 35 63 30 32
                                                ; 8010 53 4B 20 57 44 43 4D 4F
                                                ; 8018 4E 20 56 65 72 73 69 6F
                                                ; 8020 6E 20 3D 20 20 32 2E
        .byte   "0.4.3Version Date = Tue Apr 26 "; 8027 30 2E 34 2E 33 56 65 72
                                                ; 802F 73 69 6F 6E 20 44 61 74
                                                ; 8037 65 20 3D 20 54 75 65 20
                                                ; 803F 41 70 72 20 32 36 20
        .byte   "2011 12:28"                    ; 8046 32 30 31 31 20 31 32 3A
                                                ; 804E 32 38
        .byte   $00                             ; 8050 00
; ----------------------------------------------------------------------------
        .res    40, $FF
        .byte   $FF,$FF,$FF,$FF,$FF,$FF,$FF,$04 ; 8079 FF FF FF FF FF FF FF 04
        .byte   $80,$21,$81,$B1,$84,$C3,$84,$E5 ; 8081 80 21 81 B1 84 C3 84 E5
        .byte   $84,$11,$7E,$08,$80,$70,$7E,$06 ; 8089 84 11 7E 08 80 70 7E 06
        .byte   $84,$20,$84,$06,$84,$20,$84,$FF ; 8091 84 20 84 06 84 20 84 FF
        .res    103, $FF
; ----------------------------------------------------------------------------
IrqEntry:
        jmp     (IRQ_VEC)                       ; 8100 6C 70 7E

; ----------------------------------------------------------------------------
        nop                                     ; 8103 EA
NmiEntry:
        jmp     (NMI_VEC)                       ; 8104 6C 72 7E

; ----------------------------------------------------------------------------
        nop                                     ; 8107 EA
        jmp     (IRQ_VEC)                       ; 8108 6C 70 7E

; ----------------------------------------------------------------------------
        nop                                     ; 810B EA
        jmp     (NMI_VEC)                       ; 810C 6C 72 7E

; ----------------------------------------------------------------------------
        nop                                     ; 810F EA
L8110:  jsr     L852C                           ; 8110 20 2C 85
        bra     L8110                           ; 8113 80 FB
WdcMon: jsr     SaveCtxInit                     ; 8115 20 1B 81
        jmp     WdcMain                         ; 8118 4C AB 81

; ----------------------------------------------------------------------------
SaveCtxInit:
        php                                     ; 811B 08
        pha                                     ; 811C 48
        lda     #$01                            ; 811D A9 01
        bra     SaveCtxCommon                   ; 811F 80 04
SaveCtx:php                                     ; 8121 08
        pha                                     ; 8122 48
        lda     #$00                            ; 8123 A9 00
; A = 1: install shadow vectors, 0: skip
SaveCtxCommon:
        sei                                     ; 8125 78
        cld                                     ; 8126 D8
        stz     UNUSED_7E1B                     ; 8127 9C 1B 7E
        stz     WR_FLAG                         ; 812A 9C 1A 7E
        stx     CTX_X                           ; 812D 8E 02 7E
        sty     CTX_Y                           ; 8130 8C 04 7E
        plx                                     ; 8133 FA
        stx     CTX_A                           ; 8134 8E 00 7E
        ply                                     ; 8137 7A
        sty     CTX_SR                          ; 8138 8C 0C 7E
        pha                                     ; 813B 48
        tsx                                     ; 813C BA
        inx                                     ; 813D E8
        inx                                     ; 813E E8
        inx                                     ; 813F E8
        stx     CTX_SP                          ; 8140 8E 0A 7E
        lda     #$01                            ; 8143 A9 01
        sta     CTX_SP+1                        ; 8145 8D 0B 7E
        lda     #$00                            ; 8148 A9 00
        sta     CTX_A+1                         ; 814A 8D 01 7E
        sta     CTX_X+1                         ; 814D 8D 03 7E
        sta     CTX_Y+1                         ; 8150 8D 05 7E
        sta     $7E08                           ; 8153 8D 08 7E
        sta     $7E09                           ; 8156 8D 09 7E
        sta     $7E0E                           ; 8159 8D 0E 7E
        sta     $7E0F                           ; 815C 8D 0F 7E
        lda     #$01                            ; 815F A9 01
        sta     $7E0D                           ; 8161 8D 0D 7E
        sec                                     ; 8164 38
        .byte   $FB                             ; 8165 FB
        clc                                     ; 8166 18
        .byte   $FB                             ; 8167 FB
        ldx     #$00                            ; 8168 A2 00
        bcc     L816D                           ; 816A 90 01
        inx                                     ; 816C E8
L816D:  .byte   $FB                             ; 816D FB
        stx     CPU_TYPE                        ; 816E 8E 10 7E
        pla                                     ; 8171 68
        beq     L818A                           ; 8172 F0 16
        lda     #$10                            ; 8174 A9 10
        ldx     #$06                            ; 8176 A2 06
L8178:  sta     $7EF8,x                         ; 8178 9D F8 7E
        dex                                     ; 817B CA
        dex                                     ; 817C CA
        bne     L8178                           ; 817D D0 F9
        lda     #$81                            ; 817F A9 81
        ldx     #$06                            ; 8181 A2 06
L8183:  sta     $7EF9,x                         ; 8183 9D F9 7E
        dex                                     ; 8186 CA
        dex                                     ; 8187 CA
        bne     L8183                           ; 8188 D0 F9
L818A:  lda     #$01                            ; 818A A9 01
        sta     $7E11                           ; 818C 8D 11 7E
        dec     a                               ; 818F 3A
        sta     $7E12                           ; 8190 8D 12 7E
        lda     #$06                            ; 8193 A9 06
        sta     IRQ_VEC                         ; 8195 8D 70 7E
        lda     #$84                            ; 8198 A9 84
        sta     IRQ_VEC+1                       ; 819A 8D 71 7E
        lda     #$20                            ; 819D A9 20
        sta     NMI_VEC                         ; 819F 8D 72 7E
        lda     #$84                            ; 81A2 A9 84
        sta     NMI_VEC+1                       ; 81A4 8D 73 7E
        jsr     UsbInit                         ; 81A7 20 75 84
        rts                                     ; 81AA 60

; ----------------------------------------------------------------------------
WdcMain:ldx     #$04                            ; 81AB A2 04
L81AD:  lda     $00,x                           ; 81AD B5 00
        sta     $7E15,x                         ; 81AF 9D 15 7E
        dex                                     ; 81B2 CA
        bpl     L81AD                           ; 81B3 10 F8
WdcSync:jsr     HostRecv                        ; 81B5 20 C3 84
L81B8:  cmp     #$55                            ; 81B8 C9 55
        bne     WdcSync                         ; 81BA D0 F9
        jsr     HostRecv                        ; 81BC 20 C3 84
        cmp     #$AA                            ; 81BF C9 AA
        bne     L81B8                           ; 81C1 D0 F5
        lda     #$CC                            ; 81C3 A9 CC
        jsr     HostSend                        ; 81C5 20 E5 84
        jsr     HostRecv                        ; 81C8 20 C3 84
        sec                                     ; 81CB 38
        sbc     #$00                            ; 81CC E9 00
        cmp     #$0A                            ; 81CE C9 0A
        bcs     WdcSync                         ; 81D0 B0 E3
        asl     a                               ; 81D2 0A
        tax                                     ; 81D3 AA
        lda     #$81                            ; 81D4 A9 81
        pha                                     ; 81D6 48
        lda     #$B4                            ; 81D7 A9 B4
        pha                                     ; 81D9 48
        lda     WdcCmdTable+1,x                 ; 81DA BD E4 81
        pha                                     ; 81DD 48
        lda     WdcCmdTable,x                   ; 81DE BD E3 81
        pha                                     ; 81E1 48
        rts                                     ; 81E2 60

; ----------------------------------------------------------------------------
WdcCmdTable:
        .word   Cmd0_Status-1                   ; 81E3 F6 81
        .word   Cmd1_LinkTest-1                 ; 81E5 FB 81
        .word   Cmd2_Write-1                    ; 81E7 2E 82
        .word   Cmd3_Read-1                     ; 81E9 B0 82
        .word   Cmd4_Info-1                     ; 81EB 08 83
        .word   Cmd5_Run-1                      ; 81ED 9A 83
        .word   L83CE-1                         ; 81EF CD 83
        .word   L83CE-1                         ; 81F1 CD 83
        .word   L83E1-1                         ; 81F3 E0 83
        .word   L83F2-1                         ; 81F5 F1 83
; ----------------------------------------------------------------------------
Cmd0_Status:
        lda     #$00                            ; 81F7 A9 00
        jmp     HostSend                        ; 81F9 4C E5 84

; ----------------------------------------------------------------------------
Cmd1_LinkTest:
        lda     #$00                            ; 81FC A9 00
        sta     $02                             ; 81FE 85 02
        jsr     HostRecv                        ; 8200 20 C3 84
        sta     $00                             ; 8203 85 00
        jsr     HostRecv                        ; 8205 20 C3 84
        sta     $01                             ; 8208 85 01
        ora     $00                             ; 820A 05 00
        beq     L822E                           ; 820C F0 20
        lda     $00                             ; 820E A5 00
        beq     L8214                           ; 8210 F0 02
        inc     $01                             ; 8212 E6 01
L8214:  jsr     HostRecv                        ; 8214 20 C3 84
        cmp     $02                             ; 8217 C5 02
        beq     L8220                           ; 8219 F0 05
L821B:  jsr     LinkError                       ; 821B 20 2B 85
        bra     L821B                           ; 821E 80 FB
L8220:  inc     a                               ; 8220 1A
        jsr     HostSend                        ; 8221 20 E5 84
        inc     $02                             ; 8224 E6 02
        dec     $00                             ; 8226 C6 00
        bne     L8214                           ; 8228 D0 EA
        dec     $01                             ; 822A C6 01
        bne     L8214                           ; 822C D0 E6
L822E:  rts                                     ; 822E 60

; ----------------------------------------------------------------------------
Cmd2_Write:
        jsr     HostRecv                        ; 822F 20 C3 84
        sta     $00                             ; 8232 85 00
        jsr     HostRecv                        ; 8234 20 C3 84
        sta     $01                             ; 8237 85 01
        jsr     HostRecv                        ; 8239 20 C3 84
        sta     $02                             ; 823C 85 02
        lda     #$00                            ; 823E A9 00
        cmp     $02                             ; 8240 C5 02
        bcc     L825D                           ; 8242 90 19
        lda     #$80                            ; 8244 A9 80
        cmp     $01                             ; 8246 C5 01
        bcc     L825D                           ; 8248 90 13
        lda     #$00                            ; 824A A9 00
        cmp     $00                             ; 824C C5 00
        bcc     L825D                           ; 824E 90 0D
        lda     #$01                            ; 8250 A9 01
        cmp     $02                             ; 8252 C5 02
        bcs     L825D                           ; 8254 B0 07
        lda     #$01                            ; 8256 A9 01
        sta     WR_FLAG                         ; 8258 8D 1A 7E
        bra     L8296                           ; 825B 80 39
L825D:  jsr     HostRecv                        ; 825D 20 C3 84
        sta     $03                             ; 8260 85 03
        jsr     HostRecv                        ; 8262 20 C3 84
        sta     $04                             ; 8265 85 04
        ora     $03                             ; 8267 05 03
        beq     L82A8                           ; 8269 F0 3D
        ldy     #$00                            ; 826B A0 00
        lda     $03                             ; 826D A5 03
        beq     L8273                           ; 826F F0 02
        inc     $04                             ; 8271 E6 04
L8273:  lda     $01                             ; 8273 A5 01
        ora     $02                             ; 8275 05 02
        bne     L828A                           ; 8277 D0 11
        lda     $00                             ; 8279 A5 00
        cmp     #$05                            ; 827B C9 05
        bcs     L828A                           ; 827D B0 0B
        tay                                     ; 827F A8
        jsr     HostRecv                        ; 8280 20 C3 84
        sta     $7E15,y                         ; 8283 99 15 7E
        ldy     #$00                            ; 8286 A0 00
        beq     L8296                           ; 8288 F0 0C
L828A:  jsr     HostRecv                        ; 828A 20 C3 84
        ldx     CPU_TYPE                        ; 828D AE 10 7E
        bne     L8296                           ; 8290 D0 04
        sta     ($00),y                         ; 8292 91 00
        beq     L8296                           ; 8294 F0 00
L8296:  inc     $00                             ; 8296 E6 00
        bne     L82A0                           ; 8298 D0 06
        inc     $01                             ; 829A E6 01
        bne     L82A0                           ; 829C D0 02
        inc     $02                             ; 829E E6 02
L82A0:  dec     $03                             ; 82A0 C6 03
        bne     L8273                           ; 82A2 D0 CF
        dec     $04                             ; 82A4 C6 04
        bne     L8273                           ; 82A6 D0 CB
L82A8:  lda     WR_FLAG                         ; 82A8 AD 1A 7E
        beq     L82B0                           ; 82AB F0 03
        stz     WR_FLAG                         ; 82AD 9C 1A 7E
L82B0:  rts                                     ; 82B0 60

; ----------------------------------------------------------------------------
Cmd3_Read:
        jsr     HostRecv                        ; 82B1 20 C3 84
        sta     $00                             ; 82B4 85 00
        jsr     HostRecv                        ; 82B6 20 C3 84
        sta     $01                             ; 82B9 85 01
        jsr     HostRecv                        ; 82BB 20 C3 84
        sta     $02                             ; 82BE 85 02
        jsr     HostRecv                        ; 82C0 20 C3 84
        sta     $03                             ; 82C3 85 03
        jsr     HostRecv                        ; 82C5 20 C3 84
        sta     $04                             ; 82C8 85 04
        ora     $03                             ; 82CA 05 03
        beq     L8308                           ; 82CC F0 3A
        ldy     #$00                            ; 82CE A0 00
        lda     $03                             ; 82D0 A5 03
        beq     L82D6                           ; 82D2 F0 02
        inc     $04                             ; 82D4 E6 04
L82D6:  lda     $01                             ; 82D6 A5 01
        ora     $02                             ; 82D8 05 02
        bne     L82EA                           ; 82DA D0 0E
        lda     $00                             ; 82DC A5 00
        cmp     #$05                            ; 82DE C9 05
        bcs     L82EA                           ; 82E0 B0 08
        tay                                     ; 82E2 A8
        lda     $7E15,y                         ; 82E3 B9 15 7E
        ldy     #$00                            ; 82E6 A0 00
        beq     L82F3                           ; 82E8 F0 09
L82EA:  lda     CPU_TYPE                        ; 82EA AD 10 7E
        bne     L82F3                           ; 82ED D0 04
        lda     ($00),y                         ; 82EF B1 00
        bra     L82F3                           ; 82F1 80 00
L82F3:  jsr     HostSend                        ; 82F3 20 E5 84
        inc     $00                             ; 82F6 E6 00
        bne     L8300                           ; 82F8 D0 06
        inc     $01                             ; 82FA E6 01
        bne     L8300                           ; 82FC D0 02
        inc     $02                             ; 82FE E6 02
L8300:  dec     $03                             ; 8300 C6 03
        bne     L82D6                           ; 8302 D0 D2
        dec     $04                             ; 8304 C6 04
        bne     L82D6                           ; 8306 D0 CE
L8308:  rts                                     ; 8308 60

; ----------------------------------------------------------------------------
Cmd4_Info:
        lda     #$00                            ; 8309 A9 00
        jsr     HostSend                        ; 830B 20 E5 84
        lda     #$7E                            ; 830E A9 7E
        jsr     HostSend                        ; 8310 20 E5 84
        lda     #$00                            ; 8313 A9 00
        jsr     HostSend                        ; 8315 20 E5 84
        lda     CPU_TYPE                        ; 8318 AD 10 7E
        jsr     HostSend                        ; 831B 20 E5 84
        lda     #$50                            ; 831E A9 50
        jsr     HostSend                        ; 8320 20 E5 84
        lda     #$00                            ; 8323 A9 00
        jsr     HostSend                        ; 8325 20 E5 84
        lda     #$7E                            ; 8328 A9 7E
        jsr     HostSend                        ; 832A 20 E5 84
        lda     #$00                            ; 832D A9 00
        jsr     HostSend                        ; 832F 20 E5 84
        lda     #$00                            ; 8332 A9 00
        jsr     HostSend                        ; 8334 20 E5 84
        lda     #$80                            ; 8337 A9 80
        jsr     HostSend                        ; 8339 20 E5 84
        lda     #$00                            ; 833C A9 00
        jsr     HostSend                        ; 833E 20 E5 84
        lda     #$FA                            ; 8341 A9 FA
        jsr     HostSend                        ; 8343 20 E5 84
        lda     #$7E                            ; 8346 A9 7E
        jsr     HostSend                        ; 8348 20 E5 84
        lda     #$00                            ; 834B A9 00
        jsr     HostSend                        ; 834D 20 E5 84
        lda     #$00                            ; 8350 A9 00
        jsr     HostSend                        ; 8352 20 E5 84
        lda     #$7F                            ; 8355 A9 7F
        jsr     HostSend                        ; 8357 20 E5 84
        lda     #$00                            ; 835A A9 00
        jsr     HostSend                        ; 835C 20 E5 84
        lda     #$FA                            ; 835F A9 FA
        jsr     HostSend                        ; 8361 20 E5 84
        lda     #$FF                            ; 8364 A9 FF
        jsr     HostSend                        ; 8366 20 E5 84
        lda     #$00                            ; 8369 A9 00
        jsr     HostSend                        ; 836B 20 E5 84
        lda     #$20                            ; 836E A9 20
        jsr     HostSend                        ; 8370 20 E5 84
        lda     #$7F                            ; 8373 A9 7F
        jsr     HostSend                        ; 8375 20 E5 84
        lda     #$00                            ; 8378 A9 00
        jsr     HostSend                        ; 837A 20 E5 84
        lda     #$FF                            ; 837D A9 FF
        jsr     HostSend                        ; 837F 20 E5 84
        lda     #$7F                            ; 8382 A9 7F
        jsr     HostSend                        ; 8384 20 E5 84
        lda     #$00                            ; 8387 A9 00
        jsr     HostSend                        ; 8389 20 E5 84
        lda     #$FF                            ; 838C A9 FF
        jsr     HostSend                        ; 838E 20 E5 84
        lda     #$FF                            ; 8391 A9 FF
        jsr     HostSend                        ; 8393 20 E5 84
        lda     #$FF                            ; 8396 A9 FF
        jmp     HostSend                        ; 8398 4C E5 84

; ----------------------------------------------------------------------------
Cmd5_Run:
        jsr     L8524                           ; 839B 20 24 85
        ldx     #$04                            ; 839E A2 04
L83A0:  lda     $7E15,x                         ; 83A0 BD 15 7E
        sta     $00,x                           ; 83A3 95 00
        dex                                     ; 83A5 CA
        bpl     L83A0                           ; 83A6 10 F8
        lda     $7E0D                           ; 83A8 AD 0D 7E
        beq     L83CC                           ; 83AB F0 1F
L83AD:  ldx     CTX_SP                          ; 83AD AE 0A 7E
        txs                                     ; 83B0 9A
        ldx     CTX_X                           ; 83B1 AE 02 7E
        ldy     CTX_Y                           ; 83B4 AC 04 7E
        lda     CTX_PC+1                        ; 83B7 AD 07 7E
        pha                                     ; 83BA 48
        lda     CTX_PC                          ; 83BB AD 06 7E
        pha                                     ; 83BE 48
        lda     CTX_SR                          ; 83BF AD 0C 7E
        pha                                     ; 83C2 48
        lda     #$00                            ; 83C3 A9 00
        sta     $7E11                           ; 83C5 8D 11 7E
        lda     CTX_A                           ; 83C8 AD 00 7E
        rti                                     ; 83CB 40

; ----------------------------------------------------------------------------
L83CC:  bra     L83AD                           ; 83CC 80 DF
L83CE:  rts                                     ; 83CE 60

; ----------------------------------------------------------------------------
        jmp     HostSend                        ; 83CF 4C E5 84

; ----------------------------------------------------------------------------
        lda     #$24                            ; 83D2 A9 24
        jsr     HostSend                        ; 83D4 20 E5 84
        lda     #$80                            ; 83D7 A9 80
        jsr     HostSend                        ; 83D9 20 E5 84
        lda     #$00                            ; 83DC A9 00
        jmp     HostSend                        ; 83DE 4C E5 84

; ----------------------------------------------------------------------------
L83E1:  jsr     L83F0                           ; 83E1 20 F0 83
        bcc     L83EB                           ; 83E4 90 05
        lda     #$01                            ; 83E6 A9 01
        jmp     HostSend                        ; 83E8 4C E5 84

; ----------------------------------------------------------------------------
L83EB:  lda     #$00                            ; 83EB A9 00
        jmp     HostSend                        ; 83ED 4C E5 84

; ----------------------------------------------------------------------------
L83F0:  clc                                     ; 83F0 18
        rts                                     ; 83F1 60

; ----------------------------------------------------------------------------
L83F2:  jsr     HostRecv                        ; 83F2 20 C3 84
        jsr     L8404                           ; 83F5 20 04 84
        bcc     L83FF                           ; 83F8 90 05
        lda     #$01                            ; 83FA A9 01
        jmp     HostSend                        ; 83FC 4C E5 84

; ----------------------------------------------------------------------------
L83FF:  lda     #$00                            ; 83FF A9 00
        jmp     HostSend                        ; 8401 4C E5 84

; ----------------------------------------------------------------------------
L8404:  clc                                     ; 8404 18
        rts                                     ; 8405 60

; ----------------------------------------------------------------------------
WdcIrq: inc     $7E11                           ; 8406 EE 11 7E
        pha                                     ; 8409 48
        phx                                     ; 840A DA
        tsx                                     ; 840B BA
        lda     $0103,x                         ; 840C BD 03 01
        plx                                     ; 840F FA
        and     #$10                            ; 8410 29 10
        bne     L841B                           ; 8412 D0 07
        stz     $7E11                           ; 8414 9C 11 7E
        pla                                     ; 8417 68
        jmp     (SHADOW_VECS+4)                 ; 8418 6C FE 7E

; ----------------------------------------------------------------------------
L841B:  lda     #$02                            ; 841B A9 02
        jmp     L842F                           ; 841D 4C 2F 84

; ----------------------------------------------------------------------------
WdcNmi: pha                                     ; 8420 48
        lda     $7E11                           ; 8421 AD 11 7E
        bne     L842D                           ; 8424 D0 07
        inc     $7E11                           ; 8426 EE 11 7E
        lda     #$07                            ; 8429 A9 07
        bra     L842F                           ; 842B 80 02
L842D:  pla                                     ; 842D 68
        rti                                     ; 842E 40

; ----------------------------------------------------------------------------
L842F:  sta     $7E13                           ; 842F 8D 13 7E
        pla                                     ; 8432 68
        sta     CTX_A                           ; 8433 8D 00 7E
        stx     CTX_X                           ; 8436 8E 02 7E
        sty     CTX_Y                           ; 8439 8C 04 7E
        pla                                     ; 843C 68
        sta     CTX_SR                          ; 843D 8D 0C 7E
        pla                                     ; 8440 68
        sta     CTX_PC                          ; 8441 8D 06 7E
        pla                                     ; 8444 68
        sta     CTX_PC+1                        ; 8445 8D 07 7E
        stz     $7E0E                           ; 8448 9C 0E 7E
        stz     $7E0F                           ; 844B 9C 0F 7E
        stz     $7E08                           ; 844E 9C 08 7E
        stz     $7E09                           ; 8451 9C 09 7E
        stz     CTX_A+1                         ; 8454 9C 01 7E
        stz     CTX_X+1                         ; 8457 9C 03 7E
        stz     CTX_Y+1                         ; 845A 9C 05 7E
        tsx                                     ; 845D BA
        stx     CTX_SP                          ; 845E 8E 0A 7E
        lda     #$01                            ; 8461 A9 01
        sta     CTX_SP+1                        ; 8463 8D 0B 7E
        sta     $7E0D                           ; 8466 8D 0D 7E
        jmp     L846C                           ; 8469 4C 6C 84

; ----------------------------------------------------------------------------
L846C:  lda     $7E13                           ; 846C AD 13 7E
        jsr     HostSend                        ; 846F 20 E5 84
        jmp     WdcMain                         ; 8472 4C AB 81

; ----------------------------------------------------------------------------
UsbInit:lda     #$00                            ; 8475 A9 00
        sta     $7F2B                           ; 8477 8D 2B 7F
        lda     #$00                            ; 847A A9 00
        sta     USB_PCR                         ; 847C 8D 2C 7F
        sta     SAVE_PCR                        ; 847F 8D 14 7E
        lda     #$18                            ; 8482 A9 18
        sta     USB_PORTB                       ; 8484 8D 20 7F
        lda     #$1C                            ; 8487 A9 1C
        sta     USB_DDRB                        ; 8489 8D 22 7F
        sta     $7E1D                           ; 848C 8D 1D 7E
        lda     #$00                            ; 848F A9 00
        sta     USB_DDRA                        ; 8491 8D 23 7F
        sta     $7E1E                           ; 8494 8D 1E 7E
        lda     USB_PORTB                       ; 8497 AD 20 7F
        pha                                     ; 849A 48
        and     #$EF                            ; 849B 29 EF
        sta     USB_PORTB                       ; 849D 8D 20 7F
        ldx     #$5D                            ; 84A0 A2 5D
        jsr     Delay                           ; 84A2 20 12 85
        pla                                     ; 84A5 68
        sta     USB_PORTB                       ; 84A6 8D 20 7F
        lda     #$20                            ; 84A9 A9 20
L84AB:  bit     USB_PORTB                       ; 84AB 2C 20 7F
        bne     L84AB                           ; 84AE D0 FB
        rts                                     ; 84B0 60

; ----------------------------------------------------------------------------
HostPoll:
        lda     #$00                            ; 84B1 A9 00
        sta     USB_DDRA                        ; 84B3 8D 23 7F
        lda     #$02                            ; 84B6 A9 02
        bit     USB_PORTB                       ; 84B8 2C 20 7F
        bne     L84C0                           ; 84BB D0 03
        lda     #$01                            ; 84BD A9 01
        rts                                     ; 84BF 60

; ----------------------------------------------------------------------------
L84C0:  lda     #$00                            ; 84C0 A9 00
        rts                                     ; 84C2 60

; ----------------------------------------------------------------------------
HostRecv:
        lda     #$00                            ; 84C3 A9 00
        sta     USB_DDRA                        ; 84C5 8D 23 7F
        lda     #$02                            ; 84C8 A9 02
L84CA:  bit     USB_PORTB                       ; 84CA 2C 20 7F
        bne     L84CA                           ; 84CD D0 FB
        lda     USB_PORTB                       ; 84CF AD 20 7F
        ora     #$08                            ; 84D2 09 08
        tax                                     ; 84D4 AA
        and     #$F7                            ; 84D5 29 F7
        sta     USB_PORTB                       ; 84D7 8D 20 7F
        nop                                     ; 84DA EA
        nop                                     ; 84DB EA
        nop                                     ; 84DC EA
        nop                                     ; 84DD EA
        lda     USB_PORTA                       ; 84DE AD 21 7F
        stx     USB_PORTB                       ; 84E1 8E 20 7F
        rts                                     ; 84E4 60

; ----------------------------------------------------------------------------
HostSend:
        ldx     #$00                            ; 84E5 A2 00
        stx     USB_DDRA                        ; 84E7 8E 23 7F
        sta     USB_PORTA                       ; 84EA 8D 21 7F
        lda     #$01                            ; 84ED A9 01
L84EF:  bit     USB_PORTB                       ; 84EF 2C 20 7F
        bne     L84EF                           ; 84F2 D0 FB
        lda     USB_PORTB                       ; 84F4 AD 20 7F
        tax                                     ; 84F7 AA
        ora     #$04                            ; 84F8 09 04
        sta     USB_PORTB                       ; 84FA 8D 20 7F
        lda     #$FF                            ; 84FD A9 FF
        sta     USB_DDRA                        ; 84FF 8D 23 7F
        txa                                     ; 8502 8A
        and     #$FB                            ; 8503 29 FB
        sta     USB_PORTB                       ; 8505 8D 20 7F
        lda     USB_PORTA                       ; 8508 AD 21 7F
        ldx     #$00                            ; 850B A2 00
        stx     USB_DDRA                        ; 850D 8E 23 7F
        rts                                     ; 8510 60

; ----------------------------------------------------------------------------
        rts                                     ; 8511 60

; ----------------------------------------------------------------------------
Delay:  phx                                     ; 8512 DA
        ldx     #$00                            ; 8513 A2 00
L8515:  dex                                     ; 8515 CA
        bne     L8515                           ; 8516 D0 FD
        plx                                     ; 8518 FA
        dex                                     ; 8519 CA
        bne     Delay                           ; 851A D0 F6
        rts                                     ; 851C 60

; ----------------------------------------------------------------------------
        lda     USB_PCR                         ; 851D AD 2C 7F
        sta     SAVE_PCR                        ; 8520 8D 14 7E
        rts                                     ; 8523 60

; ----------------------------------------------------------------------------
L8524:  lda     SAVE_PCR                        ; 8524 AD 14 7E
        sta     USB_PCR                         ; 8527 8D 2C 7F
        rts                                     ; 852A 60

; ----------------------------------------------------------------------------
LinkError:
        rts                                     ; 852B 60

; ----------------------------------------------------------------------------
L852C:  rts                                     ; 852C 60

; ----------------------------------------------------------------------------
        rts                                     ; 852D 60

; ----------------------------------------------------------------------------
        rts                                     ; 852E 60

; ----------------------------------------------------------------------------
        rts                                     ; 852F 60

; ----------------------------------------------------------------------------
        .res    23248, $00
Reset:  stz     PORTB_BASE                      ; E000 64 F4
        stz     MENU_PAGE                       ; E002 64 F3
        stz     FONT_PTR                        ; E004 64 FB
        lda     #$F6                            ; E006 A9 F6
        sta     FONT_PTR+1                      ; E008 85 FC
        jsr     ViaInit                         ; E00A 20 07 E1
        jsr     LcdInit                         ; E00D 20 13 E1
        jsr     LE25B                           ; E010 20 5B E2
        jsr     MulTableInit                    ; E013 20 1C E4
        jsr     Cls_impl                        ; E016 20 DF E2
        jsr     KbInit                          ; E019 20 A8 F1
        lda     PORTB_BASE                      ; E01C A5 F4
        eor     #$40                            ; E01E 49 40
        sta     PORTB_BASE                      ; E020 85 F4
        jsr     BootChime                       ; E022 20 39 E1
        jsr     ShowSplash                      ; E025 20 61 E1
        jsr     ShowVersion                     ; E028 20 95 E1
        jsr     DelayWrap                       ; E02B 20 13 E3
        jsr     DelayWrap                       ; E02E 20 13 E3
        jsr     DelayWrap                       ; E031 20 13 E3
        jsr     DelayWrap                       ; E034 20 13 E3
        jsr     DelayWrap                       ; E037 20 13 E3
        jsr     DelayWrap                       ; E03A 20 13 E3
        jsr     Cls_impl                        ; E03D 20 DF E2
        jsr     ShowMenu1                       ; E040 20 AD E1
MenuLoop:
        jsr     GetKb_impl                      ; E043 20 63 EF
        cmp     #$81                            ; E046 C9 81
        beq     KeyAbout                        ; E048 F0 1F
        cmp     #$82                            ; E04A C9 82
        beq     LE07B                           ; E04C F0 2D
        cmp     #$83                            ; E04E C9 83
        beq     LE081                           ; E050 F0 2F
        cmp     #$84                            ; E052 C9 84
        beq     LE087                           ; E054 F0 31
        cmp     #$85                            ; E056 C9 85
        beq     KeyBacklight                    ; E058 F0 3E
        cmp     #$86                            ; E05A C9 86
        beq     KeySoundTest                    ; E05C F0 49
        cmp     #$87                            ; E05E C9 87
        beq     LE0D7                           ; E060 F0 75
        cmp     #$09                            ; E062 C9 09
        beq     KeyMenuPage                     ; E064 F0 7D
        jmp     MenuLoop                        ; E066 4C 43 E0

; ----------------------------------------------------------------------------
KeyAbout:
        jsr     ShowSplash                      ; E069 20 61 E1
        jsr     ShowVersion                     ; E06C 20 95 E1
        jsr     GetKb_impl                      ; E06F 20 63 EF
        jsr     Cls_impl                        ; E072 20 DF E2
        jsr     ShowMenu1                       ; E075 20 AD E1
        jmp     MenuLoop                        ; E078 4C 43 E0

; ----------------------------------------------------------------------------
LE07B:  jsr     MemTest                         ; E07B 20 56 E3
        jmp     MenuLoop                        ; E07E 4C 43 E0

; ----------------------------------------------------------------------------
LE081:  jsr     AscTest                         ; E081 20 26 E3
        jmp     MenuLoop                        ; E084 4C 43 E0

; ----------------------------------------------------------------------------
LE087:  jsr     Cls_impl                        ; E087 20 DF E2
        lda     #$4B                            ; E08A A9 4B
        sta     STR_PTR                         ; E08C 85 F6
        lda     #$FE                            ; E08E A9 FE
        sta     STR_PTR+1                       ; E090 85 F7
        jsr     StrOut_impl                     ; E092 20 C8 E1
        jmp     WdcMon                          ; E095 4C 15 81

; ----------------------------------------------------------------------------
KeyBacklight:
        lda     PORTB_BASE                      ; E098 A5 F4
        eor     #$40                            ; E09A 49 40
        sta     PORTB_BASE                      ; E09C 85 F4
        jsr     Cls_impl                        ; E09E 20 DF E2
        jsr     ShowMenu1                       ; E0A1 20 AD E1
        jmp     MenuLoop                        ; E0A4 4C 43 E0

; ----------------------------------------------------------------------------
KeySoundTest:
        jsr     Cls_impl                        ; E0A7 20 DF E2
        lda     #$10                            ; E0AA A9 10
        sta     VIA_ACR                         ; E0AC 8D 0B 7F
        lda     #$33                            ; E0AF A9 33
        sta     VIA_SR                          ; E0B1 8D 0A 7F
        lda     #$7D                            ; E0B4 A9 7D
        sta     VIA_T2CL                        ; E0B6 8D 08 7F
        jsr     DelayWrap                       ; E0B9 20 13 E3
        lda     #$76                            ; E0BC A9 76
        sta     VIA_T2CL                        ; E0BE 8D 08 7F
        jsr     DelayWrap                       ; E0C1 20 13 E3
        lda     #$6E                            ; E0C4 A9 6E
        sta     VIA_T2CL                        ; E0C6 8D 08 7F
        jsr     DelayWrap                       ; E0C9 20 13 E3
        lda     #$00                            ; E0CC A9 00
        sta     VIA_T2CL                        ; E0CE 8D 08 7F
        jsr     ShowMenu1                       ; E0D1 20 AD E1
        jmp     MenuLoop                        ; E0D4 4C 43 E0

; ----------------------------------------------------------------------------
LE0D7:  jsr     Monitor_impl                    ; E0D7 20 6D E4
        jsr     Cls_impl                        ; E0DA 20 DF E2
        jsr     ShowMenu1                       ; E0DD 20 AD E1
        jsr     MenuLoop                        ; E0E0 20 43 E0
KeyMenuPage:
        jsr     Cls_impl                        ; E0E3 20 DF E2
        lda     MENU_PAGE                       ; E0E6 A5 F3
        eor     #$04                            ; E0E8 49 04
        sta     MENU_PAGE                       ; E0EA 85 F3
        lda     #$04                            ; E0EC A9 04
        bit     MENU_PAGE                       ; E0EE 24 F3
        bne     LE0F8                           ; E0F0 D0 06
        jsr     ShowMenu1                       ; E0F2 20 AD E1
        jmp     MenuLoop                        ; E0F5 4C 43 E0

; ----------------------------------------------------------------------------
LE0F8:  jsr     ShowMenu2                       ; E0F8 20 B9 E1
        jmp     MenuLoop                        ; E0FB 4C 43 E0

; ----------------------------------------------------------------------------
        jsr     Cls_impl                        ; E0FE 20 DF E2
        jsr     ShowMenu1                       ; E101 20 AD E1
        jmp     MenuLoop                        ; E104 4C 43 E0

; ----------------------------------------------------------------------------
ViaInit:lda     #$FF                            ; E107 A9 FF
        sta     VIA_DDRA                        ; E109 8D 03 7F
        sta     VIA_DDRB                        ; E10C 8D 02 7F
        sta     VIA_PORTA                       ; E10F 8D 01 7F
        rts                                     ; E112 60

; ----------------------------------------------------------------------------
LcdInit:jsr     SelHalfA                        ; E113 20 64 E2
        lda     #$C0                            ; E116 A9 C0
        sta     VIA_PORTA                       ; E118 8D 01 7F
        jsr     LcdCmd                          ; E11B 20 8C E2
LE11E:  jsr     SelHalfA                        ; E11E 20 64 E2
        lda     #$B8                            ; E121 A9 B8
        sta     VIA_PORTA                       ; E123 8D 01 7F
        jsr     LcdCmd                          ; E126 20 8C E2
        stz     LCD_PAGE                        ; E129 64 FA
LcdSetPos:
        jsr     SelHalfA                        ; E12B 20 64 E2
        lda     #$40                            ; E12E A9 40
        sta     VIA_PORTA                       ; E130 8D 01 7F
        jsr     LcdCmd                          ; E133 20 8C E2
        stz     $F9                             ; E136 64 F9
        rts                                     ; E138 60

; ----------------------------------------------------------------------------
BootChime:
        lda     #$10                            ; E139 A9 10
        sta     VIA_ACR                         ; E13B 8D 0B 7F
        lda     #$33                            ; E13E A9 33
        sta     VIA_SR                          ; E140 8D 0A 7F
        lda     #$7D                            ; E143 A9 7D
        sta     VIA_T2CL                        ; E145 8D 08 7F
        jsr     DelayWrap                       ; E148 20 13 E3
        lda     #$76                            ; E14B A9 76
        sta     VIA_T2CL                        ; E14D 8D 08 7F
        jsr     DelayWrap                       ; E150 20 13 E3
        lda     #$6E                            ; E153 A9 6E
        sta     VIA_T2CL                        ; E155 8D 08 7F
        jsr     DelayWrap                       ; E158 20 13 E3
        lda     #$00                            ; E15B A9 00
        sta     VIA_T2CL                        ; E15D 8D 08 7F
        rts                                     ; E160 60

; ----------------------------------------------------------------------------
ShowSplash:
        jsr     Cls_impl                        ; E161 20 DF E2
        ldy     #$00                            ; E164 A0 00
        jsr     LcdSetPos                       ; E166 20 2B E1
LE169:  lda     Bitmap,y                        ; E169 B9 00 F3
        sta     BOUT_BYTE                       ; E16C 85 FD
        jsr     BOut_impl                       ; E16E 20 28 E2
        iny                                     ; E171 C8
        bne     LE169                           ; E172 D0 F5
        ldy     #$00                            ; E174 A0 00
        jsr     LcdSetPos                       ; E176 20 2B E1
LE179:  lda     LF400,y                         ; E179 B9 00 F4
        sta     BOUT_BYTE                       ; E17C 85 FD
        jsr     BOut_impl                       ; E17E 20 28 E2
        iny                                     ; E181 C8
        bne     LE179                           ; E182 D0 F5
        ldy     #$00                            ; E184 A0 00
        jsr     LcdSetPos                       ; E186 20 2B E1
LE189:  lda     LF500,y                         ; E189 B9 00 F5
        sta     BOUT_BYTE                       ; E18C 85 FD
        jsr     BOut_impl                       ; E18E 20 28 E2
        iny                                     ; E191 C8
        bne     LE189                           ; E192 D0 F5
        rts                                     ; E194 60

; ----------------------------------------------------------------------------
ShowVersion:
        lda     #$BD                            ; E195 A9 BD
        sta     VIA_PORTA                       ; E197 8D 01 7F
        jsr     LcdCmd                          ; E19A 20 8C E2
        lda     #$05                            ; E19D A9 05
        sta     LCD_PAGE                        ; E19F 85 FA
        lda     #$80                            ; E1A1 A9 80
        sta     STR_PTR                         ; E1A3 85 F6
        lda     #$FF                            ; E1A5 A9 FF
        sta     STR_PTR+1                       ; E1A7 85 F7
        jsr     StrOut_impl                     ; E1A9 20 C8 E1
        rts                                     ; E1AC 60

; ----------------------------------------------------------------------------
ShowMenu1:
        lda     #$60                            ; E1AD A9 60
        sta     STR_PTR                         ; E1AF 85 F6
        lda     #$FE                            ; E1B1 A9 FE
        sta     STR_PTR+1                       ; E1B3 85 F7
        jsr     StrOut_impl                     ; E1B5 20 C8 E1
        rts                                     ; E1B8 60

; ----------------------------------------------------------------------------
ShowMenu2:
        lda     #$F0                            ; E1B9 A9 F0
        sta     STR_PTR                         ; E1BB 85 F6
        lda     #$FE                            ; E1BD A9 FE
        sta     STR_PTR+1                       ; E1BF 85 F7
        jsr     StrOut_impl                     ; E1C1 20 C8 E1
        rts                                     ; E1C4 60

; ----------------------------------------------------------------------------
        jsr     SaveRegs                        ; E1C5 20 E1 E3
StrOut_impl:
        ldy     #$00                            ; E1C8 A0 00
LE1CA:  lda     (STR_PTR),y                     ; E1CA B1 F6
        cmp     #$23                            ; E1CC C9 23
        beq     LE1DB                           ; E1CE F0 0B
        jsr     COut_impl                       ; E1D0 20 DC E1
        iny                                     ; E1D3 C8
        cpy     #$00                            ; E1D4 C0 00
        bne     LE1CA                           ; E1D6 D0 F2
        jsr     RestoreRegs                     ; E1D8 20 ED E3
LE1DB:  rts                                     ; E1DB 60

; ----------------------------------------------------------------------------
COut_impl:
        phx                                     ; E1DC DA
        phy                                     ; E1DD 5A
        pha                                     ; E1DE 48
        lda     #$02                            ; E1DF A9 02
        bit     MENU_PAGE                       ; E1E1 24 F3
        bne     LE1F5                           ; E1E3 D0 10
        pla                                     ; E1E5 68
        cmp     #$0D                            ; E1E6 C9 0D
        beq     LE213                           ; E1E8 F0 29
        cmp     #$08                            ; E1EA C9 08
        beq     LE222                           ; E1EC F0 34
        cmp     #$12                            ; E1EE C9 12
        beq     LE219                           ; E1F0 F0 27
        jmp     LE1F6                           ; E1F2 4C F6 E1

; ----------------------------------------------------------------------------
LE1F5:  pla                                     ; E1F5 68
LE1F6:  ldy     #$08                            ; E1F6 A0 08
        jsr     Mply_impl                       ; E1F8 20 07 E4
        stx     $FE                             ; E1FB 86 FE
        clc                                     ; E1FD 18
        adc     FONT_PTR+1                      ; E1FE 65 FC
        sta     $FF                             ; E200 85 FF
        ldy     #$00                            ; E202 A0 00
LE204:  lda     ($FE),y                         ; E204 B1 FE
        sta     BOUT_BYTE                       ; E206 85 FD
        jsr     BOut_impl                       ; E208 20 28 E2
        iny                                     ; E20B C8
        cpy     #$08                            ; E20C C0 08
        bne     LE204                           ; E20E D0 F4
        ply                                     ; E210 7A
        plx                                     ; E211 FA
        rts                                     ; E212 60

; ----------------------------------------------------------------------------
LE213:  jsr     CrLf_impl                       ; E213 20 9F E2
        ply                                     ; E216 7A
        plx                                     ; E217 FA
        rts                                     ; E218 60

; ----------------------------------------------------------------------------
LE219:  lda     MENU_PAGE                       ; E219 A5 F3
        eor     #$01                            ; E21B 49 01
        .byte   $85                             ; E21D 85
HomeP_impl:
        .byte   $F3                             ; E21E F3
        ply                                     ; E21F 7A
        plx                                     ; E220 FA
        rts                                     ; E221 60

; ----------------------------------------------------------------------------
LE222:  jsr     LE2B9                           ; E222 20 B9 E2
        ply                                     ; E225 7A
        plx                                     ; E226 FA
        rts                                     ; E227 60

; ----------------------------------------------------------------------------
BOut_impl:
        lda     #$01                            ; E228 A9 01
        bit     MENU_PAGE                       ; E22A 24 F3
        bne     LE24B                           ; E22C D0 1D
        lda     BOUT_BYTE                       ; E22E A5 FD
LE230:  sta     VIA_PORTA                       ; E230 8D 01 7F
        jsr     LcdData                         ; E233 20 7C E2
        inc     $F9                             ; E236 E6 F9
        lda     $F9                             ; E238 A5 F9
        cmp     #$80                            ; E23A C9 80
        beq     LE247                           ; E23C F0 09
        cmp     #$40                            ; E23E C9 40
        beq     LE243                           ; E240 F0 01
        rts                                     ; E242 60

; ----------------------------------------------------------------------------
LE243:  jsr     SelHalfB                        ; E243 20 6C E2
        rts                                     ; E246 60

; ----------------------------------------------------------------------------
LE247:  jsr     CrLf_impl                       ; E247 20 9F E2
        rts                                     ; E24A 60

; ----------------------------------------------------------------------------
LE24B:  lda     BOUT_BYTE                       ; E24B A5 FD
        eor     #$FF                            ; E24D 49 FF
        jmp     LE230                           ; E24F 4C 30 E2

; ----------------------------------------------------------------------------
        lda     #$3E                            ; E252 A9 3E
        sta     VIA_PORTA                       ; E254 8D 01 7F
        jsr     LcdCmd                          ; E257 20 8C E2
        rts                                     ; E25A 60

; ----------------------------------------------------------------------------
LE25B:  lda     #$3F                            ; E25B A9 3F
        sta     VIA_PORTA                       ; E25D 8D 01 7F
        jsr     LcdCmd                          ; E260 20 8C E2
        rts                                     ; E263 60

; ----------------------------------------------------------------------------
SelHalfA:
        lda     #$0B                            ; E264 A9 0B
        clc                                     ; E266 18
        adc     PORTB_BASE                      ; E267 65 F4
        sta     DATA_CTRL                       ; E269 85 F8
        rts                                     ; E26B 60

; ----------------------------------------------------------------------------
SelHalfB:
        lda     #$0D                            ; E26C A9 0D
        clc                                     ; E26E 18
        adc     PORTB_BASE                      ; E26F 65 F4
        sta     DATA_CTRL                       ; E271 85 F8
SetCol0:lda     #$40                            ; E273 A9 40
        sta     VIA_PORTA                       ; E275 8D 01 7F
        jsr     LcdCmd                          ; E278 20 8C E2
        rts                                     ; E27B 60

; ----------------------------------------------------------------------------
LcdData:lda     DATA_CTRL                       ; E27C A5 F8
        sta     VIA_PORTB                       ; E27E 8D 00 7F
        eor     #$01                            ; E281 49 01
        sta     VIA_PORTB                       ; E283 8D 00 7F
        eor     #$01                            ; E286 49 01
        sta     VIA_PORTB                       ; E288 8D 00 7F
        rts                                     ; E28B 60

; ----------------------------------------------------------------------------
LcdCmd: lda     #$07                            ; E28C A9 07
        clc                                     ; E28E 18
        adc     PORTB_BASE                      ; E28F 65 F4
        sta     VIA_PORTB                       ; E291 8D 00 7F
        eor     #$01                            ; E294 49 01
        sta     VIA_PORTB                       ; E296 8D 00 7F
        eor     #$01                            ; E299 49 01
        sta     VIA_PORTB                       ; E29B 8D 00 7F
        rts                                     ; E29E 60

; ----------------------------------------------------------------------------
CrLf_impl:
        lda     #$B8                            ; E29F A9 B8
        adc     LCD_PAGE                        ; E2A1 65 FA
        sta     VIA_PORTA                       ; E2A3 8D 01 7F
        jsr     LcdCmd                          ; E2A6 20 8C E2
        inc     LCD_PAGE                        ; E2A9 E6 FA
        jsr     LcdSetPos                       ; E2AB 20 2B E1
        lda     LCD_PAGE                        ; E2AE A5 FA
        cmp     #$08                            ; E2B0 C9 08
        beq     LE2B5                           ; E2B2 F0 01
        rts                                     ; E2B4 60

; ----------------------------------------------------------------------------
LE2B5:  jsr     LE11E                           ; E2B5 20 1E E1
        rts                                     ; E2B8 60

; ----------------------------------------------------------------------------
LE2B9:  sec                                     ; E2B9 38
        lda     $F9                             ; E2BA A5 F9
        sbc     #$08                            ; E2BC E9 08
        sta     $F9                             ; E2BE 85 F9
        clc                                     ; E2C0 18
        adc     #$40                            ; E2C1 69 40
        sta     VIA_PORTA                       ; E2C3 8D 01 7F
        jsr     LcdCmd                          ; E2C6 20 8C E2
        lda     #$20                            ; E2C9 A9 20
        jsr     COut_impl                       ; E2CB 20 DC E1
        sec                                     ; E2CE 38
        lda     $F9                             ; E2CF A5 F9
        sbc     #$08                            ; E2D1 E9 08
        sta     $F9                             ; E2D3 85 F9
        clc                                     ; E2D5 18
        adc     #$40                            ; E2D6 69 40
        sta     VIA_PORTA                       ; E2D8 8D 01 7F
        jsr     LcdCmd                          ; E2DB 20 8C E2
        rts                                     ; E2DE 60

; ----------------------------------------------------------------------------
Cls_impl:
        jsr     SaveRegs                        ; E2DF 20 E1 E3
        lda     #$01                            ; E2E2 A9 01
        bit     MENU_PAGE                       ; E2E4 24 F3
        bne     LE303                           ; E2E6 D0 1B
LE2E8:  jsr     LE11E                           ; E2E8 20 1E E1
        lda     #$00                            ; E2EB A9 00
        sta     BOUT_BYTE                       ; E2ED 85 FD
        ldy     #$08                            ; E2EF A0 08
LE2F1:  ldx     #$80                            ; E2F1 A2 80
LE2F3:  jsr     BOut_impl                       ; E2F3 20 28 E2
        dex                                     ; E2F6 CA
        bne     LE2F3                           ; E2F7 D0 FA
        dey                                     ; E2F9 88
        bne     LE2F1                           ; E2FA D0 F5
        jsr     LE11E                           ; E2FC 20 1E E1
        jsr     RestoreRegs                     ; E2FF 20 ED E3
        rts                                     ; E302 60

; ----------------------------------------------------------------------------
LE303:  lda     MENU_PAGE                       ; E303 A5 F3
        eor     #$01                            ; E305 49 01
        sta     MENU_PAGE                       ; E307 85 F3
        jmp     LE2E8                           ; E309 4C E8 E2

; ----------------------------------------------------------------------------
LE30C:  lda     MENU_PAGE                       ; E30C A5 F3
        eor     #$02                            ; E30E 49 02
        sta     MENU_PAGE                       ; E310 85 F3
        rts                                     ; E312 60

; ----------------------------------------------------------------------------
DelayWrap:
        jsr     SaveRegs                        ; E313 20 E1 E3
        ldx     #$FF                            ; E316 A2 FF
LE318:  ldy     #$FF                            ; E318 A0 FF
LE31A:  nop                                     ; E31A EA
        dey                                     ; E31B 88
        bne     LE31A                           ; E31C D0 FC
        nop                                     ; E31E EA
        dex                                     ; E31F CA
        bne     LE318                           ; E320 D0 F6
        jsr     RestoreRegs                     ; E322 20 ED E3
        rts                                     ; E325 60

; ----------------------------------------------------------------------------
AscTest:jsr     Cls_impl                        ; E326 20 DF E2
        jsr     LE30C                           ; E329 20 0C E3
        lda     #$00                            ; E32C A9 00
LE32E:  pha                                     ; E32E 48
        jsr     COut_impl                       ; E32F 20 DC E1
        pla                                     ; E332 68
        inc     a                               ; E333 1A
        cmp     #$80                            ; E334 C9 80
        beq     LE33F                           ; E336 F0 07
        cmp     #$00                            ; E338 C9 00
        beq     LE33F                           ; E33A F0 03
        jmp     LE32E                           ; E33C 4C 2E E3

; ----------------------------------------------------------------------------
LE33F:  pha                                     ; E33F 48
        jsr     GetKb_impl                      ; E340 20 63 EF
        cmp     #$1B                            ; E343 C9 1B
        beq     LE34B                           ; E345 F0 04
        pla                                     ; E347 68
        jmp     LE32E                           ; E348 4C 2E E3

; ----------------------------------------------------------------------------
LE34B:  pla                                     ; E34B 68
        jsr     LE30C                           ; E34C 20 0C E3
        jsr     Cls_impl                        ; E34F 20 DF E2
        jsr     ShowMenu1                       ; E352 20 AD E1
        rts                                     ; E355 60

; ----------------------------------------------------------------------------
MemTest:jsr     Cls_impl                        ; E356 20 DF E2
        stz     $F5                             ; E359 64 F5
        ldx     #$0A                            ; E35B A2 0A
        ldy     #$00                            ; E35D A0 00
        stx     STR_PTR+1                       ; E35F 86 F7
LE361:  sty     STR_PTR                         ; E361 84 F6
        lda     #$AA                            ; E363 A9 AA
        sta     (STR_PTR)                       ; E365 92 F6
        lda     (STR_PTR)                       ; E367 B2 F6
        cmp     #$AA                            ; E369 C9 AA
        bne     LE39F                           ; E36B D0 32
        lda     #$55                            ; E36D A9 55
        sta     (STR_PTR)                       ; E36F 92 F6
        lda     (STR_PTR)                       ; E371 B2 F6
        cmp     #$55                            ; E373 C9 55
        bne     LE39F                           ; E375 D0 28
LE377:  iny                                     ; E377 C8
        cpy     #$00                            ; E378 C0 00
        bne     LE361                           ; E37A D0 E5
        lda     #$03                            ; E37C A9 03
        jsr     COut_impl                       ; E37E 20 DC E1
        inx                                     ; E381 E8
        stx     STR_PTR+1                       ; E382 86 F7
        cpx     #$7E                            ; E384 E0 7E
        bne     LE361                           ; E386 D0 D9
        jsr     DelayWrap                       ; E388 20 13 E3
        jsr     DelayWrap                       ; E38B 20 13 E3
        jsr     DelayWrap                       ; E38E 20 13 E3
        jsr     DelayWrap                       ; E391 20 13 E3
        lda     $F5                             ; E394 A5 F5
        cmp     #$00                            ; E396 C9 00
        beq     LE3AB                           ; E398 F0 11
        cmp     #$FF                            ; E39A C9 FF
        beq     LE3D2                           ; E39C F0 34
        rts                                     ; E39E 60

; ----------------------------------------------------------------------------
LE39F:  lda     #$FF                            ; E39F A9 FF
        sta     $F5                             ; E3A1 85 F5
        lda     #$04                            ; E3A3 A9 04
        jsr     COut_impl                       ; E3A5 20 DC E1
        jmp     LE377                           ; E3A8 4C 77 E3

; ----------------------------------------------------------------------------
LE3AB:  lda     #$B0                            ; E3AB A9 B0
        sta     STR_PTR                         ; E3AD 85 F6
        lda     #$FF                            ; E3AF A9 FF
        sta     STR_PTR+1                       ; E3B1 85 F7
        jsr     CrLf_impl                       ; E3B3 20 9F E2
        jsr     StrOut_impl                     ; E3B6 20 C8 E1
        jsr     DelayWrap                       ; E3B9 20 13 E3
        jsr     DelayWrap                       ; E3BC 20 13 E3
        jsr     DelayWrap                       ; E3BF 20 13 E3
        jsr     DelayWrap                       ; E3C2 20 13 E3
        jsr     DelayWrap                       ; E3C5 20 13 E3
        jsr     DelayWrap                       ; E3C8 20 13 E3
        jsr     Cls_impl                        ; E3CB 20 DF E2
        jsr     ShowMenu1                       ; E3CE 20 AD E1
        rts                                     ; E3D1 60

; ----------------------------------------------------------------------------
LE3D2:  lda     #$A0                            ; E3D2 A9 A0
        sta     STR_PTR                         ; E3D4 85 F6
        lda     #$FF                            ; E3D6 A9 FF
        sta     STR_PTR+1                       ; E3D8 85 F7
        jsr     CrLf_impl                       ; E3DA 20 9F E2
        jsr     StrOut_impl                     ; E3DD 20 C8 E1
        rts                                     ; E3E0 60

; ----------------------------------------------------------------------------
SaveRegs:
        sta     SAVE_A                          ; E3E1 85 C1
        stx     SAVE_X                          ; E3E3 86 C2
        sty     SAVE_Y                          ; E3E5 84 C3
        php                                     ; E3E7 08
        pla                                     ; E3E8 68
        sta     SAVE_SR                         ; E3E9 85 C4
        cld                                     ; E3EB D8
        rts                                     ; E3EC 60

; ----------------------------------------------------------------------------
RestoreRegs:
        lda     SAVE_SR                         ; E3ED A5 C4
        pha                                     ; E3EF 48
        lda     SAVE_A                          ; E3F0 A5 C1
        ldx     SAVE_X                          ; E3F2 A6 C2
        ldy     SAVE_Y                          ; E3F4 A4 C3
        plp                                     ; E3F6 28
        rts                                     ; E3F7 60

; ----------------------------------------------------------------------------
Div_impl:
        sty     $F2                             ; E3F8 84 F2
        ldy     #$00                            ; E3FA A0 00
        sec                                     ; E3FC 38
LE3FD:  sbc     $F2                             ; E3FD E5 F2
        bcc     LE404                           ; E3FF 90 03
        iny                                     ; E401 C8
        bne     LE3FD                           ; E402 D0 F9
LE404:  adc     $F2                             ; E404 65 F2
        rts                                     ; E406 60

; ----------------------------------------------------------------------------
Mply_impl:
        sta     MUL_SQL                         ; E407 85 EA
        sta     MUL_SQH                         ; E409 85 EC
        eor     #$FF                            ; E40B 49 FF
        sta     MUL_NEGL                        ; E40D 85 EE
        sta     MUL_NEGH                        ; E40F 85 F0
        sec                                     ; E411 38
        lda     (MUL_SQL),y                     ; E412 B1 EA
        sbc     (MUL_NEGL),y                    ; E414 F1 EE
        tax                                     ; E416 AA
        lda     (MUL_SQH),y                     ; E417 B1 EC
        sbc     (MUL_NEGH),y                    ; E419 F1 F0
        rts                                     ; E41B 60

; ----------------------------------------------------------------------------
MulTableInit:
        ldx     #$00                            ; E41C A2 00
        stx     NEGSQ_LO+254                    ; E41E 8E FE 06
        stx     NEGSQ_HI+254                    ; E421 8E FE 08
        ldy     #$FF                            ; E424 A0 FF
LE426:  txa                                     ; E426 8A
        lsr     a                               ; E427 4A
        clc                                     ; E428 18
        adc     NEGSQ_LO+254,x                  ; E429 7D FE 06
        sta     SQ_LO,x                         ; E42C 9D 00 02
        sta     NEGSQ_LO+255,x                  ; E42F 9D FF 06
        sta     NEGSQ_LO,y                      ; E432 99 00 06
        lda     #$00                            ; E435 A9 00
        adc     NEGSQ_HI+254,x                  ; E437 7D FE 08
        sta     SQ_HI,x                         ; E43A 9D 00 04
        sta     NEGSQ_HI+255,x                  ; E43D 9D FF 08
        sta     NEGSQ_HI,y                      ; E440 99 00 08
        dey                                     ; E443 88
        inx                                     ; E444 E8
        bne     LE426                           ; E445 D0 DF
LE447:  txa                                     ; E447 8A
        sec                                     ; E448 38
        ror     a                               ; E449 6A
        clc                                     ; E44A 18
        adc     SQ_LO+255,x                     ; E44B 7D FF 02
        sta     SQ_LO+256,x                     ; E44E 9D 00 03
        lda     #$00                            ; E451 A9 00
        adc     SQ_HI+255,x                     ; E453 7D FF 04
        sta     SQ_HI+256,x                     ; E456 9D 00 05
        inx                                     ; E459 E8
        bne     LE447                           ; E45A D0 EB
        lda     #$02                            ; E45C A9 02
        sta     MUL_SQL+1                       ; E45E 85 EB
        lda     #$04                            ; E460 A9 04
        sta     MUL_SQH+1                       ; E462 85 ED
        lda     #$06                            ; E464 A9 06
        sta     MUL_NEGL+1                      ; E466 85 EF
        lda     #$08                            ; E468 A9 08
        sta     MUL_NEGH+1                      ; E46A 85 F1
        rts                                     ; E46C 60

; ----------------------------------------------------------------------------
Monitor_impl:
        jsr     Cls_impl                        ; E46D 20 DF E2
        jsr     ShowRegs                        ; E470 20 08 E6
        ldy     #$00                            ; E473 A0 00
        ldx     #$00                            ; E475 A2 00
ClrBuf: stz     CMD_BUF,x                       ; E477 74 D0
        inx                                     ; E479 E8
        cpx     #$10                            ; E47A E0 10
        bne     ClrBuf                          ; E47C D0 F9
        stz     $E6                             ; E47E 64 E6
        stz     $E7                             ; E480 64 E7
        stz     $E8                             ; E482 64 E8
        stz     $E9                             ; E484 64 E9
        stz     $E4                             ; E486 64 E4
        stz     $E5                             ; E488 64 E5
        lda     #$3E                            ; E48A A9 3E
        jsr     COut_impl                       ; E48C 20 DC E1
ReadKey:phy                                     ; E48F 5A
        jsr     GetKb_impl                      ; E490 20 63 EF
        ply                                     ; E493 7A
        cmp     #$1B                            ; E494 C9 1B
        beq     MonExit                         ; E496 F0 16
        cmp     #$0D                            ; E498 C9 0D
        beq     MonEnter                        ; E49A F0 13
        cmp     #$08                            ; E49C C9 08
        beq     MonBackspace                    ; E49E F0 18
        sta     CMD_BUF,y                       ; E4A0 99 D0 00
        iny                                     ; E4A3 C8
        cpy     #$10                            ; E4A4 C0 10
        beq     MonEnter                        ; E4A6 F0 07
        jsr     COut_impl                       ; E4A8 20 DC E1
        jmp     ReadKey                         ; E4AB 4C 8F E4

; ----------------------------------------------------------------------------
MonExit:rts                                     ; E4AE 60

; ----------------------------------------------------------------------------
MonEnter:
        jsr     CrLf_impl                       ; E4AF 20 9F E2
        jsr     DispatchCmd                     ; E4B2 20 C6 E4
        jmp     Monitor_impl                    ; E4B5 4C 6D E4

; ----------------------------------------------------------------------------
MonBackspace:
        cpy     #$01                            ; E4B8 C0 01
        bcs     LE4BF                           ; E4BA B0 03
        jmp     ReadKey                         ; E4BC 4C 8F E4

; ----------------------------------------------------------------------------
LE4BF:  dey                                     ; E4BF 88
        jsr     COut_impl                       ; E4C0 20 DC E1
        jmp     ReadKey                         ; E4C3 4C 8F E4

; ----------------------------------------------------------------------------
DispatchCmd:
        ldy     #$00                            ; E4C6 A0 00
        lda     CMD_BUF,y                       ; E4C8 B9 D0 00
        beq     LE4E5                           ; E4CB F0 18
        cmp     #$20                            ; E4CD C9 20
        beq     LE4E5                           ; E4CF F0 14
        cmp     #$52                            ; E4D1 C9 52
        beq     CmdRegs                         ; E4D3 F0 3A
        cmp     #$41                            ; E4D5 C9 41
        beq     CmdAlter                        ; E4D7 F0 3A
        cmp     #$47                            ; E4D9 C9 47
        beq     CmdGo                           ; E4DB F0 09
        cmp     #$4D                            ; E4DD C9 4D
        beq     CmdMemory                       ; E4DF F0 12
        jsr     UnknownCmd                      ; E4E1 20 C3 E6
        rts                                     ; E4E4 60

; ----------------------------------------------------------------------------
LE4E5:  rts                                     ; E4E5 60

; ----------------------------------------------------------------------------
CmdGo:  jsr     FindDollar                      ; E4E6 20 26 E5
        jsr     ParseAddr                       ; E4E9 20 38 E5
        jsr     MakeAddr                        ; E4EC 20 C4 E5
        jmp     (ADDR_PTR)                      ; E4EF 6C CE 00

; ----------------------------------------------------------------------------
        rts                                     ; E4F2 60

; ----------------------------------------------------------------------------
CmdMemory:
        jsr     FindDollar                      ; E4F3 20 26 E5
        jsr     ParseAddr                       ; E4F6 20 38 E5
        jsr     MakeAddr                        ; E4F9 20 C4 E5
        lda     #$24                            ; E4FC A9 24
        jsr     COut_impl                       ; E4FE 20 DC E1
        lda     (ADDR_PTR)                      ; E501 B2 CE
        jsr     PrintHex                        ; E503 20 84 E6
        lda     #$0D                            ; E506 A9 0D
        jsr     COut_impl                       ; E508 20 DC E1
        jsr     GetKb_impl                      ; E50B 20 63 EF
        rts                                     ; E50E 60

; ----------------------------------------------------------------------------
CmdRegs:jsr     ShowRegs                        ; E50F 20 08 E6
        rts                                     ; E512 60

; ----------------------------------------------------------------------------
CmdAlter:
        jsr     FindDollar                      ; E513 20 26 E5
        jsr     ParseAddr                       ; E516 20 38 E5
        jsr     FindDollar                      ; E519 20 26 E5
        jsr     ParseByte                       ; E51C 20 7E E5
        jsr     MakeAddr                        ; E51F 20 C4 E5
        jsr     StoreByte                       ; E522 20 F1 E5
        rts                                     ; E525 60

; ----------------------------------------------------------------------------
FindDollar:
        iny                                     ; E526 C8
        cpy     #$10                            ; E527 C0 10
        beq     ParseError                      ; E529 F0 08
        lda     CMD_BUF,y                       ; E52B B9 D0 00
        cmp     #$24                            ; E52E C9 24
        bne     FindDollar                      ; E530 D0 F4
        rts                                     ; E532 60

; ----------------------------------------------------------------------------
ParseError:
        jsr     SyntaxError                     ; E533 20 B6 E6
        pla                                     ; E536 68
        rts                                     ; E537 60

; ----------------------------------------------------------------------------
ParseAddr:
        ldx     #$00                            ; E538 A2 00
LE53A:  iny                                     ; E53A C8
        cpy     #$10                            ; E53B C0 10
        beq     FindDollar                      ; E53D F0 E7
        lda     CMD_BUF,y                       ; E53F B9 D0 00
        sec                                     ; E542 38
        cmp     #$2F                            ; E543 C9 2F
        bcc     ParseError                      ; E545 90 EC
        clc                                     ; E547 18
        cmp     #$47                            ; E548 C9 47
        bcs     ParseError                      ; E54A B0 E7
        cmp     #$3A                            ; E54C C9 3A
        beq     ParseError                      ; E54E F0 E3
        cmp     #$3B                            ; E550 C9 3B
        beq     ParseError                      ; E552 F0 DF
        cmp     #$3C                            ; E554 C9 3C
        beq     ParseError                      ; E556 F0 DB
        cmp     #$3D                            ; E558 C9 3D
        beq     ParseError                      ; E55A F0 D7
        cmp     #$3E                            ; E55C C9 3E
        beq     ParseError                      ; E55E F0 D3
        cmp     #$3F                            ; E560 C9 3F
        beq     ParseError                      ; E562 F0 CF
        cmp     #$40                            ; E564 C9 40
        beq     ParseError                      ; E566 F0 CB
        clc                                     ; E568 18
        cmp     #$41                            ; E569 C9 41
        bcs     LE573                           ; E56B B0 06
        sec                                     ; E56D 38
        sbc     #$30                            ; E56E E9 30
        jmp     LE576                           ; E570 4C 76 E5

; ----------------------------------------------------------------------------
LE573:  sec                                     ; E573 38
        sbc     #$37                            ; E574 E9 37
LE576:  sta     $E6,x                           ; E576 95 E6
        inx                                     ; E578 E8
        cpx     #$04                            ; E579 E0 04
        bne     LE53A                           ; E57B D0 BD
        rts                                     ; E57D 60

; ----------------------------------------------------------------------------
ParseByte:
        ldx     #$00                            ; E57E A2 00
LE580:  iny                                     ; E580 C8
        cpy     #$10                            ; E581 C0 10
        beq     ParseError                      ; E583 F0 AE
        lda     CMD_BUF,y                       ; E585 B9 D0 00
        sec                                     ; E588 38
        cmp     #$2F                            ; E589 C9 2F
        bcc     ParseError                      ; E58B 90 A6
        clc                                     ; E58D 18
        cmp     #$47                            ; E58E C9 47
        bcs     ParseError                      ; E590 B0 A1
        cmp     #$3A                            ; E592 C9 3A
        beq     ParseError                      ; E594 F0 9D
        cmp     #$3B                            ; E596 C9 3B
        beq     ParseError                      ; E598 F0 99
        cmp     #$3C                            ; E59A C9 3C
        beq     ParseError                      ; E59C F0 95
        cmp     #$3D                            ; E59E C9 3D
        beq     ParseError                      ; E5A0 F0 91
        cmp     #$3E                            ; E5A2 C9 3E
        beq     ParseError                      ; E5A4 F0 8D
        cmp     #$3F                            ; E5A6 C9 3F
        beq     ParseError                      ; E5A8 F0 89
        cmp     #$40                            ; E5AA C9 40
        beq     ParseError                      ; E5AC F0 85
        clc                                     ; E5AE 18
        cmp     #$41                            ; E5AF C9 41
        bcs     LE5B9                           ; E5B1 B0 06
        sec                                     ; E5B3 38
        sbc     #$30                            ; E5B4 E9 30
        jmp     LE5BC                           ; E5B6 4C BC E5

; ----------------------------------------------------------------------------
LE5B9:  sec                                     ; E5B9 38
        sbc     #$37                            ; E5BA E9 37
LE5BC:  sta     $E4,x                           ; E5BC 95 E4
        inx                                     ; E5BE E8
        cpx     #$02                            ; E5BF E0 02
        bne     LE580                           ; E5C1 D0 BD
        rts                                     ; E5C3 60

; ----------------------------------------------------------------------------
MakeAddr:
        stz     ADDR_PTR+1                      ; E5C4 64 CF
        stz     ADDR_PTR                        ; E5C6 64 CE
        ldy     #$10                            ; E5C8 A0 10
        lda     $E6                             ; E5CA A5 E6
        jsr     Mply_impl                       ; E5CC 20 07 E4
        txa                                     ; E5CF 8A
        clc                                     ; E5D0 18
        adc     ADDR_PTR+1                      ; E5D1 65 CF
        sta     ADDR_PTR+1                      ; E5D3 85 CF
        lda     $E7                             ; E5D5 A5 E7
        clc                                     ; E5D7 18
        adc     ADDR_PTR+1                      ; E5D8 65 CF
        sta     ADDR_PTR+1                      ; E5DA 85 CF
        ldy     #$10                            ; E5DC A0 10
        lda     $E8                             ; E5DE A5 E8
        jsr     Mply_impl                       ; E5E0 20 07 E4
        txa                                     ; E5E3 8A
        clc                                     ; E5E4 18
        adc     ADDR_PTR                        ; E5E5 65 CE
        sta     ADDR_PTR                        ; E5E7 85 CE
        lda     $E9                             ; E5E9 A5 E9
        clc                                     ; E5EB 18
        adc     ADDR_PTR                        ; E5EC 65 CE
        sta     ADDR_PTR                        ; E5EE 85 CE
        rts                                     ; E5F0 60

; ----------------------------------------------------------------------------
StoreByte:
        stz     CMD_BUF+13                      ; E5F1 64 DD
        ldy     #$10                            ; E5F3 A0 10
        lda     $E4                             ; E5F5 A5 E4
        jsr     Mply_impl                       ; E5F7 20 07 E4
        txa                                     ; E5FA 8A
        clc                                     ; E5FB 18
        adc     CMD_BUF+13                      ; E5FC 65 DD
        sta     CMD_BUF+13                      ; E5FE 85 DD
        lda     $E5                             ; E600 A5 E5
        clc                                     ; E602 18
        adc     CMD_BUF+13                      ; E603 65 DD
        sta     (ADDR_PTR)                      ; E605 92 CE
        rts                                     ; E607 60

; ----------------------------------------------------------------------------
ShowRegs:
        jsr     SaveRegs                        ; E608 20 E1 E3
        lda     #$14                            ; E60B A9 14
        sta     STR_PTR                         ; E60D 85 F6
        lda     #$FE                            ; E60F A9 FE
        sta     STR_PTR+1                       ; E611 85 F7
        jsr     StrOut_impl                     ; E613 20 C8 E1
        lda     #$24                            ; E616 A9 24
        jsr     COut_impl                       ; E618 20 DC E1
        lda     SAVE_PC+1                       ; E61B A5 C9
        jsr     PrintHex                        ; E61D 20 84 E6
        lda     SAVE_PC                         ; E620 A5 C8
        jsr     PrintHex                        ; E622 20 84 E6
        lda     #$20                            ; E625 A9 20
        jsr     COut_impl                       ; E627 20 DC E1
        lda     #$24                            ; E62A A9 24
        jsr     COut_impl                       ; E62C 20 DC E1
        lda     SAVE_SR                         ; E62F A5 C4
        jsr     PrintHex                        ; E631 20 84 E6
        lda     #$20                            ; E634 A9 20
        jsr     COut_impl                       ; E636 20 DC E1
        lda     #$24                            ; E639 A9 24
        jsr     COut_impl                       ; E63B 20 DC E1
        lda     SAVE_A                          ; E63E A5 C1
        jsr     PrintHex                        ; E640 20 84 E6
        lda     #$0D                            ; E643 A9 0D
        jsr     COut_impl                       ; E645 20 DC E1
        lda     #$28                            ; E648 A9 28
        sta     STR_PTR                         ; E64A 85 F6
        lda     #$FE                            ; E64C A9 FE
        sta     STR_PTR+1                       ; E64E 85 F7
        jsr     StrOut_impl                     ; E650 20 C8 E1
        lda     #$24                            ; E653 A9 24
        jsr     COut_impl                       ; E655 20 DC E1
        lda     SAVE_X                          ; E658 A5 C2
        jsr     PrintHex                        ; E65A 20 84 E6
        lda     #$20                            ; E65D A9 20
        jsr     COut_impl                       ; E65F 20 DC E1
        lda     #$24                            ; E662 A9 24
        jsr     COut_impl                       ; E664 20 DC E1
        lda     SAVE_Y                          ; E667 A5 C3
        jsr     PrintHex                        ; E669 20 84 E6
        lda     #$20                            ; E66C A9 20
        jsr     COut_impl                       ; E66E 20 DC E1
        lda     #$24                            ; E671 A9 24
        jsr     COut_impl                       ; E673 20 DC E1
        lda     SAVE_SP                         ; E676 A5 C5
        jsr     PrintHex                        ; E678 20 84 E6
        lda     #$0D                            ; E67B A9 0D
        jsr     COut_impl                       ; E67D 20 DC E1
        jsr     RestoreRegs                     ; E680 20 ED E3
        rts                                     ; E683 60

; ----------------------------------------------------------------------------
PrintHex:
        ldy     #$10                            ; E684 A0 10
        jsr     Div_impl                        ; E686 20 F8 E3
        sty     $C6                             ; E689 84 C6
        sta     $C7                             ; E68B 85 C7
        lda     $C6                             ; E68D A5 C6
        jsr     PrintNibble                     ; E68F 20 98 E6
        lda     $C7                             ; E692 A5 C7
        jsr     PrintNibble                     ; E694 20 98 E6
        rts                                     ; E697 60

; ----------------------------------------------------------------------------
PrintNibble:
        cmp     #$0A                            ; E698 C9 0A
        bcc     LE6A1                           ; E69A 90 05
        clc                                     ; E69C 18
        adc     #$37                            ; E69D 69 37
        bra     LE6A4                           ; E69F 80 03
LE6A1:  clc                                     ; E6A1 18
        adc     #$30                            ; E6A2 69 30
LE6A4:  jsr     COut_impl                       ; E6A4 20 DC E1
        rts                                     ; E6A7 60

; ----------------------------------------------------------------------------
LE6A8:  lda     #$C0                            ; E6A8 A9 C0
        sta     STR_PTR                         ; E6AA 85 F6
        lda     #$FF                            ; E6AC A9 FF
        sta     STR_PTR+1                       ; E6AE 85 F7
        jsr     StrOut_impl                     ; E6B0 20 C8 E1
        jmp     LE6A8                           ; E6B3 4C A8 E6

; ----------------------------------------------------------------------------
SyntaxError:
        stz     STR_PTR                         ; E6B6 64 F6
        lda     #$FE                            ; E6B8 A9 FE
        sta     STR_PTR+1                       ; E6BA 85 F7
        jsr     StrOut_impl                     ; E6BC 20 C8 E1
        jsr     GetKb_impl                      ; E6BF 20 63 EF
        rts                                     ; E6C2 60

; ----------------------------------------------------------------------------
UnknownCmd:
        lda     #$36                            ; E6C3 A9 36
        sta     STR_PTR                         ; E6C5 85 F6
        lda     #$FE                            ; E6C7 A9 FE
        sta     STR_PTR+1                       ; E6C9 85 F7
        jsr     StrOut_impl                     ; E6CB 20 C8 E1
        jsr     GetKb_impl                      ; E6CE 20 63 EF
        rts                                     ; E6D1 60

; ----------------------------------------------------------------------------
        .res    1326, $FF
; ----------------------------------------------------------------------------
HelloMsg:
        .byte   "Hello World#"                  ; EC00 48 65 6C 6C 6F 20 57 6F
                                                ; EC08 72 6C 64 23
; ----------------------------------------------------------------------------
        .res    4, $FF
; ----------------------------------------------------------------------------
        jsr     cls                             ; EC10 20 25 EE
        lda     #$00                            ; EC13 A9 00
        sta     STR_PTR                         ; EC15 85 F6
        lda     #$EC                            ; EC17 A9 EC
        sta     STR_PTR+1                       ; EC19 85 F7
        jsr     strout                          ; EC1B 20 21 EE
        jsr     getkb                           ; EC1E 20 15 EE
        brk                                     ; EC21 00
        brk                                     ; EC22 00
        .res    242, $FF
; ----------------------------------------------------------------------------
        cli                                     ; ED15 58
        sta     SAVE_A                          ; ED16 85 C1
        stx     SAVE_X                          ; ED18 86 C2
        sty     SAVE_Y                          ; ED1A 84 C3
        pla                                     ; ED1C 68
        sta     SAVE_SR                         ; ED1D 85 C4
        pla                                     ; ED1F 68
        plx                                     ; ED20 FA
        sec                                     ; ED21 38
        sbc     #$02                            ; ED22 E9 02
        sta     SAVE_PC                         ; ED24 85 C8
        bcs     LED29                           ; ED26 B0 01
        dex                                     ; ED28 CA
LED29:  stx     SAVE_PC+1                       ; ED29 86 C9
        tsx                                     ; ED2B BA
        stx     SAVE_SP                         ; ED2C 86 C5
        ldx     #$FF                            ; ED2E A2 FF
        txs                                     ; ED30 9A
        jsr     Monitor_impl                    ; ED31 20 6D E4
        ldx     SAVE_PC+1                       ; ED34 A6 C9
        lda     SAVE_PC                         ; ED36 A5 C8
        clc                                     ; ED38 18
        adc     #$02                            ; ED39 69 02
        bcc     LED3E                           ; ED3B 90 01
        inx                                     ; ED3D E8
LED3E:  phx                                     ; ED3E DA
        pha                                     ; ED3F 48
        lda     SAVE_SR                         ; ED40 A5 C4
        pha                                     ; ED42 48
        rti                                     ; ED43 40

; ----------------------------------------------------------------------------
        .res    209, $FF
; ----------------------------------------------------------------------------
getkb:  jsr     GetKb_impl                      ; EE15 20 63 EF
        rts                                     ; EE18 60

; ----------------------------------------------------------------------------
bout:   jsr     BOut_impl                       ; EE19 20 28 E2
        rts                                     ; EE1C 60

; ----------------------------------------------------------------------------
cout:   jsr     COut_impl                       ; EE1D 20 DC E1
        rts                                     ; EE20 60

; ----------------------------------------------------------------------------
strout: jsr     StrOut_impl                     ; EE21 20 C8 E1
        rts                                     ; EE24 60

; ----------------------------------------------------------------------------
cls:    jsr     Cls_impl                        ; EE25 20 DF E2
        rts                                     ; EE28 60

; ----------------------------------------------------------------------------
creturn:jsr     CrLf_impl                       ; EE29 20 9F E2
        rts                                     ; EE2C 60

; ----------------------------------------------------------------------------
homep:  jsr     LE11E                           ; EE2D 20 1E E1
        rts                                     ; EE30 60

; ----------------------------------------------------------------------------
mply:   jsr     Mply_impl                       ; EE31 20 07 E4
        rts                                     ; EE34 60

; ----------------------------------------------------------------------------
monitor:jsr     Monitor_impl                    ; EE35 20 6D E4
        rts                                     ; EE38 60

; ----------------------------------------------------------------------------
div:    jsr     Div_impl                        ; EE39 20 F8 E3
        rts                                     ; EE3C 60

; ----------------------------------------------------------------------------
        .res    205, $FF
LEF0A:  .res    79, $FF
; ----------------------------------------------------------------------------
warmboot:
        jmp     Reset                           ; EF59 4C 00 E0

; ----------------------------------------------------------------------------
        .byte   $FF                             ; EF5C FF
        .byte   $FF                             ; EF5D FF
LEF5E:  .byte   $FF                             ; EF5E FF
        .byte   $FF                             ; EF5F FF
LEF60:  jsr     KbInit                          ; EF60 20 A8 F1
GetKb_impl:
        jsr     LF046                           ; EF63 20 46 F0
        bne     GetKb_impl                      ; EF66 D0 FB
LEF68:  jsr     KbRecv                          ; EF68 20 47 F1
        jsr     LF05F                           ; EF6B 20 5F F0
        beq     LEF68                           ; EF6E F0 F8
        tax                                     ; EF70 AA
        cmp     #$78                            ; EF71 C9 78
        beq     LEF89                           ; EF73 F0 14
        cmp     #$69                            ; EF75 C9 69
        bmi     LEF89                           ; EF77 30 10
        cmp     #$7E                            ; EF79 C9 7E
        bpl     LEF89                           ; EF7B 10 0C
        lda     KB_LEDS                         ; EF7D A5 E2
        bit     #$02                            ; EF7F 89 02
        beq     LEF8F                           ; EF81 F0 0C
        txa                                     ; EF83 8A
        and     #$7F                            ; EF84 29 7F
        tax                                     ; EF86 AA
        bra     LEF93                           ; EF87 80 0A
LEF89:  lda     KB_LEDS                         ; EF89 A5 E2
        bit     #$10                            ; EF8B 89 10
        beq     LEF93                           ; EF8D F0 04
LEF8F:  txa                                     ; EF8F 8A
        ora     #$80                            ; EF90 09 80
        tax                                     ; EF92 AA
LEF93:  lda     KB_LEDS                         ; EF93 A5 E2
        bit     #$08                            ; EF95 89 08
        beq     LEFA7                           ; EF97 F0 0E
        lda     KeyNormal,x                     ; EF99 BD EF F1
        cmp     #$8F                            ; EF9C C9 8F
        beq     LEF60                           ; EF9E F0 C0
        and     #$1F                            ; EFA0 29 1F
        beq     LEF68                           ; EFA2 F0 C4
        tax                                     ; EFA4 AA
        bra     LEFC0                           ; EFA5 80 19
LEFA7:  lda     KeyNormal,x                     ; EFA7 BD EF F1
        beq     LEF68                           ; EFAA F0 BC
        tax                                     ; EFAC AA
        lda     KB_LEDS                         ; EFAD A5 E2
        bit     #$04                            ; EFAF 89 04
        beq     LEFC0                           ; EFB1 F0 0D
        txa                                     ; EFB3 8A
        cmp     #$61                            ; EFB4 C9 61
        bcc     LEFC0                           ; EFB6 90 08
        cmp     #$7B                            ; EFB8 C9 7B
        bcs     LEFC0                           ; EFBA B0 04
        sec                                     ; EFBC 38
        sbc     #$20                            ; EFBD E9 20
        tax                                     ; EFBF AA
LEFC0:  phx                                     ; EFC0 DA
LEFC1:  jsr     LF046                           ; EFC1 20 46 F0
        beq     LEFC1                           ; EFC4 F0 FB
        pla                                     ; EFC6 68
        rts                                     ; EFC7 60

; ----------------------------------------------------------------------------
LEFC8:  lda     #$02                            ; EFC8 A9 02
        rts                                     ; EFCA 60

; ----------------------------------------------------------------------------
LEFCB:  lda     #$10                            ; EFCB A9 10
        .byte   $2C                             ; EFCD 2C
LEFCE:  lda     #$08                            ; EFCE A9 08
        ora     KB_LEDS                         ; EFD0 05 E2
        sta     KB_LEDS                         ; EFD2 85 E2
        bra     LEFF1                           ; EFD4 80 1B
LEFD6:  lda     KB_LEDS                         ; EFD6 A5 E2
        eor     #$02                            ; EFD8 49 02
        sta     KB_LEDS                         ; EFDA 85 E2
        jsr     LF1BF                           ; EFDC 20 BF F1
        bra     LEFF1                           ; EFDF 80 10
LEFE1:  lda     $E3                             ; EFE1 A5 E3
        jsr     KbSend                          ; EFE3 20 BF F0
        bra     LEFF1                           ; EFE6 80 09
LEFE8:  lda     KB_LEDS                         ; EFE8 A5 E2
        eor     #$04                            ; EFEA 49 04
        sta     KB_LEDS                         ; EFEC 85 E2
        jsr     LF1BF                           ; EFEE 20 BF F1
LEFF1:  lda     #$00                            ; EFF1 A9 00
        rts                                     ; EFF3 60

; ----------------------------------------------------------------------------
LEFF4:  jsr     KbRecv                          ; EFF4 20 47 F1
        cmp     #$F0                            ; EFF7 C9 F0
        beq     LF01C                           ; EFF9 F0 21
        cmp     #$14                            ; EFFB C9 14
        beq     LEFCE                           ; EFFD F0 CF
        ldx     #$03                            ; EFFF A2 03
LF001:  cmp     XlatTbl,x                       ; F001 DD 14 F0
        beq     LF010                           ; F004 F0 0A
        dex                                     ; F006 CA
        bpl     LF001                           ; F007 10 F8
        cmp     #$3F                            ; F009 C9 3F
        bmi     LF00F                           ; F00B 30 02
        ora     #$80                            ; F00D 09 80
LF00F:  rts                                     ; F00F 60

; ----------------------------------------------------------------------------
LF010:  lda     LF018,x                         ; F010 BD 18 F0
        rts                                     ; F013 60

; ----------------------------------------------------------------------------
XlatTbl:.byte   $7E,$4A,$12,$7C                 ; F014 7E 4A 12 7C
LF018:  .byte   $20,$6A,$00,$0F                 ; F018 20 6A 00 0F
; ----------------------------------------------------------------------------
LF01C:  jsr     KbRecv                          ; F01C 20 47 F1
        cmp     #$12                            ; F01F C9 12
        bne     LF030                           ; F021 D0 0D
        bra     LEFF1                           ; F023 80 CC
LF025:  jsr     KbRecv                          ; F025 20 47 F1
        cmp     #$12                            ; F028 C9 12
        beq     LF03E                           ; F02A F0 12
        cmp     #$59                            ; F02C C9 59
        beq     LF03E                           ; F02E F0 0E
LF030:  cmp     #$14                            ; F030 C9 14
        beq     LF03B                           ; F032 F0 07
        cmp     #$11                            ; F034 C9 11
        bne     LEFF1                           ; F036 D0 B9
        lda     #$13                            ; F038 A9 13
        rts                                     ; F03A 60

; ----------------------------------------------------------------------------
LF03B:  lda     #$F7                            ; F03B A9 F7
        .byte   $2C                             ; F03D 2C
LF03E:  lda     #$EF                            ; F03E A9 EF
        and     KB_LEDS                         ; F040 25 E2
        sta     KB_LEDS                         ; F042 85 E2
        bra     LEFF1                           ; F044 80 AB
LF046:  lda     KB_LEDS                         ; F046 A5 E2
        eor     #$01                            ; F048 49 01
        sta     KB_LEDS                         ; F04A 85 E2
        jsr     LF1BF                           ; F04C 20 BF F1
        lda     KB_LEDS                         ; F04F A5 E2
        bit     #$01                            ; F051 89 01
        rts                                     ; F053 60

; ----------------------------------------------------------------------------
LF054:  ldx     #$07                            ; F054 A2 07
LF056:  jsr     KbRecv                          ; F056 20 47 F1
        dex                                     ; F059 CA
        bne     LF056                           ; F05A D0 FA
        lda     #$10                            ; F05C A9 10
        rts                                     ; F05E 60

; ----------------------------------------------------------------------------
LF05F:  ldx     #$0E                            ; F05F A2 0E
LF061:  cmp     KeyCmds,x                       ; F061 DD 72 F0
        beq     LF06A                           ; F064 F0 04
        dex                                     ; F066 CA
        bpl     LF061                           ; F067 10 F8
        rts                                     ; F069 60

; ----------------------------------------------------------------------------
LF06A:  txa                                     ; F06A 8A
        asl     a                               ; F06B 0A
        tax                                     ; F06C AA
        lda     $E0                             ; F06D A5 E0
        jmp     (KeyJumps,x)                    ; F06F 7C 81 F0
KeyCmds:.byte   $83,$58,$12,$59,$14,$77,$E1,$E0 ; F072 83 58 12 59 14 77 E1 E0
        .byte   $F0,$FA,$AA,$EE,$FE,$FF,$00     ; F07A F0 FA AA EE FE FF 00
; ----------------------------------------------------------------------------
KeyJumps:
        .addr   LEFC8                           ; F081 C8 EF
        .addr   LEFE8                           ; F083 E8 EF
        .addr   LEFCB                           ; F085 CB EF
        .addr   LEFCB                           ; F087 CB EF
        .addr   LEFCE                           ; F089 CE EF
        .addr   LEFD6                           ; F08B D6 EF
        .addr   LF054                           ; F08D 54 F0
        .addr   LEFF4                           ; F08F F4 EF
        .addr   LF025                           ; F091 25 F0
        .addr   LEFF1                           ; F093 F1 EF
        .addr   LEFF1                           ; F095 F1 EF
        .addr   LEFF1                           ; F097 F1 EF
        .addr   LEFE1                           ; F099 E1 EF
        .addr   LF0BD                           ; F09B BD F0
        .addr   LF0BD                           ; F09D BD F0
; ----------------------------------------------------------------------------
        ldx     #$10                            ; F09F A2 10
        lda     VIA_DDRB                        ; F0A1 AD 02 7F
        and     #$CF                            ; F0A4 29 CF
        sta     VIA_DDRB                        ; F0A6 8D 02 7F
LF0A9:  lda     #$10                            ; F0A9 A9 10
        bit     VIA_PORTB                       ; F0AB 2C 00 7F
        beq     LF0B9                           ; F0AE F0 09
        dex                                     ; F0B0 CA
        bne     LF0A9                           ; F0B1 D0 F6
        jsr     LF195                           ; F0B3 20 95 F1
        lda     #$00                            ; F0B6 A9 00
        rts                                     ; F0B8 60

; ----------------------------------------------------------------------------
LF0B9:  jsr     LF195                           ; F0B9 20 95 F1
        rts                                     ; F0BC 60

; ----------------------------------------------------------------------------
LF0BD:  lda     #$F4                            ; F0BD A9 F4
KbSend: sta     $E0                             ; F0BF 85 E0
        phx                                     ; F0C1 DA
        phy                                     ; F0C2 5A
        sta     $E3                             ; F0C3 85 E3
        lda     VIA_PORTB                       ; F0C5 AD 00 7F
        and     #$EF                            ; F0C8 29 EF
        ora     #$20                            ; F0CA 09 20
        sta     VIA_PORTB                       ; F0CC 8D 00 7F
        lda     VIA_DDRB                        ; F0CF AD 02 7F
        ora     #$30                            ; F0D2 09 30
        sta     VIA_DDRB                        ; F0D4 8D 02 7F
        lda     #$20                            ; F0D7 A9 20
LF0D9:  dec     a                               ; F0D9 3A
        bne     LF0D9                           ; F0DA D0 FD
        ldy     #$00                            ; F0DC A0 00
        ldx     #$08                            ; F0DE A2 08
        lda     VIA_PORTB                       ; F0E0 AD 00 7F
        and     #$CF                            ; F0E3 29 CF
        sta     VIA_PORTB                       ; F0E5 8D 00 7F
        lda     VIA_DDRB                        ; F0E8 AD 02 7F
        and     #$EF                            ; F0EB 29 EF
        sta     VIA_DDRB                        ; F0ED 8D 02 7F
        jsr     LF1D3                           ; F0F0 20 D3 F1
LF0F3:  ror     $E0                             ; F0F3 66 E0
        bcs     LF101                           ; F0F5 B0 0A
        lda     VIA_PORTB                       ; F0F7 AD 00 7F
        and     #$DF                            ; F0FA 29 DF
        sta     VIA_PORTB                       ; F0FC 8D 00 7F
        bra     LF10A                           ; F0FF 80 09
LF101:  lda     VIA_PORTB                       ; F101 AD 00 7F
        ora     #$20                            ; F104 09 20
        sta     VIA_PORTB                       ; F106 8D 00 7F
        iny                                     ; F109 C8
LF10A:  jsr     LF1D3                           ; F10A 20 D3 F1
        dex                                     ; F10D CA
        bne     LF0F3                           ; F10E D0 E3
        tya                                     ; F110 98
        and     #$01                            ; F111 29 01
        bne     LF11F                           ; F113 D0 0A
        lda     VIA_PORTB                       ; F115 AD 00 7F
        ora     #$20                            ; F118 09 20
        sta     VIA_PORTB                       ; F11A 8D 00 7F
        bra     LF127                           ; F11D 80 08
LF11F:  lda     VIA_PORTB                       ; F11F AD 00 7F
        and     #$DF                            ; F122 29 DF
        sta     VIA_PORTB                       ; F124 8D 00 7F
LF127:  jsr     LF1D3                           ; F127 20 D3 F1
        lda     VIA_DDRB                        ; F12A AD 02 7F
        and     #$CF                            ; F12D 29 CF
        sta     VIA_DDRB                        ; F12F 8D 02 7F
        ply                                     ; F132 7A
        plx                                     ; F133 FA
        jsr     LF1D3                           ; F134 20 D3 F1
        bne     KbInit                          ; F137 D0 6F
LF139:  lda     VIA_PORTB                       ; F139 AD 00 7F
        and     #$10                            ; F13C 29 10
        beq     LF139                           ; F13E F0 F9
        bra     LF195                           ; F140 80 53
LF142:  lda     #$FE                            ; F142 A9 FE
        jsr     KbSend                          ; F144 20 BF F0
KbRecv: phx                                     ; F147 DA
        phy                                     ; F148 5A
        lda     #$00                            ; F149 A9 00
        sta     $E0                             ; F14B 85 E0
        sta     $E1                             ; F14D 85 E1
        ldy     #$00                            ; F14F A0 00
        ldx     #$08                            ; F151 A2 08
        lda     VIA_DDRB                        ; F153 AD 02 7F
        and     #$CF                            ; F156 29 CF
        sta     VIA_DDRB                        ; F158 8D 02 7F
LF15B:  lda     #$10                            ; F15B A9 10
        bit     VIA_PORTB                       ; F15D 2C 00 7F
        bne     LF15B                           ; F160 D0 F9
        lda     VIA_PORTB                       ; F162 AD 00 7F
        and     #$20                            ; F165 29 20
        bne     LF15B                           ; F167 D0 F2
LF169:  jsr     LF1D3                           ; F169 20 D3 F1
        cmp     #$01                            ; F16C C9 01
        ror     $E0                             ; F16E 66 E0
        bpl     LF173                           ; F170 10 01
        iny                                     ; F172 C8
LF173:  dex                                     ; F173 CA
        bne     LF169                           ; F174 D0 F3
        jsr     LF1D3                           ; F176 20 D3 F1
        beq     LF17D                           ; F179 F0 02
        inc     $E1                             ; F17B E6 E1
LF17D:  tya                                     ; F17D 98
        ply                                     ; F17E 7A
        plx                                     ; F17F FA
        eor     $E1                             ; F180 45 E1
        and     #$01                            ; F182 29 01
        beq     LF142                           ; F184 F0 BC
        jsr     LF1D3                           ; F186 20 D3 F1
        beq     LF142                           ; F189 F0 B7
        lda     $E0                             ; F18B A5 E0
        beq     KbRecv                          ; F18D F0 B8
        jsr     LF195                           ; F18F 20 95 F1
        lda     $E0                             ; F192 A5 E0
        rts                                     ; F194 60

; ----------------------------------------------------------------------------
LF195:  lda     VIA_PORTB                       ; F195 AD 00 7F
        and     #$EF                            ; F198 29 EF
        sta     VIA_PORTB                       ; F19A 8D 00 7F
        lda     VIA_DDRB                        ; F19D AD 02 7F
        and     #$CF                            ; F1A0 29 CF
        ora     #$10                            ; F1A2 09 10
        sta     VIA_DDRB                        ; F1A4 8D 02 7F
        rts                                     ; F1A7 60

; ----------------------------------------------------------------------------
KbInit: lda     #$02                            ; F1A8 A9 02
        sta     KB_LEDS                         ; F1AA 85 E2
LF1AC:  lda     #$FF                            ; F1AC A9 FF
        jsr     KbSend                          ; F1AE 20 BF F0
        jsr     KbRecv                          ; F1B1 20 47 F1
        cmp     #$FA                            ; F1B4 C9 FA
        bne     LF1AC                           ; F1B6 D0 F4
        jsr     KbRecv                          ; F1B8 20 47 F1
        cmp     #$AA                            ; F1BB C9 AA
        bne     LF1AC                           ; F1BD D0 ED
LF1BF:  lda     #$ED                            ; F1BF A9 ED
        jsr     KbSend                          ; F1C1 20 BF F0
        jsr     KbRecv                          ; F1C4 20 47 F1
        cmp     #$FA                            ; F1C7 C9 FA
        bne     LF1BF                           ; F1C9 D0 F4
        lda     KB_LEDS                         ; F1CB A5 E2
        and     #$07                            ; F1CD 29 07
        jsr     KbSend                          ; F1CF 20 BF F0
        rts                                     ; F1D2 60

; ----------------------------------------------------------------------------
LF1D3:  phx                                     ; F1D3 DA
        ldx     #$00                            ; F1D4 A2 00
LF1D6:  dex                                     ; F1D6 CA
        beq     LF1EC                           ; F1D7 F0 13
        lda     #$10                            ; F1D9 A9 10
        bit     VIA_PORTB                       ; F1DB 2C 00 7F
        beq     LF1D6                           ; F1DE F0 F6
        plx                                     ; F1E0 FA
LF1E1:  bit     VIA_PORTB                       ; F1E1 2C 00 7F
        bne     LF1E1                           ; F1E4 D0 FB
        lda     VIA_PORTB                       ; F1E6 AD 00 7F
        and     #$20                            ; F1E9 29 20
        rts                                     ; F1EB 60

; ----------------------------------------------------------------------------
LF1EC:  jmp     LE6A8                           ; F1EC 4C A8 E6

; ----------------------------------------------------------------------------
KeyNormal:
        .byte   $00,$89,$87,$85,$83,$81,$82,$8C ; F1EF 00 89 87 85 83 81 82 8C
        .byte   $00,$8A,$88,$86,$84,$09,$60,$8F ; F1F7 00 8A 88 86 84 09 60 8F
        .byte   $03,$A0,$00,$E0,$00,$71,$31,$00 ; F1FF 03 A0 00 E0 00 71 31 00
        .byte   $00,$00,$7A,$73,$61,$77,$32,$A1 ; F207 00 00 7A 73 61 77 32 A1
        .byte   $02,$63,$78,$64,$65,$34,$33,$A2 ; F20F 02 63 78 64 65 34 33 A2
        .byte   $00,$20,$76,$66,$74,$72,$35,$A3 ; F217 00 20 76 66 74 72 35 A3
        .byte   $00,$6E,$62,$68,$67,$79,$36,$00 ; F21F 00 6E 62 68 67 79 36 00
        .byte   $00,$00,$6D,$6A,$75,$37,$38,$00 ; F227 00 00 6D 6A 75 37 38 00
        .byte   $00,$2C,$6B,$69,$6F,$30,$39,$00 ; F22F 00 2C 6B 69 6F 30 39 00
        .byte   $00,$2E,$2F,$6C,$3B,$70,$2D,$00 ; F237 00 2E 2F 6C 3B 70 2D 00
        .byte   $00,$00,$27,$00,$5B,$3D,$00,$00 ; F23F 00 00 27 00 5B 3D 00 00
        .byte   $00,$00,$0D,$5D,$00,$5C,$00,$00 ; F247 00 00 0D 5D 00 5C 00 00
        .byte   $00,$00,$00,$00,$00,$00,$08,$00 ; F24F 00 00 00 00 00 00 08 00
        .byte   $00,$31,$2F,$34,$37,$00,$00,$00 ; F257 00 31 2F 34 37 00 00 00
        .byte   $30,$2E,$32,$35,$36,$38,$1B,$00 ; F25F 30 2E 32 35 36 38 1B 00
        .byte   $8B,$2B,$33,$2D,$2A,$39,$8D,$00 ; F267 8B 2B 33 2D 2A 39 8D 00
KeyShift:
        .byte   $00,$C9,$C7,$C5,$C3,$C1,$C2,$CC ; F26F 00 C9 C7 C5 C3 C1 C2 CC
        .byte   $00,$CA,$C8,$C6,$C4,$09,$7E,$CF ; F277 00 CA C8 C6 C4 09 7E CF
        .byte   $03,$A0,$00,$E0,$00,$51,$21,$00 ; F27F 03 A0 00 E0 00 51 21 00
        .byte   $00,$00,$5A,$53,$41,$57,$40,$E1 ; F287 00 00 5A 53 41 57 40 E1
        .byte   $02,$43,$58,$44,$45,$24,$23,$E2 ; F28F 02 43 58 44 45 24 23 E2
        .byte   $00,$20,$56,$46,$54,$52,$25,$E3 ; F297 00 20 56 46 54 52 25 E3
        .byte   $00,$4E,$42,$48,$47,$59,$5E,$00 ; F29F 00 4E 42 48 47 59 5E 00
        .byte   $00,$00,$4D,$4A,$55,$26,$2A,$00 ; F2A7 00 00 4D 4A 55 26 2A 00
        .byte   $00,$3C,$4B,$49,$4F,$29,$28,$00 ; F2AF 00 3C 4B 49 4F 29 28 00
        .byte   $00,$3E,$3F,$4C,$3A,$50,$5F,$00 ; F2B7 00 3E 3F 4C 3A 50 5F 00
        .byte   $00,$00,$22,$00,$7B,$2B,$00,$00 ; F2BF 00 00 22 00 7B 2B 00 00
        .byte   $00,$00,$0D,$7D,$00,$7C,$00,$00 ; F2C7 00 00 0D 7D 00 7C 00 00
        .byte   $00,$00,$00,$00,$00,$00,$08,$00 ; F2CF 00 00 00 00 00 00 08 00
        .byte   $00,$91,$2F,$94,$97,$00,$00,$00 ; F2D7 00 91 2F 94 97 00 00 00
        .byte   $90,$7F,$92,$95,$96,$98,$1B,$00 ; F2DF 90 7F 92 95 96 98 1B 00
        .byte   $CB,$2B,$93,$2D,$2A,$99,$CD,$FF ; F2E7 CB 2B 93 2D 2A 99 CD FF
        .res    17, $FF
Bitmap: .res    8, $00
        .byte   $FE,$01,$01,$F9,$F9,$FD,$FD,$FD ; F308 FE 01 01 F9 F9 FD FD FD
        .byte   $FD,$7D,$7D,$7D,$7D,$7D,$7D,$7D ; F310 FD 7D 7D 7D 7D 7D 7D 7D
        .res    16, $FD
        .byte   $FD,$FD,$FD,$FD,$FD,$FD,$7D,$3D ; F328 FD FD FD FD FD FD 7D 3D
        .byte   $F9,$01,$01,$01,$01,$01,$01,$01 ; F330 F9 01 01 01 01 01 01 01
        .res    56, $01
        .byte   $01,$01,$01,$01,$01,$01,$01,$FF ; F370 01 01 01 01 01 01 01 FF
        .res    16, $00
        .byte   $FF,$00,$00,$FF,$0F,$03,$01,$C0 ; F388 FF 00 00 FF 0F 03 01 C0
        .byte   $F0,$F8,$FC,$FC,$FC,$FE,$FE,$FC ; F390 F0 F8 FC FC FC FE FE FC
        .byte   $FC,$FD,$F9,$F3,$CF,$3F,$FF,$FF ; F398 FC FD F9 F3 CF 3F FF FF
        .byte   $FF,$FF,$FF,$FF,$FF,$FF,$FF,$7F ; F3A0 FF FF FF FF FF FF FF 7F
        .byte   $3F,$1F,$0F,$03,$01,$00,$00,$00 ; F3A8 3F 1F 0F 03 01 00 00 00
        .byte   $FF,$00,$00,$00,$00,$00,$80,$E0 ; F3B0 FF 00 00 00 00 00 80 E0
        .byte   $F8,$FE,$DE,$FE,$F0,$C0,$00,$00 ; F3B8 F8 FE DE FE F0 C0 00 00
        .byte   $00,$FE,$FE,$FE,$26,$26,$26,$3E ; F3C0 00 FE FE FE 26 26 26 3E
        .byte   $3C,$00,$00,$C0,$F0,$FE,$DE,$FE ; F3C8 3C 00 00 C0 F0 FE DE FE
        .byte   $F8,$E0,$80,$00,$06,$06,$06,$FE ; F3D0 F8 E0 80 00 06 06 06 FE
        .byte   $FE,$06,$06,$06,$00,$00,$F8,$FC ; F3D8 FE 06 06 06 00 00 F8 FC
        .byte   $8E,$06,$06,$06,$06,$8C,$8C,$00 ; F3E0 8E 06 06 06 06 8C 8C 00
        .byte   $00,$F8,$FC,$8E,$06,$06,$06,$8E ; F3E8 00 F8 FC 8E 06 06 06 8E
        .byte   $FC,$F8,$00,$00,$00,$00,$00,$FF ; F3F0 FC F8 00 00 00 00 00 FF
        .res    8, $00
LF400:  .res    8, $00
        .byte   $FF,$00,$00,$FF,$00,$00,$00,$03 ; F408 FF 00 00 FF 00 00 00 03
        .byte   $0F,$1F,$3F,$3F,$7F,$7F,$7F,$7F ; F410 0F 1F 3F 3F 7F 7F 7F 7F
        .byte   $7F,$3F,$1F,$2F,$33,$3E,$1F,$1F ; F418 7F 3F 1F 2F 33 3E 1F 1F
        .byte   $0F,$07,$07,$03,$01,$00,$00,$00 ; F420 0F 07 07 03 01 00 00 00
        .byte   $00,$00,$00,$00,$00,$00,$80,$C0 ; F428 00 00 00 00 00 00 80 C0
        .byte   $FF,$00,$00,$00,$00,$12,$13,$F3 ; F430 FF 00 00 00 00 12 13 F3
        .byte   $30,$10,$90,$80,$03,$83,$83,$00 ; F438 30 10 90 80 03 83 83 00
        .byte   $80,$83,$83,$83,$00,$00,$80,$80 ; F440 80 83 83 83 00 00 80 80
        .byte   $80,$80,$03,$83,$83,$80,$80,$80 ; F448 80 80 03 83 83 80 80 80
        .byte   $00,$83,$83,$82,$80,$80,$00,$03 ; F450 00 83 83 82 80 80 00 03
        .byte   $F3,$00,$80,$80,$00,$80,$80,$01 ; F458 F3 00 80 80 00 80 80 01
        .byte   $83,$83,$03,$83,$83,$01,$B1,$00 ; F460 83 83 03 83 83 01 B1 00
        .byte   $00,$80,$81,$83,$83,$03,$83,$83 ; F468 00 80 81 83 83 03 83 83
        .byte   $81,$80,$80,$00,$00,$00,$00,$FF ; F470 81 80 80 00 00 00 00 FF
        .res    16, $00
        .byte   $FF,$00,$00,$FF,$FF,$FE,$FC,$F0 ; F488 FF 00 00 FF FF FE FC F0
        .byte   $F0,$E0,$C0,$C0,$80,$80,$80,$00 ; F490 F0 E0 C0 C0 80 80 80 00
        .res    8, $00
        .byte   $00,$80,$80,$80,$C0,$E0,$E0,$F0 ; F4A0 00 80 80 80 C0 E0 E0 F0
        .byte   $F0,$F8,$FC,$FC,$FE,$FF,$FF,$FF ; F4A8 F0 F8 FC FC FE FF FF FF
        .byte   $FF,$00,$00,$00,$00,$00,$00,$1F ; F4B0 FF 00 00 00 00 00 00 1F
        .byte   $00,$00,$0F,$18,$10,$18,$0B,$00 ; F4B8 00 00 0F 18 10 18 0B 00
        .byte   $0F,$10,$10,$19,$0D,$00,$01,$00 ; F4C0 0F 10 10 19 0D 00 01 00
        .byte   $00,$1F,$00,$1F,$01,$00,$00,$1F ; F4C8 00 1F 00 1F 01 00 00 1F
        .byte   $00,$0F,$18,$10,$10,$1D,$07,$00 ; F4D0 00 0F 18 10 10 1D 07 00
        .byte   $1F,$00,$0D,$10,$10,$18,$0F,$00 ; F4D8 1F 00 0D 10 10 18 0F 00
        .byte   $6F,$58,$10,$58,$3F,$00,$1F,$00 ; F4E0 6F 58 10 58 3F 00 1F 00
        .byte   $07,$1B,$10,$10,$1B,$00,$09,$1B ; F4E8 07 1B 10 10 1B 00 09 1B
        .byte   $12,$1E,$0D,$00,$00,$00,$00,$FF ; F4F0 12 1E 0D 00 00 00 00 FF
        .res    8, $00
LF500:  .res    8, $00
        .byte   $3F,$40,$40,$47,$4F,$4F,$4F,$4F ; F508 3F 40 40 47 4F 4F 4F 4F
        .res    32, $4F
        .byte   $4F,$40,$40,$40,$40,$40,$40,$40 ; F530 4F 40 40 40 40 40 40 40
        .res    56, $40
        .byte   $40,$40,$40,$40,$40,$40,$40,$7F ; F570 40 40 40 40 40 40 40 7F
        .res    136, $00
Font8x8:.byte   $00,$7E,$81,$BD,$9D,$AD,$81,$7E ; F600 00 7E 81 BD 9D AD 81 7E
        .byte   $7E,$81,$95,$B1,$B1,$95,$81,$7E ; F608 7E 81 95 B1 B1 95 81 7E
        .byte   $7E,$FF,$EB,$CF,$CF,$EB,$FF,$7E ; F610 7E FF EB CF CF EB FF 7E
        .byte   $0E,$1F,$3F,$7E,$3F,$1F,$0E,$00 ; F618 0E 1F 3F 7E 3F 1F 0E 00
        .byte   $00,$08,$1C,$3E,$7F,$3E,$1C,$08 ; F620 00 08 1C 3E 7F 3E 1C 08
        .byte   $00,$38,$38,$9F,$FF,$9F,$38,$38 ; F628 00 38 38 9F FF 9F 38 38
        .byte   $10,$38,$BC,$FF,$BC,$38,$10,$00 ; F630 10 38 BC FF BC 38 10 00
        .byte   $00,$00,$18,$3C,$3C,$18,$00,$00 ; F638 00 00 18 3C 3C 18 00 00
        .byte   $FF,$FF,$E7,$C3,$C3,$E7,$FF,$FF ; F640 FF FF E7 C3 C3 E7 FF FF
        .byte   $00,$3C,$66,$42,$42,$66,$3C,$00 ; F648 00 3C 66 42 42 66 3C 00
        .byte   $FF,$C3,$99,$BD,$BD,$99,$C3,$FF ; F650 FF C3 99 BD BD 99 C3 FF
        .byte   $70,$F8,$88,$88,$FD,$7F,$07,$0F ; F658 70 F8 88 88 FD 7F 07 0F
        .byte   $00,$4E,$5F,$F1,$F1,$5F,$4E,$00 ; F660 00 4E 5F F1 F1 5F 4E 00
        .byte   $C0,$E0,$FF,$7F,$05,$05,$07,$07 ; F668 C0 E0 FF 7F 05 05 07 07
        .byte   $C0,$FF,$7F,$05,$05,$65,$7F,$3F ; F670 C0 FF 7F 05 05 65 7F 3F
        .byte   $5A,$5A,$3C,$E7,$E7,$3C,$5A,$5A ; F678 5A 5A 3C E7 E7 3C 5A 5A
        .byte   $7F,$3E,$3E,$1C,$1C,$08,$08,$00 ; F680 7F 3E 3E 1C 1C 08 08 00
        .byte   $08,$08,$1C,$1C,$3E,$3E,$7F,$00 ; F688 08 08 1C 1C 3E 3E 7F 00
        .byte   $00,$24,$66,$FF,$FF,$66,$24,$00 ; F690 00 24 66 FF FF 66 24 00
        .byte   $00,$5F,$5F,$00,$00,$5F,$5F,$00 ; F698 00 5F 5F 00 00 5F 5F 00
        .byte   $06,$0F,$09,$7F,$7F,$01,$7F,$7F ; F6A0 06 0F 09 7F 7F 01 7F 7F
        .byte   $40,$DA,$BF,$A5,$FD,$59,$03,$02 ; F6A8 40 DA BF A5 FD 59 03 02
        .byte   $00,$70,$70,$70,$70,$70,$70,$00 ; F6B0 00 70 70 70 70 70 70 00
        .byte   $80,$94,$B6,$FF,$FF,$B6,$94,$80 ; F6B8 80 94 B6 FF FF B6 94 80
        .byte   $00,$04,$06,$7F,$7F,$06,$04,$00 ; F6C0 00 04 06 7F 7F 06 04 00
        .byte   $00,$10,$30,$7F,$7F,$30,$10,$00 ; F6C8 00 10 30 7F 7F 30 10 00
        .byte   $08,$08,$08,$2A,$3E,$1C,$08,$00 ; F6D0 08 08 08 2A 3E 1C 08 00
        .byte   $08,$1C,$3E,$2A,$08,$08,$08,$00 ; F6D8 08 1C 3E 2A 08 08 08 00
        .byte   $3C,$3C,$20,$20,$20,$20,$20,$00 ; F6E0 3C 3C 20 20 20 20 20 00
        .byte   $08,$1C,$3E,$08,$08,$3E,$1C,$08 ; F6E8 08 1C 3E 08 08 3E 1C 08
        .byte   $30,$38,$3C,$3E,$3E,$3C,$38,$30 ; F6F0 30 38 3C 3E 3E 3C 38 30
        .byte   $06,$0E,$1E,$3E,$3E,$1E,$0E,$06 ; F6F8 06 0E 1E 3E 3E 1E 0E 06
        .res    8, $00
        .byte   $00,$06,$5F,$5F,$06,$00,$00,$00 ; F708 00 06 5F 5F 06 00 00 00
        .byte   $00,$07,$07,$00,$07,$07,$00,$00 ; F710 00 07 07 00 07 07 00 00
        .byte   $14,$7F,$7F,$14,$7F,$7F,$14,$00 ; F718 14 7F 7F 14 7F 7F 14 00
        .byte   $00,$24,$2E,$6B,$6B,$3A,$12,$00 ; F720 00 24 2E 6B 6B 3A 12 00
        .byte   $00,$46,$66,$30,$18,$0C,$66,$62 ; F728 00 46 66 30 18 0C 66 62
        .byte   $00,$30,$7A,$4F,$5D,$37,$7A,$48 ; F730 00 30 7A 4F 5D 37 7A 48
        .byte   $00,$04,$07,$03,$00,$00,$00,$00 ; F738 00 04 07 03 00 00 00 00
        .byte   $00,$00,$1C,$3E,$63,$41,$00,$00 ; F740 00 00 1C 3E 63 41 00 00
        .byte   $00,$00,$41,$63,$3E,$1C,$00,$00 ; F748 00 00 41 63 3E 1C 00 00
        .byte   $08,$2A,$3E,$1C,$1C,$3E,$2A,$08 ; F750 08 2A 3E 1C 1C 3E 2A 08
        .byte   $08,$08,$3E,$3E,$08,$08,$00,$00 ; F758 08 08 3E 3E 08 08 00 00
        .byte   $00,$00,$80,$E0,$60,$00,$00,$00 ; F760 00 00 80 E0 60 00 00 00
        .byte   $00,$08,$08,$08,$08,$08,$08,$00 ; F768 00 08 08 08 08 08 08 00
        .byte   $00,$00,$00,$60,$60,$00,$00,$00 ; F770 00 00 00 60 60 00 00 00
        .byte   $00,$60,$30,$18,$0C,$06,$03,$01 ; F778 00 60 30 18 0C 06 03 01
        .byte   $00,$3E,$7F,$41,$49,$41,$7F,$3E ; F780 00 3E 7F 41 49 41 7F 3E
        .byte   $00,$44,$42,$7F,$7F,$40,$40,$00 ; F788 00 44 42 7F 7F 40 40 00
        .byte   $00,$62,$73,$59,$49,$6F,$66,$00 ; F790 00 62 73 59 49 6F 66 00
        .byte   $00,$22,$63,$49,$49,$7F,$36,$00 ; F798 00 22 63 49 49 7F 36 00
        .byte   $00,$18,$1C,$16,$53,$7F,$7F,$50 ; F7A0 00 18 1C 16 53 7F 7F 50
        .byte   $00,$27,$67,$45,$45,$7D,$39,$00 ; F7A8 00 27 67 45 45 7D 39 00
        .byte   $00,$3C,$7E,$4B,$49,$79,$30,$00 ; F7B0 00 3C 7E 4B 49 79 30 00
        .byte   $00,$03,$03,$71,$79,$0F,$07,$00 ; F7B8 00 03 03 71 79 0F 07 00
        .byte   $00,$36,$7F,$49,$49,$7F,$36,$00 ; F7C0 00 36 7F 49 49 7F 36 00
        .byte   $00,$06,$4F,$49,$69,$3F,$1E,$00 ; F7C8 00 06 4F 49 69 3F 1E 00
        .byte   $00,$00,$00,$66,$66,$00,$00,$00 ; F7D0 00 00 00 66 66 00 00 00
        .byte   $00,$00,$80,$E6,$66,$00,$00,$00 ; F7D8 00 00 80 E6 66 00 00 00
        .byte   $00,$08,$1C,$36,$63,$41,$00,$00 ; F7E0 00 08 1C 36 63 41 00 00
        .byte   $00,$24,$24,$24,$24,$24,$24,$00 ; F7E8 00 24 24 24 24 24 24 00
        .byte   $00,$00,$41,$63,$36,$1C,$08,$00 ; F7F0 00 00 41 63 36 1C 08 00
        .byte   $00,$02,$03,$51,$59,$0F,$06,$00 ; F7F8 00 02 03 51 59 0F 06 00
        .byte   $00,$3E,$7F,$41,$5D,$55,$57,$1E ; F800 00 3E 7F 41 5D 55 57 1E
        .byte   $00,$7C,$7E,$13,$13,$7E,$7C,$00 ; F808 00 7C 7E 13 13 7E 7C 00
        .byte   $00,$41,$7F,$7F,$49,$49,$7F,$36 ; F810 00 41 7F 7F 49 49 7F 36
        .byte   $00,$1C,$3E,$63,$41,$41,$63,$22 ; F818 00 1C 3E 63 41 41 63 22
        .byte   $00,$41,$7F,$7F,$41,$63,$3E,$1C ; F820 00 41 7F 7F 41 63 3E 1C
        .byte   $00,$41,$7F,$7F,$49,$5D,$41,$63 ; F828 00 41 7F 7F 49 5D 41 63
        .byte   $00,$41,$7F,$7F,$49,$1D,$01,$03 ; F830 00 41 7F 7F 49 1D 01 03
        .byte   $00,$1C,$3E,$63,$41,$51,$73,$72 ; F838 00 1C 3E 63 41 51 73 72
        .byte   $00,$7F,$7F,$08,$08,$7F,$7F,$00 ; F840 00 7F 7F 08 08 7F 7F 00
        .byte   $00,$00,$41,$7F,$7F,$41,$00,$00 ; F848 00 00 41 7F 7F 41 00 00
        .byte   $00,$30,$70,$40,$41,$7F,$3F,$01 ; F850 00 30 70 40 41 7F 3F 01
        .byte   $00,$41,$7F,$7F,$08,$1C,$77,$63 ; F858 00 41 7F 7F 08 1C 77 63
        .byte   $00,$41,$7F,$7F,$41,$40,$60,$70 ; F860 00 41 7F 7F 41 40 60 70
        .byte   $00,$7F,$7F,$0E,$1C,$0E,$7F,$7F ; F868 00 7F 7F 0E 1C 0E 7F 7F
        .byte   $00,$7F,$7F,$06,$0C,$18,$7F,$7F ; F870 00 7F 7F 06 0C 18 7F 7F
        .byte   $00,$3E,$7F,$41,$41,$41,$7F,$3E ; F878 00 3E 7F 41 41 41 7F 3E
        .byte   $00,$41,$7F,$7F,$49,$09,$0F,$06 ; F880 00 41 7F 7F 49 09 0F 06
        .byte   $00,$1E,$3F,$21,$71,$7F,$5E,$00 ; F888 00 1E 3F 21 71 7F 5E 00
        .byte   $00,$41,$7F,$7F,$09,$19,$7F,$66 ; F890 00 41 7F 7F 09 19 7F 66
        .byte   $00,$22,$67,$4D,$59,$73,$22,$00 ; F898 00 22 67 4D 59 73 22 00
        .byte   $00,$03,$41,$7F,$7F,$41,$03,$00 ; F8A0 00 03 41 7F 7F 41 03 00
        .byte   $00,$7F,$7F,$40,$40,$7F,$7F,$00 ; F8A8 00 7F 7F 40 40 7F 7F 00
        .byte   $00,$1F,$3F,$60,$60,$3F,$1F,$00 ; F8B0 00 1F 3F 60 60 3F 1F 00
        .byte   $00,$7F,$7F,$30,$18,$30,$7F,$7F ; F8B8 00 7F 7F 30 18 30 7F 7F
        .byte   $00,$43,$67,$3C,$18,$3C,$67,$43 ; F8C0 00 43 67 3C 18 3C 67 43
        .byte   $00,$07,$4F,$78,$78,$4F,$07,$00 ; F8C8 00 07 4F 78 78 4F 07 00
        .byte   $00,$47,$63,$71,$59,$4D,$67,$73 ; F8D0 00 47 63 71 59 4D 67 73
        .byte   $00,$00,$7F,$7F,$41,$41,$00,$00 ; F8D8 00 00 7F 7F 41 41 00 00
        .byte   $00,$01,$03,$06,$0C,$18,$30,$60 ; F8E0 00 01 03 06 0C 18 30 60
        .byte   $00,$00,$41,$41,$7F,$7F,$00,$00 ; F8E8 00 00 41 41 7F 7F 00 00
        .byte   $00,$08,$0C,$06,$03,$06,$0C,$08 ; F8F0 00 08 0C 06 03 06 0C 08
        .res    8, $80
        .byte   $00,$00,$00,$03,$07,$04,$00,$00 ; F900 00 00 00 03 07 04 00 00
        .byte   $00,$20,$74,$54,$54,$3C,$78,$40 ; F908 00 20 74 54 54 3C 78 40
        .byte   $00,$41,$7F,$3F,$44,$44,$7C,$38 ; F910 00 41 7F 3F 44 44 7C 38
        .byte   $00,$38,$7C,$44,$44,$6C,$28,$00 ; F918 00 38 7C 44 44 6C 28 00
        .byte   $00,$38,$7C,$44,$45,$3F,$7F,$40 ; F920 00 38 7C 44 45 3F 7F 40
        .byte   $00,$38,$7C,$54,$54,$5C,$18,$00 ; F928 00 38 7C 54 54 5C 18 00
        .byte   $00,$48,$7E,$7F,$49,$03,$02,$00 ; F930 00 48 7E 7F 49 03 02 00
        .byte   $00,$98,$BC,$A4,$A4,$F8,$7C,$04 ; F938 00 98 BC A4 A4 F8 7C 04
        .byte   $00,$41,$7F,$7F,$08,$04,$7C,$78 ; F940 00 41 7F 7F 08 04 7C 78
        .byte   $00,$00,$44,$7D,$7D,$40,$00,$00 ; F948 00 00 44 7D 7D 40 00 00
        .byte   $00,$60,$E0,$80,$80,$FD,$7D,$00 ; F950 00 60 E0 80 80 FD 7D 00
        .byte   $00,$41,$7F,$7F,$10,$38,$6C,$44 ; F958 00 41 7F 7F 10 38 6C 44
        .byte   $00,$00,$41,$7F,$7F,$40,$00,$00 ; F960 00 00 41 7F 7F 40 00 00
        .byte   $00,$7C,$7C,$18,$38,$1C,$7C,$78 ; F968 00 7C 7C 18 38 1C 7C 78
        .byte   $00,$7C,$7C,$04,$04,$7C,$78,$00 ; F970 00 7C 7C 04 04 7C 78 00
        .byte   $00,$38,$7C,$44,$44,$7C,$38,$00 ; F978 00 38 7C 44 44 7C 38 00
        .byte   $00,$84,$FC,$F8,$A4,$24,$3C,$18 ; F980 00 84 FC F8 A4 24 3C 18
        .byte   $00,$18,$3C,$24,$A4,$F8,$FC,$84 ; F988 00 18 3C 24 A4 F8 FC 84
        .byte   $00,$44,$7C,$78,$4C,$04,$1C,$18 ; F990 00 44 7C 78 4C 04 1C 18
        .byte   $00,$48,$5C,$54,$54,$74,$24,$00 ; F998 00 48 5C 54 54 74 24 00
        .byte   $00,$00,$04,$3E,$7F,$44,$24,$00 ; F9A0 00 00 04 3E 7F 44 24 00
        .byte   $00,$3C,$7C,$40,$40,$3C,$7C,$40 ; F9A8 00 3C 7C 40 40 3C 7C 40
        .byte   $00,$1C,$3C,$60,$60,$3C,$1C,$00 ; F9B0 00 1C 3C 60 60 3C 1C 00
        .byte   $00,$3C,$7C,$70,$38,$70,$7C,$3C ; F9B8 00 3C 7C 70 38 70 7C 3C
        .byte   $00,$44,$6C,$38,$10,$38,$6C,$44 ; F9C0 00 44 6C 38 10 38 6C 44
        .byte   $00,$9C,$BC,$A0,$A0,$FC,$7C,$00 ; F9C8 00 9C BC A0 A0 FC 7C 00
        .byte   $00,$4C,$64,$74,$5C,$4C,$64,$00 ; F9D0 00 4C 64 74 5C 4C 64 00
        .byte   $00,$08,$08,$3E,$77,$41,$41,$00 ; F9D8 00 08 08 3E 77 41 41 00
        .byte   $00,$00,$00,$00,$77,$77,$00,$00 ; F9E0 00 00 00 00 77 77 00 00
        .byte   $00,$41,$41,$77,$3E,$08,$08,$00 ; F9E8 00 41 41 77 3E 08 08 00
        .byte   $00,$02,$03,$01,$03,$02,$03,$01 ; F9F0 00 02 03 01 03 02 03 01
        .byte   $00,$70,$78,$4C,$46,$4C,$78,$70 ; F9F8 00 70 78 4C 46 4C 78 70
        .byte   $00,$0E,$9F,$91,$B1,$FB,$4A,$00 ; FA00 00 0E 9F 91 B1 FB 4A 00
        .byte   $00,$3A,$7A,$40,$40,$7A,$7A,$40 ; FA08 00 3A 7A 40 40 7A 7A 40
        .byte   $38,$7C,$54,$55,$5D,$19,$00,$00 ; FA10 38 7C 54 55 5D 19 00 00
        .byte   $02,$23,$75,$55,$55,$7D,$7B,$42 ; FA18 02 23 75 55 55 7D 7B 42
        .byte   $00,$21,$75,$54,$54,$7D,$79,$40 ; FA20 00 21 75 54 54 7D 79 40
        .byte   $00,$21,$75,$55,$54,$7C,$78,$40 ; FA28 00 21 75 55 54 7C 78 40
        .byte   $00,$20,$74,$57,$57,$7C,$78,$40 ; FA30 00 20 74 57 57 7C 78 40
        .byte   $00,$18,$3C,$A4,$A4,$E4,$40,$00 ; FA38 00 18 3C A4 A4 E4 40 00
        .byte   $02,$3B,$7D,$55,$55,$5D,$1B,$02 ; FA40 02 3B 7D 55 55 5D 1B 02
        .byte   $39,$7D,$54,$54,$5D,$19,$00,$00 ; FA48 39 7D 54 54 5D 19 00 00
        .byte   $00,$39,$7D,$55,$54,$5C,$18,$00 ; FA50 00 39 7D 55 54 5C 18 00
        .byte   $00,$01,$45,$7C,$7C,$41,$01,$00 ; FA58 00 01 45 7C 7C 41 01 00
        .byte   $00,$02,$03,$45,$7D,$7D,$43,$02 ; FA60 00 02 03 45 7D 7D 43 02
        .byte   $00,$01,$45,$7D,$7C,$40,$00,$00 ; FA68 00 01 45 7D 7C 40 00 00
        .byte   $00,$79,$7D,$16,$12,$16,$7D,$79 ; FA70 00 79 7D 16 12 16 7D 79
        .byte   $00,$78,$7C,$27,$27,$7C,$78,$00 ; FA78 00 78 7C 27 27 7C 78 00
        .byte   $44,$7C,$7C,$55,$55,$45,$00,$00 ; FA80 44 7C 7C 55 55 45 00 00
        .byte   $20,$74,$54,$54,$7C,$7C,$54,$54 ; FA88 20 74 54 54 7C 7C 54 54
        .byte   $00,$7C,$7E,$0B,$09,$7F,$7F,$49 ; FA90 00 7C 7E 0B 09 7F 7F 49
        .byte   $00,$32,$7B,$49,$49,$7B,$32,$00 ; FA98 00 32 7B 49 49 7B 32 00
        .byte   $00,$32,$7A,$48,$48,$7A,$32,$00 ; FAA0 00 32 7A 48 48 7A 32 00
        .byte   $00,$32,$7A,$4A,$48,$78,$30,$00 ; FAA8 00 32 7A 4A 48 78 30 00
        .byte   $00,$3A,$7B,$41,$41,$7B,$7A,$40 ; FAB0 00 3A 7B 41 41 7B 7A 40
        .byte   $00,$3A,$7A,$42,$40,$78,$78,$40 ; FAB8 00 3A 7A 42 40 78 78 40
        .byte   $9A,$BA,$A0,$A0,$FA,$7A,$00,$00 ; FAC0 9A BA A0 A0 FA 7A 00 00
        .byte   $01,$19,$3C,$66,$66,$3C,$19,$01 ; FAC8 01 19 3C 66 66 3C 19 01
        .byte   $00,$3D,$7D,$40,$40,$7D,$3D,$00 ; FAD0 00 3D 7D 40 40 7D 3D 00
        .byte   $00,$38,$7C,$64,$54,$4C,$7C,$38 ; FAD8 00 38 7C 64 54 4C 7C 38
        .byte   $00,$68,$7E,$7F,$49,$43,$66,$20 ; FAE0 00 68 7E 7F 49 43 66 20
        .byte   $00,$3E,$7F,$51,$49,$45,$7F,$3E ; FAE8 00 3E 7F 51 49 45 7F 3E
        .byte   $FF,$FF,$09,$09,$2F,$F6,$F8,$A0 ; FAF0 FF FF 09 09 2F F6 F8 A0
        .byte   $40,$C0,$88,$FE,$7F,$09,$03,$02 ; FAF8 40 C0 88 FE 7F 09 03 02
        .byte   $00,$20,$74,$54,$55,$7D,$79,$40 ; FB00 00 20 74 54 55 7D 79 40
        .byte   $00,$00,$44,$7D,$7D,$41,$00,$00 ; FB08 00 00 44 7D 7D 41 00 00
        .byte   $00,$30,$78,$48,$4A,$7A,$32,$00 ; FB10 00 30 78 48 4A 7A 32 00
        .byte   $00,$38,$78,$40,$42,$7A,$7A,$40 ; FB18 00 38 78 40 42 7A 7A 40
        .byte   $00,$7A,$7A,$0A,$0A,$7A,$70,$00 ; FB20 00 7A 7A 0A 0A 7A 70 00
        .byte   $00,$7D,$7D,$19,$31,$7D,$7D,$00 ; FB28 00 7D 7D 19 31 7D 7D 00
        .byte   $00,$00,$26,$2F,$29,$2F,$2F,$28 ; FB30 00 00 26 2F 29 2F 2F 28
        .byte   $00,$00,$26,$2F,$29,$2F,$26,$00 ; FB38 00 00 26 2F 29 2F 26 00
        .byte   $00,$30,$78,$4D,$45,$60,$20,$00 ; FB40 00 30 78 4D 45 60 20 00
        .byte   $00,$38,$38,$08,$08,$08,$08,$00 ; FB48 00 38 38 08 08 08 08 00
        .byte   $08,$08,$08,$08,$38,$38,$00,$00 ; FB50 08 08 08 08 38 38 00 00
        .byte   $4F,$6F,$30,$18,$CC,$EE,$BB,$91 ; FB58 4F 6F 30 18 CC EE BB 91
        .byte   $4F,$6F,$30,$18,$6C,$76,$FB,$F9 ; FB60 4F 6F 30 18 6C 76 FB F9
        .byte   $00,$00,$00,$7B,$7B,$00,$00,$00 ; FB68 00 00 00 7B 7B 00 00 00
        .byte   $08,$1C,$36,$22,$08,$1C,$36,$22 ; FB70 08 1C 36 22 08 1C 36 22
        .byte   $22,$36,$1C,$08,$22,$36,$1C,$08 ; FB78 22 36 1C 08 22 36 1C 08
        .byte   $AA,$00,$55,$00,$AA,$00,$55,$00 ; FB80 AA 00 55 00 AA 00 55 00
        .byte   $AA,$55,$AA,$55,$AA,$55,$AA,$55 ; FB88 AA 55 AA 55 AA 55 AA 55
        .byte   $DD,$FF,$AA,$77,$DD,$AA,$FF,$77 ; FB90 DD FF AA 77 DD AA FF 77
        .byte   $00,$00,$00,$FF,$FF,$00,$00,$00 ; FB98 00 00 00 FF FF 00 00 00
        .byte   $10,$10,$10,$FF,$FF,$00,$00,$00 ; FBA0 10 10 10 FF FF 00 00 00
        .byte   $14,$14,$14,$FF,$FF,$00,$00,$00 ; FBA8 14 14 14 FF FF 00 00 00
        .byte   $10,$10,$FF,$FF,$00,$FF,$FF,$00 ; FBB0 10 10 FF FF 00 FF FF 00
        .byte   $10,$10,$F0,$F0,$10,$F0,$F0,$00 ; FBB8 10 10 F0 F0 10 F0 F0 00
        .byte   $14,$14,$14,$FC,$FC,$00,$00,$00 ; FBC0 14 14 14 FC FC 00 00 00
        .byte   $14,$14,$F7,$F7,$00,$FF,$FF,$00 ; FBC8 14 14 F7 F7 00 FF FF 00
        .byte   $00,$00,$FF,$FF,$00,$FF,$FF,$00 ; FBD0 00 00 FF FF 00 FF FF 00
        .byte   $14,$14,$F4,$F4,$04,$FC,$FC,$00 ; FBD8 14 14 F4 F4 04 FC FC 00
        .byte   $14,$14,$17,$17,$10,$1F,$1F,$00 ; FBE0 14 14 17 17 10 1F 1F 00
        .byte   $10,$10,$1F,$1F,$10,$1F,$1F,$00 ; FBE8 10 10 1F 1F 10 1F 1F 00
        .byte   $14,$14,$14,$1F,$1F,$00,$00,$00 ; FBF0 14 14 14 1F 1F 00 00 00
        .byte   $10,$10,$10,$F0,$F0,$00,$00,$00 ; FBF8 10 10 10 F0 F0 00 00 00
        .byte   $00,$00,$00,$1F,$1F,$10,$10,$10 ; FC00 00 00 00 1F 1F 10 10 10
        .byte   $10,$10,$10,$1F,$1F,$10,$10,$10 ; FC08 10 10 10 1F 1F 10 10 10
        .byte   $10,$10,$10,$F0,$F0,$10,$10,$10 ; FC10 10 10 10 F0 F0 10 10 10
        .byte   $00,$00,$00,$FF,$FF,$10,$10,$10 ; FC18 00 00 00 FF FF 10 10 10
        .res    8, $10
        .byte   $10,$10,$10,$FF,$FF,$10,$10,$10 ; FC28 10 10 10 FF FF 10 10 10
        .byte   $00,$00,$00,$FF,$FF,$14,$14,$14 ; FC30 00 00 00 FF FF 14 14 14
        .byte   $00,$00,$FF,$FF,$00,$FF,$FF,$10 ; FC38 00 00 FF FF 00 FF FF 10
        .byte   $00,$00,$1F,$1F,$10,$17,$17,$14 ; FC40 00 00 1F 1F 10 17 17 14
        .byte   $00,$00,$FC,$FC,$04,$F4,$F4,$14 ; FC48 00 00 FC FC 04 F4 F4 14
        .byte   $14,$14,$17,$17,$10,$17,$17,$14 ; FC50 14 14 17 17 10 17 17 14
        .byte   $14,$14,$F4,$F4,$04,$F4,$F4,$14 ; FC58 14 14 F4 F4 04 F4 F4 14
        .byte   $00,$00,$FF,$FF,$00,$F7,$F7,$14 ; FC60 00 00 FF FF 00 F7 F7 14
        .res    8, $14
        .byte   $14,$14,$F7,$F7,$00,$F7,$F7,$14 ; FC70 14 14 F7 F7 00 F7 F7 14
        .byte   $14,$14,$14,$17,$17,$14,$14,$14 ; FC78 14 14 14 17 17 14 14 14
        .byte   $10,$10,$1F,$1F,$10,$1F,$1F,$10 ; FC80 10 10 1F 1F 10 1F 1F 10
        .byte   $14,$14,$14,$F4,$F4,$14,$14,$14 ; FC88 14 14 14 F4 F4 14 14 14
        .byte   $10,$10,$F0,$F0,$10,$F0,$F0,$10 ; FC90 10 10 F0 F0 10 F0 F0 10
        .byte   $00,$00,$1F,$1F,$10,$1F,$1F,$10 ; FC98 00 00 1F 1F 10 1F 1F 10
        .byte   $00,$00,$00,$1F,$1F,$14,$14,$14 ; FCA0 00 00 00 1F 1F 14 14 14
        .byte   $00,$00,$00,$FC,$FC,$14,$14,$14 ; FCA8 00 00 00 FC FC 14 14 14
        .byte   $00,$00,$F0,$F0,$10,$F0,$F0,$10 ; FCB0 00 00 F0 F0 10 F0 F0 10
        .byte   $10,$10,$FF,$FF,$10,$FF,$FF,$10 ; FCB8 10 10 FF FF 10 FF FF 10
        .byte   $14,$14,$14,$FF,$FF,$14,$14,$14 ; FCC0 14 14 14 FF FF 14 14 14
        .byte   $10,$10,$10,$1F,$1F,$00,$00,$00 ; FCC8 10 10 10 1F 1F 00 00 00
        .byte   $00,$00,$00,$F0,$F0,$10,$10,$10 ; FCD0 00 00 00 F0 F0 10 10 10
        .res    8, $FF
        .res    8, $F0
        .byte   $FF,$FF,$FF,$FF,$00,$00,$00,$00 ; FCE8 FF FF FF FF 00 00 00 00
        .byte   $00,$00,$00,$00,$FF,$FF,$FF,$FF ; FCF0 00 00 00 00 FF FF FF FF
        .res    8, $0F
        .byte   $00,$38,$7C,$44,$6C,$38,$6C,$44 ; FD00 00 38 7C 44 6C 38 6C 44
        .byte   $00,$FC,$FE,$2A,$2A,$3E,$14,$00 ; FD08 00 FC FE 2A 2A 3E 14 00
        .byte   $00,$7E,$7E,$02,$02,$06,$06,$00 ; FD10 00 7E 7E 02 02 06 06 00
        .byte   $00,$02,$7E,$7E,$02,$7E,$7E,$02 ; FD18 00 02 7E 7E 02 7E 7E 02
        .byte   $00,$63,$77,$5D,$49,$63,$63,$00 ; FD20 00 63 77 5D 49 63 63 00
        .byte   $00,$38,$7C,$44,$7C,$3C,$04,$04 ; FD28 00 38 7C 44 7C 3C 04 04
        .byte   $00,$80,$FE,$7E,$20,$20,$3E,$1E ; FD30 00 80 FE 7E 20 20 3E 1E
        .byte   $00,$04,$06,$02,$7E,$7C,$06,$02 ; FD38 00 04 06 02 7E 7C 06 02
        .byte   $00,$99,$BD,$E7,$E7,$BD,$99,$00 ; FD40 00 99 BD E7 E7 BD 99 00
        .byte   $00,$1C,$3E,$6B,$49,$6B,$3E,$1C ; FD48 00 1C 3E 6B 49 6B 3E 1C
        .byte   $00,$4C,$7E,$73,$01,$73,$7E,$4C ; FD50 00 4C 7E 73 01 73 7E 4C
        .byte   $00,$30,$78,$4A,$4F,$7D,$39,$00 ; FD58 00 30 78 4A 4F 7D 39 00
        .byte   $18,$3C,$24,$3C,$3C,$24,$3C,$18 ; FD60 18 3C 24 3C 3C 24 3C 18
        .byte   $98,$FC,$64,$3C,$3E,$27,$3D,$18 ; FD68 98 FC 64 3C 3E 27 3D 18
        .byte   $00,$1C,$3E,$6B,$49,$49,$00,$00 ; FD70 00 1C 3E 6B 49 49 00 00
        .byte   $00,$7E,$7F,$01,$01,$7F,$7E,$00 ; FD78 00 7E 7F 01 01 7F 7E 00
        .byte   $00,$2A,$2A,$2A,$2A,$2A,$2A,$00 ; FD80 00 2A 2A 2A 2A 2A 2A 00
        .byte   $00,$44,$44,$5F,$5F,$44,$44,$00 ; FD88 00 44 44 5F 5F 44 44 00
        .byte   $00,$40,$51,$5B,$4E,$44,$40,$00 ; FD90 00 40 51 5B 4E 44 40 00
        .byte   $00,$40,$44,$4E,$5B,$51,$40,$00 ; FD98 00 40 44 4E 5B 51 40 00
        .byte   $00,$00,$00,$FE,$FF,$01,$07,$06 ; FDA0 00 00 00 FE FF 01 07 06
        .byte   $60,$E0,$80,$FF,$7F,$00,$00,$00 ; FDA8 60 E0 80 FF 7F 00 00 00
        .byte   $00,$08,$08,$6B,$6B,$08,$08,$00 ; FDB0 00 08 08 6B 6B 08 08 00
        .byte   $00,$24,$36,$12,$36,$24,$36,$12 ; FDB8 00 24 36 12 36 24 36 12
        .byte   $00,$00,$06,$0F,$09,$0F,$06,$00 ; FDC0 00 00 06 0F 09 0F 06 00
        .byte   $00,$00,$00,$00,$18,$18,$00,$00 ; FDC8 00 00 00 00 18 18 00 00
        .byte   $00,$00,$00,$10,$10,$00,$00,$00 ; FDD0 00 00 00 10 10 00 00 00
        .byte   $10,$30,$70,$C0,$FF,$FF,$01,$01 ; FDD8 10 30 70 C0 FF FF 01 01
        .byte   $00,$1F,$1F,$01,$1F,$1E,$00,$00 ; FDE0 00 1F 1F 01 1F 1E 00 00
        .byte   $00,$19,$1D,$17,$12,$00,$00,$00 ; FDE8 00 19 1D 17 12 00 00 00
        .byte   $00,$00,$3C,$3C,$3C,$3C,$00,$00 ; FDF0 00 00 3C 3C 3C 3C 00 00
        .byte   $00,$3E,$41,$5D,$55,$55,$41,$3E ; FDF8 00 3E 41 5D 55 55 41 3E
; ----------------------------------------------------------------------------
MonMsgs:.byte   $12,$0D                         ; FE00 12 0D
        .byte   "?Syntax Error"                 ; FE02 3F 53 79 6E 74 61 78 20
                                                ; FE0A 45 72 72 6F 72
        .byte   $12,$0D                         ; FE0F 12 0D
        .byte   "#"                             ; FE11 23
        .byte   $FF,$FF,$12                     ; FE12 FF FF 12
        .byte   "PC    SR  AC"                  ; FE15 50 43 20 20 20 20 53 52
                                                ; FE1D 20 20 41 43
        .byte   $12,$0D                         ; FE21 12 0D
        .byte   "#"                             ; FE23 23
        .byte   $FF,$FF,$FF,$FF,$12             ; FE24 FF FF FF FF 12
        .byte   "XR  YR  SP"                    ; FE29 58 52 20 20 59 52 20 20
                                                ; FE31 53 50
        .byte   $12,$0D                         ; FE33 12 0D
        .byte   "#"                             ; FE35 23
        .byte   $12,$0D                         ; FE36 12 0D
        .byte   "?Command Unknown"              ; FE38 3F 43 6F 6D 6D 61 6E 64
                                                ; FE40 20 55 6E 6B 6E 6F 77 6E
        .byte   $12                             ; FE48 12
        .byte   "#"                             ; FE49 23
        .byte   $FF                             ; FE4A FF
        .byte   "WDC Mon V2.0.4.3#"             ; FE4B 57 44 43 20 4D 6F 6E 20
                                                ; FE53 56 32 2E 30 2E 34 2E 33
                                                ; FE5B 23
        .byte   $FF,$FF,$FF,$FF,$12             ; FE5C FF FF FF FF 12
        .byte   ">>>EB50 Menu<<<"               ; FE61 3E 3E 3E 45 42 35 30 20
                                                ; FE69 4D 65 6E 75 3C 3C 3C
        .byte   $12,$0D,$0D                     ; FE70 12 0D 0D
        .byte   "F1 - About    "                ; FE73 46 31 20 2D 20 41 62 6F
                                                ; FE7B 75 74 20 20 20 20
        .byte   $0D                             ; FE81 0D
        .byte   "F2 - Mem Test "                ; FE82 46 32 20 2D 20 4D 65 6D
                                                ; FE8A 20 54 65 73 74 20
        .byte   $0D                             ; FE90 0D
        .byte   "F3 - ASC Test "                ; FE91 46 33 20 2D 20 41 53 43
                                                ; FE99 20 54 65 73 74 20
        .byte   $0D                             ; FE9F 0D
        .byte   "F4 - WDC Mon  "                ; FEA0 46 34 20 2D 20 57 44 43
                                                ; FEA8 20 4D 6F 6E 20 20
        .byte   $0D                             ; FEAE 0D
        .byte   "F5 - Backlite "                ; FEAF 46 35 20 2D 20 42 61 63
                                                ; FEB7 6B 6C 69 74 65 20
        .byte   $0D                             ; FEBD 0D
        .byte   "#"                             ; FEBE 23
; ----------------------------------------------------------------------------
        .res    49, $FF
; ----------------------------------------------------------------------------
MenuMsgs:
        .byte   $12                             ; FEF0 12
        .byte   ">>>EB50 Menu<<<"               ; FEF1 3E 3E 3E 45 42 35 30 20
                                                ; FEF9 4D 65 6E 75 3C 3C 3C
        .byte   $12,$0D,$0D                     ; FF00 12 0D 0D
        .byte   "F6 - Sound Test"               ; FF03 46 36 20 2D 20 53 6F 75
                                                ; FF0B 6E 64 20 54 65 73 74
        .byte   $0D                             ; FF12 0D
        .byte   "F7 - Mini Mon  "               ; FF13 46 37 20 2D 20 4D 69 6E
                                                ; FF1B 69 20 4D 6F 6E 20 20
        .byte   $0D                             ; FF22 0D
        .byte   "F8 -           "               ; FF23 46 38 20 2D 20 20 20 20
                                                ; FF2B 20 20 20 20 20 20 20
        .byte   $0D                             ; FF32 0D
        .byte   "F9 -           "               ; FF33 46 39 20 2D 20 20 20 20
                                                ; FF3B 20 20 20 20 20 20 20
        .byte   $0D                             ; FF42 0D
        .byte   "F10 -          "               ; FF43 46 31 30 20 2D 20 20 20
                                                ; FF4B 20 20 20 20 20 20 20
        .byte   $0D                             ; FF52 0D
        .byte   "#"                             ; FF53 23
; ----------------------------------------------------------------------------
        .res    44, $FF
; ----------------------------------------------------------------------------
SysMsgs:.byte   "EB50 Ver 1.0"                  ; FF80 45 42 35 30 20 56 65 72
                                                ; FF88 20 31 2E 30
        .byte   $0D,$FF                         ; FF8C 0D FF
        .byte   "2010, 2011#"                   ; FF8E 32 30 31 30 2C 20 32 30
                                                ; FF96 31 31 23
        .res    7, $FF
        .byte   "Mem Test Failed Mem Test Passed"; FFA0 4D 65 6D 20 54 65 73 74
                                                ; FFA8 20 46 61 69 6C 65 64 20
                                                ; FFB0 4D 65 6D 20 54 65 73 74
                                                ; FFB8 20 50 61 73 73 65 64
        .byte   " Keyboard Error!"              ; FFBF 20 4B 65 79 62 6F 61 72
                                                ; FFC7 64 20 45 72 72 6F 72 21
        .byte   $0D                             ; FFCF 0D
        .byte   "Power off unit"                ; FFD0 50 6F 77 65 72 20 6F 66
                                                ; FFD8 66 20 75 6E 69 74
        .byte   $0D                             ; FFDE 0D
        .byte   "& check wires#"                ; FFDF 26 20 63 68 65 63 6B 20
                                                ; FFE7 77 69 72 65 73 23
        .res    13, $FF
; ----------------------------------------------------------------------------
VECTORS:.addr   NmiEntry                        ; FFFA 04 81
        .addr   Reset                           ; FFFC 00 E0
        .addr   IrqEntry                        ; FFFE 00 81
