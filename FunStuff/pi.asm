; -----------------------------------------------------------------------------
;
; The goal of the challege is to compute pi to a high bit precision using
; simple arithmetic operations. The Bailey-Borwein-Plouffe formula is well
; suited to this task as its multiplication operations can be replaced with
; bit shift operations. For example Bellard's formula is faster, but requires
; multiply by ten which is more complicated.
;
; Described in C syntax k starts at 0 and iterates to the desired precision.
; pi = ((4/(8*k+1)) - (2/(8*k+4) - (1/(8*k+5) - (1/(8*k+6)) / 16^k + ...
;
; Here's a three iteration example with an error slightly more than 0.000005
;
; pi = (4/1 - 2/4 - 1/5 - 1/6)/1 +
;      (4/9 - 2/12 - 1/13 - 1/14)/16 +
;      (4/17 - 2/20 - 1/21 - 1/22)/256
;    = 3.14158739035
;
; It's also possible to use this forula with the spigot algorithm to find
; the Nth hexadecimal digit.
;
; See:
; https://en.wikipedia.org/wiki/Bailey%E2%80%93Borwein%E2%80%93Plouffe_formula
; https://en.wikipedia.org/wiki/Bellard%27s_formula
; https://en.wikipedia.org/wiki/Spigot_algorithm
;
; Martin Heermance <mheermance@gmail.com>
; -----------------------------------------------------------------------------

;
; Aliases
;

; Character set (ASCII)
.alias AscBS	$08	; backspace ASCII character
.alias AscCC	$03	; break (Control-C) ASCII character
.alias AscCR	$0D	; carriage return ASCII character
.alias AscDEL	$7F	; DEL ASCII character
.alias AscESC	$1B	; Escape ASCII character
.alias AscLF	$0A	; line feed ASCII character
.alias AscSP	$20	; space ASCII character

.alias RegSize	$04	; width of arithmetic registers in bytes
	
;
; Data segments
;
.data ZPDATA
.org $0080		; we'll need to use ZP addressing
.space strPtr	2	; pointer used for string processing
.space K	2	; 16 bit K counter allows for enough precision
.space ACC32	[RegSize]	; 32 bit "accumulator" for results

.data BSS
.org $0300		; page 3 is used for uninitialized data.

.text

;
; Macros
;
.macro incw
        inc _1
        bne _over
        inc _1+1
_over:
.macend

; loads a word from a constant.
.macro loadwi
	lda #<_2
	sta _1
	lda #>_2
	sta _1+1
.macend

; Prints a line feed.
.macro printcr
        lda #AscLF
        jsr _putch
.macend

.org $8000
.outfile "pi.rom"
.advance $8000

;
; Functions
;
main:
	jsr printWelcome
	brk

_welcome:
	.byte "Calculate pi using the Bailey-Borwein-Plouffe formula.",AscLF,0
printWelcome:
	`loadwi strPtr, _welcome
	jsr cputs
	rts

; pi = ((4/(8*k+1)) - (2/(8*k+4) - (1/(8*k+5) - (1/(8*k+6)) / 16^k + ...

; Calculates a single term
calc_term:
	rts

; Computes pi as a ratio of integers
pi:
.scope
	`loadwi K, $0000	; zero out k to begin computation.
_loop:
	bne _loop		; loop until remainder is zero.
	rts
.scend

; Arithmetic support routines.

; left shift software accumulator number of bits in hardware accumulator.
lshift32:
.scope
	and #%00011111
	beq _done         ; if it is zero, don't do anything
	tay
_while:	asl ACC32
	rol ACC32+1
	rol ACC32+2
	rol ACC32+3
	dey
	bne _while
_done:	rts
.scend

; right shift software accumulator number of bits in hardware accumulator.
rshift32:
.scope
	and #%00011111
	beq _done         ; if it is zero, don't do anything
	tay
_while:	lsr ACC32
	ror ACC32+1
	ror ACC32+2
	ror ACC32+3
	dey
	bne _while
_done:	rts
.scend

; cputs is like the MSDOS console I/O function. It prints a null terminated
; string to the console using _putch.
cputs:
.scope
_loop:	lda (strPtr)		; get the string via address from zero page
	beq _exit		; if it is a zero, we quit and leave
	jsr _putch		; if not, write one character
	`incw strPtr		; get the next byte
	jmp _loop
_exit:	rts
.scend

; conio functions unique to each platform.
.alias _py65_putc	$f001	; Definitions for the py65mon emulator
.alias _py65_getc	$f004

_getch:
.scope
*	lda _py65_getc
	beq -
	rts
.scend

_putch:
.scope
	sta _py65_putc
	rts
.scend

; Interrupt handler for RESET button, also boot sequence.
; Note: This doesn't count for the restricted instruction challenge as
; these steps are required to set the hardware to a known state.
.scope
resetv:
	sei		; diable interupts, until interupt vectors are set.
	cld		; clear decimal mode
	ldx #$FF	; reset stack pointer
	txs

	lda #$00	; clear all three registers
	tax
	tay

	pha		; clear all flags
	plp
	jmp main	; go to monitor or main program initialization.
.scend

; redirect the NMI interrupt vector here to be safe, but this 
; should never be reached for py65mon.
irqv:
nmiv:
panic:
	brk

; Interrupt vectors.
.advance $FFFA

.word nmiv    ; NMI vector 
.word resetv  ; RESET vector
.word irqv    ; IRQ vector
