; Required Notice: Copyright (c) 1992-2026 Christian Becker
; License: PolyForm Noncommercial License 1.0.0
;          https://polyformproject.org/licenses/noncommercial/1.0.0
;
; SEEKTEST - can a drive jump to any 256-byte block of an open file?
; Test for the viewer of DWX. It only reads, it never writes.
; Needs S3:SEEK.DAT: block n starts with n and ends with n XOR 55H.
; The ROM keeps the block number in the FCB: +30H = n AND 7FH,
; +31H = n / 128. The MEP takes all 8 bits from +30H. With +30H = n and
; +31H = n / 128 both read the same block.
#target bin
XFILE    equ $01DE
PRTANK   equ $0100
CLS      equ $0112
CRSRSET  equ $0115
KEYGET   equ $0166
BASPARES equ $0312
RESCA    equ $0253
DMA      equ $FC46
TICKS    equ $F156        ; half seconds, stops at 255
FCB      equ $F3C7
BUF      equ $F400
LASTBL   equ 140          ; last block of SEEK.DAT

#Code STEST,$D000-16
         defb $FF,$10,0,0,$10
         defw ENDE-START
         defb 0
         defw START
         defb 0
         defw START
         defb 0,0,$0F

START:   in a,($31)
         push af
         call CLS
         ld de,0
         call CRSRSET
         ld hl,BUF
         ld (DMA),hl
         ld hl,FCBINI
         ld de,FCB
         ld bc,FCBEND-FCBINI
         ldir
         ld a,1
         ld (FCB),a
         ld hl,TOPEN
         call PR
         ld c,$0F
         call FIL
         jr nz,ERROR
         ld hl,TOK
         call PR

         ld hl,TFWD       ; 1: forward, as every program reads
         call PR
         xor a
         ld (TICKS),a
         ld b,a
FWD:     call READ
         jr nz,ERROR
         inc b
         ld a,b
         cp LASTBL+1
         jr nz,FWD
         call TIME

         ld hl,TBACK      ; 2: backward, block number set
         call PR
         xor a
         ld (TICKS),a
         ld b,LASTBL
BACK:    call SEEK
         call READ
         jr nz,ERROR
         ld a,b
         dec b
         or a
         jr nz,BACK
         call TIME

         ld hl,TEND       ; 3: behind the end: must be refused
         call PR
         ld b,200
         call SEEK
         ld c,$14
         call FIL
         ld hl,TOK
         jr nz,DONE
         ld hl,TBAD
DONE:    call PR
         jr CLOSE

ERROR:   push af          ; block and status
         push bc
         ld hl,TERR
         call PR
         pop bc
         ld a,b
         call HEX
         ld a,"/"
         call PRTANK
         pop af
         call HEX
CLOSE:   xor a
         ld (FCB),a
         ld c,$10
         call FIL
         call KEYGET
         pop af
         out ($31),a
         call CLS
         call BASPARES
         jp RESCA

; read a block and compare it. In: B = block. NZ = wrong, A = status
READ:    ld a,b
         cpl
         ld (BUF),a       ; so that old data cannot pass
         ld (BUF+255),a
         ld c,$14
         call FIL
         ret nz
         ld a,(BUF)
         cp b
         ld a,$EE         ; EE = wrong block read
         ret nz
         ld a,b
         cp LASTBL
         ret z            ; the last block is a short one
         xor $55
         ld hl,BUF+255
         cp (hl)
         ld a,$EE
         ret

; set the block number. In: B
SEEK:    ld a,b           ; the MEP takes 8 bits, the ROM ignores bit 7
         ld (FCB+$30),a
         rlca
         and 1
         ld (FCB+$31),a
         xor a
         ld (FCB+$32),a
         ret

FIL:     push bc
         ld de,FCB
         call XFILE
         pop bc
         and a
         ret

; print the ticks as hexadecimal number
TIME:    ld a,(TICKS)
         push af
         ld hl,TOKT
         call PR
         pop af
         call HEX
         ld hl,TCR
         jp PR

PR:      ld a,(hl)        ; "|" = next line
         inc hl
         or a
         ret z
         push hl
         cp "|"
         jr nz,PR1
         ld hl,LINE
         inc (hl)
         ld e,(hl)
         ld d,0
         call CRSRSET
         jr PR2
PR1:     call PRTANK
PR2:     pop hl
         jr PR

HEX:     push af
         rrca
         rrca
         rrca
         rrca
         call HX1
         pop af
HX1:     and $0F
         cp 10
         jr c,HX2
         add a,7
HX2:     add a,"0"
         jp PRTANK

LINE:    defb 0
TOPEN:   defm "S3:SEEK.DAT ",0
TOK:     defm "OK",0
TFWD:    defm "|FORWARD  ",0
TBACK:   defm "BACKWARD ",0
TEND:    defm "BEHIND END ",0
TOKT:    defm "OK, TIME ",0
TCR:     defm "|",0
TBAD:    defm "NOT REFUSED",0
TERR:    defm "ERROR ",0
FCBINI:  defb 0
         defm "S3",0,0,0,0,0,0
FCBNAM:  defm "SEEK    DAT"
         defs $39-9-11
FCBEND:
ENDE:
