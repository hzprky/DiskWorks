; ---------------------------------------------------
; * Module          df.asm
; * Purpose:        definitions for DWX
; *
; * Description:    ROM entry points, system variables, constants
; *                 and macros. Several are not used by DWX, they
; *                 are kept for other programs
; * Version:        27.6.0
; * Date:           2026-12-29
; * Changes:        2025-06-17: first version from the old project
; * Assembler:      ZASM 4.4
; * Author:         Christian Becker aka XianBild/XianSoft
; * Copyright:      1992-2026 Christian Becker
; * License:        PolyForm Noncommercial License 1.0.0
; *                 https://polyformproject.org/licenses/noncommercial/1.0.0
; ---------------------------------------------------
; Required Notice: Copyright (c) 1992-2026 Christian Becker
;
START    EQU $D000 ; start address of DWX
;
; -------------------------------------
; definitions and macros
; -------------------------------------
DBUFF     EQU $80D0 ; module memory, was the buffer of the disk copy
MSTACK    EQU $F9C0 ; machine stack
HEADERCV  EQU $F21D ; header for receive
HEADRSND  EQU $FB60 ; header for send
XX        EQU $FA00 ; arithmetic variable of OS
YY        EQU $FA10 ; also
ZZ        EQU $FA08 ; also
ARGCOUNT  EQU $F88C ; argument counter for arithmetic operations
CPLUS     EQU $021A ; plus: XX = XX op YY
CMINUS    EQU $021D ; minus: XX = XX op YY
CMULT     EQU $0220 ; multiplication: XX = XX op YY
CDIVIS    EQU $0223 ; division: XX = XX op YY
CMOD      EQU $0226 ; MOD: XX = XX op YY
CDIV      EQU $0229 ; DIV: XX = XX op YY (integer division)
CGETR     EQU $0244 ; result XX as text to (DE)

; keyboard functions
KBUFSET   EQU $016C ; A characters from DE into the keyboard buffer
KEYDRCT   EQU $0175 ; empties the buffer, A = key held down, 0 = none
KBWP      EQU $F07F ; keyboard buffer: write pointer, read pointer
BRRESET   EQU $018A
KEYGET    EQU $0166 ; wait for a key
KEYGETND  EQU $0187 ; next key without removing it, CY = none

; definitions for display functions
PRTASTR   EQU $00EB
PRTSTR    EQU $0106
PRTAKKU   EQU $0100
BLANKS    EQU $013F
CRSRPOS   EQU $0118
CRSRSET   EQU $0115
CRSRSTA   EQU $011E
UPSCRL    EQU $012D
DNSCRL    EQU $0130
INS1LIN   EQU $0142
DEL1LIN   EQU $0145
CLS       EQU $0112
HOME      EQU $0109
SMBLRD    EQU $0139
SMBLSET   EQU $013C
RVSCHR    EQU $011B

; definitions for timer and ad functions
TIMER     EQU $01D5
TMREAD    EQU $03

; definitions for serial interface functions
SERIELL   EQU $01D8
SETCOM    EQU $01
SETDEV    EQU $12
SETRCB    EQU $17  ; receive buffer, HL = size, 0 = the internal one
OUTSTA    EQU $10  ; COM1: output lines (OUTSTAT)
SNDSTA    EQU $14  ; lines checked for sending (SNDSTAT)
RCVSTA    EQU $15  ; lines checked for receiving (RCVSTAT)
COMLIN    EQU $F14F ; output lines of COM1:, copy of port 23h: b5 RTS, b1 DTR
COMRNG    EQU $F140 ; receive buffer: start, end, read and write pointer
COMERR    EQU $F150 ; receive errors: b2 buffer full, b3 parity, b4 overrun,
                    ;                 b5 framing, b6 break
COM1      EQU $01
COM2      EQU $02

; definitions for printer
PRINTER   EQU $4008
PINIT     EQU $00
PRESET    EQU $28
PTEXT     EQU $01
POUT      EQU $4023
PCRLF     EQU $2B
PCR       EQU $29
PLEFTM    EQU $07
PCSIZE    EQU $03

; common functions
OFF       EQU $0005
BASIC     EQU $6844
BANKCALL  EQU $019F
DREAD     EQU $84
DWRITE    EQU $85
RESTORE   EQU $82
STRCNV    EQU $0283
BASPARES  EQU $0312
RUNSET    EQU $0295 ; as at RUN: clear variables, close files
EXROMWK   EQU $02DF ; reserve DE bytes for area C, 0 = release
FCBWRK    EQU $10   ; area of the file blocks (MAXFILES)
FBNO      EQU $F02D ; value of MAXFILES
RESCA     EQU $0253 ; CA after reset, back to BASIC
BIN2BCD   EQU $024A
SOUT      EQU $01B7
ASCBIN    EQU $023E


; IOCS file functions, called with XFILE. C = function, DE = FCB
XFILE     EQU $01DE
OP_FL     EQU $0F  ;OPENFILE
CL_FL     EQU $10  ;close file
SFIRST    EQU $11  ;SEARCH 1ST
SNEXT     EQU $12  ;SEARCH NXT
DL_FL     EQU $13  ;DELFILE
RD_FL     EQU $14  ; sequential READ FILE
WR_FL     EQU $15  ; sequential WRITE FILE
CR_FL     EQU $16  ;CREATE FILE
NM_FL     EQU $17  ;Rename file
CR_FC     EQU $1A  ;CREATE FCB
; ----------------------------------------------
GETALC    EQU $1B  ; get alloc get inf. about drive (not impl. in MEP)
SETATR    EQU $1E  ; set file attributes (not impl. in MEP)
; ----------------------------------------------
TRANAD    EQU $FC46 ; address of the block for reading and writing
BASMODE   EQU $F64F ; bit 5 = PRO mode, bit 6 = RUN mode
TICKS     EQU $F156 ; counts half seconds, stops at 255
MEMTOP    EQU $F04E ; end of free memory, lowered by CE-1600F and MAXFILES
TRDATA    EQU $F400 ; block buffer, 256 bytes
; ----------------------------------------------

; file list and FCB
WLDCRD    EQU "?"        ; wildcard for one character
FBFLEN    EQU 12+3+1     ; list entry: name, length, mark. GFNADR needs 16
FNLEN     EQU 12         ; name and attribute
FNNR      EQU 30
KILLED    EQU $E5        ; first byte of a deleted entry

; key codes

SOT       EQU $00
SHIFT     EQU $01
SML       EQU $02
CTRL      EQU $03
KB2       EQU $04
KBII      EQU $04
BS        EQU $05
CLEFT     EQU $08
UPDN      EQU $09
CDN       EQU $0A
LF        EQU $0A
CUP       EQU $0B
CRIGHT    EQU $0C
CR        EQU $0D
ENTER     EQU $0D
KON				EQU $0E		; on/break key
KOFF      EQU $0F
F1        EQU $11
F2        EQU $12
F3        EQU $13
F4        EQU $14
F5        EQU $15
F6        EQU $16
CL        EQU $18
RCL       EQU $19
EOF       EQU $1A
DEF       EQU $1B
MODE      EQU $1F
SPACE     EQU $20

; definitions for OS addresses
FCB       EQU $F3C7
FCB2      EQU $F256
ASTR      EQU $F8C0  ; A$
BSTR      EQU $F8D0  ; B$
; variables of the viewer, in ASTR
VW_TOP    EQU ASTR       ; start of the first line
VW_BOT    EQU ASTR+2     ; end of the last line
VW_LEN    EQU ASTR+4     ; length of the file, FF00h at most
VW_BF2    EQU ASTR+6     ; second buffer, high byte 0 = none
VW_TG0    EQU ASTR+8     ; block in TRDATA
VW_TG1    EQU ASTR+9     ; block in the second buffer, must follow
VW_HEX    EQU ASTR+10    ; 0 = text, 1 = hexadecimal
VW_PRT    EQU ASTR+11    ; 0 = only count, 1 = print, must follow
VW_SP     EQU ASTR+14    ; stack at the start
CURX      EQU $F060
CURY      EQU $F05F
IBUFF     EQU $F21D
ERRCODE   EQU $F89B
ROMBITS   EQU $F0AE

; macros of DWX.CFG
TRENNER   EQU "^"        ; start and end mark (German: Trenner = separator)
CFGDATA   EQU $CC00      ; DWX.CFG, 512 bytes up to TXTADR

; **** macro definitions ****

; -----------------------------------
; BANKCAL RST $20
;
BCALL:	.macro &A, &B
		RST $20
		DEFB &A
		DEFW &B
		.endm

;------------------------------------
; invert character
;
; D = X coordinate
; E = Y coordinate
; A = number of chars to be inverted
; return: CF=1 if coordinates out of bounds
; registers changed: -.-
;
INVERT:	.macro &A, &B
		LD DE, &A
		LD A, &B
		CALL RVSCHR
		.endm

; -----------------------------------
; set cursor position
;
; D = X coordinate
; E = Y coordinate
; return: CF=1 if coordinates out of bounds
; registers changed: AF, $F05F (Y), $F060 (X)
;
CURSOR:	.macro &A
		LD DE, &A
		CALL CRSRSET
		.endm

; -----------------------------------
; print string up to endcode in A
;
; DE = start address of string
; A  = string terminating character
; return: CF = 1 if last character in most right screen position
;         DE = address of least displayed character + 1
; registers changed: AF, $F060 (X), cursor type ($F067)
;
APRINT:	.macro &A, &B
		LD A, &A
		LD DE, &B
		CALL PRTASTR
		.endm

; -----------------------------------
; print string terminated by 0
;
; DE = start address of string
; return: CF = 1 if last character in most right screen position
;         DE = address of least displayed character + 1
; registers changed: AF, $F060 (X), cursor type ($F067)
;
PRINT:	.macro &A
		LD DE, &A
		CALL PRTSTR
		.endm

; -----------------------------------
; print string terminated by 0 at certain position
; first position is set, then string is printed
; both macros above in one
;
PRINTAT:	.macro &A, &B
			LD DE, &A
			CALL CRSRSET
			LD DE, &B
			CALL PRTSTR
			.endm
;

; -----------------------------------
; Routines of the MEP (USB drive S3:) in ROM bank 7.
; Call them with BCALL. All files must be closed before CDIR
;
MEPBANK   EQU 7
CDIR      EQU $4020  ; change directory. DE = path, B = length. CY = error
DIRMODE   EQU $4023  ; SFIRST and SNEXT return directories
FILEMODE  EQU $4026  ; SFIRST and SNEXT return files
MEPNAME   EQU $4011  ; address of the device name, "S3",0,0
PROMPT    EQU $FB10  ; path after CDIR, ended by CR, 26 characters at most
BANKCPY   EQU $01B1  ; copy C bytes from HL to DE, HL in the bank set by B
; ---------------------------------


; --------- 4 kate -----------
; kate: hl z80;
