; ---------------------------------------------------
; * Module:         DWX
; * Purpose:        DWX is an operating system tool for
; *                 the Sharp PC-1600. It mainly allows
; *                 to manage files, transfer data and
; *                 files from and to the pocket computer.
; *                 It can start BASIC and machine language
; *                 programs. All activities can be
; *                 performed with any interface as is:
; *                 serial, RAM drive (S1:, S2: S3:) and
; *                 CE-1600F (floppy disk).
; *                 This version is re-engineered from the
; *                 last available binary version, as I lost
; *                 the source code of that version but wanted
; *                 to develop the program further.
; *
; * Description:    the complete code is written in Z80 assembler.
; *                 I started developing in the late 80s and finished
; *                 the public version in 1992.
; *                 This version was disassembled with the help of
; *                 z80dasm and then I started to correct, re-understand
; *                 and make it work as initially designed.
; *                 With this code comes a complete user documentation
; *                 and the binary program for the Sharp PC-1600. The
; *                 complete package can be found at
; *                 https://github.com/hzprky/DiskWorks
; *                 The software is free for noncommercial use, see
; *                 License below. The license should be delivered
; *                 with the package.
; *                 Have fun using the software and code, please respect
; *                 my intellectual property and mention me with your
; *                 versions.
; *
; * Version:        27.6.0
; * Date:           2026-12-29
; * Changes:        2025-06-17 DWX25.1: first version from the
; *                 disassembler
; *                 2026-12-25 v27.0.0: removed disk copy, disk
; *                 format and serial setup menu; COM1: is set to
; *                 9600,8,N,1,N,N with RTS/CTS at program start
; *                 D-01: a file can no longer be copied onto itself
; *                 D-27: a failed copy no longer deletes files on the
; *                 target drive
; *                 D-03, D-04: the file list ends at the free memory,
; *                 "+" in the menu line = more files on the drive
; *                 D-05: marking keys do nothing in an empty list
; *                 D-07: KILL without marked files works again
; *                 D-08: copying one file keeps the file mask
; *                 D-10, D-11: file sizes, 64 KB and more in KB
; *                 D-12, D-30: errors and file length with COM1:
; *                 D-14, D-29: file list after KILL and COPY
; *                 D-26: end mark of the macros in DWX.CFG
; *                 C-6:  question before a file is overwritten
; *                 D-20, D-21, D-23, D-24: marks, cursor, HEX, error 158
; *                 the variant with splash screen (PUBLIC) is gone
; *                 simplified: shared routines, tables for keys, drives
; *                 and error messages, unused code removed
; *                 COM1: large receive buffer, exact error messages,
; *                 the sender is stopped before a drive is used
; *                 D-31: N and MODE stop the sending to COM1:
; *                 the second entry at $D00F is gone
; *                 error messages: shorter, number printed by FEHLER
; *                 D-35, D-36: write-protected files with NAM and KIL
; *                 D-37: KIL keeps the file mask
; *                 C-12: input with cursor keys, KIL, CPY and NAM start
; *                 with the name of the file
; *                 C-9:  PRO works on all marked files, the marks stay
; *                 C-10: KIL, NAM and HEX keep the marks of the files
; *                 that are left
; *                 D-13: programs start at once, from PRO mode too
; *                 D-18, D-19: names and file mask when renaming
; *                 D-28: an invalid name deletes or renames nothing
; *                 D-06: DWX.CFG of more than 1024 bytes is refused
; *                 2026-12-25 v27.1.0: file list in alphabetical
; *                 order, SML switches it off and on
; *                 SHIFT + letter goes to the next file with this
; *                 letter
; *                 MSK and INF in the second menu layer as well
; *                 list entry 16 instead of 19 bytes
; *                 MENU=n in DWX.CFG hides the menu after n seconds
; *                 2026-12-26 v27.2.0: the list of S3: shows the
; *                 directories of the MEP above the files, ENTER
; *                 changes the directory, INF shows the path
; *                 MEP is recognised by its device name
; *                 CTRL hides and shows the menu, all other keys
; *                 work with a hidden menu as well
; *                 TCH sets date and time of files (not on S3:)
; *                 texts moved in front of the program (from CE00H),
; *                 DWX.CFG may have 512 instead of 1024 bytes
; *                 2026-12-26 v27.3.0: viewer VIE for text and
; *                 hexadecimal, forward and back, in place of HEX
; *                 D-38: error number when DWX.CFG cannot be read
; *                 2026-12-26 v27.3.1: D-39: the memory of MAXFILES
; *                 and INIT"COM1:",n is released at the start
; *                 D-40 to D-53, see DiskWorks-REVIEW.md
; *                 smaller program, variables outside of it
; *                 code AFh in place of "->", list one column left
; *                 2026-12-26 v27.3.2: viewer: S3: can go back
; *                 directly, as the other drives do
; *                 2026-12-26 v27.4.0: two panels (BS, VIEW=1)
; *                 2026-12-27 v27.5.0: ! in place of the dot in the
; *                 normal list as well, viewer: SPACE = page back
; *                 2026-12-29 v27.6.0: second menu level INF NAM VIE
; *                 MSK PRO TCH. Without S2: DWX starts with S3: or X:
; *                 and reads DWX.CFG there. Target COM1: if there is
; *                 neither S3: nor X:
; * Assembler:      ZASM 4.4
; * Author:         Christian Becker aka XianBild/XianSoft
; * Copyright:      1992-2026 Christian Becker
; * License:        PolyForm Noncommercial License 1.0.0
; *                 https://polyformproject.org/licenses/noncommercial/1.0.0
; ---------------------------------------------------
; Required Notice: Copyright (c) 1992-2026 Christian Becker
;
; addresses of the ROM and system variables, constants, macros
#include "df.asm"
; Variables without start value: in the place of the BASIC variables E$ to O$
; (F650-F6FF), set to 0 at the program start. E$ to L$ are lost then
VARS      EQU $F650
ERGEB     EQU VARS+104      ; free space as text, 20 bytes at most
VARLEN    EQU 103
QUELLE    EQU VARS+0
ZIEL      EQU VARS+1
; variables of one panel, PVLEN bytes. PV = active panel, OV = the other one
PV        EQU VARS+2
COUNT     EQU PV+0
MARKED    EQU PV+1
FPTR      EQU PV+2
NDIR      EQU PV+3
DIRCNT    EQU PV+4
DIROK     EQU PV+5
MORE      EQU PV+6
LSTADR    EQU PV+7
DMPTR     EQU PV+9
FMASK     EQU PV+11
PVLEN     EQU 23
OV        EQU PV+PVLEN
OCOUNT    EQU OV+0
OFPTR     EQU OV+2
OLSTADR   EQU OV+7
ODMPTR    EQU OV+9
FMASK1    EQU VARS+48
PATH      EQU VARS+60
BANK      EQU VARS+87
LAYER     EQU VARS+88
HIDDEN    EQU VARS+89
LINES     EQU VARS+90
MENTIM    EQU VARS+91
DIRFLG    EQU VARS+92
OVRALL    EQU VARS+93
COMTYP    EQU VARS+94
BUFFCPD   EQU VARS+95
BES_TAG   EQU VARS+96
UNSORT    EQU VARS+97      ; 1 = list in the order on the drive, 0 = alphabetical
TWO       EQU VARS+98      ; 1 = two panels
SIDE      EQU VARS+99      ; column of the active panel, 0 or 13. Follows TWO
LSTEND    EQU VARS+100     ; end of the memory for the active list
COPIED    EQU VARS+102     ; not 0 = CPY has written to the target
; -------------------------------------------------------------------------
;
; assemble to binary file for PC-1600
#target bin
;
; start address of the program code
#define STARTADR $D000
; the file starts with texts in front of the program. DWX.CFG is below
#define TXTADR $CE00
;
; -----------------------------------------------------------------
; 1 = with file header, for BLOAD and the PC-1600
; 0 = without header, for some emulators
#define HEADER 1
; -----------------------------------------------------------------
;
; internal structure of the file header
;
; no header for ascii files, simply ascii codes, line terminated
; with CR+LF ($0D, $0A)
; end of file is $1A
;
; header for BASIC and machine language programs
; position  : content and explanation
; -----------------------------------
; +00-03    : $FF $10 $00 $00 (starter)
; +04       : $10: machine language program
;             $21: tokenised basic program
; +05/      : length mod 65536d
; +07       : length \65536d
; +08-0D    : only ml-programs otherwise 0
; +08/      : load address of ml program
; +0A       : bank
; +0B       : autostart address or (if none) $FFFF
; +0D       : bank of autostart or $FF
; +0E-0F    : $00 $0F
; +10++     : program data
; -----------------------------------

;
#IF HEADER = 1          ; with header
#Code DWX,TXTADR-16   ; 16 bytes for the header
;
; header indicating a machine language program
    defb $FF,$10,$00,$00    ; starter
    defb $10                ; machine language program
    ;
; length of program
    ; low byte and highbyte order
    defw ENDADR-TXTADR
    ; bank
    defb $00
; load address of program
    ; low byte and highbyte order
    defw TXTADR
    ; bank
    defb $00
; (auto) start address
    ; low byte and highbyte order
    defw ASTART
    ; bank
    defb $00
; end of header
    defb $00,$0F
;
#ELSE                 ; without header
#Code M.BIN,STARTADR
#ENDIF
;
;
          org  TXTADR

; ---------------------------------------------------------------
; Texts in front of the program, 512 bytes at most. They use the
; upper half of the memory reserved below D000H, the lower half is
; for DWX.CFG. So they take no space from the file list.
; Texts that are changed or must follow others stay behind the
; program.

          DEFB 0            ; end mark for DWX.CFG of 512 bytes
ERRTAB:
          ; 1 to 4: messages of DWX, shown without number
          DEFB 1,"Stopped",0
          DEFB 2,"Buffer full",0
          DEFB 3,"Baud/Format?",0
          DEFB 4,"Data lost",0
          DEFB 143,"COM1: Not ready",0
          DEFB 151,"File exists",0
          DEFB 152,"Not found",0
          DEFB 154,"Already open",0
          DEFB 155,"No device",0
          DEFB 157,"Invalid name",0
          DEFB 158,"Not possible",0
          DEFB 159,"Write protected",0
          DEFB 160,"No disk",0
          DEFB 161,"Not formatted",0
          DEFB 162,"Read/write error",0
          DEFB 163,"Disk changed",0
          DEFB 164,"Drive full",0
          DEFB 167,"Fatal error",0
          DEFB 168,"Battery empty",0
          DEFB 0,"Error",0

CFGNAME:  defb "DWX     CFG"

COM_TX:   DEFB "COM1: ",0

RNTX03:
          DEFB "Start Program? "
          DEFB &00

CFGLTX:   DEFB "DWX.CFG line too long"
          DEFB &00

ZGQ_TX:
          DEFB "Target = Source"
          DEFB &00

MN2_TX:
          DEFB " INF NAM VIE MSK PRO TCH"
          DEFB &00

MEN_TX:   DEFB "MENU=",0

; The directories of the current level of S3: stay in memory, at DIRMEM.
; The files of any drive are behind them
AF_TXT:
          DEFB "Number of Files: "
          DEFB 0

Q_TXT:
          DEFB ": COM  X:  Y: S3: S2:"
          DEFB 0

MI_TXT:   ; input field for file mask
          DEFB "File Mask: "
          DEFB &00

; texts and variables of the functions

OVR_TX:   DEFB "Overwrite? [Y/N/A]:"
          DEFB 00

NMTX01:
          DEFB "Name "
          DEFB &22
          DEFB &00

NMTX02:
          DEFB "  as "
          DEFB &22
          DEFB &00

NM_TXT:
          DEFB "Name as:"
          DEFB &00

SERTXT:
          DEFB "Interface ready? "
          DEFB 0

CPT1_TXT: DEFB "COPY "
          DEFB 00

CPT2_TXT: DEFB "TO  : "
          DEFB 00

CPTX01:
          DEFB "Copy. Ready? "
          DEFB &00

BIG_TX:   DEFB " >9MB",0

TXTEND:
          defs STARTADR-TXTEND  ; free, up to the program

; ---------------------------------------------------------------
; ASTART   Program start, also with CALL &D000: release the
;          memory of MAXFILES and INIT"COM1:",n, clear the
;          variables, set the drives, load DWX.CFG, set up COM1:,
;          read the source drive, then the main loop. Source is
;          S2:. Target is S3: with a MEP, else X: with a CE-1600F,
;          else COM1:. Without S2: see LOADCFG.
;   Out:   does not return
;   Regs:  all
ASTART:   ; program start point after loading from disk

          ; give the memory reserved by BASIC to the file list
          ld a,(MEMTOP+1)
          cp DIRMEM/256+1
          jr nc,O_INI_02
          xor a               ; DWX was loaded over the file blocks: they
          ld (FBNO),a         ; must not be closed
O_INI_02:
          call RUNSET         ; close all files, clear the variables: the
                              ; ROM would move them into the program
          ld hl,VARS          ; all variables of DWX = 0
          xor a
          ld bc,VARLEN-1
          call FILL
          in a,($31)          ; memory bank at program start
          ld (BANK),a
          ld de,0
          ld c,FCBWRK         ; as MAXFILES=0. First, it is the lowest area
          call EXROMWK
          xor a
          ld (FBNO),a
          call COMBFX         ; as INIT"COM1:",0

          ld a,"2"            ; source: S2:, LOADCFG checks it
          ld (QUELLE),a

          call ISMEP          ; target: S3: with a MEP
          ld a,"3"
          jr c, O_INI_01

          call ISDISK         ; else X: with a CE-1600F
          ld a,"X"
          jr c,O_INI_01
          ld a,"C"            ; else COM1:

O_INI_01:
          ld (ZIEL),a

          call SYMBOL

          call LOADCFG        ; macros from DWX.CFG
          ld de,MEN_TX        ; and its settings
          call RDCFG
          jr nc,O_INI_03
          add a,a             ; the first half second is not complete
          add a,3
          ld (MENTIM),a
O_INI_03:
          ld de,VIEWTX
          call RDCFG
          sbc a,a
          and 1
          ld (TWO),a
          call DROP
          ld c,SETCOM
          ld de,&0100       ; D = COM1:, E = 0 for OUTSTA. DE stays
          ld hl,SERCON1
          call SERIELL
          ld c,SETDEV
          xor a
          call SERIELL

          ; hardware handshake with RTS and CTS
          ld c,OUTSTA       ; OUTSTAT "COM1:"  RTS and DTR automatic
          call SERIELL
          ld e,&18          ; SNDSTAT "COM1:",59: bit 2 = CTS used
          ld bc,59*256+SNDSTA
          call SERIELL
          ld e,&1C          ; RCVSTAT "COM1:",61,0: no line is checked
          ld bc,RCVSTA
          call SERIELL
          call WLDALL
          call CHKOTH
          call CLS
MN_LOOP:  ; main loop, with menu line
          call MENUE
          xor a
          ld (HIDDEN),a
          ld (TICKS),a    ; the time of the menu starts
MNLP_07:  ; both panels
          call SETLIN
          call SHOWOTH
MNLP_02:  ; main loop, only the file list
          call SETLIN
          ld a,(FPTR)
          call SHOWDIR    ; files from the current one on
          ld a,3
          ld (LINES),a    ; the functions use the menu line
          call SYMBOL     ; capital letters

          ; Time to hide the menu? The keyboard is polled only until
          ; then: the automatic switch-off works in KEYGET only
          ld a,(MENTIM)
          or a
          jr z,MNLP_05    ; never
          ld b,a
          ld a,(HIDDEN)
          or a
          jr nz,MNLP_05   ; hidden already
MNLP_04:
          call KEYGETND
          jr nc,MNLP_05   ; key pressed
          ld a,(TICKS)
          cp b
          ei
          halt            ; until the next interrupt
          jr c,MNLP_04
MNLP_06:  ; hide the menu
          ld a,1
          ld (HIDDEN),a
          call MENLIN
          jr MNLP_07
MNLP_05:
          call INKEY      ; wait for a key

          ; Each key table is searched in turn. The routine found there
          ; returns to the address pushed here
          ld hl,MNLP_02
          push hl
          cp "a"          ; small letter = SHIFT + letter
          jr c,MNLP_01
          cp "z"+1
          jp c,K_FIND
MNLP_01:
          ld hl,KT_LST    ; keys for the list
          call DOKEY
          pop hl
          ld hl,MN_LOOP
          push hl
          ld hl,KT_GEN    ; keys for both menu layers
          call DOKEY
          push af
          call MMKCHK     ; key of a macro?
          pop af
          ld hl,(LAYER)   ; L = layer
          inc l
          dec l
          ld hl,KT_L1
          jr z,MNLP_03
          ld hl,KT_L2
MNLP_03:
          call DOKEY
          ret             ; macro or key without function: MN_LOOP
SETLIN:   ; lines for the file list: 3, or 4 without menu
          ld a,(HIDDEN)
          add a,3
          ld (LINES),a
          ret

; ---------------------------------------------------------------
; INPUTC   As INPUTN, for the current file and with the input at
;          column 6.
;   In:    HL = text to show
;   Out:   as INPUT
;   Regs:  AF, BC, DE, HL
INPUTC:   ; the current file, position 6
          ld a,(FPTR)
          ld de,&0603
; ---------------------------------------------------------------
; INPUTN   As INPUT, a file name from the list is given as
;          default.
;   In:    A = number of the file, 1 = first. HL, DE as INPUT
;   Out:   as INPUT
;   Regs:  AF, BC, DE, HL
INPUTN:
          push de
          push hl
          call ISDIR
          call c,CLRAST     ; directory: no default. CY stays
          call nc,NAMAST
          jr IP_00

; ---------------------------------------------------------------
; NAMAST   Name of a list entry into ASTR as NAME.EXT, without
;          blanks. The rest of ASTR is CR.
;   In:    A = number of the entry
;   Out:   C = length
;   Regs:  AF, BC, DE, HL
NAMAST:
          call CLRAST
          call GFNAD1
          ld de,ASTR
          ld bc,8*256       ; C counts the characters
          call BF_01        ; name without blanks
          ld a,(hl)
          cp " "
          ret z             ; no extension
          ld a,"."
          call BF_03
          ld b,3
          jp BF_01

; ---------------------------------------------------------------
; INPUT    Text input in the menu line, 15 characters at most,
;          empty at the start. Keys: cursor left and right, BS,
;          CL = clear, ENTER, MODE. Characters are inserted at
;          the cursor.
;   In:    HL = text to show, DE = position of the input (D =
;          column, E = 3)
;   Out:   HL = ASTR, the input, ended by CR. CY = MODE pressed.
;          Z = nothing entered (check CY first)
;   Regs:  AF, BC, DE, HL
INPUT:
          push de
          push hl
          call CLRAST
          pop hl
          pop de

; ---------------------------------------------------------------
; INPEDT   As INPUT, but edit the text already in ASTR. A
;          character typed first replaces it, any other key edits
;          it.
;   In:    as INPUT. ASTR: text, filled with CR up to 16 bytes
;   Out:   as INPUT
;   Regs:  AF, BC, DE, HL
INPEDT:
          push de
          push hl
IP_00:
          call MENLIN
          pop de
          call PRTSTR
          pop de
          ld a,d
          or &80
          ld c,a            ; C = start column, b7 = text not touched yet
          call IP_LEN       ; B = cursor position in the text

IP_01:    ; print the text, B is kept
          push bc
          ld b,0
          call IP_POS
          ld hl,ASTR
          ld b,15
IP_02:
          ld a,(hl)
          cp CR
          jr nz,IP_03
          dec hl            ; stay at the end, print blanks
          ld a," "
IP_03:
          inc hl
          call PRTAKKU
          djnz IP_02
          pop bc
          call IP_POS

IP_04:    ; next key
          call INKEY2
          cp MODE
          scf
          ret z
          ld hl,ASTR
          ld d,0
          ld e,b
          add hl,de         ; HL = character under the cursor
          cp CR
          jr z,IP_EX
          cp BS
          jr z,IP_BS
          cp CLEFT
          jr z,IP_LE
          cp CRIGHT
          jr z,IP_RI
          cp CL
          jr z,IP_CL
          cp " "
          jr c,IP_04        ; other function and control keys

          bit 7,c           ; first key: replace the text
          jr z,IP_05
          call CLRAST
          ld b,0
          ld hl,ASTR
IP_05:
          ld e,a
          ld a,(ASTR+14)
          cp CR
          jr nz,IP_04       ; full
          inc b
IP_06:    ; insert E, move the rest to the right
          ld a,(hl)
          ld (hl),e
          ld e,a
          inc hl
          cp CR
          jr nz,IP_06

IP_07:    ; text touched
          res 7,c
          jr IP_01

IP_CL:    ; clear the text
          call CLRAST
          ld b,0
          jr IP_07

IP_LE:    ; cursor left
          ld a,b
          or a
          jr z,IP_07
          dec b
          jr IP_07

IP_RI:    ; cursor right
          ld a,(hl)
          cp CR
          jr z,IP_07
          inc b
          jr IP_07

IP_BS:    ; delete the character on the left
          ld a,b
          or a
          jr z,IP_07
          dec b
IP_08:
          ld a,(hl)
          dec hl
          ld (hl),a
          inc hl
          inc hl
          cp CR
          jr nz,IP_08
          jr IP_07

IP_EX:    ; valid input, cursor behind the text
          call IP_LEN
          call IP_POS
          ld hl,ASTR
          ld a,(hl)
          xor CR            ; NC, Z = empty
          ret

IP_LEN:   ; B = length of the text
          ld hl,ASTR
          ld b,&FF
IP_09:
          inc b
          ld a,(hl)
          inc hl
          cp CR
          jr nz,IP_09
          ret

IP_POS:   ; cursor to character B
          ld a,c
          and &7F
          add a,b
          ld d,a
          ld e,3
          jp CRSRSET

; ---------------------------------------------------------------
; CLRAST   Fill ASTR with 16 CR.
;   Regs:  DE, HL (CY unchanged)
CLRAST:
          push bc
          ld hl,ASTR
          ld de,ASTR+1
          ld bc,15
          ld (hl),CR
          ldir
          pop bc
          ret

; ---------------------------------------------------------------
; LINEUP   Move the menu line up, inverted, so that it stays
;          visible above a second input.
;   Regs:  AF, DE
LINEUP:
          call INVLIN
          jp UPSCRL

SERCON1:  DEFB &08,&00   ; baud rate divider 76800/9600

SERCON2:  DEFB &0C       ; 8 bits, no parity, 1 stop bit, no Xon/Xoff

; ---------------------------------------------------------------
; VIEW     VIE: show the current file as text or hexadecimal,
;          forward and back, the first 65280 bytes. MODE stops. A
;          place in the file is a 16-bit number: high byte =
;          block, low byte = byte in the block. The VW_ routines
;          are only for the viewer.
;   Regs:  all
VIEW:
          call BEGFL
          call NOTDIR
          call CLS
          call GETCUR
          ld (VW_SP),sp     ; the viewer can be left from any depth
          call OPENFF
          jp c,VW_EXI

          ld hl,(FCB+&25)   ; length, FF00h at most
          ld a,(FCB+&27)
          or a
          jr nz,VW_01
          ld a,h
          inc a
          jr nz,VW_02
VW_01:
          ld hl,&FF00
VW_02:
          ld (VW_LEN),hl

          ld hl,(DMPTR)     ; second buffer behind the file list
          ld (VW_BF2),hl
          inc h
          ld de,(LSTEND)
          or a
          sbc hl,de
          jr c,VW_03
          xor a             ; not enough room: no second buffer
          ld (VW_BF2+1),a
VW_03:
          ld hl,&0001       ; both buffers are empty: an odd number for the
          ld (VW_TG0),hl    ; even one, an even number for the odd one
          dec l
          ld (VW_HEX),hl    ; VW_PRT as well
          ld a,4
          ld (LINES),a      ; no status line

          call VW_GET       ; programs start with FFh 10h: hexadecimal
          inc a
          jr nz,VW_04
          inc l
          call VW_GET
          dec l
          sub &10
          jr nz,VW_04
          inc a
          ld (VW_HEX),a
VW_04:
          call VW_ALL
VW_05:
          call VW_STA
          call INKEY
          ld hl,VW_05       ; the functions return to this address
          push hl
          ld hl,KT_VW
          call DOKEY
          sub "0"
          cp 10
          jr c,VW_JMP
          ret

KT_VW:    ; keys of the viewer
          DEFB CDN
          DEFW VW_DN
          DEFB CUP
          DEFW VW_UP
          DEFB CRIGHT
          DEFW VW_PDN
          DEFB SPACE
          DEFW VW_PUP
          DEFB ENTER
          DEFW VW_PDN
          DEFB CLEFT
          DEFW VW_PUP
          DEFB "."
          DEFW VW_END
          DEFB SML
          DEFW VW_TGL
          DEFB CTRL
          DEFW VW_SLN
          DEFB MODE
          DEFW VW_EXI
          DEFB 0

VW_ERR:   ; read error, A = number
          call FEHLER
VW_EXI:   ; end of the viewer
          ld sp,(VW_SP)
          call CLOSE1
          call LD_FMSK
          jp CLS

VW_JMP:   ; to A * 10 % of the file
          ld hl,(VW_LEN)
          ld de,10
          ld bc,&FFFF
VW_J1:                      ; BC = length / 10
          inc bc
          or a
          sbc hl,de
          jr nc,VW_J1
          ld h,d            ; 0
          ld l,d
          inc a
VW_J2:
          dec a
          jr z,VW_J3
          add hl,bc
          jr VW_J2
VW_J3:
          inc a
          jr VW_AT

VW_TGL:   ; text or hexadecimal, at the same place
          ld hl,VW_HEX
          ld a,(hl)
          xor 1
          ld (hl),a
          ld hl,(VW_TOP)
          jr nz,VW_AT
          ld a,8            ; a line that starts in these 8 bytes

VW_AT:    ; show the line that holds the byte in front of HL + A
          ld e,a
          ld d,0
          add hl,de
          call VW_CMP       ; not behind the end
          jr c,VW_BK1
          ex de,hl
          jr VW_BK1

VW_END:   ; last page
          ld hl,(VW_LEN)
VW_E1:
          ld a,h
          or l
          jr z,VW_ALL
          dec hl
          call VW_GET
          jr c,VW_E1        ; skip the end marks 1Ah
          inc hl
          jr VW_PU1

VW_PUP:   ; one page back
          ld hl,(VW_TOP)
VW_PU1:
          ld a,(LINES)
          jr VW_BCK

VW_UP:    ; one line back
          ld hl,(VW_TOP)
VW_BK1:
          ld a,1

VW_BCK:   ; A lines back from HL
          push af
          call VW_PRE
          pop af
          dec a
          jr nz,VW_BCK
          jr VW_ALL

VW_SLN:   ; status line on or off
          ld hl,LINES
          ld a,(hl)
          xor 7             ; 3 or 4
          ld (hl),a
          ld hl,(VW_TOP)
          jr VW_ALL

VW_DN:    ; one line forward
          ld hl,(VW_BOT)
          call VW_GET
          ret c             ; the end is visible
          ld hl,(VW_TOP)
          call VW_LIN
          jr VW_ALL

VW_PDN:   ; one page forward
          ld hl,(VW_BOT)
          call VW_GET
          ret c

VW_ALL:   ; show all lines from HL on
          ld (VW_TOP),hl
          ld a,1
          ld (VW_PRT),a
          ld b,0
VW_A1:
          push bc
          ld a,b
          call CLRLIN
          call VW_LIN
          pop bc
          inc b
          ld a,(LINES)
          cp b
          jr nz,VW_A1
          ld (VW_BOT),hl
          xor a
          ld (VW_PRT),a
          ret

; ---------------------------------------------------------------
; VW_CMP   Compare a place with the length of the file.
;   In:    HL = place
;   Out:   CY = in front of the end. DE = length
;   Regs:  F, DE
VW_CMP:
          ld de,(VW_LEN)
          or a
          sbc hl,de
          add hl,de
          ret

; ---------------------------------------------------------------
; VW_STA   Print the status line, if it is on: name, offset of
;          the first character shown (hexadecimal), position in
;          percent.
;   In:    VW_TOP, VW_BOT
;   Regs:  all
VW_STA:
          ld a,(LINES)
          cp 4
          ret z
          call MENLIN
          call PRMASK
          call PRBLNK
          ld a,"&"          ; offset of the first character shown
          call PRTAKKU
          ld hl,(VW_TOP)
          ld a,h
          call AOUT
          ld a,l
          call AOUT
          call PRBLNK
          ld hl,(VW_BOT)
          call VW_CMP       ; DE = length
          jr c,VW_S1
          ld h,d            ; hexadecimal: the last line may be shorter
          ld l,e
VW_S1:
          ld a,d
          or a
          jr z,VW_S2
          srl d
          rr e
          srl h
          rr l
          jr VW_S1
VW_S2:
          or e
          jr z,VW_S5        ; empty file
          ld e,l
          ld h,d            ; 0
          ld l,d
          ld b,100
VW_S3:
          add hl,de
          djnz VW_S3
          ld e,a
          ld a,&FF
VW_S4:
          inc a
          sbc hl,de
          jr nc,VW_S4
          ld l,a
          ld h,d
          call PRPCT
VW_S5:
          jp INVLIN

; ---------------------------------------------------------------
; VW_LIN   One line of the file: 26 characters or up to the line
;          end, or 8 bytes in hexadecimal. Prints it if VW_PRT is
;          not 0.
;   In:    HL = place
;   Out:   HL = place behind the line. CY = end of the file,
;          nothing done
;   Regs:  AF, BC, HL
VW_LIN:
          call VW_GET
          ret c
          ld a,(VW_HEX)
          or a
          jr nz,VW_H1

          ld b,26
VW_L1:
          call VW_GET
          jr c,VW_L4
          inc hl
          cp LF
          jr z,VW_L4
          cp CR
          jr z,VW_L2
          call VW_PUT
          djnz VW_L1
          call VW_GET       ; line is full: a line end belongs to it
          jr c,VW_L4
          cp CR
          jr nz,VW_L3
          inc hl
VW_L2:
          call VW_GET
          jr c,VW_L4
VW_L3:
          cp LF
          jr nz,VW_L4
          inc hl
VW_L4:
          or a              ; NC
          ret

VW_H1:    ; hexadecimal
          ld a,(VW_PRT)
          or a
          jr z,VW_H6
          push hl
          ld b,8
VW_H2:
          call VW_GET
          jr c,VW_H3
          call AOUT
          jr VW_H4
VW_H3:
          call PRBLNK
          call PRBLNK
VW_H4:
          inc hl
          djnz VW_H2
          call PRBLNK
          pop hl
          push hl
          ld b,8
VW_H5:
          call VW_GET
          call nc,VW_PUT
          inc hl
          djnz VW_H5
          pop hl
VW_H6:
          ld bc,8
          add hl,bc         ; NC
          ret

; ---------------------------------------------------------------
; VW_PUT   Print a character of the file if VW_PRT is not 0. Tab
;          = blank, other control characters = dot.
;   In:    A
;   Regs:  AF, C
VW_PUT:
          ld c,a
          ld a,(VW_PRT)
          or a
          ret z
          ld a,c
          cp " "
          jr nc,VW_P1
          cp 9
          ld a," "
          jr z,VW_P1
          ld a,"."
VW_P1:
          jp PRTAKKU

; ---------------------------------------------------------------
; VW_PRE   Start of the line in front of a place. Text: go back
;          to a line end, 9 lines of 26 characters at most, then
;          count lines from there.
;   In:    HL = place
;   Out:   HL = start of the line, 0 = start of the file
;   Regs:  AF, BC, DE, HL
VW_PRE:
          ld a,h
          or l
          ret z
          ld d,h
          ld e,l
          dec hl
          ld a,(VW_HEX)
          or a
          jr z,VW_B1
          ld a,l
          and &F8
          ld l,a
          ret

VW_B1:    ; search the start of the text line
          call VW_GET
          ld c,a            ; C = character at HL
          ld b,9*26-1
VW_B2:
          ld a,h
          or l
          jr z,VW_B5
          dec hl
          call VW_GET
          cp LF
          jr z,VW_B4
          cp CR
          jr nz,VW_B3
          ld a,c            ; CR LF belong together
          cp LF
          ld a,CR
          jr nz,VW_B4
VW_B3:
          ld c,a
          djnz VW_B2
          jr VW_B5
VW_B4:
          inc hl
VW_B5:    ; from there forward to the last line in front of the old place
          push hl
          call VW_LIN
          jr c,VW_B6
          sbc hl,de
          add hl,de
          jr nc,VW_B6
          pop af
          jr VW_B5
VW_B6:
          pop hl
          ret

; ---------------------------------------------------------------
; VW_GET   Read a byte of the file. Two blocks are kept: even
;          numbers in TRDATA, odd numbers behind the file list.
;          If there is no room, TRDATA is used for both.
;   In:    HL = place
;   Out:   A = byte. CY = end of the file, or 1Ah in a text
;   Regs:  AF
VW_GET:
          push bc
          push de
          push hl
          call VW_CMP
          ccf
          jr c,VW_G2
          ld bc,TRDATA      ; even blocks
          ld de,VW_TG0
          bit 0,h
          jr z,VW_G1
          ld a,(VW_BF2+1)
          or a
          jr z,VW_G1
          ld bc,(VW_BF2)    ; odd blocks
          inc de
VW_G1:
          ld a,(de)         ; block in memory?
          cp h
          call nz,VW_RD
          ld h,0
          add hl,bc
          ld b,(hl)
          ld a,(VW_HEX)
          or a
          ld a,b
          jr nz,VW_G2       ; NC
          cp &1A            ; ends a text
          scf
          jr z,VW_G2
          or a              ; NC
VW_G2:
          pop hl
          pop de
          pop bc
          ret

; ---------------------------------------------------------------
; VW_RD    Read a block, in any order. Its number is set in the
;          FCB in a way that suits both the ROM and the MEP.
;          Errors end the viewer.
;   In:    H = block, BC = buffer, DE = address of its number
;   Regs:  AF, DE
VW_RD:
          ld a,h
          ld (de),a
          ld (TRANAD),bc
          ld (FCB+&30),a    ; the MEP takes all 8 bits from here, the ROM
          rlca              ; (S1: S2: X: Y:) only bits 0 to 6 ...
          and 1
          ld (FCB+&31),a    ; ... and bit 7 from here
          push bc
          call RDREC
          pop bc
          ret nc
          jp VW_ERR

; ---------------------------------------------------------------
; PROTECT  PRO: write protection of the marked files, else of the
;          current file. A single file is toggled. Marked files:
;          if one of them is not protected, all are protected,
;          else all are unprotected. The marks stay. Not on S3:,
;          the MEP does not support it.
;   Regs:  all
PROTECT:
          call SRCS3
          ret z
          call BEGFL
          jr nz,PT_01

          ld a,(FPTR)       ; no marks: toggle the current file
          call PT_ATR
          ld a,(hl)
          xor 1
          ld c,a
          ld a,(FPTR)
          call PT_SET
          jr PT_04

PT_01:    ; marked files: which attribute?
          ld c,&20
          xor a
PT_02:
          call NXTMK
          jr z,PT_03
          call PT_ATR
          bit 0,(hl)
          jr nz,PT_02
          inc c             ; one is not protected: protect all
          xor a

PT_03:    ; A = 0: start again with the first one
          call NXTMK
          jr z,PT_04
          call PT_SET
          jr nc,PT_03
PT_04:
          jr LD_FMSK

; ---------------------------------------------------------------
; PT_ATR   Address of the attribute in the list: 20h = normal,
;          21h = write-protected.
;   In:    A = number, 1 = first
;   Out:   HL = address
;   Regs:  F, DE, HL
PT_ATR:
          call GFNADR       ; the entry behind file A
          ld de,11-FBFLEN
          add hl,de
          ret

; ---------------------------------------------------------------
; PT_SET   Set the attribute of a file on the drive and in the
;          list.
;   In:    A = number, 1 = first. C = attribute
;   Out:   CY = error, already shown. A and C as before
;   Regs:  F, B, DE, HL
PT_SET:
          push af
          push bc
          call FNFCB
          pop bc
          push bc
          ld a,c
          ld (FCB+&14),a
          ld c,SETATR
          call FILE1E
          pop bc
          pop hl
          ld a,h
          ret c
          call PT_ATR
          ld (hl),c
          or a              ; NC
          ret

; ---------------------------------------------------------------
; BEGFL    Start of a file function: save the file mask. With an
;          empty list it leaves the calling function.
;   Out:   A = number of marked files, Z = none
;   Regs:  AF, BC, DE, HL
BEGFL:
          ld a,(COUNT)
          or a
          jr nz,BG_01
          pop hl            ; return address of the calling function
          ret
BG_01:
          call SV_FMSK
          ld a,(MARKED)
          or a
          ret

; ---------------------------------------------------------------
; GETCUR   Name of the current file into FMASK.
;   Regs:  AF, BC, DE, HL
GETCUR:
          ld a,(FPTR)

; ---------------------------------------------------------------
; GETFN    Name of a file into FMASK.
;   In:    A = number, 1 = first
;   Regs:  A - 1, F, BC, DE, HL
GETFN:
          call GFNAD1
          jr TOMASK

; ---------------------------------------------------------------
; SV_FMSK  Save the file mask.
;   Regs:  BC, DE, HL (CY unchanged)
SV_FMSK:
          ld hl,FMASK
          ld de,FMASK1
          jr CPYFN

; ---------------------------------------------------------------
; LD_FMSK  Restore the saved file mask.
;   Regs:  BC, DE, HL (CY unchanged)
LD_FMSK:
          ld hl,FMASK1

; ---------------------------------------------------------------
; TOMASK   Copy a file name to FMASK.
;   In:    HL = name
;   Regs:  BC, DE, HL (CY unchanged)
TOMASK:
          ld de,FMASK

; ---------------------------------------------------------------
; CPYFN    Copy a file name with attribute (12 bytes).
;   In:    HL = source, DE = target
;   Regs:  BC, DE, HL (CY unchanged)
CPYFN:
          ld bc,FNLEN
          ldir
          ret

; ---------------------------------------------------------------
; NEWNAM   Write the new name in the FCB (rename) into the list.
;          ? keeps the old character.
;   In:    A = number, 1 = first
;   Regs:  F, B, DE, HL
NEWNAM:
          push af
          call GFNAD1
          ld de,FCB+&29
          ld b,FNLEN-1
NN_01:
          ld a,(de)
          cp WLDCRD
          jr z,NN_02
          ld (hl),a
NN_02:
          inc de
          inc hl
          djnz NN_01
          pop af
          ret

; ---------------------------------------------------------------
; REREAD   Restore the file mask and read the list again. The
;          current file stays the same, by its name in the list,
;          else by its number. Uses BSTR.
;   Regs:  all
REREAD:
          call LD_FMSK
          ld a,(FPTR)
          push af
          call GFNAD1
          ld de,BSTR
          call CPYFN            ; name of the current file
          call RDSRC
          pop bc                ; B = old number
          ld a,(COUNT)
          or a
          ret z                 ; empty: RDSRC has set FPTR to 1
          cp b
          jr c,RR_00            ; the list is shorter now: last file
          ld a,b
RR_00:
          ld (FPTR),a           ; if the name is not found
          ld a,(COUNT)          ; search from the end to the start
RR_01:
          or a
          ret z
          call GFNAD1
          ld c,a
          ld de,BSTR
          ld b,FNLEN-1
RR_02:
          ld a,(de)
          cp (hl)
          inc hl
          inc de
          ld a,c
          jr nz,RR_01
          djnz RR_02
          inc a
          jp K_SET

; ---------------------------------------------------------------
; NXTSHW   As NXTMK, shows the list from this file on.
;   In:    as NXTMK
;   Out:   as NXTMK
;   Regs:  AF, BC, DE, HL
NXTSHW:
          call NXTMK
          ret z
          jp SHOWDIR

; ---------------------------------------------------------------
; NXTMK    Find the next marked file.
;   In:    A = number of the last one, 0 = start
;   Out:   NZ = found, A = number. Z = no more
;   Regs:  AF, B, HL
NXTMK:
          ld b,a
NX_01:
          ld a,(COUNT)
          sub b
          ret z
          inc b
          ld a,b
          call GFNADR
          dec hl
          ld a,(hl)
          or a
          jr z,NX_01
          ld a,b
          ret

; ---------------------------------------------------------------
; PRMASK   Print the file mask.
;   In:    FMASK
;   Regs:  AF, BC, DE
PRMASK:   ; print the file mask
          ld de,FMASK
          ld c,0
; ---------------------------------------------------------------
; PRNAM    Print a file name as NAME.EXT.
;   In:    DE = name, 11 characters. C = character to leave out:
;          " " = no blanks, 0 = print all
;   Out:   DE = DE + 11
;   Regs:  AF, B, DE
PRNAM:
          ld b,8
          call PN_01
PN_02:
          ld a,"."
PN_03:
          call PRTAKKU
          ld b,3
PN_01:
          ld a,(de)
          inc de
          cp c
          call nz,PRTAKKU
          djnz PN_01
          ret

; ---------------------------------------------------------------
; BLDFN    Build DRIVE:NAME.EXT without blanks, as BASIC wants
;          it. The drive is QUELLE.
;   In:    HL = name, 11 characters. DE = target. C = counter
;   Out:   DE = end of the text, C = C + length
;   Regs:  AF, BC, DE, HL
BLDFN:
          push hl
          push de
          ld a,(QUELLE)
          call Q_TEXT       ; HL = DE = name
          pop de
          ld b,4
          call BF_01
          ld a,":"
          call BF_03
          pop hl
          ld b,8
          call BF_01
          ld a,"."
          call BF_03
          ld b,3
BF_01:
          ld a,(hl)
          inc hl
          cp " "
          jr z,BF_02
          or a
          call nz,BF_03
BF_02:
          djnz BF_01
          ret
BF_03:
          ld (de),a
          inc de
          inc c
          ret

; ---------------------------------------------------------------
; BATTI    Measure a battery 16 times and print the mean * 3 - DE
;          as percentage.
;   In:    C = TIMER function: 18h internal, 1Ah CE-1600F. DE =
;          offset: 496 internal, 557 CE-1600F
;   Regs:  AF, BC, DE, HL, IX
BATTI:
          push de
          ld hl,0
          ld b,16           ; 16 measurements

BT_01:
          push bc
          push hl
          call TIMER
          pop hl
          ld d,0
          ld e,a
          add hl,de
          pop bc
          djnz BT_01

          add hl,hl         ; * 16 / 256: divide by 16
          add hl,hl
          add hl,hl
          add hl,hl
          ld l,h
          ld h,d            ; 0

          ld d,h
          ld e,l
          add hl,hl         ; * 3
          add hl,de
          pop de
          or a
          sbc hl,de
; ---------------------------------------------------------------
; PRPCT    Print HL as decimal number with a percent sign.
;   In:    HL
;   Regs:  AF, BC, DE, HL, IX
PRPCT:
          call PRNUM
          ld a,"%"
          jp PRTAKKU

; ---------------------------------------------------------------
; PRDOT    Print a dot.
;   Regs:  A
PRDOT:
          ld a,"."
          jr PRCHR
; ---------------------------------------------------------------
; PRBLNK   Print a blank.
;   Regs:  A
PRBLNK:
          ld a," "
PRCHR:
          jp PRTAKKU

; ---------------------------------------------------------------
; PRNUMA   Print A as decimal number.
;   In:    A
;   Regs:  AF, BC, DE, HL, IX
PRNUMA:
          ld l,a
          ld h,0

; ---------------------------------------------------------------
; PRNUM    Print HL as decimal number. Uses BSTR.
;   In:    HL
;   Regs:  AF, BC, DE, HL, IX
PRNUM:
          ld de,BSTR        ; B$
          call STRCNV       ; convert HL into string (DE)
          xor a
          ld (de),a
          jp PRBSTR

; ---------------------------------------------------------------
; RDDIRS   Read the directories of the current level of S3: to
;          DIRMEM. The entry .. comes first, but not in the top
;          directory. FMASK and the saved mask must be equal.
;          Uses ASTR.
;   In:    COUNT and NDIR = 0
;   Out:   CY = error, already shown. NC: DIRCNT, DIROK, PATH
;   Regs:  all
RDDIRS:
          call ISMEP
          jr c,RD_01
          or a                  ; no MEP: no directories, NC
          ret
RD_01:
          ld de,DOTS
          ld b,1                ; "." = this directory
          call CHGDIR
          jr nc,RD_02
          ld de,DOTS+11         ; "/": does not exist any more, top directory
          ld b,1
          call CHGDIR
          jp c,FEHLER
RD_02:
          ld hl,PROMPT
          ld de,PATH
          ld bc,PATHLN
          ldir
          ld hl,DIRMEM          ; the directories are the first entries
          ld (LSTADR),hl
          ex de,hl
          ld a,">"              ; top directory: S3:> or S3:/>
          ld hl,PATH+3
          cp (hl)
          jr z,RD_03
          inc hl
          cp (hl)
          jr z,RD_03
          ld hl,DOTS            ; else ".." is the first entry
          ld bc,FBFLEN
          ldir
          ld a,1
          ld (COUNT),a
          ld (NDIR),a           ; it stays in front
RD_03:
          ld (DMPTR),de
          ld a,1
          ld (DIRFLG),a
          call WLDMSK           ; the file mask is not for directories
          BCALL MEPBANK,DIRMODE
          call RDLIST
          push af
          BCALL MEPBANK,FILEMODE
          call LD_FMSK
          xor a
          ld (DIRFLG),a
          pop af
          ret c
          ld a,(COUNT)
          ld (DIRCNT),a
          ld a,(MORE)
          inc a
          ld (DIROK),a          ; 2 = not all of them
          or a
          ret

; ---------------------------------------------------------------
; CHDIR    ENTER on a directory: open it and read the list. The
;          file mask and the marks are reset.
;   Out:   CY = error, already shown
;   Regs:  all
CHDIR:
          call SETWLD           ; all files
          ld a,(FPTR)
          call NAMAST
          ld b,c
          ld de,ASTR
          call CHGDIR
          call c,FEHLER
; ---------------------------------------------------------------
; NEWDIR   Read directories and files again.
;   Out:   CY = error, already shown
;   Regs:  all
NEWDIR:
          xor a
          ld (DIROK),a
          jp RDSRC

; ---------------------------------------------------------------
; CHGDIR   Call CDIR of the MEP. All files must be closed.
;   In:    DE = path, B = length
;   Out:   CY = error, A = number. NC: PROMPT = the new path,
;          ended by CR
;   Regs:  AF, BC, DE, HL, IX, IY
CHGDIR:
          BCALL MEPBANK,CDIR
          ld a,(ERRCODE)
          ret

; ---------------------------------------------------------------
; CURISD   As ISDIR, for the current entry.
;   In:    FPTR
;   Out:   A = FPTR. CY = directory
;   Regs:  AF
CURISD:
          ld a,(FPTR)
; ---------------------------------------------------------------
; ISDIR    Is an entry of the list a directory?
;   In:    A = number, 1 = first
;   Out:   CY = yes. A as before
;   Regs:  F
ISDIR:
          push hl
          ld hl,NDIR
          dec a
          cp (hl)
          inc a
          pop hl
          ret

; ---------------------------------------------------------------
; NOTDIR   Leave the calling function with error 158 if the
;          current entry is a directory.
;   Regs:  AF
NOTDIR:
          call CURISD
          ret nc
          pop hl                ; leave the calling function
NOTPOS:
          ld a,158              ; not possible
          jp FEHLER

; ---------------------------------------------------------------
; TOUCH    TCH: give the marked files, else the current file, the
;          present date and time. The marks stay. Not on the MEP,
;          it cannot change a file.
;   Regs:  all
TOUCH:
          call SRCS3
          jr z,NOTPOS
          call SRCCOM
          jr z,NOTPOS
          call BEGFL
          ld a,(FPTR)
          jr z,TC_03            ; no marks: the current file
          xor a
TC_02:
          call NXTMK
          jr z,TC_04
          push af
          call TCHFIL
          pop bc
          ld a,b
          jr nc,TC_02
          jr TC_04
TC_03:
          call TCHFIL
TC_04:
          jp LD_FMSK

; ---------------------------------------------------------------
; TCHFIL   Date and time for one file. The first byte is read and
;          written back, closing the file stores the time. Empty
;          files are left out.
;   In:    A = number, 1 = first
;   Out:   CY = error, already shown
;   Regs:  all
TCHFIL:
          call GETFN
          call OPENFF
          ret c
          ld hl,(FCB+&25)       ; empty file?
          ld a,h
          or l
          ld hl,(FCB+&27)
          or h
          or l
          jr z,TCF_01           ; A = 0, NC: only close it
          ld hl,1               ; record length 1 byte
          ld (FCB+&2E),hl
          call SETBUF
          call RDREC
          jr c,TCF_01
          ld hl,0               ; back to the first record
          ld (FCB+&30),hl
          ld (FCB+&32),hl
          ld c,WR_FL
          call FILE1
TCF_01:
          push af
          call CLOSE1
          pop bc
          bit 0,c               ; CY of reading or writing
          jr z,TCF_03
          ld a,b
          scf
TCF_03:
          ret nc
          jp FEHLER

; ---------------------------------------------------------------
; INFO     INF: free space, number of files, file mask, date,
;          batteries.
;   Regs:  all
INFO:
          call CLS

          call SRCCOM
          jp z,INF_03   ; COM1: only file mask, date and batteries
          call SRCS3
          jr z,INF_PT   ; S3: no free space

          ; drive and free space on drive
          call SETFCB
          ld c,GETALC     ; IOCS: allocation data of the drive
          call XFILE
          or a            ; error?
          ld a,(ERRCODE)
          jr z,INF_01
          call FEHLER       ; no number then
          jr INF_S3
INF_01:

          push bc         ; bytes per sector
          ld d,0
          push de         ; sectors per cluster
          ex de,hl        ; free cluster
          call BIN2BCD    ; -> XX
          pop de
          call MULXX
          pop de
          call MULXX
          ld hl,XX
          ld de,ERGEB
          call CGETR        ; result as text into (DE)
          ld de,&0000
          ld hl,ANZERG
          call PRTAT
          ld de,&0900
          ld a,(QUELLE)
          call PRDRV
          PRINT ERGEB
          PRINT ANZBYT

          jr INF_S3
INF_PT:   ; S3: path of the MEP instead
          ld a,(DIROK)
          or a
          jr z,INF_S3
          ld de,0
          call CRSRSET
          ld de,PATH
          ld a,CR
          call PRTASTR
INF_S3:   ; number of files and number of marked files
          ld de,&0101
          ld hl,AF_TXT
          call PRTAT
          ld a,(COUNT)
          ld hl,NDIR
          sub (hl)
          call PRNUMA
          ld a,"("
          call PRTAKKU
          ld a,(MARKED)
          call PRNUMA
          ld a,")"
          call PRTAKKU

INF_03:   ; file mask
          ld de,&0102
          ld hl,MI_TXT
          call PRTAT
          call PRMASK

          ; date and time
          ld de,&0103
          call CRSRSET
          ld hl,ASTR        ; month binary, day, hour, minute BCD
          ld c,TMREAD
          call TIMER

          ld hl,ASTR+1
          ld a,(hl)         ; day
          call AOUT
          call PRDOT
          dec hl
          ld a,(hl)         ; month
          push hl
          call PRNUMA
          pop hl
          call PRDOT
          call PRBLNK
          inc hl
          inc hl
          ld a,(hl)         ; hour
          call AOUT
          ld a,":"
          call PRTAKKU
          inc hl
          ld a,(hl)         ; minute
          call AOUT

          ; internal battery
          ld de,&0E03
          ld hl,POWERI
          call PRTAT
          ld de,496
          ld c,&18
          call BATTI

          call ISDISK
          jr nc,INF_EX ; no CE-1600F
          PRINT POWERE
          ld de,557
          ld c,&1A
          call BATTI

INF_EX:
          call INKEY2
          jp CLS

; ---------------------------------------------------------------
; KILL     KIL: delete the marked files, else ask for a name.
;          After N, MODE or an error the files left keep their
;          marks.
;   Regs:  all
KILL:
          call BEGFL
          jp z,KLWLD

          ld de,BES_TXT
          call MENASK
          ret z
          sbc a,a
          ld (BES_TAG),a    ; not 0 = confirm each file

          ld de,DEL_TX
          call MENTXT
          xor a

KL_03:
          call NXTSHW
          jr z,DEL_EX

          ld b,a
          ld a,(BES_TAG)
          or a
          ld a,b
          jr z,KL_04
          push af
          ld de,&0E00
          ld hl,JANEIN
          call PRTAT
          call YESNO
          pop bc                ; the flags stay
          ld a,b
          jr z,DEL_E1
          jr nc,KL_03

KL_04:
          call DEL_FL
          jr c,DEL_E1
          ; remove the entry from the list
          push af
          call GFNADR           ; the entry behind file A
          ex de,hl
          ld hl,(DMPTR)
          or a
          sbc hl,de
          ld b,h                ; BC = bytes behind the entry
          ld c,l
          ld hl,-FBFLEN
          add hl,de
          ex de,hl              ; HL = source, DE = target
          ld a,b
          or c
          jr z,DLE_01           ; last entry
          ldir
DLE_01:
          ld (DMPTR),de
          ld hl,COUNT
          dec (hl)
          inc hl
          dec (hl)              ; MARKED
          pop af
          dec a
          jr KL_03

DEL_EX:
          ld a,(MARKED)
          or a
          ld a,1
          jr nz,DEL_E1          ; files skipped with N
          call LD_FMSK          ; all done, the file mask stays
          jp RDSRC

DEL_E1:   ; stopped: the files left keep their marks
; ---------------------------------------------------------------
; KEEPL    End of a function that was stopped: the list with its
;          marks stays, file A becomes the current one.
;   In:    A = number, 1 = first
;   Regs:  BC, DE, HL (CY unchanged)
KEEPL:
          ld (FPTR),a
          jp LD_FMSK

; ---------------------------------------------------------------
; DEL_FL   Delete one file.
;   In:    A = number, 1 = first
;   Out:   CY = error, already shown. A as before
;   Regs:  all but A
DEL_FL:
          push af
          call FNFCB
          ld c,DL_FL
          call FILE1E
          pop bc                ; CY stays
          ld a,b
          ret

; ---------------------------------------------------------------
; MENASK   Show a question in the menu line, then YESNO.
;   In:    DE = text
;   Out:   as YESNO
;   Regs:  AF, DE
MENASK:
          call MENTXT

; ---------------------------------------------------------------
; YESNO    Wait for Y, N or MODE. Small letters are accepted.
;   Out:   Y: CY and NZ. N: NC and NZ. MODE: NC and Z
;   Regs:  AF
YESNO:
          call INKEY2
          and &DF           ; small letters may be on
          cp MODE
          ret z
          cp "Y"
          jr z,YN_01
          cp "N"
          jr nz,YESNO
          or a
          ret
YN_01:
          or a
          scf
          ret

; ---------------------------------------------------------------
; KLWLD    KIL without marks: delete by name, wildcards allowed.
;   Regs:  all
KLWLD:
          ld hl,KLTX01
          call INPUTC
          ret c
          ret z

          ; check the name before asking. Without the ret the FCB would
          ; keep the file mask and all files would be deleted (D-28)
          call SETFCN
          ret c

          PRINT JANEIN
          call YESNO
          ret nc              ; N or MODE

          ld c,DL_FL
          call FILE1E           ; other files may be deleted
          jp RDSRC

; ---------------------------------------------------------------
; MULXX    Decimal multiplication XX = XX * DE.
;   In:    XX, DE
;   Out:   XX
;   Regs:  all
MULXX:
          push de
          ld hl,XX
          ld de,YY
          ld bc,8
          ldir
          pop de
          call BIN2BCD
          ld a,2          ; 2 operators
          ld (ARGCOUNT),a
          jp CMULT

; ---------------------------------------------------------------
; PRLEN    Print a file length with 5 characters, right-aligned.
;          From 64 KB on in KB (68K), from 10000 KB on >9MB. Uses
;          BSTR.
;   In:    DE = length, 3 bytes, low byte first
;   Regs:  AF, BC, DE, HL, IX
PRLEN:
          ex de,hl
          ld e,(hl)
          inc hl
          ld d,(hl)
          inc hl
          ld a,(hl)
          ex de,hl          ; A,HL = length
          or a
          jr z,PL_01        ; less than 64 KB, A = 0 = no unit

          ld l,h            ; HL = length / 256
          ld h,a
          srl h             ; / 4 = KB
          rr l
          srl h
          rr l
          ld de,10000
          or a
          sbc hl,de
          jr nc,PL_04
          add hl,de
          ld a,"K"

PL_01:
          push af
          ld de,BSTR
          call STRCNV       ; DE = end of the digits
          pop af
          or a
          jr z,PL_02
          ld (de),a
          inc de

PL_02:
          xor a
          ld (de),a
          ld a,5+&D0         ; BSTR + 5, low byte
          sub e             ; blanks in front
          ld b,a
          inc b
          jr PL_05
PL_03:
          call PRBLNK
PL_05:
          djnz PL_03
PRBSTR:
          ld de,BSTR
PL_06:
          jp PRTSTR

PL_04:
          ld de,BIG_TX
          jr PL_06

; ---------------------------------------------------------------
; LOADCFG  Load DWX.CFG from the source drive to CFGDATA (512
;          bytes). A file that is too long is refused. If the
;          source S2: cannot be used, the target S3: or X: becomes
;          the source, COM1: the target, and DWX.CFG is read there.
;          At the program start only.
;   Out:   CY = no macros, error already shown
;   Regs:  all
LOADCFG:

          ld hl,CFGDATA
          ld bc,TXTADR-CFGDATA-1
          xor a
          call FILL

          ld hl,CFGNAME
          call TOMASK

          call SETFCB
          ld a,1
          ld (de),a
          ld c,OP_FL
          call FILE1
          jr nc,LDCFG_04
          cp 152          ; the drive is there, but no file: no macros
          jr z,LDCFG_05
          ld hl,(ZIEL)    ; no S2:
          ld h,a
          ld a,l
          cp "C"
          ld a,h
LDCFG_05:
          jp z,FEHLER     ; there is no other drive
          ld h,"C"
          ld (QUELLE),hl  ; and ZIEL
          call OPENFF
          ret c
LDCFG_04:
          ld hl,CFGDATA-&0100

LDCFG_01: ; read block by block
          ld de,&0100       ; next block
          add hl,de
          ld a,h
          cp &CE            ; CFGDATA is full? = high byte of TXTADR
          jr c,LDCFG_02
          ld hl,TRDATA      ; then only check if the file goes on

LDCFG_02:
          ld (TRANAD),hl
          call RDREC
          jr c,LDCFG_03     ; error or end of file
          ld a,h
          cp &F4            ; read into TRDATA? then the file is too long
          jr nz,LDCFG_01    ; next block

          call CLOSE1
          xor a
          ld (CFGDATA),a    ; without "^" at the start no macro is used
          ld de,CFGLTX
          jp FEAUS

LDCFG_03:
          push af
          call CLOSE1
          pop af
          cp 162            ; end of file
          ret z
          jp FEHLER         ; read error

; ---------------------------------------------------------------
; MMKCHK   Is the key a macro? Then expand its text into the
;          keyboard buffer. ~ = ENTER, \n\ = character code n, \@
;          = drive and name of the current file. The macro starts
;          on the first menu level. More than 64 characters:
;          error text, nothing is typed.
;   In:    A = key
;   Regs:  all
MMKCHK:
          ld b,a
          ld hl,CFGDATA
          ld a,(hl)
          cp TRENNER
          ret nz

MMKC_01:
          inc hl
          ld a,(hl)
          cp TRENNER        ; end mark on a line of its own (D-26)
          ret z
          cp b
          jr z,MMKC_03

MMKC_02:  ; skip to the next line
          inc hl
          ld a,h
          cp &CE            ; end of CFGDATA = high byte of TXTADR
          ret nc
          ld a,(hl)
          cp &0A            ; end of a macro?
          jr z,MMKC_01
          cp TRENNER
          ret z
          jr MMKC_02

MMKC_03:  ; key found, skip the blank
          xor a
          ld (LAYER),a      ; macros always start on the first menu level
          inc hl
          inc hl
          ld de,HEADERCV      ; receive header of the ROM, used as buffer
          push de
          ld c,000h

MMKC_04:
          ld a,(hl)
          cp &7E            ; ~ = ENTER
          jr nz,MMKC_05
          ld a,CR
          jr MMKC_07

MMKC_05:
          cp &5C            ; \ = special character
          jr nz,MMKC_06
          inc hl
          ld a,(hl)
          cp &5C            ; \\ = \ itself
          jr z,MMKC_07
          cp "@"
          jr z,MMKC_09
          call MMK_EXEC
          jr c,MMKC_08
          jr MMKC_07

MMKC_06:
          or a              ; end of the file without CR
          jr z,MMKC_08
          cp CR             ; end of the macro
          jr z,MMKC_08
          cp TRENNER
          jr z,MMKC_08
MMKC_07:
          ld (de),a
          inc hl
          inc de
          inc c
MMKC_10:
          ld a,c
          cp 65             ; KBUFSET takes 64 characters at most
          jr c,MMKC_04
MMKC_08:
          pop de
          ld a,c
          cp 65
          jp c,KBUFSET
          ld de,CFGLTX      ; too long: nothing is typed
          jp FEAUS
MMKC_09:  ; \@ = drive and name of the current file
          push hl
          ld a,(COUNT)
          or a
          jr z,MMKC_11      ; empty list: no name
          ld a,(FPTR)
          call GFNAD1
          call BLDFN
MMKC_11:
          pop hl
          inc hl
          jr MMKC_10

; ---------------------------------------------------------------
; MMK_EXEC Convert \n\ in a macro text into a character. The
;          closing \ becomes 0 at the first use.
;   In:    HL = address of the first \ + 1
;   Out:   A = character, CY = no closing \
;   Regs:  AF, HL
MMK_EXEC:
          push de
          push bc
          push hl
MME_01:
          inc hl
          ld a,(hl)
          cp CR
          jr z,MME_03
          cp TRENNER
          jr z,MME_03
          or a
          jr z,MME_02       ; closed already at the first use
          cp &5C
          jr nz,MME_01
          xor a
          ld (hl),a
MME_02:
          pop hl
          call ASCBIN
          ld a,e
          or a              ; NC
MME_04:
          pop bc
          pop de
          ret

MME_03:   ; no closing \
          pop hl
          scf
          jr MME_04

; ---------------------------------------------------------------
; RENAME   NAM: rename the marked files, else ask for the names.
;          After MODE or an error the files left keep their
;          marks. A write-protected file is an error.
;   Regs:  all
RENAME:
          call BEGFL
          jr z,NAMWLD
          xor a

NM_01:
          call NXTSHW
          jp z,REREAD
          push af               ; number of the file
          call PT_ATR
          bit 0,(hl)            ; write-protected?
          ld a,159
          jr nz,NM_ER
          pop af
          push af
          ld hl,NM_TXT          ; "name as"
          ld de,&0803
          call INPUTN
          jr c,NM_EX
          jr z,NM_EX

          pop af
          push af
          call FNFCB
          call NMFILE
          jr c,NM_EX
          pop af
          call NEWNAM
          call MARK
          jr NM_01

NM_ER:
          call FEHLER
NM_EX:
          pop af
          jp KEEPL

; ---------------------------------------------------------------
; NAMWLD   NAM without marks: rename by name, wildcards allowed.
;          Write-protected files are not renamed, error 159 is
;          shown then.
;   Regs:  all
NAMWLD:
          ld hl,NMTX01
          call INPUTC
          jr c,NMWD_01
          ret z

          call SETFCN
          jr c,NMWD_01          ; invalid name, rename nothing (D-28)
          call LINEUP
          ld hl,NMTX02
          ld de,&0603
          call INPEDT           ; the first name is the default
          jr c,NMWD_01
          jr z,NMWD_01
          call NMFILE
          jr c,NMWD_01
          call CURISD
          call nc,NEWNAM        ; REREAD looks for the new name
          ; is a file matching the old name write-protected? The ROM skips it
          call SETBUF
          ld c,SFIRST
CKP_01:
          call FILE1
          jr c,NMWD_01         ; no more files
          ld a,(TRDATA+&0B)     ; attribute
          rra
          ld c,SNEXT
          jr nc,CKP_01
          ld a,159
          call FEHLER
NMWD_01:
          call REREAD
          ld a,2
          jp DEL1LIN

; ---------------------------------------------------------------
; NMFILE   Rename the file in the FCB. Refuses the same name.
;   In:    new name in ASTR
;   Out:   CY = error, already shown
;   Regs:  all
NMFILE:
          ld hl,ASTR            ; A$
          ld de,FCB+&29
          call SETFN
          ret c

          ld hl,FCB+&09         ; both names equal?
          ld de,FCB+&29
          ld b,FNLEN-1
NF_01:
          ld a,(de)
          cp (hl)
          jr nz,NF_02
          inc de
          inc hl
          djnz NF_01
          ld a,151
          jp FEHLER

NF_02:
          ld c,NM_FL
          jp FILE1E

; ---------------------------------------------------------------
; RUNIT    ENTER: start the current file, BASIC or machine
;          language. Puts LOAD"...",R or BLOAD"..." into the
;          keyboard buffer and ends DWX.
;   Regs:  all
RUNIT:
          call BEGFL
          call CURISD
          jp c,CHDIR            ; directory: open it
          call GETCUR
          call OPENFF
          jr c,RI_10
          call SETBUF

          call RDREC
          push af
          call CLOSE1
          pop af
          jr c,RI_10

          ld a,(TRDATA)
          inc a             ; header of a program?
          jr nz,RI_10       ; neither: do nothing

          ld de,RNTX03
          call MENASK
          jr nc,RI_10

          ld hl,FMASK
          ld de,RNTX02      ; the text is built here
          ld c,6            ; characters before the name
          call BLDFN

          ld a,(TRDATA+4)
          cp &10
          jr z,MLPRO

BASPRO:   ; BASIC program
          ex de,hl
          ld (hl),&22
          inc hl
          ld (hl),","
          inc hl
          ld (hl),"R"
          inc hl
          ld (hl),CR
          ld a,c
          add a,003h
          ld de,RNTX04
          ld hl,BASMODE
          bit 5,(hl)
          jr z,RI_09          ; not in PRO mode
          ; LOAD"...",R needs RUN mode: put the MODE key in front.
          ; It replaces the "B" of BLOAD, MLPRO sets that again
          ld hl,RNTX01
          ld (hl),MODE
          ex de,hl
          inc a
          jr RI_09

MLPRO:    ; machine language program
          ld a,"B"
          ld (RNTX01),a
          ld a,CR
          ld (de),a
          inc c
          ld a,c
          ld de,RNTX01

RI_09:
          call KBUFSET
          jp EXIT

RI_10:
          jp LD_FMSK

; ---------------------------------------------------------------
; TRGNAM   Drive and name of the target into FCB2: BSTR if
;          BUFFCPD is set, else FMASK.
;   Regs:  AF, BC, DE, HL
TRGNAM:
          ld hl,FMASK
          ld a,(BUFFCPD)
          or a
          jr z,TN_01
          ld hl,BSTR
TN_01:
          ld de,FCB2+9
          call CPYFN
          ld a,(ZIEL)
          ld de,FCB2+1

; ---------------------------------------------------------------
; CPDRV    Copy the name of a drive, 4 characters as in an FCB.
;   In:    A = drive letter, DE = target
;   Out:   DE = DE + 4
;   Regs:  F, BC, DE, HL
CPDRV:
          push de
          call Q_TEXT       ; HL = DE = name
          pop de
          ld bc,4
          ldir
          ret

; ---------------------------------------------------------------
; COMCOP   CPY with COM1: as source: the user enters the name.
;   Regs:  all
COMCOP:
          ld hl,NM_TXT
          ld de,&0803
          call INPUT
          ret c               ; MODE
          ret z               ; empty input

          call SV_FMSK
          ld hl,ASTR
          ld de,FMASK
          call SETFN
          ret c

          call CHKOVR
          jp c,LD_FMSK          ; MODE
          jp z,LD_FMSK          ; N
          jp COPYX              ; shows errors itself

; ---------------------------------------------------------------
; CPFD_MN  CPY for the current file: the user enters the new
;          name.
;   Regs:  all
CPFD_MN:
          call NOTDIR
          ld a,1
          ld (BUFFCPD),a
          ld de,CPT1_TXT
          call MENTXT
          ld a,(FPTR)
          call GFNAD1
          ex de,hl
          ld c," "              ; no blanks
          call PRNAM
          call LINEUP
          ld hl,CPT2_TXT
          call INPUTC
          jr c,CPFD_03
          jr z,CPFD_03

          ld de,BSTR            ; target name, FMASK1 holds the saved
          call SETFN            ; file mask and must stay as it is (D-08)
          jr c,CPFD_03
          ld a,WLDCRD
          ld (de),a             ; attribute not defined
          call GETCUR

          ; on the same drive the target must have another name, as
          ; creating the target would delete the source (D-01)
          call SAMDRV
          jr nz,CPFD_05         ; different drives, no conflict
          ld hl,FMASK           ; source name
          ld de,BSTR            ; target name
          ld b,FNLEN-1          ; without attribute

CPFD_04:
          ld a,(de)
          xor (hl)
          and &DF               ; upper and lower case are equal
          jr nz,CPFD_05         ; names differ
          inc hl
          inc de
          djnz CPFD_04

          ld de,ZGQ_TX          ; target equals source error!
          call FEAUS
          jr CPFD_03

CPFD_05:
          call CHKOVR
          jr c,CPFD_03          ; MODE
          call nz,COPYX         ; Z = N

CPFD_03:
          call CLS
          xor a
          ld (BUFFCPD),a
          call SAMDRV
          jp z,REREAD           ; same drive: read the list again (D-29)
          jp LD_FMSK

; ---------------------------------------------------------------
; CP_FILE  CPY: copy the marked files, else the current file,
;          else from COM1:.
;   Regs:  all
CP_FILE:
          xor a
          ld (OVRALL),a       ; ask before a file is overwritten
          call SRCCOM
          jr z,CPF_01         ; COM1: has no list
          call BEGFL
          jp z,CPFD_MN        ; no marks: the current file
CPF_01:
          call SAMDRV
          ld de,ZGQ_TX        ; target equals source error!
          jp z,FEAUS
          call SRCCOM
          jp z,COMCOP

          ld de,CPTX01        ; "Copy. Ready?"
          call MENASK
          ret nc
          xor a

CPF_03:
          call NXTSHW
          jp z,LD_FMSK
          push af
          call GETFN
          call CHKOVR
          jr c,CPF_04           ; MODE, stop copying
          jr z,CPF_06           ; N, next file. This one stays marked
          call COPYX
          jr c,CPF_04
          pop af
          call MARK
          push af
CPF_06:
          pop af
          jr CPF_03

CPF_04:
          pop af
          jp LD_FMSK

; ---------------------------------------------------------------
; OTHER    Is there another panel with a list of its own?
;   Out:   Z = no
;   Regs:  AF, HL
OTHER:
          ld a,(TWO)
          or a
          ret z
; ---------------------------------------------------------------
; SAMDRV   Are source and target the same drive?
;   Out:   Z = yes
;   Regs:  AF, HL
SAMDRV:
          ld a,(QUELLE)
          ld hl,ZIEL
          cp (hl)
          ret

; ---------------------------------------------------------------
; SRCS3    Is the MEP the source? S3:, or Y: without a CE-1600F.
;   Out:   Z = yes
;   Regs:  AF
SRCS3:
          ld a,(QUELLE)
          cp "3"
          ret z
          cp "Y"
          ret nz
          call ISDISK
          sbc a,a           ; Z = no CE-1600F
          ret

; ---------------------------------------------------------------
; SRCCOM   Is COM1: the source?
;   Out:   Z = yes
;   Regs:  AF
SRCCOM:
          ld a,(QUELLE)
          cp "C"
          ret

; ---------------------------------------------------------------
; COPYX    Copy one file block by block. An incomplete target is
;          deleted.
;   In:    QUELLE, ZIEL, name in FMASK. BUFFCPD not 0: new name
;          in BSTR
;   Out:   NC = done. CY = error (already shown) or stopped
;   Regs:  all
COPYX:
          ld a,(ZIEL)
          ld (COPIED),a     ; not 0
          cp "C"
          jr nz,CPX_01
          ld de,SERTXT      ; "Interface ready?"
          call MENASK
          ccf
          ret c             ; N or MODE: stop, the marks stay (D-31)

CPX_01:
          call SETBUF
          call SRCCOM
          call z,COMBUF     ; large receive buffer
          call OPENFF
          jp c,CPX_09
          call COMHLD       ; the target is created next

          call MENLIN
          call SRCCOM
          jr z,CPX_02
          ld hl,FCB+9           ; attribute, date and length of the source
          ld de,FCB2+9
          ld bc,&001A
          ldir

CPX_02:
          call TRGNAM

CPX_03:
          xor a
          ld (COMTYP),a     ; nothing received from COM1: yet
          ld c,CR_FL
          ld de,FCB2
          ld a,&01
          ld (de),a
          call FILE
          jp c,CPX_10           ; nothing created, so nothing to delete

CPX_04:   ; read from file in FCB 1
          call PRDOT        ; "." is read progress
          ld hl,TRDATA      ; fill the buffer with "end of text", so that
          ld bc,&00FF
          ld a,&1A
          call FILL
          call COMGO
          call RDREC
          jr nc,CPX_05
          cp 162            ; end of file
          jp z,CPX_07
          ld b,a
          call SRCCOM
          ld a,b
          jr nz,CPX_06

          ; COM1: 0 = BRK pressed, 142 = line error.
          ; BRK ends a text without end mark, the data received so far
          ; is kept. Anything else is incomplete: error
          or a
          jr nz,CPX_14
          ld a,(COMTYP)
          or a
          jr nz,CPX_13
          ld a,(TRDATA)
          cp &1A
          jr z,CPX_12       ; nothing received at all
CPX_13:
          call COMLEN
          ld a,(COMTYP)
          dec a
          jr nz,CPX_12      ; binary data
          call WRITE2
          jr nc,CPX_07
          jr CPX_06
CPX_12:
          ld a,1            ; "stopped"
          jr CPX_06

CPX_14:   ; line error: the reason is in COMERR, see ERRTAB
          ld hl,COMERR
          bit 2,(hl)
          ld a,2            ; receive buffer full
          jr nz,CPX_06
          bit 4,(hl)
          ld a,4            ; byte overwritten in the UART
          jr nz,CPX_06
          dec a             ; 3: parity, framing, break: wrong bits
          jr CPX_06

CPX_05:   ; write to file in FCB2
          call COMHLD
          call COMLEN
          call WRITE2
          push af           ; show progress in progress bar
          ld hl,CURX
          dec (hl)
          ld a,"o"          ; "o" is write progress
          call PRTAKKU
          pop af
          jr c,CPX_06

          ; binary file from COM1: complete? The ROM would deliver one
          ; more, empty block if the last one was full
          ld a,(COMTYP)
          cp 2
          jr nz,CPX_04
          ld hl,FCB+&0E         ; bytes still to come, 24 bits
          ld a,(hl)
          inc hl
          or (hl)
          inc hl
          or (hl)
          jp nz,CPX_04
          jr CPX_07

CPX_06:   ; close all and delete target
          ; on error
          ld b,a
          call CLOSEALL
          ld de,FCB2
          ld c,DL_FL
          call FILE

CPX_11:
          ld a,b
          call FEHLER
          jr CPX_09

CPX_10:   ; the target could not be created: close the source only.
          ; DELETE FILE must not be called here, it accepts wildcards
          ; and would delete existing files on the target (D-27)
          ld b,a
          call CLOSE1
          jr CPX_11

CPX_07:
          ld a,(FCB+&25)      ; length of the last block
          ld (FCB2+&06),a

          call SRCCOM
          jr z,CPX_08         ; COM1: no attribute, date and time

          ld a,(FCB+&09+&0B)  ; attribute
          ld (FCB2+&09+&0B),a

          ld hl,FCB+&1F       ; date and time etc.
          ld de,FCB2+&1F
          ld bc,&0004
          ldir

CPX_08:
          call CLOSE1           ; source
          ld de,FCB2
          call CLOSEF           ; target: the last data is written here
          call c,FEHLER

CPX_09:
          push af
          call SRCCOM
          call z,COMBFX     ; old receive buffer again
          pop af
          jp LD_FMSK

; ---------------------------------------------------------------
; COMHLD   Stop the sender before a drive is used: RTS off, then
;          wait until nothing has arrived for about 50 ms. Drives
;          switch the interrupts off, bytes arriving then are
;          lost, and adapters send some more bytes after RTS is
;          off. Works on both ROM versions; only the New ROM has
;          a function for this. Does nothing if COM1: is not the
;          source.
;   Regs:  AF, DE, HL
COMHLD:
          call SRCCOM
          ret nz
          di
          ld a,(COMLIN)
          and &DF           ; RTS off
          call SETRTS
CHL_01:
          ld hl,(COMRNG+6)  ; write pointer
          ld de,7000
CHL_02:
          dec de
          ld a,d
          or e
          jr nz,CHL_02
          ld de,(COMRNG+6)
          or a
          sbc hl,de
          jr nz,CHL_01
          ret

; ---------------------------------------------------------------
; COMGO    Let the sender go on: RTS on. Enables the interrupts.
;          Does nothing if COM1: is not the source.
;   Regs:  AF
COMGO:
          call SRCCOM
          ret nz
          di                ; the receive interrupt changes COMLIN too
          ld a,(COMLIN)
          or &20            ; RTS on
SETRTS:
          ld (COMLIN),a
          and &7F
          out (&23),a
          ei
          ret

; ---------------------------------------------------------------
; COMBUF   Use the free memory behind the program as receive
;          buffer of COM1:. The ROM has 40 bytes only. The file
;          list is empty then, the list of the other panel is
;          removed. Enables the interrupts.
;   Regs:  AF, BC, DE, HL
COMBUF:
          call DROP         ; the other panel is read again after CPY
          ld hl,(DMPTR)     ; behind the directories of S3:
          ld de,(LSTEND)
          di                ; no receive interrupt in between
          ld (COMRNG),hl
          ld (COMRNG+2),de
          ld (COMRNG+4),hl  ; read pointer
          ld (COMRNG+6),hl  ; write pointer
          ei
          ret

; ---------------------------------------------------------------
; COMBFX   Back to the receive buffer of the ROM, as
;          INIT"COM1:",0. Memory reserved for a larger one is
;          released.
;   Regs:  AF, C, HL
COMBFX:   ; the internal buffer of 40 bytes, as INIT"COM1:",0
          xor a
          ld h,a
          ld l,a
          ld c,SETRCB
          jp SERIELL

; ---------------------------------------------------------------
; CHKOVR   Ask before an existing target is overwritten. No
;          question for COM1:, after the answer A, and if the
;          drive reports an error (COPYX shows it then).
;   In:    as COPYX
;   Out:   NC and NZ = copy. NC and Z = N, skip this file. CY =
;          MODE, stop
;   Regs:  all
CHKOVR:
          ld a,(OVRALL)
          or a
          ret nz
          ld a,(ZIEL)
          cp "C"
          jr z,CO_YES
          call TRGNAM
          ld hl,FCB2+9
          ld bc,FNLEN-1
          ld a,WLDCRD
          cpir
          jr z,CO_YES         ; wildcards: CREATE FILE will refuse them
          call SETBUF
          ld de,FCB2
          xor a
          ld (de),a
          ld c,SFIRST
          call FILE
          jr c,CO_YES         ; not found

          ld de,OVR_TX
          call MENTXT
CO_01:
          call INKEY2
          and &DF
          cp MODE
          scf
          ret z
          cp "N"
          ret z
          cp "Y"
          jr z,CO_YES
          cp "A"
          jr nz,CO_01
          ld (OVRALL),a
CO_YES:
          or 1
          ret

; ---------------------------------------------------------------
; COMLEN   COM1: as source: find out the type of the file and the
;          length of the block just received. COMTYP: 0 = nothing
;          received, 1 = text, 2 = binary.
;   In:    block in TRDATA
;   Out:   FCB+25h = length mod 256
;   Regs:  AF, BC, HL
COMLEN:
          call SRCCOM
          ret nz
          ld hl,TRDATA
          ld a,(COMTYP)
          cp 1
          jr z,CML_01         ; text goes on
          ret nc              ; binary: length known from the 1st block
          ld a,(hl)
          inc a
          ld a,1
          jr nz,CML_02
          ld a,(TRDATA+5)     ; binary: header 16 bytes + data
          add a,16
          ld (FCB+&25),a
          ld a,2
          ld (COMTYP),a
          ret

CML_02:
          ld (COMTYP),a
CML_01:   ; text up to and including the end mark
          ld a,&1A
          ld bc,&0100
          cpir
          ld a,l              ; TRDATA is &F400, 0 = full block
          ld (FCB+&25),a
          ret

; ---------------------------------------------------------------
; OPENFF   Open the file in QUELLE and FMASK for reading.
;   Out:   CY = error, already shown
;   Regs:  all
OPENFF:
          call SETFCB       ; DE = FCB
          ld c,OP_FL
          ld a,&01
          ld (de),a
; ---------------------------------------------------------------
; FILE1E   As FILE1, errors are shown.
;   In:    C = function
;   Out:   CY = error, already shown
;   Regs:  all
FILE1E:   ; as FILE1, errors are shown
          call FILE1
          ret nc
          jp FEHLER

; ---------------------------------------------------------------
; CLOSEALL Close target and source file.
;   Out:   as FILE for the source
;   Regs:  AF, DE
CLOSEALL:
          ld de,FCB2
          call CLOSEF           ; close the source in any case

; ---------------------------------------------------------------
; CLOSE1   Close the source file.
;   Out:   as FILE
;   Regs:  AF, DE
CLOSE1:
          ld de,FCB

; ---------------------------------------------------------------
; CLOSEF   Close a file.
;   In:    DE = FCB
;   Out:   as FILE
;   Regs:  AF
CLOSEF:
          xor a
          ld (de),a
          push bc
          ld c,CL_FL
          call FILE
          pop bc
          ret

; ---------------------------------------------------------------
; WRITE2   Write 256 bytes from (TRANAD) to the target file.
;   Out:   as FILE
;   Regs:  AF, C, DE
WRITE2:
          ld de,FCB2
          ld c,WR_FL
          jr FILE

; ---------------------------------------------------------------
; SETBUF   File data and directory entries go to TRDATA.
;   Out:   HL = TRDATA
;   Regs:  HL
SETBUF:
          ld hl,TRDATA
          ld (TRANAD),hl
          ret

; ---------------------------------------------------------------
; RDREC    Read the next block of the source file.
;   In:    TRANAD
;   Out:   as FILE
;   Regs:  AF, C, DE
RDREC:
          ld c,RD_FL
; ---------------------------------------------------------------
; FILE1    As FILE, with the FCB of the source.
;   In:    C = function
;   Out:   as FILE
;   Regs:  AF, DE
FILE1:
          ld de,FCB

; ---------------------------------------------------------------
; FILE     Call a file function of the ROM (IOCS) and report
;          errors in one way.
;   In:    C = function, DE = FCB
;   Out:   NC = done. CY = error, A = number; 162 = end of file
;   Regs:  AF
FILE:
          push bc
          push de
          push hl
          call XFILE
          pop hl
          pop de
          pop bc
          and a
          ret z             ; no error
          cp 4              ; end of file? COM1: sets no error code then
          ld a,162
          scf
          ret z
          ld a,(ERRCODE)    ; error number from BASIC's ERL
          scf
          ret

; ---------------------------------------------------------------
; AOUT     Print A as two hexadecimal digits.
;   In:    A
;   Regs:  AF
AOUT:
          push af
          rrca
          rrca
          rrca
          rrca
          call AO_01
          pop af
AO_01:
          and &0F
          cp 10
          sbc a,&69
          daa
          jp PRTAKKU

; ---------------------------------------------------------------
; RDSRC    Read the source drive into the list. With COM1: the
;          list is empty. S3: with a MEP: directories first. They
;          are read only if DIROK = 0, else they are still in
;          memory; DIROK = 2: not all of them. If the memory is
;          full, MORE is set.
;   Out:   CY = error, already shown. An empty drive is no error
;   Regs:  all
RDSRC:
          call RS_CLR
          ld (MORE),a
          inc a
          ld (FPTR),a           ; file pointer on first
          call SRCS3
          jr nz,RS_01
          ld a,(DIROK)          ; directories of this level in memory?
          sub 1
          jr c,RS_00
          ld (MORE),a
          jr RS_01
RS_00:
          xor a
          ld (DIRCNT),a
          call RDDIRS
          jr nc,RS_01
          call RS_CLR           ; error, already shown
          scf
          ret
; ---------------------------------------------------------------
; RS_CLR   Empty the list.
;   Out:   A = 0
;   Regs:  A, HL
RS_CLR:   ; empty list
          xor a
          ld (NDIR),a           ; no directories in front of the files
          ld h,a
          ld l,a
          ld (COUNT),hl         ; COUNT and MARKED = 0
          ret
RS_01:
          ld hl,DIRMEM          ; the list starts behind the program
          ld (LSTADR),hl
          ld a,(DIRCNT)
          call GFNADR
          ld (DMPTR),hl         ; the files go behind the directories
          call SRCS3
          jr nz,RS_02
          ld a,(DIRCNT)         ; S3: the list includes the directories
          ld (NDIR),a
          ld (COUNT),a
          jr RDLIST
RS_02:
          ld (LSTADR),hl        ; other drives: only the files. COUNT is 0
          call SRCCOM           ; COM1: has no directory
          ret z

; ---------------------------------------------------------------
; RDLIST   Read the entries matching FMASK from the source drive
;          into the list.
;   In:    COUNT, NDIR, DMPTR
;   Out:   CY = error, already shown
;   Regs:  all
RDLIST:
          ld c,CR_FC            ; SET DMA: the entries found go to FCB
          call FILE1
          ld c,SFIRST           ; search the first file
NXT_1:
          push bc
          call SETFCB
          pop bc
          call FILE
          jr c,RS_05
          call TFDATA           ; into the list
          ret z                 ; memory full, stop reading (no error)
          ld c,SNEXT            ; next file
          jr NXT_1
RS_05:
          cp 152                ; no more files
          ret z                 ; end of the directory, NC
          jp FEHLER

; ---------------------------------------------------------------
; TFDATA   Insert the file found (in FCB) into the list: in
;          alphabetical order, or at the end if UNSORT is set.
;          Capital and small letters are equal.
;   Out:   NZ = done. Z = memory full
;   Regs:  all
TFDATA:
          ld a,(DIRFLG)
          or a
          jr z,TFD_09
          ld a,(COUNT)          ; leave enough memory for files
          cp DIRMAX
          jr nc,TFD_10
TFD_09:
          ld hl,(DMPTR)
          ld de,FBFLEN
          add hl,de
          ex de,hl              ; DE = first address after the entry
          ld hl,(LSTEND)
          or a
          sbc hl,de
          jr nc,TFD_01
TFD_10:
          ld a,1
          ld (MORE),a
          xor a
          ret

TFD_01:
          ld a,(FCB)
          sub KILLED            ; deleted file?
          jp z,TFD_EX

          ; find the place: go back from the end of the list
          ld hl,(DMPTR)
          ld a,(UNSORT)
          or a
          jr nz,TFD_05
          ld a,(COUNT)
TFD_02:
          push hl
          ld hl,NDIR
          cp (hl)
          pop hl
          jr z,TFD_05           ; begin of the files
          dec a
          push hl
          ld de,-FBFLEN
          add hl,de             ; the entry before
          push hl
          push af
          ld de,FCB
          ld b,FNLEN-1
TFD_03:
          ld a,(hl)
          and &DF               ; upper and lower case are equal
          ld c,a
          ld a,(de)
          and &DF
          cp c
          jr nz,TFD_04
          inc hl
          inc de
          djnz TFD_03
TFD_04:
          pop de
          ld a,d
          pop de
          pop hl
          jr nc,TFD_05          ; not smaller: the place is found
          ex de,hl
          jr TFD_02

TFD_05:   ; HL = place, move the entries behind it
          push hl
          ex de,hl
          ld hl,(DMPTR)
          push hl
          or a
          sbc hl,de
          ld b,h                ; BC = bytes to move
          ld c,l
          pop hl
          push hl
          ld de,FBFLEN
          add hl,de
          ld (DMPTR),hl         ; new end of the list
          ex de,hl
          pop hl
          ld a,b
          or c
          jr z,TFD_06           ; append
          dec hl
          dec de
          lddr
TFD_06:
          pop de
          ld hl,FCB
          ld bc,FNLEN
          ldir                  ; name and attribute
          ld a,(DIRFLG)
          or a
          jr z,TFD_08
          dec de
          ld a,"/"              ; attribute of a directory
          ld (de),a
          inc de
TFD_08:
          ld hl,FCB+FNLEN+16
          ld c,3
          ldir                  ; length
          ld a,(hl)             ; 16 MB and more?
          or a
          jr z,TFD_07
          dec de
          ld a,&FF
          ld (de),a             ; shown as >9MB
          inc de
TFD_07:
          xor a
          ld (de),a             ; not marked
          ld hl,COUNT           ; increment number of files
          inc (hl)

TFD_EX:
          or 1
          ret

; ---------------------------------------------------------------
; FNFCB    Name of a file into FMASK and the FCB of the source.
;   In:    A = number, 1 = first
;   Out:   DE = FCB
;   Regs:  all
FNFCB:    ; file A into FMASK and FCB
          call GETFN
; ---------------------------------------------------------------
; SETFCB   Fill the FCB of the source from QUELLE and FMASK.
;   Out:   DE = FCB
;   Regs:  AF, BC, DE
SETFCB:
          push hl
          ld de,FCB
          xor a
          ld (de),a
          inc de
          ld a,(QUELLE)
          call CPDRV
          ld de,FCB+&09   ; name
          ld hl,FMASK
          call CPYFN
          ld de,FCB
          pop hl
          ret

; ---------------------------------------------------------------
; Q_TEXT   Find the name of a drive.
;   In:    A = drive letter, must be in DRVTAB
;   Out:   DE and HL = name, 4 characters, filled with 0
;   Regs:  F, DE, HL
Q_TEXT:
          ld hl,DRVTAB
QT_01:
          cp (hl)
          inc hl
          ld d,h
          ld e,l
          ret z
          ld de,4
          add hl,de
          jr QT_01

; ---------------------------------------------------------------
; FEHLER   Show an error number and its text (table ERRTAB), beep
;          and wait for a key. Unknown numbers get the text
;          Error. 1 to 4 are own messages, shown without number.
;   In:    A = error number
;   Out:   CY
;   Regs:  all
FEHLER:
          ld b,a
          ld hl,ERRTAB
FE_01:
          ld a,(hl)
          inc hl
          or a              ; end of the table: unknown error
          jr z,FE_03
          cp b
          jr z,FE_03
FE_02:    ; skip the text
          ld a,(hl)
          inc hl
          or a
          jr nz,FE_02
          jr FE_01

FE_03:    ; HL = text
          call MENLIN
          push hl
          ld a,b
          cp 5              ; own messages have no number
          jr c,FE_04
          call PRNUMA
          call PRBLNK
          jr FE_06
FE_04:
          PRINT COM_TX
FE_06:
          pop de
          call PRTSTR
          jr FE_05

; ---------------------------------------------------------------
; FEAUS    Show an error text inverted in the menu line, beep and
;          wait for a key.
;   In:    DE = text, ended by 0
;   Out:   CY
;   Regs:  AF, BC, DE
FEAUS:
          call MENTXT
FE_05:
          call INVLIN
          ld a,$50          ; short beep
          ld bc,$00FF
          call SOUT
          call INKEY2
          scf
          ret

; ---------------------------------------------------------------
; SWAP     KBII: swap source and target. Normal list: read the
;          new source, back again after an error. Two panels:
;          change the active panel without reading.
;   Regs:  all
SWAP:
          ld a,(TWO)
          or a
          jr nz,SWP_02
          call SETWLD
          call SWP_01
          ret nc
SWP_01:
          call SWDRV
          jp RDSRC
SWP_02:
          call SAMDRV           ; same drive: the list moves to the other side
          jr z,SWDRV
; ---------------------------------------------------------------
; EXCH     Exchange the lists of the two panels, their variables,
;          source and target. The list of the active panel is at
;          DIRMEM, the other one ends at MEMTOP.
;   Out:   NC
;   Regs:  AF, BC, DE, HL
EXCH:
          ; both lists are at the ends of the free memory: turn all of it
          ; round, then each list
          ld de,(MEMTOP)
          call TURNDM
          ld de,(ODMPTR)
          call TURNDM
          ld hl,(MEMTOP)
          ld de,(DMPTR)
          or a
          sbc hl,de
          ld de,DIRMEM
          add hl,de
          ld (LSTEND),hl        ; start of the list that waits
          ld de,(MEMTOP)
          call TURN

          ld hl,PV
          ld de,OV
          ld b,PVLEN
EX_01:
          ld a,(de)
          ld c,(hl)
          ld (hl),a
          ld a,c
          ld (de),a
          inc hl
          inc de
          djnz EX_01
; ---------------------------------------------------------------
; SWDRV    Exchange source and target drive and the side of the
;          active panel.
;   Regs:  AF, HL
SWDRV:
          ld hl,(QUELLE)        ; QUELLE and ZIEL
          ld a,h
          ld h,l
          ld l,a
          ld (QUELLE),hl
          ld a,(SIDE)
          xor 13
          ld (SIDE),a
          ret
TURNDM:   ; from DIRMEM on
          ld hl,DIRMEM
; ---------------------------------------------------------------
; TURN     Reverse the order of the bytes in a memory area.
;   In:    HL = start, DE = end + 1
;   Regs:  AF, C, DE, HL
TURN:
          dec de
          push hl
          or a
          sbc hl,de
          pop hl
          ret nc
          ld a,(de)
          ld c,(hl)
          ld (hl),a
          ld a,c
          ld (de),a
          inc hl
          jr TURN
; ---------------------------------------------------------------
; DROP     Remove the list of the other panel. All free memory
;          belongs to the active one.
;   Out:   A = 0
;   Regs:  AF, BC, DE, HL
DROP:
          ld hl,OV
          ld bc,PVLEN-1
          xor a
          call FILL
          ld hl,(MEMTOP)
          ld (LSTEND),hl
          ld hl,DIRMEM
          ld (ODMPTR),hl
          ret
; ---------------------------------------------------------------
; C_ZIEL   Change the target drive (German: Ziel). Two panels:
;          read it.
;   Regs:  all
C_ZIEL:
          ld de,Z_TXT         ; "TAR"
          call Q_IN
          ld (ZIEL),a
; ---------------------------------------------------------------
; NEWOTH   Read the target drive into the other panel, all files.
;   Regs:  all
NEWOTH:
          call DROP
; ---------------------------------------------------------------
; CHKOTH   As NEWOTH, but only if the other panel has no list
;          yet. Nothing happens with one panel, or if source and
;          target are the same drive.
;   Regs:  all
CHKOTH:
          call OTHER
          ret z
          ld a,(OFPTR)
          or a
          ret nz                ; it is in memory
          call EXCH
          call WLDALL
          jp EXCH
; ---------------------------------------------------------------
; K_CPY    F2: CPY, then read the other panel again if something
;          was copied.
;   Regs:  all
K_CPY:
          xor a
          ld (COPIED),a
          call CP_FILE
          ld a,(COPIED)
          or a
          ret z
          ld a,(OFPTR)
          or a
          jr z,CHKOTH           ; removed by COMBUF
; ---------------------------------------------------------------
; RDOTH    Read the other panel again. Its file mask and current
;          file stay, its marks are lost.
;   Regs:  all
RDOTH:
          call OTHER
          ret z
          call EXCH
          call SV_FMSK
          call REREAD
          jp EXCH
; ---------------------------------------------------------------
; K_VIEW   BS: change between the normal list and two panels.
;          Waits until the key is released.
;   Regs:  all
K_VIEW:
          ld hl,(KBWP)
          ld a,h
          cp l
          jr nz,KV_02           ; more keys of a macro are waiting
KV_01:
          call KEYDRCT          ; BS must not repeat
          or a
          jr nz,KV_01
KV_02:
          call SRCS3
          jr z,KV_03
          xor a                 ; the other panel may change the directory
          ld (DIROK),a
KV_03:
          ld hl,TWO
          ld a,(hl)
          xor 1
          ld (hl),a
          jr nz,NEWOTH
          call DROP
          call CLS
          ld a,(MORE)
          or a
          ret z
          call SV_FMSK          ; there is more room for the list now
          jp REREAD

; ---------------------------------------------------------------
; IMASK    MSK: enter the file mask. Empty = all files.
;   Regs:  all
IMASK:
          ld hl,MI_TXT
          ld de,&0B03
          call INPUT
          ret c
          jp z,WLDALL       ; empty: all files
          ld de,FMASK
          call SETFN
          ret c
          call SV_FMSK
          jp RDSRC

; ---------------------------------------------------------------
; SETFCN   Drive QUELLE and a name typed in into the FCB of the
;          source.
;   In:    HL = name, ended by CR
;   Out:   as SETFN
;   Regs:  AF, BC, DE, HL
SETFCN:   ; name HL into the FCB
          call SETFCB
          ld de,FCB+&09
; ---------------------------------------------------------------
; SETFN    Check a file name and store it with 8 + 3 characters.
;          * is replaced by ? up to the end of the part;
;          characters behind it are refused, also a name that
;          begins with the dot.
;   In:    HL = name, ended by CR. DE = target
;   Out:   NC = done, DE = DE + 11. CY = invalid name, already
;          shown
;   Regs:  AF, BC, DE, HL
SETFN:
          push hl
          ld a,(hl)         ; no name before the dot?
          cp "."
          jr z,SF_ER
          ld b,9              ; name: 8 characters and end
          call SF_CK
          jr c,SF_ER
          cp CR
          jr z,SF_06
          ld b,4              ; extension: 3 characters and end
          call SF_CK
          jr c,SF_ER
          cp CR
          jr z,SF_06
SF_ER:    ; error in filename
          ld a,157
          call FEHLER
          pop hl
          ret

; ---------------------------------------------------------------
; SF_CK    Check one part of a file name.
;   In:    HL = text, B = number of characters + 1
;   Out:   HL = behind the part, A = its end (dot or CR). CY =
;          too long or characters behind *
;   Regs:  AF, BC, HL
SF_CK:    ; up to B-1 characters, then "." or CR (in A). CY = too long, or
          ; something behind *
          ld c,0
SF_03:
          ld a,(hl)
          inc hl
          cp "."
          ret z
          cp CR
          ret z
          inc c               ; was the last one *?
          jr z,SF_05
          ld c,0
          cp "*"
          jr nz,SF_04
          dec c
SF_04:
          djnz SF_03
SF_05:
          scf
          ret

SF_06:
          pop hl

          ld b,&08
          call SF_07
          ld b,&03
          ld a,(hl)
          cp CR
          jr z,SF_08
          inc hl

SF_07:    ; copy up to B characters
          ld a,(hl)
          cp "*"            ; all further characters?
          jr z,SF_11
          cp "."
          jr z,SF_08
          cp CR
          jr z,SF_08
          ld (de),a
          inc hl
          inc de
          djnz SF_07

SF_08:
          ld a,b
          or a
          ret z
          ld a," "          ; blanks

SF_09:    ; fill up with blanks or wildcards
          ld (de),a
          inc de
          djnz SF_09

          ret

SF_11:
          inc hl
          ld a,"?"
          jr SF_09

; ---------------------------------------------------------------
; ISDISK   Is a CE-1600F connected?
;   Out:   CY = yes
;   Regs:  AF
ISDISK:
          ld a,(ROMBITS)
          rrca
          rrca
          rrca              ; bit 2
          ret

; ---------------------------------------------------------------
; ISMEP    Is a MEP (r2 or later) or the host drive of Calc-U
;          present? Bit 0 of ROMBITS must be set, and the pointer
;          at bank 7, 4011H must lead to the device name S3. Uses
;          ASTR.
;   Out:   CY = yes
;   Regs:  all
ISMEP:
          ld a,(ROMBITS)
          rrca              ; bit 0: a ROM in bank 7
          ret nc
          ld hl,MEPNAME
          call IM_01        ; address of the name
          call IM_01        ; its first two characters
          ld de,"3"*256+"S"
          or a
          sbc hl,de
          scf
          ret z
          ccf
          ret
IM_01:    ; HL = word at HL in bank 7
          in a,($31)
          or %00001110      ; page 4000H: bank 7
          ld b,a
          ld c,2
          ld de,ASTR
          call BANKCPY
          ld hl,(ASTR)
          ret

; ---------------------------------------------------------------
; RDCFG    Find a setting in DWX.CFG, a line such as MENU=5.
;   In:    DE = text to find, ended by 0. CFGDATA
;   Out:   CY = found, with a digit from 1 to 9: A = digit - 1
;   Regs:  AF, BC, DE, HL
RDCFG:
          ld hl,CFGDATA
          ld bc,TXTADR-CFGDATA
RM_01:
          ld a,LF
          or a              ; NC
          cpir              ; next line
          ret nz
          push hl
          push de
RM_02:
          ld a,(de)
          or a
          jr z,RM_03        ; found
          cp (hl)
          inc hl
          inc de
          jr z,RM_02
          pop de
          pop hl
          jr RM_01
RM_03:
          pop de
          pop de
          ld a,(hl)
          sub "1"
          cp 9              ; NC: 0 or no digit
          ret

; ---------------------------------------------------------------
; EXIT     End the program: old memory bank, clear the display,
;          back to BASIC.
;   Out:   does not return
;   Regs:  all
EXIT:
          ld a,(BANK)         ; memory bank as at program start
          out (031h),a
          call CLS
          call BASPARES       ; BASIC parameters as after a reset
          jp RESCA            ; back to BASIC

; ---------------------------------------------------------------
; WLDALL   Set the file mask for all files and read the source
;          drive.
;   Out:   as RDSRC
;   Regs:  all
WLDALL:   ; all files, read the drive
          call SETWLD
          jp RDSRC

; ---------------------------------------------------------------
; SETWLD   Set and save the file mask for all files.
;   Regs:  BC, DE, HL
SETWLD:
          call WLDMSK
          jp SV_FMSK

; ---------------------------------------------------------------
; DOKEY    Search a key in a table and run its routine. Table:
;          key (1 byte), routine (2 bytes), ... , 0. A routine
;          that is found does not return to the caller of DOKEY
;          but to the address below it on the stack: push the
;          address to go on with, then call DOKEY.
;   In:    A = key, HL = table, stack: address to go on with
;   Out:   only if not found: A = key
;   Regs:  AF, B, DE, HL
DOKEY:
          ld b,a
DK_01:
          ld a,(hl)
          inc hl
          or a
          jr z,DK_02
          cp b
          ld e,(hl)
          inc hl
          ld d,(hl)
          inc hl
          jr nz,DK_01
          pop hl          ; not back to the caller
          push de
          ret             ; jump to the routine
DK_02:
          ld a,b
          ret

; key tables: key, routine. 0 = end
KT_LST:
          DEFB SPACE
          DEFW K_MARK
          DEFB UPDN
          DEFW DEMK_ALL
          DEFB RCL
          DEFW TGL_MK
          DEFB CUP
          DEFW K_UP
          DEFB CDN
          DEFW K_DOWN
          DEFB CLEFT
          DEFW K_LEFT
          DEFB CRIGHT
          DEFW K_RIGHT
          DEFB 0
KT_GEN:
          DEFB DEF
          DEFW K_DEF
          DEFB MODE
          DEFW EXIT
          DEFB ENTER
          DEFW RUNIT
          DEFB KBII
          DEFW SWAP
          DEFB SML
          DEFW K_SORT
          DEFB BS
          DEFW K_VIEW
          DEFB CTRL
          DEFW K_MENU
          DEFB 0
KT_L1:    ; first menu layer
          DEFB F1
          DEFW INFO
          DEFB F2
          DEFW K_CPY
          DEFB F3
          DEFW KILL
          DEFB F4
          DEFW IMASK
          DEFB F5
          DEFW C_QUELL
          DEFB F6
          DEFW C_ZIEL
          DEFB 0
KT_L2:    ; second menu layer
          DEFB F1
          DEFW INFO
          DEFB F2
          DEFW RENAME
          DEFB F3
          DEFW VIEW
          DEFB F4
          DEFW IMASK
          DEFB F5
          DEFW PROTECT
          DEFB F6
          DEFW TOUCH
          DEFB 0

K_UP:     ; previous file
          ld a,(FPTR)
          cp 2            ; first file or no file (COM1:)?
          ret c
          dec a
          jr K_SET

K_DOWN:   ; next file
          ld a,(FPTR)
          ld hl,COUNT
          cp (hl)
          ret nc          ; last file
          inc a
          jr K_SET

K_RIGHT:  ; end of the list
          ld a,(COUNT)
          jr K_SET

K_LEFT:   ; begin of the list
          ld a,1
K_SET:
          ld (FPTR),a
          ret

K_MARK:   ; toggle the mark of the current file
          ld a,(COUNT)
          or a
          ret z           ; empty list, nothing to mark
          ld a,(FPTR)
          jr MARK

; ---------------------------------------------------------------
; K_MENU   CTRL: hide the menu line at once, or show it. After
;          showing it disappears again as set with MENU=n.
;   In:    stack: MN_LOOP
;   Regs:  AF, HL
K_MENU:
          ld a,(HIDDEN)
          dec a
          ret z             ; hidden: MN_LOOP shows it
          pop hl
          jp MNLP_06

; ---------------------------------------------------------------
; K_SORT   SML: switch between alphabetical order and the order
;          on the drive. Reads the drive again: the marks are
;          lost, the current file stays. Two panels: both are
;          read.
;   Regs:  all
K_SORT:
          xor a
          ld (DIROK),a      ; read the directories as well
          ld hl,UNSORT
          ld a,(hl)
          xor 1
          ld (hl),a
          call SV_FMSK
          call REREAD
          jp RDOTH

; ---------------------------------------------------------------
; K_FIND   SHIFT + letter: go to the next file that begins with
;          this letter, after the end of the list from its start.
;   In:    A = small letter
;   Regs:  AF, BC, DE, HL
K_FIND:
          and &DF
          ld c,a
          ld a,(COUNT)
          or a
          ret z           ; empty list
          ld b,a          ; every file once, the current one last
          ld a,(FPTR)
KF_01:
          ld hl,COUNT
          cp (hl)
          jr c,KF_02
          xor a           ; end of the list: from its start
KF_02:
          call GFNADR
          inc a
          ld e,a
          ld a,(hl)
          and &DF
          cp c
          ld a,e
          jr z,K_SET
          djnz KF_01
          ret

K_DEF:    ; change the menu layer
          ld a,(LAYER)
          cpl
          ld (LAYER),a
          ret

; ---------------------------------------------------------------
; WLDMSK   Set the file mask for all files, without saving it.
;   Regs:  BC, DE, HL
WLDMSK:
          ld hl,FMASK
          ld a,WLDCRD
          ld bc,FNLEN-1
; ---------------------------------------------------------------
; FILL     Fill memory with a value.
;   In:    HL = start, BC = number - 1, A = value
;   Regs:  BC, DE, HL
FILL:     ; HL = start, BC = number - 1, A = value
          ld d,h
          ld e,l
          inc de
          ld (hl),a
          ldir
          ret

; ---------------------------------------------------------------
; SYMBOL   Switch off the status symbols Busy, Small, CTRL, S and
;          KBII. Small = off also means capital letters.
;   Regs:  AF, B
SYMBOL:
          ld b,$00          ; DEF , I , II , III , Small , - , Shift , Busy
          call SMBLRD
          and %11110110     ; Small and Busy off
          call SMBLSET
          ld b,002h         ; KBII, - , - , - , S , - , CTRL , bat
          call SMBLRD
          and %01110101     ; CTRL, S and KBII off
          jp SMBLSET

; ---------------------------------------------------------------
; GFNAD1   As GFNADR, but A = 1 for the first entry.
;   In:    A = number, 1 = first
;   Out:   HL = address, A = A - 1
;   Regs:  AF, HL
GFNAD1:
          dec a
; ---------------------------------------------------------------
; GFNADR   Address of an entry. The mark of the entry before is
;          the byte before this address.
;   In:    A = number, 0 = first
;   Out:   HL = address
;   Regs:  F, HL
GFNADR:
          push de
          ld de,(LSTADR)
          call GFN_01
          pop de
          ret
GFN_01:   ; the same with DE = start of the list
          ld l,a
          ld h,0
          add hl,hl         ; * 16 = FBFLEN
          add hl,hl
          add hl,hl
          add hl,hl
          add hl,de
          ret

; ---------------------------------------------------------------
; MARK     Toggle the mark of a file and count the marks.
;   In:    A = number, 1 = first
;   Regs:  F, HL
MARK:
          call ISDIR
          ret c             ; directories cannot be marked
          push af
          call GFNADR
          dec hl
          ld a,(hl)
          xor 1
          ld (hl),a
          ld hl,MARKED
          jr z,MK_02
          inc (hl)
          inc (hl)
MK_02:
          dec (hl)
          pop af
          ret

; ---------------------------------------------------------------
; TGL_MK   Toggle the marks of all files.
;   Regs:  AF, HL
TGL_MK:
          ld a,(COUNT)
TGL_01:
          or a
          ret z
          call MARK
          dec a
          jr TGL_01

; ---------------------------------------------------------------
; DEMK_ALL Remove all marks.
;   Regs:  AF, B, HL
DEMK_ALL:
          xor a
DM_01:
          call NXTMK
          ret z
          call MARK
          jr DM_01

; ---------------------------------------------------------------
; MENTXT   Clear the menu line and print a text there.
;   In:    DE = text, ended by 0
;   Regs:  AF, DE
MENTXT:
          call MENLIN
          jp PRTSTR

; ---------------------------------------------------------------
; INKEY2   As INKEY, with blinking cursor.
;   Out:   A = key code
;   Regs:  AF
INKEY2:
          ld a,002h
          jr IN_06

; ---------------------------------------------------------------
; INKEY    Wait for a key, no cursor. SHIFT is handled here, OFF
;          switches the computer off. SML is returned as a key;
;          with INKEY2 it switches to small letters.
;   Out:   A = key code
;   Regs:  AF
INKEY:
          xor a
IN_06:
          push de
          push bc
          ld e,a            ; E = cursor type, 0 = INKEY

IN_04:
          in a,(01bh)
          and 002h
          jr z,IN_05
          call BRRESET
IN_05:
          ld a,e
          call CRSRSTA
          call KEYGET
          push af
          xor a
          call CRSRSTA
          pop af
          ld c,&02          ; symbol SHIFT
          cp SHIFT
          jr z,IN_07
          cp KOFF
          jr z,IN_08
          cp SML
          jr nz,IN_09
          ld a,e
          or a
          ld c,&08          ; symbol Small
          jr nz,IN_07
          ld a,SML
IN_09:

          push af
          ld b,000h
          call SMBLRD
          res 1,a
          call SMBLSET
          pop af
          pop bc
          pop de
          ret

IN_07:    ; toggle symbol C
          ld b,000h
          call SMBLRD
          xor c
          call SMBLSET
          jr IN_04

IN_08:
          push de
          call OFF
          pop de
          jr IN_04

; ---------------------------------------------------------------
; MENUE    Print the menu line of the current layer. "+" = more
;          files on the drive than in the list.
;   Regs:  all
MENUE:
          ld a,(BANK)       ; memory bank, may have been changed
          out (031h),a
          ld a,(LAYER)
          or a
          ld de,MN2_TX
          jr nz,MN2_01
          ld de,M_TXT1
          call MENTXT
          ld de,&1103
          ld a,(QUELLE)
          call PRDRV
          ld de,&1503
          ld a,(ZIEL)
          call PRDRV
          jr MEN_EX
MN2_01:
          call MENTXT
MEN_EX:
          ld a,(MORE)       ; "+" = more files than the list can hold
          or a
          jr z,INVLIN
          ld de,&1803
          call CRSRSET
          ld a,"+"
          call PRTAKKU

; ---------------------------------------------------------------
; INVLIN   Invert the menu line.
;   Regs:  AF, DE
INVLIN:
          ld de,&0003
          ld a,26
          jp RVSCHR

; ---------------------------------------------------------------
; PRDRV    Print a drive with colon.
;   In:    A = drive letter, DE = position
;   Regs:  AF, DE, HL
PRDRV:
          push af
          call CRSRSET
          pop af
          call Q_TEXT
          call PRTSTR
          ld a,":"
          jp PRTAKKU

; ---------------------------------------------------------------
; C_QUELL  Change the source drive (German: Quelle). Back to the
;          old one after an error.
;   Regs:  all
C_QUELL:
          ld de,S_TXT         ; "SRC"
          call Q_IN

          ld hl,QUELLE
          ld b,(hl)
          push bc             ; old drive
          ld (hl),a
          ld hl,0
          ld (DIRCNT),hl      ; DIROK as well: read the directories again
          call SAMDRV
          call z,DROP         ; one list is enough
          call WLDALL
          pop bc
          jr nc,CQ_01
          ld a,b              ; error: back to the old drive
          ld (QUELLE),a
          call RDSRC
CQ_01:
          jp CHKOTH

; ---------------------------------------------------------------
; Q_IN     Wait for a drive key.
;   Out:   A = drive letter (C X Y 3 2 1) or MODE
;   Regs:  AF, BC, DE, HL
Q_IN:     ; MODE leaves the calling function
          call MENTXT
          PRINT Q_TXT
QI_02:
          call INKEY
          cp MODE
          jr nz,QI_03
          pop hl
          ret
QI_03:
          cp KBII
          ld b,"1"
          jr z,QI_01
          sub F2
          cp F6-F2+1
          jr nc,QI_02
          ld e,a
          ld d,0
          ld hl,Q_DRV
          add hl,de
          ld b,(hl)
QI_01:
          ld a,b
          ret

Q_DRV:    DEFB "CXY32"        ; F2 to F6

; ---------------------------------------------------------------
; SHOWDIR  Show the files of the list, marked ones inverted.
;          LINES = number of lines: 3, or 4 while the menu is
;          hidden. Two panels: only the active one.
;   In:    A = number of the first file
;   Regs:  BC, DE, HL
SHOWDIR:
          push af
          ld c,a                  ; C = number of the file
          call GFNAD1
          ld a,(TWO)
          or a
          jr z,SD_00
          ld a,(SIDE)
          ld d,a
          ld a,(COUNT)
          call SHOWPN
          ld e,0
          jr SD_06
SD_00:
          call DEL1LIN            ; line 0: the one with the path is longer
          ex de,hl                ; DE = entry
          ld b,0                  ; B = line
          ld a,(COUNT)
          or a
          jr z,SD_04
SD_01:
          push de
          ld d,1                  ; X-pos = 1
          ld e,b                  ; Y-pos
          call CRSRSET
          pop de
          push bc
          push de
          call SHOWFL
          pop hl
          pop bc
          ld de,FBFLEN-1
          add hl,de
          ld a,(hl)               ; marked?
          inc hl
          or a
          jr z,SD_02
          ld d,1                  ; then invert
          ld e,b
          ld a,18
          call RVSCHR
SD_02:
          ex de,hl                ; next entry
          inc b
          inc c
          ld a,(COUNT)
          cp c
          jr c,SD_04              ; end of the list
          ld a,(LINES)
          cp b
          jr nz,SD_01
          jr SD_05
SD_04:    ; clear the lines left
          ld a,(LINES)
          cp b
          jr z,SD_05
          ld a,b
          call DEL1LIN
          inc b
          jr SD_04
SD_05:
          ld de,0                 ; mark in front of the first one
SD_06:
          ld hl,ARROW
          call PRTAT
          pop af
          ret

; ---------------------------------------------------------------
; SHOWOTH  Show the other panel, from its current file on.
;   In:    LINES
;   Regs:  AF, BC, DE, HL
SHOWOTH:
          ld a,(TWO)
          or a
          ret z
          ld hl,(LSTEND)        ; the list was moved from DIRMEM to LSTEND
          ld de,(OLSTADR)
          add hl,de
          ld de,65536-DIRMEM
          add hl,de
          ld a,(OFPTR)
          ld c,a
          dec a
          ex de,hl
          call GFN_01
          ld a,(SIDE)
          xor 13
          ld d,a
          ld a,(OCOUNT)
; ---------------------------------------------------------------
; SHOWPN   Show one panel: 13 columns, mark and name. The dot is
;          replaced by ! (write-protected) or / (directory),
;          marked files are inverted.
;   In:    HL = first entry, C = its number, A = number of files
;          in the list, D = column, LINES
;   Out:   D as before
;   Regs:  AF, BC, E, HL
SHOWPN:
          or a
          jr z,SP_01
          sub c
          inc a
SP_01:
          ld b,a                ; B = entries left
          ld e,0
SP_02:
          call CRSRSET
          call PRBLNK
          ld a,b
          or a
          jr z,SP_05
          push bc
          push de
          ex de,hl
          call PRENT
          ld de,FBFLEN-FNLEN
          add hl,de
          ld a,(hl)             ; marked?
          inc hl
          pop de
          or a
          jr z,SP_04
          inc d
          ld a,12
          call RVSCHR
          dec d
SP_04:
          pop bc
          dec b
          jr SP_07
SP_05:
          ld b,12
SP_06:
          call PRBLNK
          djnz SP_06            ; B = 0 again
SP_07:
          inc e
          ld a,(LINES)
          cp e
          jr nz,SP_02
          ret

; ---------------------------------------------------------------
; SHOWFL   Print a list entry. File: name, length. Directory:
;          name and <DIR>. Entry ..: with the path.
;   In:    DE = entry
;   Regs:  AF, BC, DE, HL, IX
SHOWFL:
          ld c,0
          ld hl,FNLEN-1
          add hl,de
          ld a,(hl)
          cp "/"            ; directory?
          jr nz,SFL_01
          ld a,(de)
          cp "."
          jr z,SFL_03
          ld b,8
          call PN_01
          ld a,(de)         ; extension?
          cp " "
          jr z,SFL_02       ; no: blank instead of the dot
          ld a,"."
SFL_02:
          call PN_03
          ld de,DIR_TX
          jp PRTSTR

SFL_03:   ; "..": show the path as well, the last 22 characters of it
          ld b,3
          call PN_01        ; ".. " from the entry
          ld hl,PATH
          ld bc,PATHLN
          ld a,CR
          cpir              ; HL = end + 1
          ld de,-23
          add hl,de
          ld de,PATH
          or a
          sbc hl,de
          jr c,SFL_05       ; shorter
          jr z,SFL_05
          add hl,de
          ex de,hl
          ld b,3            ; the first three are replaced by dots
SFL_04:
          call PRDOT
          inc de
          djnz SFL_04
SFL_05:
          ld a,CR
          jp PRTASTR

SFL_01:
          call PRENT
          inc de            ; behind the attribute
          call PRBLNK
          jp PRLEN
; ---------------------------------------------------------------
; PRENT    Print the name of a list entry, 12 characters. The
;          attribute ! or / takes the place of the dot.
;   In:    DE = entry
;   Out:   HL = address of the attribute, DE = the same
;   Regs:  AF, BC, DE, HL
PRENT:
          ld hl,FNLEN-1
          add hl,de
          ld bc,8*256
          call PN_01
          ld a,(hl)         ; attribute
          cp " "
          jr nz,PE_01
          ld a,"."
PE_01:
          jp PN_03

; ---------------------------------------------------------------
; PRTAT    Print a text at a position.
;   In:    HL = text, ended by 0. DE = position (D = column, E =
;          line)
;   Regs:  AF, DE, HL
PRTAT:    ; text HL at position DE
          call CRSRSET
          ex de,hl
          jp PRTSTR

; ---------------------------------------------------------------
; MENLIN   Clear the menu line, cursor to its start.
;   Regs:  AF
MENLIN:
          ld a,3

; ---------------------------------------------------------------
; CLRLIN   Clear a line of the display and set the cursor to its
;          start.
;   In:    A = line, 0 to 3
;   Regs:  AF
CLRLIN:
          push de
          push af
          call DEL1LIN
          pop af
          ld e,a
          ld d,0
          call CRSRSET
          pop de
          ret

; -----------------------------------------------------------------
; variables and texts
; -----------------------------------------------------------------

;              "12345678123"

M_TXT1:
          DEFB " INF CPY KIL MSK"
          DEFB 0

DOTS:     DEFB "..         " ; list entry for one level up
          DEFB "/",0,0,0,0
DIR_TX:   DEFB " <DIR>",0

DRVTAB:   ; drive letter, name as in the FCB
          DEFB "XX",0,0,0
          DEFB "YY",0,0,0
          DEFB "1S1",0,0
          DEFB "2S2",0,0
          DEFB "3S3",0,0
          DEFB "CCOM",0

ARROW:    ; mark of the current file, code AFh looks like >>
          DEFB &AF
          DEFB &00

ANZERG:
          DEFB " Free on "
          DEFB 0

ANZBYT:
          DEFB " Bytes"
          DEFB &00

KLTX01:
          DEFB "Kill "
          DEFB &22
          DEFB &00

DEL_TX:
          DEFB "Delete..."
          DEFB &00

BES_TXT:
          DEFB "Confirm each?"

JANEIN:   ; must follow BES_TXT directly
          DEFB " [Y/N]:"
          DEFB &00

POWERI:
          DEFB "I=",0

POWERE:
          DEFB ",E="
          DEFB 0

VIEWTX:   DEFB "VIEW=",0

S_TXT:    DEFB "SRC",0
Z_TXT:    DEFB "TAR"
          DEFB $00

; -----------------------------------------------------------

RNTX01:
          DEFB "B"

RNTX04:
          DEFB "LOAD"
          DEFB &22

RNTX02:   ; must follow directly, the text is built from here on (D-13)
          ; it overwrites the file list, the program ends then
ENDADR:

PATHLN    EQU 27
DIRMAX    EQU 48         ; directories in memory, including ".."
DIRMEM    EQU ENDADR
          ; directories and file list, up to the end of free memory (MEMTOP). Entry, 16 bytes:
          ; 11 name, 1 attribute, 3 length, 1 mark
; ************************************************************************
; marker for the KDE editor kate, to treat this file as z80.asm
; kate: hl z80;
