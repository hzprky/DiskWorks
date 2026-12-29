# DWX – Routines

Status: 2026-12-29, version 27.6.0. This document and the comment headers in `dwx.asm` are generated from the same descriptions.

DWX is written for the Sharp PC-1600 (SC7852, Z80 instruction set) and assembled with `zasm`. This document describes the routines for use in other programs.

## 1. Conventions

- **Names** are at most eight characters long. Labels like `CPX_04` are jump targets inside a routine.
- **CY = error.** File routines return the BASIC error number in A. "Already shown" means that the user has seen the message.
- **"Changed"** lists the registers whose contents are lost. Everything else is kept. The information was checked in the emulator with the Old and the New ROM for 55 routines; for routines that wait for a key it comes from reading the code.
- **Texts** end with 0, input ends with CR (`0DH`).
- **File names** have 11 characters, 8 + 3, filled with blanks, plus one byte for the attribute (`FNLEN` = 12).
- **Drives** are single letters: `X`, `Y`, `1`, `2`, `3` for S1: to S3:, `C` for COM1:. `QUELLE` is the source drive (German: Quelle), `ZIEL` the target drive (German: Ziel).

## 2. How to reuse a routine

1. Copy the routine and everything listed under "Needs", with the same names.
2. "Follows directly" means that the routine runs on into the next one. Keep the order.
3. ROM addresses and system variables are defined in `df.asm`. Take the lines you need.
4. Routines that use `QUELLE`, `FMASK`, `FCB` or `TRANAD` expect these to be set.
5. The source is free for noncommercial use: PolyForm Noncommercial License 1.0.0. Keep the line `Required Notice:`.

Good starting points: `INPUT` or `INPEDT` for text input, `MENASK` for questions, `FEHLER` for error texts, `FILE` for file access, `DOKEY` for key tables, `COMHLD`/`COMGO`/`COMBUF` for safe reception over COM1:.

## 3. Reusable routines

### 3.1 Keyboard and input

**`DOKEY`** – Search a key in a table and run its routine. Table: key (1 byte), routine (2 bytes), ... , 0. A routine that is found does not return to the caller of DOKEY but to the address below it on the stack: push the address to go on with, then call DOKEY.

- In: A = key, HL = table, stack: address to go on with
- Out: only if not found: A = key
- Changed: AF, B, DE, HL

**`INPUT`** – Text input in the menu line, 15 characters at most, empty at the start. Keys: cursor left and right, BS, CL = clear, ENTER, MODE. Characters are inserted at the cursor.

- In: HL = text to show, DE = position of the input (D = column, E = 3)
- Out: HL = ASTR, the input, ended by CR. CY = MODE pressed. Z = nothing entered (check CY first)
- Changed: AF, BC, DE, HL
- Needs: routines `CLRAST`, `INPEDT` (follows directly)

**`INPEDT`** – As INPUT, but edit the text already in ASTR. A character typed first replaces it, any other key edits it.

- In: as INPUT. ASTR: text, filled with CR up to 16 bytes
- Out: as INPUT
- Changed: AF, BC, DE, HL
- Needs: routines `CLRAST`, `INKEY2`, `MENLIN`; ROM `CRSRSET`, `PRTAKKU`, `PRTSTR`; data `ASTR`

**`CLRAST`** – Fill ASTR with 16 CR.

- Changed: DE, HL (CY unchanged)
- Needs: data `ASTR`

**`YESNO`** – Wait for Y, N or MODE. Small letters are accepted.

- Out: Y: CY and NZ. N: NC and NZ. MODE: NC and Z
- Changed: AF
- Needs: routines `INKEY2`

**`MENASK`** – Show a question in the menu line, then YESNO.

- In: DE = text
- Out: as YESNO
- Changed: AF, DE
- Needs: routines `MENTXT`, `YESNO` (follows directly)

**`INKEY`** – Wait for a key, no cursor. SHIFT is handled here, OFF switches the computer off. SML is returned as a key; with INKEY2 it switches to small letters.

- Out: A = key code
- Changed: AF
- Needs: ROM `BRRESET`, `CRSRSTA`, `KEYGET`, `OFF`, `SMBLRD`, `SMBLSET`

**`INKEY2`** – As INKEY, with blinking cursor.

- Out: A = key code
- Changed: AF
- Needs: routines `INKEY`

**`NAMAST`** – Name of a list entry into ASTR as NAME.EXT, without blanks. The rest of ASTR is CR.

- In: A = number of the entry
- Out: C = length
- Changed: AF, BC, DE, HL
- Needs: routines `BLDFN`, `CLRAST`, `GFNAD1`; data `ASTR`

### 3.2 Display

**`MENLIN`** – Clear the menu line, cursor to its start.

- Changed: AF
- Needs: routines `CLRLIN` (follows directly)

**`MENTXT`** – Clear the menu line and print a text there.

- In: DE = text, ended by 0
- Changed: AF, DE
- Needs: routines `MENLIN`; ROM `PRTSTR`

**`INVLIN`** – Invert the menu line.

- Changed: AF, DE
- Needs: ROM `RVSCHR`

**`AOUT`** – Print A as two hexadecimal digits.

- In: A
- Changed: AF
- Needs: ROM `PRTAKKU`

**`PRDOT`** – Print a dot.

- Changed: A
- Needs: routines `PRBLNK`

**`PRBLNK`** – Print a blank.

- Changed: A
- Needs: ROM `PRTAKKU`

**`PRNUMA`** – Print A as decimal number.

- In: A
- Changed: AF, BC, DE, HL, IX
- Needs: routines `PRNUM` (follows directly)

**`PRNUM`** – Print HL as decimal number. Uses BSTR.

- In: HL
- Changed: AF, BC, DE, HL, IX
- Needs: routines `PRLEN`; ROM `STRCNV`; data `BSTR`

**`PRNAM`** – Print a file name as NAME.EXT.

- In: DE = name, 11 characters. C = character to leave out: " " = no blanks, 0 = print all
- Out: DE = DE + 11
- Changed: AF, B, DE
- Needs: ROM `PRTAKKU`

**`FEHLER`** – Show an error number and its text (table ERRTAB), beep and wait for a key. Unknown numbers get the text Error. 1 to 4 are own messages, shown without number.

- In: A = error number
- Out: CY
- Changed: all
- Needs: routines `FEAUS`, `MENLIN`, `PRBLNK`, `PRNUMA`; ROM `PRTSTR`; data `COM_TX`, `ERRTAB`

**`FEAUS`** – Show an error text inverted in the menu line, beep and wait for a key.

- In: DE = text, ended by 0
- Out: CY
- Changed: AF, BC, DE
- Needs: routines `INKEY2`, `INVLIN`, `MENTXT`; ROM `SOUT`

**`PRPCT`** – Print HL as decimal number with a percent sign.

- In: HL
- Changed: AF, BC, DE, HL, IX
- Needs: routines `PRNUM`; ROM `PRTAKKU`

**`PRTAT`** – Print a text at a position.

- In: HL = text, ended by 0. DE = position (D = column, E = line)
- Changed: AF, DE, HL
- Needs: ROM `CRSRSET`, `PRTSTR`

### 3.3 Hardware

**`ISDISK`** – Is a CE-1600F connected?

- Out: CY = yes
- Changed: AF
- Needs: data `ROMBITS`

**`ISMEP`** – Is a MEP (r2 or later) or the host drive of Calc-U present? Bit 0 of ROMBITS must be set, and the pointer at bank 7, 4011H must lead to the device name S3. Uses ASTR.

- Out: CY = yes
- Changed: all
- Needs: ROM `BANKCPY`, `MEPNAME`; data `ASTR`, `ROMBITS`

**`BATTI`** – Measure a battery 16 times and print the mean \* 3 - DE as percentage.

- In: C = TIMER function: 18h internal, 1Ah CE-1600F. DE = offset: 496 internal, 557 CE-1600F
- Changed: AF, BC, DE, HL, IX
- Needs: routines `PRPCT` (follows directly); ROM `TIMER`

### 3.4 Files

**`FILE`** – Call a file function of the ROM (IOCS) and report errors in one way.

- In: C = function, DE = FCB
- Out: NC = done. CY = error, A = number; 162 = end of file
- Changed: AF
- Needs: ROM `XFILE`; data `ERRCODE`

**`SETBUF`** – File data and directory entries go to TRDATA.

- Out: HL = TRDATA
- Changed: HL
- Needs: data `TRANAD`, `TRDATA`

**`RDREC`** – Read the next block of the source file.

- In: TRANAD
- Out: as FILE
- Changed: AF, C, DE
- Needs: routines `FILE1` (follows directly)

**`FILE1`** – As FILE, with the FCB of the source.

- In: C = function
- Out: as FILE
- Changed: AF, DE
- Needs: routines `FILE` (follows directly); data `FCB`

**`WRITE2`** – Write 256 bytes from (TRANAD) to the target file.

- Out: as FILE
- Changed: AF, C, DE
- Needs: routines `FILE`; data `FCB2`

**`OPENFF`** – Open the file in QUELLE and FMASK for reading.

- Out: CY = error, already shown
- Changed: all
- Needs: routines `FILE1E` (follows directly), `SETFCB`

**`CLOSE1`** – Close the source file.

- Out: as FILE
- Changed: AF, DE
- Needs: routines `CLOSEF` (follows directly); data `FCB`

**`CLOSEF`** – Close a file.

- In: DE = FCB
- Out: as FILE
- Changed: AF
- Needs: routines `FILE`

**`CLOSEALL`** – Close target and source file.

- Out: as FILE for the source
- Changed: AF, DE
- Needs: routines `CLOSE1` (follows directly), `CLOSEF`; data `FCB2`

**`SETFCB`** – Fill the FCB of the source from QUELLE and FMASK.

- Out: DE = FCB
- Changed: AF, BC, DE
- Needs: routines `CPDRV`, `CPYFN`; data `FCB`

**`CPDRV`** – Copy the name of a drive, 4 characters as in an FCB.

- In: A = drive letter, DE = target
- Out: DE = DE + 4
- Changed: F, BC, DE, HL
- Needs: routines `Q_TEXT`

**`Q_TEXT`** – Find the name of a drive.

- In: A = drive letter, must be in DRVTAB
- Out: DE and HL = name, 4 characters, filled with 0
- Changed: F, DE, HL
- Needs: data `DRVTAB`

**`SETFN`** – Check a file name and store it with 8 + 3 characters. \* is replaced by ? up to the end of the part; characters behind it are refused, also a name that begins with the dot.

- In: HL = name, ended by CR. DE = target
- Out: NC = done, DE = DE + 11. CY = invalid name, already shown
- Changed: AF, BC, DE, HL
- Needs: routines `FEHLER`, `SF_CK`

**`CPYFN`** – Copy a file name with attribute (12 bytes).

- In: HL = source, DE = target
- Changed: BC, DE, HL (CY unchanged)

**`BLDFN`** – Build DRIVE:NAME.EXT without blanks, as BASIC wants it. The drive is QUELLE.

- In: HL = name, 11 characters. DE = target. C = counter
- Out: DE = end of the text, C = C + length
- Changed: AF, BC, DE, HL
- Needs: routines `Q_TEXT`

**`FILE1E`** – As FILE1, errors are shown.

- In: C = function
- Out: CY = error, already shown
- Changed: all
- Needs: routines `FEHLER`, `FILE1`

**`SETFCN`** – Drive QUELLE and a name typed in into the FCB of the source.

- In: HL = name, ended by CR
- Out: as SETFN
- Changed: AF, BC, DE, HL
- Needs: routines `SETFCB`, `SETFN` (follows directly); data `FCB`

**`SF_CK`** – Check one part of a file name.

- In: HL = text, B = number of characters + 1
- Out: HL = behind the part, A = its end (dot or CR). CY = too long or characters behind \*
- Changed: AF, BC, HL

### 3.5 File list

**`PRLEN`** – Print a file length with 5 characters, right-aligned. From 64 KB on in KB (68K), from 10000 KB on >9MB. Uses BSTR.

- In: DE = length, 3 bytes, low byte first
- Changed: AF, BC, DE, HL, IX
- Needs: routines `PRBLNK`; ROM `PRTSTR`, `STRCNV`; data `BIG_TX`, `BSTR`

**`K_MENU`** – CTRL: hide the menu line at once, or show it. After showing it disappears again as set with MENU=n.

- In: stack: MN_LOOP
- Changed: AF, HL
- Needs: routines `ASTART`

### 3.6 Drives of the MEP

**`RDDIRS`** – Read the directories of the current level of S3: to DIRMEM. The entry .. comes first, but not in the top directory. FMASK and the saved mask must be equal. Uses ASTR.

- In: COUNT and NDIR = 0
- Out: CY = error, already shown. NC: DIRCNT, DIROK, PATH
- Changed: all
- Needs: routines `CHGDIR`, `FEHLER`, `ISMEP`, `LD_FMSK`, `RDLIST`, `WLDMSK`; ROM `DIRMODE`, `FILEMODE`; data `DOTS`, `PROMPT`

**`CHDIR`** – ENTER on a directory: open it and read the list. The file mask and the marks are reset.

- Out: CY = error, already shown
- Changed: all
- Needs: routines `CHGDIR`, `FEHLER`, `NAMAST`, `NEWDIR` (follows directly), `SETWLD`; data `ASTR`

**`NEWDIR`** – Read directories and files again.

- Out: CY = error, already shown
- Changed: all
- Needs: routines `RDSRC`

**`CHGDIR`** – Call CDIR of the MEP. All files must be closed.

- In: DE = path, B = length
- Out: CY = error, A = number. NC: PROMPT = the new path, ended by CR
- Changed: AF, BC, DE, HL, IX, IY
- Needs: ROM `CDIR`; data `ERRCODE`

### 3.7 Menu functions

**`TOUCH`** – TCH: give the marked files, else the current file, the present date and time. The marks stay. Not on the MEP, it cannot change a file.

- Changed: all
- Needs: routines `BEGFL`, `LD_FMSK`, `NOTDIR`, `NXTMK`, `SRCCOM`, `SRCS3`, `TCHFIL`

**`TCHFIL`** – Date and time for one file. The first byte is read and written back, closing the file stores the time. Empty files are left out.

- In: A = number, 1 = first
- Out: CY = error, already shown
- Changed: all
- Needs: routines `CLOSE1`, `FEHLER`, `FILE1`, `GETFN`, `OPENFF`, `RDREC`, `SETBUF`; data `FCB`

### 3.8 Two panels

**`TURN`** – Reverse the order of the bytes in a memory area.

- In: HL = start, DE = end + 1
- Changed: AF, C, DE, HL

### 3.9 Serial interface

**`COMHLD`** – Stop the sender before a drive is used: RTS off, then wait until nothing has arrived for about 50 ms. Drives switch the interrupts off, bytes arriving then are lost, and adapters send some more bytes after RTS is off. Works on both ROM versions; only the New ROM has a function for this. Does nothing if COM1: is not the source.

- Changed: AF, DE, HL
- Needs: routines `COMGO`, `SRCCOM`; data `COMLIN`, `COMRNG`

**`COMGO`** – Let the sender go on: RTS on. Enables the interrupts. Does nothing if COM1: is not the source.

- Changed: AF
- Needs: routines `SRCCOM`; data `COMLIN`

**`COMBUF`** – Use the free memory behind the program as receive buffer of COM1:. The ROM has 40 bytes only. The file list is empty then, the list of the other panel is removed. Enables the interrupts.

- Changed: AF, BC, DE, HL
- Needs: routines `DROP`; data `COMRNG`

**`COMBFX`** – Back to the receive buffer of the ROM, as INIT"COM1:",0. Memory reserved for a larger one is released.

- Changed: AF, C, HL
- Needs: ROM `SERIELL`

### 3.10 Memory

**`FILL`** – Fill memory with a value.

- In: HL = start, BC = number - 1, A = value
- Changed: BC, DE, HL

## 4. Routines specific to DWX

| Routine | Group | Purpose |
|---|---|---|
| `COPYX` | Copying | Copy one file block by block. An incomplete target is deleted. |
| `CHKOVR` | Copying | Ask before an existing target is overwritten. No question for COM1:, after the answer A, and if the drive reports an error (COPYX shows it then). |
| `TRGNAM` | Copying | Drive and name of the target into FCB2: BSTR if BUFFCPD is set, else FMASK. |
| `LINEUP` | Display | Move the menu line up, inverted, so that it stays visible above a second input. |
| `PRDRV` | Display | Print a drive with colon. |
| `MENUE` | Display | Print the menu line of the current layer. "+" = more files on the drive than in the list. |
| `SHOWDIR` | Display | Show the files of the list, marked ones inverted. LINES = number of lines: 3, or 4 while the menu is hidden. Two panels: only the active one. |
| `PRENT` | Display | Print the name of a list entry, 12 characters. The attribute ! or / takes the place of the dot. |
| `SHOWFL` | Display | Print a list entry. File: name, length. Directory: name and &lt;DIR>. Entry ..: with the path. |
| `CLRLIN` | Display | Clear a line of the display and set the cursor to its start. |
| `PRMASK` | Display | Print the file mask. |
| `RDSRC` | File list | Read the source drive into the list. With COM1: the list is empty. S3: with a MEP: directories first. They are read only if DIROK = 0, else they are still in memory; DIROK = 2: not all of them. If the memory is full, MORE is set. |
| `TFDATA` | File list | Insert the file found (in FCB) into the list: in alphabetical order, or at the end if UNSORT is set. Capital and small letters are equal. |
| `GFNAD1` | File list | As GFNADR, but A = 1 for the first entry. |
| `GFNADR` | File list | Address of an entry. The mark of the entry before is the byte before this address. |
| `K_SORT` | File list | SML: switch between alphabetical order and the order on the drive. Reads the drive again: the marks are lost, the current file stays. Two panels: both are read. |
| `K_FIND` | File list | SHIFT + letter: go to the next file that begins with this letter, after the end of the list from its start. |
| `GETFN` | File list | Name of a file into FMASK. |
| `GETCUR` | File list | Name of the current file into FMASK. |
| `NXTMK` | File list | Find the next marked file. |
| `NXTSHW` | File list | As NXTMK, shows the list from this file on. |
| `MARK` | File list | Toggle the mark of a file and count the marks. |
| `TGL_MK` | File list | Toggle the marks of all files. |
| `DEMK_ALL` | File list | Remove all marks. |
| `NEWNAM` | File list | Write the new name in the FCB (rename) into the list. ? keeps the old character. |
| `KEEPL` | File list | End of a function that was stopped: the list with its marks stays, file A becomes the current one. |
| `REREAD` | File list | Restore the file mask and read the list again. The current file stays the same, by its name in the list, else by its number. Uses BSTR. |
| `BEGFL` | File list | Start of a file function: save the file mask. With an empty list it leaves the calling function. |
| `CURISD` | File list | As ISDIR, for the current entry. |
| `ISDIR` | File list | Is an entry of the list a directory? |
| `NOTDIR` | File list | Leave the calling function with error 158 if the current entry is a directory. |
| `RDLIST` | File list | Read the entries matching FMASK from the source drive into the list. |
| `PT_ATR` | File list | Address of the attribute in the list: 20h = normal, 21h = write-protected. |
| `FNFCB` | File list | Name of a file into FMASK and the FCB of the source. |
| `RS_CLR` | File list | Empty the list. |
| `WLDMSK` | File mask | Set the file mask for all files, without saving it. |
| `WLDALL` | File mask | Set the file mask for all files and read the source drive. |
| `TOMASK` | Files | Copy a file name to FMASK. |
| `SV_FMSK` | Files | Save the file mask. |
| `LD_FMSK` | Files | Restore the saved file mask. |
| `SETWLD` | Files | Set and save the file mask for all files. |
| `SAMDRV` | Files | Are source and target the same drive? |
| `SRCCOM` | Files | Is COM1: the source? |
| `SRCS3` | Files | Is the MEP the source? S3:, or Y: without a CE-1600F. |
| `MULXX` | Hardware | Decimal multiplication XX = XX \* DE. |
| `INPUTN` | Keyboard and input | As INPUT, a file name from the list is given as default. |
| `Q_IN` | Keyboard and input | Wait for a drive key. |
| `INPUTC` | Keyboard and input | As INPUTN, for the current file and with the input at column 6. |
| `INFO` | Menu functions | INF: free space, number of files, file mask, date, batteries. |
| `CP_FILE` | Menu functions | CPY: copy the marked files, else the current file, else from COM1:. |
| `CPFD_MN` | Menu functions | CPY for the current file: the user enters the new name. |
| `COMCOP` | Menu functions | CPY with COM1: as source: the user enters the name. |
| `KILL` | Menu functions | KIL: delete the marked files, else ask for a name. After N, MODE or an error the files left keep their marks. |
| `KLWLD` | Menu functions | KIL without marks: delete by name, wildcards allowed. |
| `DEL_FL` | Menu functions | Delete one file. |
| `IMASK` | Menu functions | MSK: enter the file mask. Empty = all files. |
| `C_QUELL` | Menu functions | Change the source drive (German: Quelle). Back to the old one after an error. |
| `C_ZIEL` | Menu functions | Change the target drive (German: Ziel). Two panels: read it. |
| `SWAP` | Menu functions | KBII: swap source and target. Normal list: read the new source, back again after an error. Two panels: change the active panel without reading. |
| `RENAME` | Menu functions | NAM: rename the marked files, else ask for the names. After MODE or an error the files left keep their marks. A write-protected file is an error. |
| `NAMWLD` | Menu functions | NAM without marks: rename by name, wildcards allowed. Write-protected files are not renamed, error 159 is shown then. |
| `NMFILE` | Menu functions | Rename the file in the FCB. Refuses the same name. |
| `PROTECT` | Menu functions | PRO: write protection of the marked files, else of the current file. A single file is toggled. Marked files: if one of them is not protected, all are protected, else all are unprotected. The marks stay. Not on S3:, the MEP does not support it. |
| `PT_SET` | Menu functions | Set the attribute of a file on the drive and in the list. |
| `RUNIT` | Menu functions | ENTER: start the current file, BASIC or machine language. Puts LOAD"...",R or BLOAD"..." into the keyboard buffer and ends DWX. |
| `VIEW` | Menu functions | VIE: show the current file as text or hexadecimal, forward and back, the first 65280 bytes. MODE stops. A place in the file is a 16-bit number: high byte = block, low byte = byte in the block. The VW_ routines are only for the viewer. |
| `RDCFG` | Program frame | Find a setting in DWX.CFG, a line such as MENU=5. |
| `EXIT` | Program frame | End the program: old memory bank, clear the display, back to BASIC. |
| `SYMBOL` | Program frame | Switch off the status symbols Busy, Small, CTRL, S and KBII. Small = off also means capital letters. |
| `LOADCFG` | Program frame | Load DWX.CFG from the source drive to CFGDATA (512 bytes). A file that is too long is refused. If the source S2: cannot be used, the target S3: or X: becomes the source, COM1: the target, and DWX.CFG is read there. At the program start only. |
| `MMKCHK` | Program frame | Is the key a macro? Then expand its text into the keyboard buffer. ~ = ENTER, \n\ = character code n, \@ = drive and name of the current file. The macro starts on the first menu level. More than 64 characters: error text, nothing is typed. |
| `MMK_EXEC` | Program frame | Convert \n\ in a macro text into a character. The closing \ becomes 0 at the first use. |
| `ASTART` | Program frame | Program start, also with CALL &D000: release the memory of MAXFILES and INIT"COM1:",n, clear the variables, set the drives, load DWX.CFG, set up COM1:, read the source drive, then the main loop. Source is S2:. Target is S3: with a MEP, else X: with a CE-1600F, else COM1:. Without S2: see `LOADCFG`. |
| `COMLEN` | Serial interface | COM1: as source: find out the type of the file and the length of the block just received. COMTYP: 0 = nothing received, 1 = text, 2 = binary. |
| `EXCH` | Two panels | Exchange the lists of the two panels, their variables, source and target. The list of the active panel is at DIRMEM, the other one ends at MEMTOP. |
| `SWDRV` | Two panels | Exchange source and target drive and the side of the active panel. |
| `DROP` | Two panels | Remove the list of the other panel. All free memory belongs to the active one. |
| `NEWOTH` | Two panels | Read the target drive into the other panel, all files. |
| `CHKOTH` | Two panels | As NEWOTH, but only if the other panel has no list yet. Nothing happens with one panel, or if source and target are the same drive. |
| `K_CPY` | Two panels | F2: CPY, then read the other panel again if something was copied. |
| `RDOTH` | Two panels | Read the other panel again. Its file mask and current file stay, its marks are lost. |
| `K_VIEW` | Two panels | BS: change between the normal list and two panels. Waits until the key is released. |
| `OTHER` | Two panels | Is there another panel with a list of its own? |
| `SHOWOTH` | Two panels | Show the other panel, from its current file on. |
| `SHOWPN` | Two panels | Show one panel: 13 columns, mark and name. The dot is replaced by ! (write-protected) or / (directory), marked files are inverted. |
| `VW_CMP` | Viewer | Compare a place with the length of the file. |
| `VW_STA` | Viewer | Print the status line, if it is on: name, offset of the first character shown (hexadecimal), position in percent. |
| `VW_LIN` | Viewer | One line of the file: 26 characters or up to the line end, or 8 bytes in hexadecimal. Prints it if VW_PRT is not 0. |
| `VW_PUT` | Viewer | Print a character of the file if VW_PRT is not 0. Tab = blank, other control characters = dot. |
| `VW_PRE` | Viewer | Start of the line in front of a place. Text: go back to a line end, 9 lines of 26 characters at most, then count lines from there. |
| `VW_GET` | Viewer | Read a byte of the file. Two blocks are kept: even numbers in TRDATA, odd numbers behind the file list. If there is no room, TRDATA is used for both. |
| `VW_RD` | Viewer | Read a block, in any order. Its number is set in the FCB in a way that suits both the ROM and the MEP. Errors end the viewer. |

## 5. How DWX works

| Address | Content |
|---|---|
| `CC00H`–`CDFFH` | `CFGDATA`: macros and settings from `DWX.CFG`, 512 bytes at most |
| `CE00H`–`CFFFH` | `TXTADR`: fixed texts of DWX, 512 bytes, nearly full. The file `DWX.BIN` starts here |
| `D000H` | program, start with `CALL &D000` |
| `F650H`–`F6C7H` | variables of DWX, in the place of the BASIC variables E$ to L$. Cleared at every start |
| `F8C0H`–`F8DFH` | `ASTR`, `BSTR`: work areas in the place of A$ and B$ |
| `DIRMEM` to `(F04EH)` | directories of the current level of S3: (at most 48), behind them the files of the source drive, 16 bytes per entry (`LSTADR` = first entry shown). With COM1: as source: receive buffer |
| `(LSTEND)` to `(F04EH)` | two panels: the list of the other panel. `LSTEND` is then the end of the memory for the active one |

**File list entry:** 11 bytes name, 1 attribute (`20H` normal, `21H` write-protected), 3 length, 1 mark (0 or 1). The entries are in alphabetical order; with `UNSORT` = 1 in the order on the drive.

**Two panels:** the functions always work on the list at `DIRMEM` and on the variables `PV` (23 bytes: number of files, marks, current file, file mask ...). The other list waits at the upper end of the free memory, its variables are in `OV`. `EXCH` exchanges both without spare memory: it reverses the whole area and then each list (`TURN`). To read the other panel, DWX exchanges, reads as usual and exchanges back (`CHKOTH`, `RDOTH`). If both drives are the same, the other list is empty and only the side (`SIDE`) changes.

**Main loop:** `MN_LOOP` prints the menu line, `MNLP_02` the file list. With `MENU=n` in `DWX.CFG` it then polls the keyboard until the time is over, hides the menu line and shows a fourth file. Afterwards it waits in `KEYGET`, as the automatic switch-off works only there. Small letters (SHIFT + letter) go to `K_FIND`. Any other key is searched in the tables `KT_LST` (keys for the list), `KT_GEN` (both layers), then among the macros, then in `KT_L1` or `KT_L2` (function keys of the layer). **A new function needs one line in a key table and a routine that ends with `RET`.**

**Copying:** `COPYX` reads and writes 256 bytes at a time through `TRDATA` (`F400H`). `FCB` belongs to the source, `FCB2` to the target. If an error occurs, the incomplete target is deleted. If the target could not even be created, nothing is deleted.

**Receiving over COM1:**

```
COMBUF                  large receive buffer
OPENFF                  open COM1:, RTS on
COMHLD                  stop the sender, then create the target
loop:  COMGO            sender may go on
       FILE1 (RD_FL)    read 256 bytes
       COMHLD           stop the sender, wait for a quiet line
       WRITE2           write to the drive
close both files
COMBFX                  old receive buffer
```

## 6. ROM routines: registers

Measured in the emulator (New ROM). BC, DE and HL are kept unless listed.

| Routine | Address | Changed |
|---|---|---|
| `PRTAKKU` print character A | `0100H` | A |
| `PRTSTR` print text DE up to 0 | `0106H` | AF, DE |
| `CLS` clear display | `0112H` | none |
| `CRSRSET` cursor to D = column, E = line | `0115H` | AF |
| `RVSCHR` invert A characters from DE | `011BH` | AF |
| `CRSRSTA` cursor type A | `011EH` | none |
| `UPSCRL` scroll up one line | `012DH` | none |
| `SMBLRD` read status symbols, group B | `0139H` | AF |
| `SMBLSET` set status symbols, group B | `013CH` | F |
| `BLANKS` print B blanks, the cursor stays | `013FH` | AF, BC |
| `DEL1LIN` clear line A | `0145H` | A |
| `TIMER` clock and A/D converter, function C | `01D5H` | AF (function 18H) |

`STRCNV` (`0283H`, HL as text to DE) returns DE behind the last digit. According to the commented ROM listing it changes A, B, C, HL and IX as well.

## 7. System variables found on the way

| Address | Content |
|---|---|
| `F04EH` | end of free memory, lower with a CE-1600F and `MAXFILES` |
| `F0AEH` | connected ROM modules: bit 0 bank 7 (MEP), bit 2 CE-1600F |
| `F140H`–`F147H` | receive buffer of COM1:: start, end + 1, read pointer, write pointer |
| `F14FH` | copy of port `23H`: bit 5 RTS, bit 1 DTR, bit 7 manual control |
| `F150H` | receive errors: bit 1 timeout, 2 buffer full, 3 parity, 4 overrun, 5 framing, 6 break, 7 BREAK key |
| `F64FH` | bit 5 PRO mode, bit 6 RUN mode |
| `F89BH` | error number (ERL) |
| `FC46H` | address of the block for reading and writing (DMA) |

Differences between the ROM versions that matter here: COM functions `22H` and `23H` exist in the New ROM only; calling them on the Old ROM crashes the computer. `PEEK 3` / `PEEK 6` give 23 / 74 for the Old and 35 / 102 for the New ROM.
