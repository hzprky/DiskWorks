# DiskWorks (DWX) – Source Analysis

Status: revision 3, 2026-12-25. No source file has been changed.

Line numbers refer to the import version of `dwx.asm` (2026-12-25, second `DISKCP` label removed, 5958 bytes). They are not adjusted to later versions.

**Progress, 27.0.0**

| Step | Change | Size |
|---|---|---|
| 1 | Disk copy, format and serial setup menu removed. D-09, D-22, D-25 and S-01 have gone with them | 4985 bytes |
| 2 | **D-01 and D-27 fixed** | 5029 bytes |
| 3 | **D-03, D-04, D-05, D-06 and D-16 fixed** | 5141 bytes |
| 4 | **D-07, D-08, D-13, D-17, D-18, D-19 and D-28 fixed** | 5145 bytes |
| 5 | **D-10, D-11, D-12, D-14, D-26, D-29 and D-30 fixed** | 5312 bytes |
| 6 | **D-02 fixed:** question before a file is overwritten | 5438 bytes |
| 7 | COM1: with RTS/CTS instead of Xon/Xoff, `PUBLIC` variant removed, **D-20, D-21, D-23 and D-24 fixed** | 5487 bytes |
| 8 | Simplified: shared routines, tables, unused code removed (section 3). D-32 fixed | 4324 bytes |
| 9 | COM1:: large receive buffer, exact error messages (D-33) | 4499 bytes |
| 10 | COM1:: the sender is stopped while a drive is used (D-34) | 4561 bytes |
| 11 | **D-31 fixed**, second entry at `$D00F` removed | 4547 bytes |
| 12 | Source commented in English, one header per routine; `DiskWorks-ROUTINES.md` added. The program is unchanged, byte for byte | 4547 bytes |
| 13 | C-9: PRO works on all marked files | 4616 bytes |
| 14 | C-10: KIL, NAM and HEX keep the marks of the files that are left | 4689 bytes |
| 15 | C-11: shorter error messages, the number is printed by the program | 4559 bytes |
| 16 | **D-35, D-36 and D-37 fixed:** write-protected files with NAM and KIL, file mask after KIL | 4599 bytes |
| 17 | C-12: input with cursor keys and default names | 4781 bytes |
| – | **Frozen as 27.0.0** (2026-12-25). Only the version number in the comments has changed, the program is the same byte for byte | 4781 bytes |
| 18 | 27.1.0: MSK and INF on the second menu level, list in alphabetical order (SML switches), SHIFT + letter searches, list entry 16 bytes | 4963 bytes |
| 19 | 27.1.0: `MENU=n` in `DWX.CFG` hides the menu line | 5073 bytes |
| 20 | 27.1.0: with a hidden menu DEF, KBII and F1 to F6 only show it | 5095 bytes |
| – | **Frozen as 27.1.0** (2026-12-26). Only the version number in the comments has changed, the program is the same byte for byte | 5095 bytes |
| 21 | 27.2.0-dev: DIR shows and changes the directories of the MEP, INF shows the path, MEP recognised by its name (D-15 fixed) | 5358 bytes |
| 22 | 27.2.0-dev: CTRL hides and shows the menu, function keys work with a hidden menu | 5348 bytes |
| 23 | 27.2.0: directories and files of S3: in one list, directories kept in memory; TCH sets date and time | 5670 bytes |
| 24 | 27.2.0: repeated instruction sequences as subroutines; fixed texts in front of the program (`CE00H`–`CFFFH`), `DWX.CFG` may have 512 bytes | 5630 bytes |
| – | **Frozen as 27.2.0** (2026-12-26). Only the version number in the comments has changed, the program is the same byte for byte | 5630 bytes |
| 25 | 27.3.0: viewer for text and hexadecimal, forward and back, in place of HEX; D-38 fixed | 6187 bytes |
| – | **Frozen as 27.3.0** (2026-12-26). Only the version number in the comments has changed, the program is the same byte for byte | 6187 bytes |
| 26 | 27.3.1: memory reserved by BASIC is released at the start (D-39) | 6220 bytes |
| 27 | 27.3.1: D-40 to D-53 fixed, smaller program, variables outside of the program, code `AFH` marks the current file, list one column to the left | 5941 bytes |
| – | **Frozen as 27.3.1** (2026-12-26). Only the version number in the comments has changed, the program is the same byte for byte | 5941 bytes |
| 28 | 27.3.2: viewer goes back on S3: directly, no more reading from the start | 5892 bytes |
| – | **Frozen as 27.3.2** (2026-12-26). Only the version number in the comments has changed, the program is the same byte for byte | 5892 bytes |
| 29 | 27.4.0: two panels (BS, `VIEW=1`), INF on F1 of both menu levels, macros start on level 1 | 6325 bytes |
| – | **Frozen as 27.4.0** (2026-12-27). Only the version number in the comments has changed, the program is the same byte for byte | 6325 bytes |
| 30 | 27.5.0: `!` in place of the dot in the normal list as well, viewer: SPACE = page back, `=` free for macros again | 6324 bytes |
| – | **Frozen as 27.5.0** (2026-12-27). Only the version number in the comments has changed, the program is the same byte for byte | 6324 bytes |
| 31 | 27.6.0: second menu level INF NAM VIE MSK PRO TCH; start without S2:, target COM1: without S3: and X: | 6357 bytes |
| – | **Frozen as 27.6.0** (2026-12-29). Only the version number in the comments has changed, the program is the same byte for byte | 6357 bytes |

**All known defects are fixed,** D-40 to D-53 from the review as well (`DiskWorks-REVIEW.md`). The file list now holds up to 149 files, 83 with a CE-1600F, whatever `MAXFILES` and `INIT "COM1:",n` were set to (27.0.0: 180, 124, 147).

New in revision 3: answers of the MEP developer (section 4).

New in revision 2: comparison with the original DW 2.0 binary (section 2.4), origin of each defect, D-26, the effect of `MAXFILES` on D-04, answers to open questions.

Basis: `dwx.asm` and `df.asm` from `DiskWorks_Archive.zip`, both system manuals, the MEP rev3 manual, the original `DW 2.0` binary, the DW 2.0 user manual, a real `DWX.CFG`.

**How the findings were checked**

| Mark | Meaning |
|---|---|
| **R** | Reproduced: the unmodified program was run in the windowless Calc-U-1600 (PC-1600 "New" ROM unless noted, CE-1600M in S1: and S2:, host folder as S3:) |
| **I** | Found by inspection of the code and the manuals, not yet reproduced |
| **Origin 2.0** | The original DW 2.0 has the same code or was seen to behave the same way |
| **Origin new** | Not in DW 2.0; came in when the program was disassembled or reworked |

Calc-U's S3: is modelled on the MEP but is not a MEP. Nothing here has been tested on real hardware.

## 1. Program overview

`zasm` 4.5.0 assembles the source without errors: 5958 bytes, including the 16-byte header.

| Address | Use |
|---|---|
| `$CC00–$CFFF` | `CFGDATA`: contents of `DWX.CFG` (key macros), 1 KB |
| `$D000–$E735` | Program, texts and variables |
| `$E736` upwards | `DIRMEM`: file list, 19 bytes per entry, no upper limit in the code |
| `$EBD7–$EFFF` | Work area of the CE-1600F, **only if it is attached** |
| `$F000` upwards | System RAM |

List entry (19 bytes): name 8, extension 3, attribute 1, size text 5, terminator 1, mark 1.

Flow: `ASTART` (choose drives, load `DWX.CFG`, set up COM1:) → `RDSRC` (read directory) → `MN_LOOP` (key loop, two menu layers switched with DEF).

Things worth knowing when reading the code:

- IOCS function `$1A` is named `CR_FC` ("create FCB") in `df.asm`. Both manuals call it **SET DMA**. `RDSRC` uses it to have directory entries written straight into the FCB, which is why `TFDATA` finds the file name at `FCB+0`.
- `FNLEN` is 12, not 11, because the attribute byte travels with the name.
- `ZIEL` is also addressed as `QUELLE+1`. The two bytes must stay adjacent.

## 2. Defects

### 2.1 Critical: data loss or crash

| ID | Finding | Where (`dwx.asm`) | Check | Origin |
|---|---|---|---|---|
| D-01 | **Copying a file onto itself empties it.** With source = target and the same name, CREATE FILE deletes the source while it is open. A 600-byte file ended with 0 bytes. The marked-files copy checks source = target, the single-file copy does not. **Fixed:** same drive and same name (upper and lower case count as equal) is refused with "Target = Source!". | `CPFD_MN` 1688, `COPYX` 1813 | R | 2.0 |
| D-02 | **An existing target is overwritten without a question.** Documented behaviour of DW 2.0 (user manual, CPY), so not a slip, but a risk. **Fixed:** `Overwrite? [Y/N/A]:`, see `CHKOVR`. | `COPYX` 1852 | R | 2.0 |
| D-03 | **The file list has no upper limit.** It reaches system RAM after 118 entries. 119 files already changed system RAM, 126 files garbled the display and brought up "Start Program?" without a key press, 171 files hung the machine. A USB stick makes such directories likely, and a 128 KB RAM disk may already hold 128 files. **Fixed:** reading stops before the end of free memory (`$F04E`, new name `MEMTOP`); `+` in the menu line shows that the drive holds more files. | `TFDATA` 2063 | R | 2.0 |
| D-04 | With a CE-1600F attached, the limit is only **62 entries**; above that the floppy work area is overwritten (81 files: 354 bytes changed). A floppy holds at most 48 files, so this concerns S1:, S2: and S3:. **`MAXFILES` lowers the limit too:** with `MAXFILES=2` and no CE-1600F the free area ends at `$ED8D` (86 entries). The system keeps the current end of free memory at `$F04E`; DWX should read it from there. **Fixed** with D-03. | `TFDATA` 2063 | R | 2.0 |
| D-05 | **RCL on an empty list writes through memory.** With `COUNT` = 0 the `djnz` loop runs 256 times and toggles bytes from `$E748` into system RAM (252 cells changed, 134 of them at or above `$F000`). `DEMK_ALL` (UPDN key) has the same loop. SPACE on an empty list also set a mark. **Fixed:** the three keys do nothing in an empty list. | `TGL_MK` 2922, `DEMK_ALL` 2958 | R (`DEMK_ALL` by calling it directly) | 2.0 |
| D-06 | **A `DWX.CFG` larger than 1 KB overwrites the program** from `$D000`. The size is never checked. The user manual warns about it. **Fixed:** up to 1024 bytes are loaded (512 since 27.2.0); a longer file is refused with "DWX.CFG is too long!" and no macro is active. | `LOADCFG` 1147 | R | 2.0 |
| D-27 | **A wildcard in the target name of a copy deletes files on the target drive.** `*.*` as target name emptied S2: completely, `*.TXT` deleted all TXT files, on S3: as well. CREATE FILE refuses the name with error 157; the clean-up then calls DELETE FILE with the same name, and that accepts wildcards. Found while testing D-01. **Fixed:** after a failed CREATE nothing is deleted. | `COPYX` 1859, `CPX_06` 1894 | R | 2.0 |
| D-28 | **An invalid name in KILL or NAME acted on other files.** The result of the name check was ignored, so the FCB kept the file mask `????????.???`. In KILL this would have deleted **all** files; it was hidden by D-07 and appeared as soon as only D-07 was repaired. In NAME the first file was renamed after an invalid source name. **Fixed:** an invalid name ends the function. | `KLWLD` 973, `NAMWLD` 1474 | R | 2.0 |

### 2.2 Major: a function does not do its job

| ID | Finding | Where | Check | Origin |
|---|---|---|---|---|
| D-07 | **KILL without marked files never deletes.** After "Y" the program returns at once. `YESNO` restores the caller's flags, and here Z is still set by the preceding `PRINT`, so `ret z` ("MODE pressed") is taken. DW 2.0 printed through a small routine that preserved A, F and DE; the macro `PRINT` does not. **Fixed:** `YESNO` now returns flags that do not depend on the caller. | `KLWLD` 960–962, `YESNO` 886 | R | **new** |
| D-08 | **After a single-file copy the file mask is wrong.** `FMASK1` holds the saved mask but is reused for the target name, which then becomes the mask. The next re-read (for example after HEX) shows an empty list. **Fixed:** the target name is kept in `BSTR`. | `CPFD_MN` 1730–1746 | R | 2.0 |
| D-09 | **Parity cannot be switched on.** Bit 4 (parity enable) is only ever cleared. DW 2.0 has a `set 4,(hl)` here that is missing in DWX. After choosing EVEN, `COM$` reports `N`. | `INITCOM` 245–266 | R | **new** |
| D-10 | **Sizes from 10000 to 10239 bytes lose the last digit** (10000 is shown as 1000). The second `cp $28` should be `cp $27`, as in DW 2.0. **Fixed**, `DATELN` rewritten. | `DATELN` 1089–1092 | R | **new** |
| D-11 | Files of 64 KB and more show size modulo 65536 (70000 is shown as 4464). **Fixed:** 64 KB and more are shown in KB (`68K`), about 10 MB and more as `>9MB`. | `DATELN` 1077 | R | 2.0 |
| D-12 | **Read errors during copy are lost.** `ld a,b` should be `ld b,a`. Consequences: other drives report "99", and for COM1: any receive error counts as normal end of file, so a truncated file looks successful. **Fixed**, but not by swapping the two registers: at the regular end COM1: returns status 4 *without* setting an error code. `FILE` now turns status 4 into error 162. A line error, or BRK during a binary file, deletes the incomplete target and shows error 162. BRK during a text ends it and keeps everything received, since many PC programs send no end mark. The line error itself was not reproduced. | `COPYX` 1872–1879 | I | 2.0 |
| D-13 | **Program start waits for ENTER.** `LOAD"S3:HI.BAS",R` appears, but does not run until ENTER is pressed. In DW 2.0 the name buffer starts directly after `LOAD"`. In DWX the label `RNTX02` moved by one byte, so an uncounted zero byte cuts off the final CR. DW 2.0 starts the program at once. **Fixed.** In PRO mode DWX puts the MODE key in front, for BASIC programs only; machine language programs start in both modes. | `RUNIT` 1555–1639, `RNTX04` 3577 | R | **new** |
| D-14 | After KILL is stopped with MODE, deleted files stay in the list. **Fixed:** the list is read again. | `DEL_E1` 818 | R | 2.0 |
| D-30 | **Files received over COM1: got a wrong length and a wrong date.** The length of the last block came from an old directory entry: 301 bytes became 511. Binary files of a multiple of 256 bytes got an extra block. **Fixed:** length from the header (binary) or the end mark (text), see `COMLEN`; the date is left to the system. | `CPX_07` 1907 | R (length), I (date) | 2.0 |
| D-15 | The macro `EXTCALL` (and so `CDIR`, `DIRMODE`, `FILEMODE`) cannot work: BANKCALL expects bank and address in **A' and HL'**, the macro loads A and HL. Its final `pop af` would also discard the error flag. Not used yet. | `df.asm` | I | **new** |

### 2.3 Minor or latent

| ID | Finding | Where | Check | Origin |
|---|---|---|---|---|
| D-16 | `TFDATA` tests for "deleted" at the *target* (`ld a,(de)` after `ex de,hl`). A leftover `$E5` in free RAM would hide files. **Fixed.** | 2075 | I | 2.0 |
| D-17 | `KLWLD` loads HL but calls `PRINTS`, which takes DE. "Kill" is also printed twice (`Kill "BBB.BASKill "`). **Fixed:** `Kill "BBB.TXT [Y/N]:`. | 948, 960 | R (double text) | **new** |
| D-18 | `NWFNS` calls `SETFN` twice although one call sets name and extension. The second call writes 11 blanks behind the name, over other FCB fields. **Fixed**, `NWFNS` removed. | 1505 | I | 2.0 |
| D-19 | `NAMWLD` and `COMCOP` restore the file mask without having saved it. **Fixed.** | 1458, 1668 | I | 2.0 |
| D-20 | `RDSRC` does not reset `MARKED` when no file is found. **Fixed.** | 2031 | I | 2.0 |
| D-21 | With COM as source, `FPTR` is 0 and cursor-up turns it into 255. **Fixed.** | 2648 | I | 2.0 |
| D-22 | Switching from 7 to 8 bits leaves the shift-in/out bit set. | 340 | I | 2.0 |
| D-23 | HEX shows the leftover buffer contents after the end of the file, and reads 2 bytes past each 256-byte block (43 lines of 6). **Fixed:** only the bytes of the file are shown, and the last page waits for a key. | 376, 450 | I | 2.0 |
| D-24 | Error 158 (function not supported, as the MEP returns for DSKF/SET) has no text and appears as "99". **Fixed:** `158 Not possible here!` | `FEHLER` 2154 | I | 2.0 |
| D-31 | Sending marked files to COM1:, N or MODE at "Interface ready?": the file is not sent but loses its mark, and the next file follows. The user manual says that both stop the copying. **Fixed:** both stop the sending, files not sent keep their marks. | `COPYX` | R | 2.0 |
| D-32 | `BATTI` did not set register L before adding up 16 measurements. For the internal battery L was always `C4H`, left over from `TIME`, which added about 36 percentage points. The constant 532 had been adjusted to that. **Fixed** in step 8: L = 0 and constant 496. The display can differ by up to 3 points. | `BATTI` | R | 2.0 |
| D-33 | **Receiving over COM1: fails with "162 Write/read Error!" on a real PC-1600.** The ROM's receive buffer has 40 bytes, full after about 40 ms at 9600 baud. While a block is written to the target, bytes are lost unless the PC stops at once. DWX showed every line error as 162. Reproduced in the emulator with a slowed-down target: files of more than one block fail. **Fixed:** the free memory (about 3.7 KB) is the buffer while receiving, and the messages name the cause. **Confirmed on hardware 2026-12-25:** 12,544 bytes received to S2:. | `COPYX` | R | 2.0 |
| D-34 | **Receiving to S3: (MEP) ends with "142 COM1: Data lost!"** after some seconds; S2: works. The MEP access keeps the interrupts off for long. The New ROM drops RTS after each block but waits only about 12 ms; an adapter that sends on longer loses bytes in the UART. The Old ROM does not drop RTS at all. Reproduced in the emulator with interrupts off for 25 ms and a sender that sends 24 more bytes. **Fixed:** `COMHLD` drops RTS and waits until nothing has arrived for 50 ms, `COMGO` raises it before the next read. **Confirmed on hardware 2026-12-25.** | `COPYX` | R | 2.0 |
| D-35 | **Renaming a write-protected file seems to work.** The ROM skips such files and reports no error, neither does BASIC's `NAME`. The file keeps its name; since step 14 the list showed the new one until it was read again (found by Xian). **Fixed:** error 159. Marked files are checked before the new name is entered. With names and wildcards the other files are renamed first. | `RENAME`, `NAMWLD` | R | 2.0, display: step 14 |
| D-36 | KIL by name with wildcards: the ROM deletes the files that are not protected and then reports 159. DWX kept showing the deleted files. **Fixed:** the list is read again. | `KLWLD` | R | 2.0 |
| D-37 | After a successful KIL the file mask was reset to all files. According to the user manual only ENTER in MSK removes it. **Fixed.** | `KILL`, `KLWLD` | R | 2.0 |
| D-38 | A read error while loading `DWX.CFG` is shown without its number: closing the file overwrites it. **Fixed** in 27.3.0. Found by reading the source, not reproduced | `LOADCFG` | I | 3.0 |
| D-39 | **Only 6 of 53 files of S2: are listed with a CE-1600F, with `+` in the menu line** (Xian 2026-12-26). No memory is overwritten. DWX respects the limit in `$F04E`, and BASIC lowers it by 313 bytes per file of `MAXFILES` and by the size of the buffer made with `INIT "COM1:",n`. 1024 bytes and `MAXFILES=1` give exactly 6 files in the emulator, Old and New ROM; on the real machine `MAXFILES=0` raises the list to 26 files, as in the emulator with a buffer of 1024 bytes, and `INIT "COM1:",0` then all 53 (Xian 2026-12-26). DWX needs neither of the two areas. **Fixed** in 27.3.1: DWX closes all files, clears the BASIC variables and releases both areas at the start. If BASIC had reserved so much that DWX was loaded over the file blocks, the files are not closed, as the blocks are destroyed already | `RDLIST`, `MEMTOP` | R | **new** |
| D-29 | After copying within the same drive the new file does not appear until the list is read again. **Fixed.** | `CPFD_MN` 1742 | R | 2.0 |
| D-25 | Disk copy uses `$80D0–$BECF` in the module as a buffer. Files on a RAM disk there could be destroyed. The user manual says so, the program does not. | 2388 | I | 2.0 |
| D-26 | **The end mark of `DWX.CFG` is not recognised when `^` stands on its own line**, which is how the user manual asks for it. The search takes that `^` for a key name and runs on, behind the file and into the program code. Reproduced with option lines after the end mark: pressing M started the macro for U. With the supplied `DWX.CFG` no printable key finds a false match in the current build, but that is luck. **Fixed.** The search also stops at the end of the 1 KB area, and a last macro without CR ends with the file. | `MMKCHK` 1192 | R | 2.0 |

### 2.4 Comparison with DW 2.0

Both binaries were disassembled and compared instruction by instruction, ignoring moved addresses. DW 2.0 also ran in the emulator.

Result: DWX is a faithful copy with few differences. **Four functions that worked in DW 2.0 are broken in DWX**, and all four need only small repairs:

| Defect | DW 2.0 | DWX | Repair |
|---|---|---|---|
| D-07 KILL without marks | deletes | does nothing | print without changing A and F, or fix `YESNO` (S-07) |
| D-09 parity | EVEN gives `9600,7,E,1` | always `N` | one `set 4,(hl)`; lapses if the serial menu is removed |
| D-10 size 10000 | shown correctly | shown as 1000 | one constant |
| D-13 program start | starts at once | waits for ENTER | remove one `DEFB &00` |

D-01 (copy onto itself) and D-08 (wrong mask after a single copy) were seen in DW 2.0 as well: on S2: a 3000-byte file came out with 440 bytes.

## 3. Simplification

Tidying up comes after the defects, so that every step can be compared with a known state.

**Done in step 8:** 5487 to 4324 bytes, 1163 bytes or 21 % less. Displays and files were compared with the version before in 49 sequences; no difference. Line numbers in section 2 still refer to the import version.

| ID | Result |
|---|---|
| S-01 | Dropped with the disk copy |
| S-02 | `NXTMK` finds the next marked file, `NXTSHW` also shows it. Used by KILL, RENAME, CPY and "unmark all" |
| S-03 | `GETFN` / `GETCUR` put a name from the list into `FMASK`, `CPYFN` copies a name |
| S-04 | `PRNAM` prints a name, `BLDFN` builds `S3:NAME.EXT` for macros and program start |
| S-05 | `ERRTAB`: error number and text in one table, searched by `FEHLER` |
| S-06 | Key tables `KT_LST`, `KT_GEN`, `KT_L1`, `KT_L2`, searched by `DOKEY`. A new function needs one table entry |
| S-07 | `YESNO` returns YES = CY, NO = NC and NZ, MODE = Z, whatever the caller had in the flags |
| S-08 | Unused code and texts removed. `LD00F` (jump at `$D00F`, a start without initialisation) removed on Xian's decision; `CALL &D000` starts DWX again |
| S-09 | Macros `PRINTX` and `BEEP` removed |

Further shared routines: `INPUT` (clears the menu line, reports an empty input), `MENTXT` and `MENASK` (text, text with question), `BEGFL` (start of a file function), `REREAD` (read the list again, keep the pointer), `FILE1` and `WRITE2` (file functions for source and target), `PRNUM`, `INVLIN`, `Q_TEXT` with the drive table `DRVTAB`.

Registers were measured in the emulator (New ROM): `PRTAKKU`, `CRSRSET`, `RVSCHR`, `DEL1LIN`, `SMBLRD`, `SMBLSET`, `UPSCRL` and `CLS` keep BC, DE and HL; `PRTSTR` keeps BC and HL. Many PUSH/POP pairs were therefore not needed.

### 3.1 Serial interface

`SERINIT` does the same as these BASIC lines:

```
SETCOM "COM1:",9600,8,N,1,N,N
OUTSTAT "COM1:"
SNDSTAT "COM1:",59
RCVSTAT "COM1:",61,0
```

| Setting | Effect |
|---|---|
| `X` changed to `N` | No Xon/Xoff. The bytes `11H` and `13H` occur in binary files and would be taken as control characters |
| `OUTSTAT "COM1:"` | RTS and DTR are set automatically. RTS tells the PC to pause when the receive buffer is nearly full |
| `SNDSTAT 59` | Send only while CTS is high; CD and DSR are ignored. In the mask, 0 means "check this line". Time limit 29.5 s, the BASIC default |
| `RCVSTAT 61,0` | No line is checked for receiving. No time limit, so the PC may start later; BRK stops |

- The PC must use RTS/CTS as well (`CRTSCTS`), and the cable must connect both lines.
- With a cable without CTS, sending should end with an error after the time limit. Not verified: the emulator does not reproduce a missing CTS.
- `PCONSOLE` is not needed. It sets line width and line end for printed output, not for file copies.
- While receiving, `COMBUF` points the ROM's receive buffer (`F140H` to `F147H`) to the free memory behind the program; the file list is empty then. Afterwards the old buffer is set again, also one made with `INIT "COM1:",n`.
- Before each drive access `COMHLD` drops RTS and waits for a quiet line. How long the drive needs does not matter then. Files up to the buffer size arrive even if the PC ignores RTS.
- COM functions `22H` (hold the sender) and `23H` (wait) exist in the New ROM only. Calling them on the Old ROM crashes the machine, so DWX writes port `23H` and its copy `F14FH` itself.

| Message | Cause (`F150H`) |
|---|---|
| `COM1: Buffer full` | bit 2: the PC does not stop when RTS is off, and the file is larger than the buffer can balance |
| `COM1: Data lost` | bit 4: a byte was overwritten in the UART, interrupts were off too long (e.g. during drive access) |
| `COM1: Baud/Format?` | bits 3, 5, 6: wrong speed or format, signals not inverted, or the PC was already sending when DWX started to receive |
| `COM1: Stopped` | BRK before the file was complete |
- **ROM behaviour, not a DWX defect:** a file without the 16-byte header and without `1AH` is sent in full blocks of 256 bytes, filled up with `00H`. BASIC `COPY` does the same. Files with the header, and texts ending with `1AH`, arrive with their exact length.

## 4. MEP directories – technical notes

Decision: option A, a separate directory screen (see `DiskWorks-REQUIREMENTS.md`, section 5).

Entry points in bank 7: `$4020` CDIR (DE = path, B = length; prompt at `$FB10`, carry = error), `$4023` DIRMODE, `$4026` FILEMODE.

- Return to FILEMODE on every exit path, including errors.
- Creating and removing directories is not offered by the documented interface.

**Answers of the MEP developer (2026-12-25)**

| Question | Answer | Consequence for DWX |
|---|---|---|
| Do open files survive a CDIR? | No, at least not on r3; avoid it | Close every file before CDIR |
| Does DIRMODE return `.` and `..`? | No, they are filtered out | DWX adds the `..` entry itself |
| How much RAM does the ROM reserve? | None | The limit at `$F04E` (D-04) is sufficient |
| How can a MEP (r2, r3, r4) be identified? | Bit 0 of `$F0AE` is set, and the pointer at bank 7, `$4011` leads to the device name `S3` followed by two zero bytes | New `ISMEP` |

**Identification.** `ISMEP` reads the pointer and the name with the ROM routine BANKCPY (`$01B1`: copies C bytes from HL to DE with port `$31` = B). Page `4000H` is selected by bits 1 to 3 of port `$31`, bank 7 = `0EH`. Correct result in DWX on the Old and New ROM with the host drive; without a MEP the bit in `$F0AE` is 0. *Correction: the first test program set bits 4 to 6 and worked only by chance.* Not yet tried with a real MEP, nor with a different ROM in bank 7.

**CDIR details seen in the emulator**

- The prompt of the top level is `S3:>`; the MEP manual shows `S3:/>`. DWX should accept both.
- `..` at the top level returns an error and leaves the directory unchanged. The prompt buffer is not valid after an error; `CDIR "."` fetches it again.
- According to the Calc-U documentation, a prompt longer than 26 characters is shortened to `...` and the last 22 characters of the path, as on the MEP. DWX therefore cannot always learn the full path from the prompt and has to keep it itself where it must return to a directory.

## 5. Additional technical results

**Starting a program from PRO mode.** `LOAD"...",R` in PRO mode ends with ERROR 26, as remembered. The mode is in `$F64F`: bit 6 = RUN, bit 5 = PRO. A throw-away test version of DWX put the MODE key (code 31) in front of the key buffer text when bit 5 was set. The BASIC program then started from RUN and from PRO mode without a further key. Tested with the New ROM only.

**ROM version.** `PRINT PEEK 3` and `PRINT PEEK 6` tell the two known versions apart (both checked in the emulator):

| Version | `PEEK 3` | `PEEK 6` |
|---|---|---|
| Old | 23 | 74 |
| New | 35 | 102 |

Any other pair would point to a third version, which Calc-U does not have. A short check showed that DWX starts and lists files on the Old ROM too.

**CTRL** hides and shows the menu line (from 27.2.0 on).

**Reading backwards in a file.** The IOCS has no function for it, but the block counter in the FCB (`+30H`..`+32H`) can be set before a read. This corrects the earlier statement here that it is not safe: the ROM does it itself for `APPEND`, and a test on S2:, X: and S3: in the emulator read the right block every time (requirements, section 8). **The real MEP can do it as well.** It takes the whole byte at `+30H` as block number (0 to 255), the ROM only bits 0 to 6 of it and the rest from `+31H`. The first test here wrote only 7 bits to `+30H` and began with block 140, so the MEP returned block 12; the conclusion that it ignores the number was wrong. The MEP developer cleared it up with his program `backread`, tried by Xian on 2026-12-26. With `+30H` = number and `+31H` = number / 128 the same code works on all drives.

## 6. Notes on the supplied `DWX.CFG`

- 375 bytes, below the limit (1 KB, 512 bytes since 27.2.0).
- Some macros still name the old files (`S2:DW.CFG`, `S2:DW`) and would load DW, not DWX.
- Macro `B` (`\19\*.BAK~J`) uses KILL without marks (D-07) and answers `J`; DWX expects `Y`.
- Macros contain function key codes. Moving menu entries changes what they do.

Open questions are now kept in `DiskWorks-OPEN-ITEMS.md`.
