# DWX – Requirements

Status: draft 3, 2026-12-25. Menu layout, size limit, overwrite question and copying between directories agreed. New: F-8 to F-10. Nothing here has been implemented.

Sources: the original project description and the comments of 2026-12-24.
Marks: **[X]** = stated by Xian, **[P]** = proposal, needs a decision. Open points refer to `DiskWorks-OPEN-ITEMS.md` (O-xx), defects to `DiskWorks-ANALYSIS.md` (D-xx).

## 1. Goal

DWX is a complete file manager for the Sharp PC-1600 and the storage media in use today, as **compact** as possible and without overhead **[X]**. Comparable programs need 12 KB and 14 KB; DWX has 5958 bytes today.

| ID | Requirement | |
|---|---|---|
| G-1 | Working name DWX, full name DiskWorks | [X] |
| G-2 | Published for the community; documentation in English | [X] |
| G-3 | Free to use, no commercial exploitation. Licences: PolyForm Noncommercial 1.0.0 (program), CC BY-NC-SA 4.0 (texts) | [X] |
| G-4 | Version `v27.x.y`: x = new functions, y = fixes | [X] |
| G-5 | Size: target 6.5 KB, upper limit 7 KB for the finished program | [X] |
| G-6 | Runs on the Old and New PC-1600 ROM, with and without CE-1600P/F, with and without MEP | [P] |
| G-7 | Clean-up and fixes come before any new function | [X] |

## 2. Media

COM1:, S1:, S2:, S3: (MEP or Calc-U host drive), X: and Y: (CE-1600F). Directories exist on S3: only; all other drives stay as they are **[X]**.

## 3. Functions to remove [X]

| ID | Function | Replacement |
|---|---|---|
| R-1 | Disk copy (DCP) | none |
| R-2 | Format (INI) | none; `INIT` in BASIC |
| R-3 | Serial setup menu (COM) | fixed setting at program start, from the configuration file |

Done in 27.0.0: 973 bytes saved (5958 to 4985), room for 51 more files at today's entry size. COM1: is set up by the routine `SERINIT`, called from `OINIT` at program start. It sets `9600,8,N,1,N,N` with RTS/CTS handshake (analysis, section 3.1). The `PUBLIC` variant with splash screen and wait has been removed as well. After the simplification the program has 4781 bytes, which leaves about 1.8 KB up to the size target for new functions.

## 4. Corrections and changed behaviour

| ID | Requirement | |
|---|---|---|
| C-1 | All critical and major defects are fixed first | [X] |
| C-2 | Source and target file must never be the same file. Same drive with a different name stays allowed (local copy). On S3: the directory counts as part of the name | [X] |
| C-3 | After "Start Program? Y" the program starts at once. **Done in 27.0.0** | [X] |
| C-4 | This also works from PRO mode: DWX switches to RUN by putting the MODE key in front. **Done in 27.0.0** | [X] |
| C-5 | Deleting marked files keeps its two steps: "confirm each?", then all at once or file by file | [X] |
| C-6 | Copying onto an existing file asks first: `Overwrite? [Y/N/A]:`. Y = this file, N = skip it (it stays marked), A = all further files of this copy as well, MODE = stop copying. Also for files received over COM1:. **Done in 27.0.0** | [X] |
| C-7 | The file list never grows beyond free memory. The limit is read from `$F04E`, so the CE-1600F is respected. **Done in 27.0.0.** The memory of `MAXFILES` and `INIT "COM1:",n` is released at the start. **Done in 27.3.1** | [X] |
| C-8 | A configuration file that is too long is refused with a message, not loaded over the program. **Done in 27.0.0** | [P] |
| C-9 | PRO works on all marked files; without marks on the current file, as in DW 2.0. If one of the marked files is not protected, all are protected, else all are unprotected. The marks stay. **Done in 27.0.0** | [X] |
| C-10 | Marks are kept when a function stops: after N, MODE or an error in KIL, after MODE or an error in NAM, and after HEX. The file where it stopped becomes the current one. **Done in 27.0.0** | [X] |
| C-11 | Error messages are short and without exclamation mark. The program prints the number, so that unknown errors show their real number instead of 99. **Done in 27.0.0** | [X] |
| C-12 | Text input can be edited: cursor left and right, insert, BS, CL. KIL, CPY and NAM without marks start with the name of the current file, NAM with marks with the name of each file. A character typed first replaces the default, so macros work as before. KIL still needs two steps, wildcards are allowed. MSK starts empty. **Done in 27.0.0** | [X] |

## 5. MEP directories (S3: only)

| ID | Requirement | |
|---|---|---|
| M-1 | The list of S3: shows the directories of the current level above the files (Xian 2026-12-26; replaces the separate function DIR). **Done in 27.2.0** | [X] |
| M-2 | ENTER opens the selected directory, `..` goes one level up. **Done in 27.2.0** | [X] |
| M-3 | After a change, the directories and files of the **new** level are shown. **Done in 27.2.0** | [X] |
| M-5 | Directories are shown only if a MEP or the host drive is present. **Done in 27.2.0** | [X] |
| M-6 | The current path is visible in the line `..` and in INF. **Done in 27.2.0** | [X] |
| M-7 | Directories and files share one memory. At most 48 directories of a level (with `..`), so that there is always room for files. **Done in 27.2.0** | [P] |
| M-8 | S3: counts as a drive with directories only if bank 7 holds a ROM with the device name `S3` (MEP r2, r3, r4 or host drive) **Done in 27.2.0** | [P] |
| M-9 | `..` is always the first entry, except at the top level. DWX adds it, because the MEP does not report it **Done in 27.2.0** | [P] |
| M-10 | DWX never changes the directory while a file is open **Done in 27.2.0** | [P] |
| M-11 | At the end DWX leaves the MEP in file mode; the chosen directory stays selected, so a program can be started from it **Done in 27.2.0** | [P] |

**Screen and keys. Done in 27.2.0 [X]:**

```
->.. S3:/TOOLS>
  SUB          <DIR>
  T1      .BIN  5358
```

- Order: `..`, then the directories, then the files. Each group is sorted. The line `..` also shows the path, a long one with its last 21 characters. In the top directory there is no such line.
- ENTER opens a directory. SHIFT + letter finds directories and files. The file mask and the marks are reset when the directory changes.
- The file mask applies to files only.
- Directories cannot be marked. On a directory CPY and HEX show `158 Not possible`, KIL and NAM ask for a name without a default. INF counts files only.
- **Buffer (idea of Xian):** the directories of the current level stay in memory. They are read again only when the level changes. After KIL, NAM, a new mask or KBII only the files are read.
- No fixed buffer is needed: the directories stay at the start of the list memory, and the file list of any drive starts behind them. Cost: 16 bytes for each directory of the level, nothing without directories.
- After changing the USB stick press SML: it reads directories and files again. If the current directory does not exist any more, DWX goes to the top directory.
- To choose the target directory for copying: KBII, open the directory, KBII.
- Switching the computer off ends DWX, as before. After that the drive is in its top directory again (host drive; to be confirmed with a MEP).

## 6. File list

| ID | Requirement | |
|---|---|---|
| L-1 | Sorted alphabetically, switchable to natural order. DWX always starts sorted, the key **SML** switches. There is no setting for it. **Done in 27.1.0** | [X] |
| L-2 | Compact two-panel view with two drives side by side, like Norton Commander | [X] |
| L-3 | Switchable between compact view and list with details (size). Key: open. CTRL was planned, but it now switches the menu | [X] |
| L-4 | Handling of directories that do not fit into memory (see below) | [X], solution [P] |
| L-5 | Sizes of 64 KB and more are shown correctly, in KB. **Done in 27.0.0** | [P] |
| L-6 | **SHIFT + letter** jumps to the first file whose name begins with this letter. Letters without SHIFT stay macro keys. **Done in 27.1.0** | [X] |
| L-7 | The same key again goes to the next file with this letter, after the last one back to the first. No match: nothing happens. **Done in 27.1.0** | [X] |
| L-8 | SML (small letters) is off whenever the file list waits for a key: at program start and after an input. In text input SML works as usual. **Done in 27.1.0** | [X] |
| L-9 | After NAM, after CPY to the same drive and after SML the same file stays the current one, although its place in the list may change. **Done in 27.1.0** | [P] |
| L-10 | The current file is marked with the character `AFH` (a small double arrow) in the first column, the names follow in the second (Xian 2026-12-26; replaces `->`). **Done in 27.3.1** | [X] |

**Keys for L-1 and L-6 (checked in the emulator, Old and New ROM).** SHIFT + letter arrives as `61H`–`7AH`, so the search needs no further test for SHIFT. SHIFT + F1 arrives as `21H` (`!`) and stays a macro key. If SML is on when DWX starts, it stays on in 27.0.0 and `B` arrives as `62H`: macros on capital letters do not react. L-8 removes this. Two consequences: macros on small letters can no longer be called, and files that begin with a digit cannot be searched; in the sorted list they are at the top.

**Two panels. Done in 27.4.0 [X]** (O-30). BS changes between the normal list and two panels.

Left panel active, S3: is the source and S2: the target:

```text
»GAMES   /    CLOCK   !BIN
 DWX     .BIN DWX     .BIN
 README  .TXT FINANZ  .BAS
 INF CPY KIL MSK S3: S2:  
```

After KBII the right panel is active. The panels keep their places, only the mark moves; source and target in the menu line are exchanged:

```text
 GAMES   /   »CLOCK   !BIN
 DWX     .BIN DWX     .BIN
 README  .TXT FINANZ  .BAS
 INF CPY KIL MSK S2: S3:  
```

**Display**

- Each panel has 13 columns: one for the mark `AFH`, 12 for the name. Both fill the 26 columns exactly.
- The current file has the mark in front, only in the active panel. Marked files are inverted. **Both as in the normal list.** This replaces the earlier idea (current file inverted, marked files with `*`): one meaning of "inverted" is enough.
- `!` in place of the dot = write-protected **[X]**, from 27.5.0 on in the normal list as well (Xian 2026-12-27), `/` in place of the dot = directory.
- There is no room for the length. The normal list and INF show it.
- With a hidden menu there are four lines.

**Rules**

- The active panel is the source, the other one the target. All functions work on the active panel as they do today.
- KBII changes the panel **without reading the drives again**: marks, current file and file mask of both panels stay. Today KBII reads the drive and loses the marks.
- After CPY the other panel is read again, so the new files appear.
- F5 changes the drive of the active panel, F6 of the other one.
- If source and target are the same drive, or COM1: is one of them, the panel of the target is empty. Two directories of S3: side by side are not possible, the MEP has only one current directory.

**How it works.** The list of the active panel is always where the list is today, so the existing functions need no change. The other list waits at the upper end of the free memory. When the panel changes, both lists and their variables are exchanged (about 0.1 to 0.2 s, calculated).

**Memory**

- Both lists share the free memory. A panel gets what the other one leaves; if it is not enough, `+` appears for the active panel as today.
- Size: 433 bytes, DWX has 6325 bytes (aim: 6.5 KB).
- 149 files for both panels together, 83 with a CE-1600F. The normal list holds the same number (27.3.2: 176 and 110).
- If the list in memory is full, the other panel stays empty. With a file mask (MSK) in the full panel and a new choice of the drive in the other one both fit.
- Changing the panel takes about 0.06 to 0.07 s (emulator, full list with a CE-1600F).

**Decided [X]**

1. **BS** changes the view (Xian: it is next to the display). It repeats after 0.8 s, so DWX waits until it is released. In a macro it works as well: `\5\`.
2. **← →** go to the start and the end of the list with one and with two panels. **KBII** changes the panel (Xian 2026-12-27). In 27.4.0 `=` did the same; it was removed in 27.5.0 and is free for macros again.
3. **`VIEW=1`** in `DWX.CFG` starts DWX with two panels.
4. Small font with lengths (section 7): not now.

**Details that came up while building**

- Back to the normal list: the active panel stays with its marks. Only if its list was cut (`+`), it is read again, as there is more room then; the marks are lost.
- SML reads both panels again, the marks of both are lost. The current files stay.
- A drive without disk gives the error message once, its panel stays empty.
- CPY from COM1: needs the memory for receiving. The other list is removed and read again afterwards, with all files.
- After CPY the other panel is read again only if something was copied.

**Smaller entries. Done in 27.1.0.** 16 bytes instead of 19: name 11, attribute 1, binary size 3, mark 1. 15 bytes would be possible with the mark inside the attribute; 16 makes the program shorter and the access faster.

| Situation | 27.0.0 (19 bytes) | 27.2.0, 5630 bytes (16 bytes) | 27.3.0, 6187 bytes | 27.3.2, 5892 bytes | 27.4.0, 6325 bytes |
|---|---|---|---|---|---|
| Without CE-1600F | 180 files | 191 files | 156 files | 176 files | 149 files |
| With CE-1600F | 124 files | 124 files | 90 files | 110 files | 83 files |
| `MAXFILES=2` | 147 files | 152 files | 117 files | 176 (released at the start) | 149 (released at the start) |

**Larger directories [P], in two stages:**

1. Fill the list up to the limit, then stop and show that more files exist. The file mask narrows the selection. Simple and safe.
2. Page through the directory. For the sorted view DWX reads the directory again and keeps the next names after the last one shown. This works for any size with fixed memory, but each page costs a full read, and marks apply to the current page only.

Stage 1 is done in 27.0.0: `+` in the menu line means that the drive holds more files than the list. Stage 2 is decided once real MEP reading times are known (O-04).

**What happens at the limit (checked 2026-12-26 with 120 files and a CE-1600F, Old and New ROM).** DWX stops reading, shows `+` at the end of the menu line and works on with the files in the list. Nothing behind the limit is overwritten. Marks and KIL affect only files in the list; after KIL the list is filled up with the files left. The `+` cannot be seen while the menu line is hidden.

**Saving memory. Adopted on 2026-12-26 [X], done in 27.2.0.**

| Step | List without / with CE-1600F |
|---|---|
| 27.2.0 before, 5670 bytes | 156 / 90 files |
| Repeated instruction sequences as subroutines, 49 bytes less | 159 / 93 |
| 503 bytes of texts moved in front of the program, to `CE00H`–`CFFFH` | **191 / 124** |

- The 1 KB from `CC00H` to `CFFFH` is reserved for `DWX.CFG`. `DWX.CFG` now uses the first half and may have 512 bytes at most (Xian's file: 373). A longer file is refused with a message, as before.
- The program still starts at `D000H`, so `CALL &D000` works. All 49 regression flows are identical, `DWX.CFG` with 511, 512, 513 and 700 bytes tested.
- Looked at and rejected: start-up code that is overwritten by the list later (`CALL &D000` could not restart DWX, macros use it); shorter jumps (4 bytes); free memory calculated in binary (2 bytes).

**Sorting. Done in 27.1.0.** Each name is inserted in order while reading; capital and small letters are equal. Files that are already in order cost almost nothing. 40 files in random order on S2: take about 0.1 s more (emulator); the time grows with the square of the number, so 200 files need about 2 s (calculated). Switching the order reads the drive again: the marks are lost, the file mask and the current file stay. If the memory is too small for all files (`+`), the list holds the first ones on the drive, in order.

**TCH: set date and time of files (idea of Xian 2026-12-26). Done in 27.2.0 [X].** After a reset the clock is wrong and files get a wrong or no time stamp. TCH (second level, F6) gives the marked files, else the current file, the present date and time of the computer. The marks stay.

- Method: open the file, read its first byte, write the same byte back, close. The ROM then stores date and time, the content stays the same.
- **S1:, S2:, X: and Y:** work. Tried in the emulator with S2:, X: and Y: on the Old and New ROM, contents compared.
- Empty files are left out. Write-protected files give error 159 and stop the function.
- **Not on S3:** (`158 Not possible`). The MEP can only read a file or write a new one; copying, deleting and renaming the file could lose data. Copying with CPY writes a new file, which should get the present time. To be checked with a MEP.

## 7. Menu

| ID | Requirement | |
|---|---|---|
| U-1 | The menu line can disappear after some seconds, giving a fourth line for files **Done in 27.1.0** | [X] |
| U-2 | **CTRL** hides the menu at once and shows it again; then it disappears after the time set with `MENU=n`. Works without `MENU=` too (Xian 2026-12-26). **Done in 27.2.0** | [X] |
| U-3 | Behaviour (automatic, by key) and time are configurable **Done in 27.1.0** | [X] |
| U-4 | DEF, KBII, F1 to F6 and all other keys do their work with a hidden menu as well. This replaces the rule of 27.1.0 that they only showed it (Xian 2026-12-26). **Done in 27.2.0** | [X] |
| U-5 | INF and MSK are on both levels. MOVE is dropped, directories are part of the list (2026-12-26) | [X] |

**How it works. Done in 27.1.0.**

- The time starts when the menu line is printed: at program start, after every function, and when CTRL shows it. So the menu is there again after each function.
- Cursor keys, marking and the search with SHIFT do not bring the menu back.
- Macros always start on the first menu level, whichever is shown; `\27\` (DEF) at the start leads to the second one (Xian 2026-12-27).
- Macros work with a hidden menu as well. A letter without macro shows the menu.
- The menu stays for at least the time set, at most half a second longer.
- **Automatic switch-off:** the PC-1600 counts down its 10 minutes only while `KEYGET` waits for a key. DWX therefore polls the keyboard (`KEYGETND` and `HALT`) only until the menu disappears, then it waits with `KEYGET`. Checked in the emulator with the Old and the New ROM: the computer switches itself off.

**Layout [X]:**

| Level | F1 | F2 | F3 | F4 | F5 | F6 |
|---|---|---|---|---|---|---|
| 1 | INF | CPY | KIL | MSK | source | target |
| 2 | INF | NAM | VIE | MSK | PRO | TCH |

**From 27.6.0 on level 2 is INF NAM VIE MSK PRO TCH (Xian 2026-12-29), so MSK is on F4 on both levels.** Before that: INF is F1 on both levels from 27.4.0 on (Xian 2026-12-27); NAM, PRO, VIE and MSK of level 2 moved one key to the right, macros that use them must be changed. Level 1 keeps its keys, so macros such as `\19\` (KIL) stay valid. SRT (sort on/off) had the last place; it is not needed any more because SML switches the order (2026-12-25). F6 on level 2 is TCH. DIR is no longer needed, F1 on level 1 stays INF (2026-12-26).

**Smaller font.** Xian's routine `39ZEICH.asm` (received 2026-12-25) writes characters of 3 x 5 dots straight to the display. To be considered with the two-panel view, not decided; the look is not convincing yet **[X]**.

- 39 characters per line. That is exactly two panels of 19 characters with name **and size**; the ROM font only has room for two names.
- As it is, the routine gives 4 lines, not 5: it writes whole display bytes, so Y counts in steps of 8 dots. Five lines need characters that are shifted across two bytes.
- With 4 lines, characters may be 7 dots high instead of 5 at no extra cost. This is easier to read.
- Speed is no problem: about 0.2 s for a full screen (emulator).
- Size: 506 bytes for routine and font. With capital letters, digits and signs only and shorter code about 260 bytes (estimate).
- The characters from `7EH` on are placeholders.

## 8. New file functions

| ID | Requirement | |
|---|---|---|
| F-1 | ~~MOVE~~ dropped (Xian 2026-12-26): CPY and KIL do the same in two steps | [X] |
| F-2 | The source is deleted only after the target was written and closed without error | [P] |
| F-3 | **Viewer** replaces HEX: hexadecimal and text, switchable. **Done in 27.3.0** | [X] |
| F-4 | Scrolling backwards in the viewer. **Done in 27.3.0** | [X] |
| F-5 | The viewer ends exactly at the end of the file. **Done in 27.3.0** | [X] |
| F-6 | Showing tokenised BASIC as text: desirable, but probably too large. Not in the first releases | [X] |
| F-8 | Copy with a new name, for example a copy within the same directory | [X], details [P] |
| F-9 | DWX suggests the name of the copy itself, as the Nemo file manager does with "(copy)" | [X], details [P] |
| F-10 | The same works for several marked files with source = target, which is refused today | [P] |
| F-7 | INF is to be reworked in general (content: O-08) | [X] |

**Viewer. Adopted by Xian on 2026-12-26 [X], done in 27.3.0.** It takes the place of HEX, level 2, F3, shown as `VIE`.

Text, all four lines for the file:

```text
This is a text file. Long 
lines go on in the next   
line of the display.      
A new line starts here.   
```

Hexadecimal, 8 bytes per line instead of 6 today:

```text
FF10000010EE1500 ........ 
00CE0000D000000F ........ 
01434F4D313A2053 .COM1: S 
746F707065640002 topped.. 
```

With the status line (CTRL, off at the start): name, offset of the character in the upper left corner (hexadecimal, added on Xian's request of 2026-12-26), and how much of the file has been shown, in percent.

```text
This is a text file. Long 
lines go on in the next   
line of the display.      
VERSION .TXT &0000 3%     
```

| Key | Function |
|---|---|
| ↓ ↑ | one line forward or back |
| → ← | one page forward or back |
| ENTER | one page forward |
| SPACE | one page back (Xian 2026-12-27; up to 27.4.0 forward) |
| `0` | start of the file |
| `1` to `9` | jump to 10 % to 90 % of the file |
| `.` | last page of the file |
| SML | change between text and hexadecimal, at the same place in the file |
| CTRL | show and hide the status line, as with the menu |
| MODE | back to the list; marks and current file stay |

Rules:

- **First view:** files that start with `FFH 10H` (tokenised BASIC, machine language) open in hexadecimal, all others as text.
- **Text:** CR, LF and CR LF end a line. Long lines go on in the next line of the display. Tab is one blank, other control characters are a dot. `1AH` ends the text; hexadecimal shows everything up to the last byte.
- **Scrolling back in text:** DWX looks for the line end before the current position and counts 26 characters per line from there. If a paragraph has no line end within 9 lines (234 characters), the lines may break at another place than on the way forward. No text is lost.
- **Hexadecimal:** 8 bytes per line fit evenly into a block of 256, so no line crosses two blocks. An address per line has no room; the status line gives the offset of the first byte.
- **Not for** directories and COM1: (`158 Not possible`, as HEX today).

**Access to the file.** DWX keeps one block of 256 bytes. To go to another block it sets the block number in the FCB (`+30H` = number, `+31H` = number / 128). The MEP uses the whole byte at `+30H`, the ROM ignores its bit 7 and takes it from `+31H`, so this suits all drives. Then it reads. The ROM does the same for `APPEND` (`SEEKEND` in bank 3). Tried 2026-12-26 in the emulator with a file of 141 blocks, Old and New ROM: right block each time on S2:, X: and S3:, forward, backward, across the limit of 128 blocks; a number behind the end of the file is refused.

- S2: and S3: (emulator): no delay to be noticed. X: 0.4 s per block, in both directions.
- **S3: with a real MEP** (Xian, 2026-12-26): 0.11 s per block. Any block can be read directly, shown by the program `backread` of the MEP developer with files of up to 39 blocks. Up to 27.3.1 DWX read S3: from the start to go back, because of a wrong test here. **Direct since 27.3.2**. `SEEKTEST` with 141 blocks: forward and backward 16 s each on his MEP.
- **Two blocks in memory:** even numbers in `TRDATA`, odd numbers behind the file list. So scrolling back and forth across the limit of a block does not read again each time. If the list leaves no room, one buffer is used for both.

**Limits.** Files of more than 65280 bytes: only the first 65280 are shown.

**Size.** 557 bytes more than 27.2.0; the estimate was 310 to 410. The first version needed 793 and was shortened: places in the file with 16 instead of 24 bits, the display is always printed as a whole.

**Left out for now:** searching for a text, changing bytes, tokenised BASIC as text (F-6), going to the next file without returning to the list.

**Name of a copy [P].** Copying one file under a new name exists already: CPY asks for the target name. What is missing is a suggestion. "Copy" is too long for 8 characters, so a number is used, as `NAME_n`:

| Original | First copy | Second copy |
|---|---|---|
| `NOTES.TXT` | `NOTES_1.TXT` | `NOTES_2.TXT` |
| `README12.TXT` | `README_1.TXT` | `README_2.TXT` |

- Long names are cut to 6 characters before `_n`. The extension never changes, so the file type stays recognisable.
- DWX takes the first number from 1 to 9 that is not in use; after that it asks for a name.
- For one file the suggestion appears in the input line: ENTER accepts it, any other key starts a new name. Marked files are named without asking.
- `~`, common on PCs for short names, is avoided, because it means ENTER in the macros.

Planned for a later version.

**Copy and MOVE between two S3: directories [X].** An open file does not survive a change of directory. DWX therefore cannot read in one directory and write in the other at the same time. Three ways:

| Way | How | Assessment |
|---|---|---|
| 1 | Not offered; the user copies to another drive (for example S2:) and from there to the target directory | No extra code |
| 2 | Read the whole file into free memory, close it, change directory, write it | Little code, fast; only for files that fit into free memory |
| 3 | As 2, but in pieces: reopen, skip forward, read; change directory, append | Any size, but slow for large files, and more code |

Agreed 2026-12-25: way 1. MOVE is dropped (2026-12-26), so way 2 is open and way 3 only if it turns out to be needed.

## 9. Configuration

| ID | Requirement | |
|---|---|---|
| K-1 | Settings survive the end of the program **Done in 27.1.0** | [X] |
| K-2 | They live in `DWX.CFG`, together with the macros, in a very simple syntax **Done in 27.1.0** | [X] |
| K-3 | Missing file or missing setting: built-in defaults apply **Done in 27.1.0** | [P] |
| K-4 | `DWX.CFG` may have 512 bytes. One macro may type 64 characters at most, the size of the keyboard buffer of the ROM: `\n\` and `~` count as 1, `\@` as the name put in (up to 15). In both cases the message is `DWX.CFG line too long` (text by Xian, 2026-12-26). **Done in 27.3.1** | [X] |

**Syntax. Done in 27.1.0:** one `NAME=VALUE` per line, capital letters, at the start of the line, after the end mark `^` of the macros:

```
^C \31\BLOAD"S2:TXT~
O \15\
^
MENU=3
```

- A file without macros starts with `^^`, the settings follow in the next lines.
- Unknown names are ignored.
- DWX only reads the settings, at program start; they are changed with an editor, as the macros are. Saving from within DWX can follow if the size allows.

| Name | Meaning | Default |
|---|---|---|
| `VIEW` | 0 = list with size, 1 = two panels. From 27.4.0 on | 0 |
| `MENU` | 0 = always visible, 1–9 = hide after this many seconds | 0 |

## 10. Release plan [P]

| Release | Content |
|---|---|
| 27.0.0 | Defects fixed, functions of section 3 removed, safe list limit, C-1 to C-12 |
| 27.1.0 | New menu, sorting with SML, search with SHIFT + letter, menu that can be hidden with its setting in `DWX.CFG` |
| 27.2.0 | MEP directories |
| 27.3.0 | Viewer with text and scrolling back |
| 27.4.0 | Two-panel view (MOVE, planned here before, was dropped 2026-12-26) |
| 27.5.0 | `!` at the same place in both views, SPACE = page back in the viewer, user manual |
| 27.6.0 | Second menu level in a new order, start without S2: |

Commenting the source, the routine reference and simplification run before 27.1.0.

## 11. Acceptance

- Every fixed defect has an emulator test that failed before and passes after the fix.
- Each release is tried on a real PC-1600, S3: with a real MEP.
- The size of the program is noted for every release.
