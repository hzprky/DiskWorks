# DWX – Open Items

Xian = Christian Becker, the author.

Status: 2026-12-29. Priority: **A** = blocks the next step, **B** = needed before the release named, **C** = later.

## Open

| ID | Prio | Item | Who | Needed for |
|---|---|---|---|---|
| O-07 | B | Move the source to `cuasm` once 1.4.0 is released (direction agreed) | both | first publication |
| O-25 | B | Compare the internal battery display (INF) of 5487 and 4324 bytes on a real PC-1600; up to 3 points difference are expected | Xian | first publication |
| O-09 | B | Run `PRINT PEEK 3` and `PRINT PEEK 6` on each PC-1600 | Xian | first publication |
| O-10 | B | Confirm the defects marked R on real hardware, D-01 and D-03 with expendable files only | Xian | first publication |
| O-08 | C | INF: which information should remain, which should go? | Xian | 27.2.0 |
| O-28 | C | Small font for the two-panel view (requirements, section 7): use it, and in which form? | both | after 27.4.0 |
| O-13 | C | Saving settings from within DWX | both | after 27.1.0 |
| O-14 | C | Showing tokenised BASIC: estimate the size | Claude | after 27.3.0 |
| O-39 | C | When the source moves to `cuasm` (O-07): use the names of the SDK include `PC1600.inc` in place of the own ROM and RAM names in `df.asm`. 59 of 75 addresses are in the include, many under another name | Claude | first publication |
| O-40 | C | Move the emulator tests to the Calc-U Testkit (pytest) and put them into the repository, so that everybody can test DWX | Claude | first publication |
| O-15 | C | Paging through large directories (requirements, section 6, stage 2) | both | after 27.2.0 |

## Ideas

Not planned, only kept here.

| ID | Idea |
|---|---|
| O-50 | Put `MAXFILES` and the receive buffer back when DWX ends (Xian 2026-12-29: not worth the code for now). Tried in the emulator, about 80 bytes. The BASIC variables cannot be kept, the file list is in their memory |
| O-53 | Two panels: `&AE` in place of `&AF` for the current file in the right panel (Xian 2026-12-29: leave it as it is, the mark shows the source panel). Tried: 10 bytes |

## Decided

| Date | Decision |
|---|---|
| 2026-12-29 | 27.6.0 is frozen, tested on a real PC-1600 |
| 2026-12-29 | Level 2 is INF NAM VIE MSK PRO TCH: MSK is on F4 on both levels, PRO and TCH are needed less often (O-51) |
| 2026-12-29 | Drives at the start: source S2:, target S3: or X:, else COM1:. Without S2: the source is S3: or X: and the target COM1:, `DWX.CFG` is read from the source (O-52) |
| 2026-12-24 | MEP functions only after clean-up and defect fixes |
| 2026-12-24 | MEP directories as a separate function (option A), S3: only |
| 2026-12-24 | Disk copy, format and serial setup are removed |
| 2026-12-24 | Programs start at once after "Y", from PRO mode as well |
| 2026-12-24 | Source file = target file must be prevented |
| 2026-12-24 | Working name DWX, versions `v27.x.y` |
| 2026-12-24 | `cuasm` and the Calc-U tools are the preferred direction |
| 2026-12-24 | Two-step confirmation for deleting stays |
| 2026-12-25 | Copy onto an existing file asks: yes / no / all |
| 2026-12-25 | Menu layout: DIR CPY KIL MOV source target / NAM PRO VIE MSK INF SRT |
| 2026-12-25 | Program size: target 6.5 KB, limit 7 KB |
| 2026-12-25 | S3: directories: copy via another drive first, directly through free memory together with MOVE |
| 2026-12-25 | `+` in the menu line is enough to show that more files exist |
| 2026-12-25 | COM1: is set up by a routine in the program start |
| 2026-12-25 | KIL and CPY stop at a write-protected file, they do not skip it |
| 2026-12-25 | Changing the source drive (F5, KBII) starts afresh: marks and file mask are reset, as in DW 2.0 (O-27; Xian decided this for the marks, the mask follows the same reasoning) |
| 2026-12-25 | State of 4781 bytes frozen as 27.0.0 |
| 2026-12-25 | SML switches between sorted and natural order, DWX always starts sorted. `SORT=` and the menu entry SRT are dropped |
| 2026-12-26 | CTRL hides and shows the menu line. Replaces the decision to keep it free for the two-panel view |
| 2026-12-25 | SHIFT + letter searches the file list, letters without SHIFT stay macro keys |
| 2026-12-25 | Order of the steps for 27.1.0: menu, sorting, search, menu that can be hidden |
| 2026-12-26 | With a hidden menu DEF, KBII and F1 to F6 only show it. Replaces the decision of 2026-12-25 on DEF (O-11); in macros DEF always changes the level |
| 2026-12-25 | SHIFT + the same letter again goes to the next file |
| 2026-12-25 | The small font (O-28) is put aside until the two-panel view |
| 2026-12-25 | Without `MENU=` in `DWX.CFG` the menu stays visible |
| 2026-12-26 | Two-panel view: write-protected files show `!` in place of the dot |
| 2026-12-26 | State of 5095 bytes frozen as 27.1.0. Next: MEP directories (27.2.0) |
| 2026-12-26 | DIR works only if S3: is the source; DIR or MODE goes back to the files of the chosen directory |
| 2026-12-26 | Function keys work with a hidden menu, too. Replaces the decision of the same day that they only show it |
| 2026-12-26 | S3: shows directories and files in one list, the directories stay in memory. The function DIR is dropped, F1 is INF |
| 2026-12-26 | TCH on F6 of level 2 for S1:, S2:, X: and Y:, not for S3: |
| 2026-12-26 | MOVE is dropped, CPY and KIL are enough |
| 2026-12-26 | 27.3.2 is frozen (O-47) |
| 2026-12-27 | Licences (O-05): PolyForm Noncommercial 1.0.0 for the program, CC BY-NC-SA 4.0 for the texts. Copyright notice: Christian Becker |
| 2026-12-27 | 27.5.0 is frozen, tested on a real PC-1600 |
| 2026-12-27 | 27.5.0: `!` replaces the dot in the normal list as well; `=` is dropped, KBII changes the panel; viewer: SPACE = page back, ENTER = page forward. Later defects and small changes: 27.5.x |
| 2026-12-27 | 27.4.0 is frozen, tested on a real PC-1600 (O-48). Defects found from now on are fixed in 27.4.x |
| 2026-12-27 | ← and → keep their function (start and end of the list) with two panels, `=` changes the panel as KBII does. Replaces the decision of 2026-12-26 |
| 2026-12-27 | Macros always start on the first menu level (O-49); `\27\` (DEF) at the start leads to level 2 |
| 2026-12-27 | INF is F1 on both menu levels, level 2 is INF NAM PRO VIE MSK TCH |
| 2026-12-26 | Two-panel view adopted (O-30): BS changes the view, ← and → choose the panel, `VIEW=1` in `DWX.CFG`, 19 to 28 files less in the list are accepted |
| 2026-12-26 | 27.3.1 is frozen, all tests of Xian on real hardware were successful |
| 2026-12-26 | Review (O-45): all defects are repaired, `*B.TXT` is refused with 157, the smaller version is adopted, DWX starts sorted after `CALL &D000` as well. The mark of the current file is code `AFH`, the list moves one column to the left |
| 2026-12-26 | The test concept is kept in `DiskWorks-TESTS.md` |
| 2026-12-26 | DWX releases the memory of `MAXFILES` and `INIT "COM1:",n` at the start (D-39, O-43). BASIC programs have to set them again afterwards; variables are cleared |
| 2026-12-26 | 27.2.0 and 27.3.0 are frozen. Tests with the CE-1600F (O-31, O-41) are still open |
| 2026-12-26 | Viewer as proposed: keys, status line off at the start, `1AH` ends a text (O-38) |
| 2026-12-26 | No change of the tools now: DWX is built with `zasm`, the SDK names come with the move to `cuasm` (O-39) |
| 2026-12-26 | Memory saving adopted: fixed texts in front of the program, `DWX.CFG` may have 512 bytes at most. The list holds 191 files, 124 with a CE-1600F (O-35) |

## Closed

| Item | Result |
|---|---|
| O-55: test 27.6.0-dev on a real PC-1600 | Done by Xian 2026-12-29, no defects. Also with X: only, no memory card: `DWX.CFG` is read from X:, source X:, target COM1: |
| O-51, O-52: menu level 2, start without S2: | Done in 27.6.0, emulator tests with Old and New ROM |
| O-54: load BASIC programs over COM1: into the BASIC memory | Dropped by Xian 2026-12-29: BASIC can do this itself, and COM1: must be set up anyway to load DWX |
| O-06: 27.5.0 in the repository | Published by Xian 2026-12-27 |
| O-16: user manual 27.5 | Finished. German version made 2026-12-27, not in the repository |
| Missing files | Manuals, `DWX.CFG` and the DW 2.0 binary received 2026-12-24 |
| Was "press ENTER to start" intended? | No. DW 2.0 starts at once (D-13) |
| O-20: 27.0.0 without the removed functions on real hardware | Tried by Xian 2026-12-25: copying S3: (MEP) to S2:, marking and inverting marks work |
| D-01, D-27: copying destroys files | Fixed 2026-12-25, emulator tests on S2: and S3:, Old and New ROM |
| D-03 to D-06: memory overwritten | Fixed 2026-12-25, emulator tests with up to 300 files, CE-1600P/F, `MAXFILES`, Old and New ROM |
| D-07, D-08, D-13, D-28: KILL and NAME without marks, file mask, program start | Fixed 2026-12-25, emulator tests on S2: and S3:, Old and New ROM |
| KILL `*.BAK` by macro (D-07) on real hardware | Tried by Xian 2026-12-25, works |
| D-10 to D-12, D-14, D-26, D-29, D-30 | Fixed 2026-12-25, emulator tests |
| D-02: question before overwriting | Done 2026-12-25, emulator tests on S2:, S3: and COM1:, Old and New ROM |
| O-19: values for COM1: at program start | Set 2026-12-25 after a program found by Xian: `9600,8,N,1,N,N`, RTS/CTS. See analysis, section 3.1 |
| `PUBLIC` variant with splash screen | Removed 2026-12-25, there is only one version now |
| D-20, D-21, D-23, D-24 | Fixed 2026-12-25, emulator tests |
| S-02 to S-09: simplification | Done 2026-12-25, 1163 bytes saved, emulator comparison with the version before |
| D-33: receiving over COM1: to S2: on real hardware | Tried by Xian 2026-12-25 with Sharp-Data-Exchange, 12,544 bytes, works |
| O-22, O-26: COM1: on real hardware | Tried by Xian 2026-12-25 with Sharp-Data-Exchange (RTS/CTS): both directions, as ASCII and tokenized with header, lengths correct |
| O-23, D-31: N and MODE at "Interface ready?" | Both stop the sending (decision Xian 2026-12-25) |
| O-24: jump at `$D00F` | Removed (decision Xian 2026-12-25) |
| Source comments in English, overview of the routines | Done 2026-12-25, `DiskWorks-ROUTINES.md` |
| PRO with several marked files (found by Xian 2026-12-25) | Done, see requirement C-9. Emulator tests, Old and New ROM |
| Marks lost after an error in KIL (found by Xian 2026-12-25), also in NAM and HEX | Done, see requirement C-10. Text of error 159 is now `159 Write protected` |
| Shorter error messages (idea of Xian 2026-12-25) | Done, see requirement C-11 |
| D-35 to D-37: write-protected files with NAM and KIL, file mask after KIL (found by Xian 2026-12-25) | Fixed, emulator tests on S2:, Old and New ROM |
| Default name and editable input for KIL, CPY and NAM (idea of Xian 2026-12-25) | Done, see requirement C-12. The editor of the BASIC ROM was examined and rejected: no MODE, memory conflict with both FCBs, own stack, different entry points in the ROM versions |
| O-21: functions of 27.0.0 on real hardware (4781 bytes) | Tried by Xian 2026-12-25: copying in both directions, interrupting, write protection, target = source, changing drives, macros including `\@`, new input. No further defect found |
| Is CTRL free? | It was; since 27.2.0 it switches the menu |
| O-03: questions to the MEP developer | Answered 2026-12-25, see analysis, section 4 |
| O-12: `cuasm convert` and macros from include files | Fixed in 1.4.0-pre, tested 2026-12-25: binary identical |
| How to tell ROM versions apart | `PEEK 3` and `PEEK 6`, see analysis, section 5 |
| Sorting (L-1) on real hardware | Tried by Xian 2026-12-25 with up to 50 files on S2:, no delay noticed at program start. Insertion sort stays. S3: takes clearly longer, as expected |
| SML and SHIFT + letter on real hardware | Tried by Xian 2026-12-25, both work |
| Function keys with a hidden menu, macros on real hardware | Tried by Xian 2026-12-26, works. No full regression test on the device |
| O-29: 27.1.0 on real hardware | Tried by Xian 2026-12-26: much copying, deleting and renaming without a fault, the automatic switch-off works with a hidden menu |
| O-18: DIR with a real MEP | Tried by Xian 2026-12-26 with 27.2.0: works as agreed. Frozen later the same day |
| O-04: reading time with a MEP | Xian 2026-12-26: directories and files together do not take noticeably longer, the better overview is worth it |
| O-37, O-42: jump to a block with a real MEP | Works. The first test (2026-12-26, `BACKWARD ERROR 8C/EE`) used the FCB in a way the MEP does not know, see ANALYSIS, section 5. Cleared up by the MEP developer with `backread`, run by Xian with success |
