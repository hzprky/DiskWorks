# DWX – Test Concept

The scripts named here belong to the development environment. They are not part of the repository yet, see O-40 in `DiskWorks-OPEN-ITEMS.md`.

Status: 2026-12-26, for 27.3.1. It describes how DWX is tested, what a release needs, and what only real hardware can show.

## 1. Goals

1. No file of the user is lost or changed by mistake. Functions that delete, copy, rename or change files are tested most.
2. A change does not break functions that worked before.
3. Every fixed defect has a test that fails without the fix.
4. The Old and the New ROM behave the same.

## 2. Three levels

| Level | Where | When | Who |
|---|---|---|---|
| 1. Build | PC | every change | Claude |
| 2. Emulator | Calc-U-1600 without a window, driven by scripts | every change: the tests concerned. Every release: all | Claude |
| 3. Real PC-1600 | device with MEP and CE-1600F | every release, before it is frozen | Xian |

**Level 1, build.** `zasm` reports no error, and `cuasm` makes the same file byte by byte from the converted source. The addresses of `DIRMEM` and `TXTEND` are checked: they give the size of the file list and the room for texts.

## 3. Test setup in the emulator

| Item | Setting |
|---|---|
| ROM | each test on `PC-1600:new` and `PC-1600:old` |
| S1:, S2: | CE-1600M. S2: is formatted at the start, S1: is left unformatted for error tests |
| S3: | a folder of the PC as host drive. It stands for the MEP |
| X:, Y: | CE-1600P with CE-1600F, or without for the tests of these cases |
| COM1: | data sent and recorded by the emulator |
| Start | `BLOAD "S3:DWX.BIN"`, some tests also `CALL &D000` |
| Clock | fixed start time, so that dates can be compared |

A test presses keys and then checks one or more of these:

- the four lines of the display,
- variables of DWX, by their names from the listing,
- the files in the host folder, **with their contents**,
- memory behind the limit of the file list (must be unchanged).

**Comparison test.** The most important test runs 49 key sequences in the old and the new version at the same time and compares the display after each key, and the files at the end. Every difference must be explained by the change. This finds side effects nobody thought of.

**Reference test.** The expected display of the viewer is calculated by a second, simple program in Python and compared line by line.

## 4. What is tested

| Area | Cases | Script |
|---|---|---|
| All functions, old against new version | 49 key sequences, both ROMs | `r30.py`, `r30.py x` |
| CPY | lengths 0, 1, 300, 5000 bytes, marked and single, new name, source = target, overwrite Y / N / A / MODE | `r29.py`, `n_ovr28.py a`, `b` |
| CPY, errors | unformatted drive, write-protected target, drive too full | `n_s1_28.py`, second review |
| KIL, NAM, PRO | marked, single, wildcards, invalid names, write-protected files, stop with N and MODE, marks stay | `n_inp28.py x`, `n_mk2028.py x`, `n_s1_28.py` |
| Directories of S3: | change, deep paths, deleted from outside, functions in subdirectories | `n_d28.py`, `n_e28.py` |
| Limits | 210 directories, 300 files, full list, with and without CE-1600F | `n_l28.py`, `n_lim28.py`, `n_vgr28.py` |
| Order and search | SML, SHIFT + letter, lengths up to more than 16 MB | `n_n2028.py`, `n_left28.py` |
| Viewer | text with CR LF, LF, CR, long lines, hexadecimal, empty file, more than 64 KB, S2:, S3:, X:, read errors | `n_view28.py`, `n_vgr28.py`, `n_verr228.py` |
| TCH | S2:, X:, Y:, contents unchanged, protected file | `n_s28.py`, `n_z28.py` |
| Two panels | all keys and functions, same drive, no disk, COM1:, `VIEW=1`, macros with BS, full lists, viewer | `pan2.py`, `pan3.py`, `pan4.py` |
| Two panels, at random | about 1450 random steps; after each one memory limits, number of files and marks, and the display are checked, the waiting list must not change | `panfz.py` |
| COM1: | send and receive, text and binary, buffer full, stop | `n_com28.py a`, `b` |
| Macros, `DWX.CFG` | 511 to 700 bytes, 64 and 65 characters, `\@`, missing `\`, `MENU=n` | `n_c28.py`, `n_g28.py`, `fin29.py` |
| Memory of BASIC | `MAXFILES`, `INIT "COM1:",n`, open file, variables | `n_d39.py`, `n_d39b.py` |
| Restart with `CALL &D000` | after a switch-off, changed directories, changed settings | `n_own.py`, `n_own2.py`, `fin29.py` |
| Defects of the review | D-40 to D-53 | `n_ver28.py v29`, `fin29.py`, `finy.py` |
| Rare setups | no MEP, no CE-1600F, MEP as Y:, start from PRO mode, program start | `n_rest28.py`, `finy.py` |

**Note, from 27.6.0 on:** level 2 is INF NAM VIE MSK PRO TCH. `r31.py` compares 27.5.0 and 27.6.0 and knows both orders, `start28.py` and `start28b.py` test the start with every combination of drives.

**Note, from 27.4.0 on:** the keys of the second menu level have changed (INF NAM PRO VIE MSK TCH). `r30.py` and the `pan` scripts know this. The older scripts (`n_*`, `fin29.py`, `finy.py`) still press the keys of 27.3 there and must be adapted before the next run. In the viewer they press SPACE for a page forward; since 27.5.0 this is ENTER.

## 5. Coverage

`covrun.py` runs a test script and notes which instructions of DWX were executed; `uncov.py` lists the ones never reached. Last measurement (27.3.1 before the review): **2584 of 2658 instructions, 97 %**. The rest are mostly error paths that need a defective drive.

Coverage only shows that an instruction ran, not that its result is right. D-41 (KIL with `*B.TXT`) was in code that had been executed many times. So reading the source stays part of the concept.

## 6. Rules

- **New function:** normal case, empty list, one file, full list, wrong input, MODE at every question, error of the drive, restart with `CALL &D000`.
- **Defect:** first reproduce it, then fix it, then repeat the same steps. It gets a number D-xx in `DiskWorks-ANALYSIS.md`.
- **Larger changes and before a first publication:** review of the whole source by somebody who does not know the reasons behind it (`DiskWorks-REVIEW.md`).
- An unexpected result is looked into until it is clear whether DWX or the test is wrong. Neither is assumed.

## 7. Release checklist

1. Build with `zasm` and `cuasm`, same file.
2. Comparison test: only differences that are intended.
3. All scripts of section 4 on both ROMs.
4. Documents and routine reference updated, sizes noted.
5. Test on the real device (section 8).
6. Xian agrees, the version is frozen. Only the version number in the comments changes after the tests.

## 8. Test on the real PC-1600

The emulator imitates S3: with a folder. It cannot show the following, so they are tried on the device. **Use a copy of the files.**

| Test | Expected |
|---|---|
| Start with `BLOAD`, then again with `CALL &D000` | list, menu, same drives |
| In the dock with CE-1600F: S2: with many files | all files, no `+` up to 110 files |
| CPY S2: to S3: and back, one file and several | contents, length, date and time are right |
| CPY to an existing file | question; N leaves the old file |
| KIL and NAM on S2:, S3: and X: with test files | only the files chosen |
| S3: open directories, go back, KIL and CPY in a subdirectory | right directory |
| Viewer on S3: with a longer file: `.`, back, `0` | right text; no waiting when going back (0.11 s per block read) |
| Viewer on X: | about 0.4 s per block |
| Start without S2: (MEP or CE-1600F only), `DWX.CFG` on S3: or X: | that drive is the source, COM: the target, macros work |
| Start with S2: only | target COM: |
| TCH on S2: and X: | new date, contents unchanged |
| COM1: receive and send | length and contents right |
| Wait 10 minutes with the menu hidden | the computer switches itself off |
| Own macros | as before |

**Known differences of the real MEP:** it is slower than the host drive, and it uses the FCB in its own way: byte `+30H` is the whole block number. The first test of this was wrong, because the test program assumed that the MEP does what the ROM does. An unexpected result on the device may be a fault of the test.

## 9. Not tested

- Read errors in the middle of a file or directory, removing a drive during a function.
- Other versions of the MEP than Xian's.
- The CE-1600F ROM itself, there is no commented listing of it.

## 10. The scripts

They are in `tools/tests`, as they were used. They need Python 3 and a built Calc-U-1600, and they contain fixed paths of the present working environment (in `drv.py` and in the functions that start the emulator), so they do not run elsewhere without changes. Their output is partly German. Moving them to the Calc-U Testkit (pytest) is planned for the first publication (O-40); this document stays valid then, only the script names change.
