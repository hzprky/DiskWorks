# DWX – Review of 27.3.1-dev

**Result (2026-12-26): Xian agreed to all proposals.** All defects D-40 to D-53 are repaired in 27.3.1, and the smaller version is adopted: 5941 bytes, 173 files, 107 with a CE-1600F. One of the 23 steps was left out: CPY still sets attribute, date and time before and after copying, as nobody knows whether the real MEP needs it (22 bytes). The text below describes the state before.

Status: 2026-12-26. Two independent passes over the whole source (6220 bytes): one by Claude, one by a second instance that did not know the earlier design discussions. **Report only, the program has not been changed.** Decisions are needed, see section 4.

## 1. How it was checked

- Every routine was read twice.
- Test coverage was measured in the emulator: 2584 of 2658 instructions (97 %) have been executed by a test. What is left are mostly rare error paths, for example a read error in the middle of a directory. No dead code was found.
- "Both" in the tables: reproduced by both passes on the Old and the New ROM. "Second": reproduced by the second pass only. "Read": found by reading, not reproduced.

## 2. Defects

| ID | Weight | Defect | Status |
|---|---|---|---|
| D-40 | **high** | **Marked files are copied into one file with a wrong name.** If the computer switches off while CPY asks for a name, and DWX is started again with `CALL &D000`, the flag `BUFFCPD` is still set. All files copied afterwards get the same meaningless name, one overwrites the other. DWX loaded with `BLOAD` is not affected | Both |
| D-41 | **high** | **KIL deletes the wrong files if characters follow a `*`.** `*B.TXT` becomes `????????.` without extension: `NOEXT` was deleted, `DB.TXT` stayed. The question shows the text typed in, not the real mask. MSK and NAM use the same routine | Both |
| D-42 | middle | After a restart with `CALL &D000`, S3: shows the directories read before, even if they have changed (`DIROK`). `MENU=n` stays active after it was removed from `DWX.CFG` (`MENTIM`), and the order chosen with SML stays | Both |
| D-43 | middle | The text of a macro has no length check. The ROM takes 64 characters; longer macros do nothing, without a message. From about 420 characters system memory is overwritten and COM1: hangs (second) | Both / Second |
| D-44 | middle | Macros: a file of 512 bytes that ends inside a macro, a code without the closing `\`, or `\@` with an empty list type wrong characters | Second |
| D-45 | middle | After NAM with a mask the current file can lie behind the end of the list: a file is shown that does not match the mask | Both |
| D-46 | low | Viewer, hexadecimal: wrong percentage with short files (160 %, 0 %) | Both |
| D-47 | low | Y and N are ignored in the KIL question while small letters are on | Both |
| D-48 | low | A name without characters before the dot is accepted: CPY to `.TXT` creates a file `.TXT` | Both |
| D-49 | low | A MEP that is used as Y: (without CE-1600F): INF prints a number that is too long and damages the text behind it; PRO shows `!` although nothing was changed | Second |
| D-50 | low | INF goes on after a disk error and shows an old number or none | Second |
| D-51 | low | S3: with more than 48 directories: the `+` disappears after changing the drive and back | Second |
| D-52 | low | COM1: to COM1: is not refused with "Target = Source" | Second |
| D-53 | low | MSK after a failed read of S3: may lose the new mask | Read |

**Not a defect, but good to know:** if a BASIC program with very large variables runs after DWX, it can overwrite DWX in memory. Then `CALL &D000` fails (`ERROR 1` in the emulator); DWX has to be loaded again.

**Checked and in order:** copying with lengths around 256, 512 and 768 bytes, drives exactly full and too small, unformatted drive as source and target, write-protected files, wildcards in NAM, files of 17 MB in the list, start from PRO mode, computer without MEP and without CE-1600F.

## 3. Memory

The second pass built a smaller version in 23 steps. All sizes are measured.

| | Program file | Files in the list | with a CE-1600F |
|---|---|---|---|
| 27.3.1-dev now | 6220 bytes | 154 | 88 |
| 23 steps, no repairs | 5838 bytes | 180 | 113 |
| **23 steps, D-40 to D-48, D-50, D-51 repaired** | **5890 bytes** | **176** | **110** |

(D-44: `\@` with an empty list is not repaired yet.)

The largest steps:

| Bytes | Step | Risk |
|---|---|---|
| 70 | Variables without a start value move to the memory of the BASIC string variables E$ to L$ and are cleared at each start. This also repairs D-40 and D-42 (directories, menu) | E$ to L$ are lost when DWX is started. Today it is A$ and B$ |
| 33 | Common error handling for file functions | low |
| 28 | Output routines do not save registers any more | internal interfaces change |
| 24 | Several short routines rewritten | low |
| 22 | CPY sets attribute, date and time once instead of twice | **to be tried with a real MEP** |
| 232 | 18 more steps of 3 to 21 bytes | low |

**Tests of the smaller version with repairs:** 49 flows on the Old and New ROM are the same as before, except the length of `DWX.BIN` and the repairs; `zasm` and `cuasm` give the same file. The wider tests (COM1:, disk, directories, viewer, full list) were run by the second pass on the version without repairs, without unwanted differences. They have to be repeated on the final version.

**Still to do before it can be used:** comments and the routine reference have to follow the changes. Nothing has been tried on real hardware.

## 4. Decisions needed

1. Repair D-40 to D-53. Proposal: all.
2. `*` followed by characters (D-41). Proposal: refuse with `157 Invalid name`. Ignoring the rest would be dangerous, as `*B.TXT` would then delete all TXT files.
3. Adopt the smaller version. Proposal: yes, including the variables in E$ to L$.
4. After `CALL &D000`: sorted again, as after loading? Proposal: yes.
