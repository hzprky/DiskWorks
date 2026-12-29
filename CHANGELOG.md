# Changelog

Versions are 27.x.y: x = new functions, y = corrections. The numbers D-xx refer to `documentation/development/DiskWorks-ANALYSIS.md`.

## 27.6.0 (2026-12-29)
- Second menu level in a new order: INF NAM VIE MSK PRO TCH. MSK is on F4 on both levels now.
- **Change your macros** if they use the second level: VIE is `\27\\19\` (was `\27\\20\`), PRO is `\27\\21\` (was `\27\\19\`).
- Without `S2:` DWX starts with `S3:` (MEP) or `X:` (CE-1600F) and reads `DWX.CFG` there.
- The target at the start is `COM1:` if there is no other drive.

## 27.5.0 (2026-12-27)
- `!` replaces the dot for write-protected files in the normal list as well.
- Viewer: SPACE goes one page back, ENTER one page forward.
- New user manual.
- New licences: PolyForm Noncommercial 1.0.0 for the program, CC BY-NC-SA 4.0 for the texts.

## 27.4.0 (2026-12-27)
- Two panels: source and target drive side by side (BS, or `VIEW=1` in `DWX.CFG`).
- INF is on F1 on both menu levels. Macros always start on the first level.

## 27.3.2 (2026-12-26)
- Viewer: going back on `S3:` reads the block directly.

## 27.3.1 (2026-12-26)
- D-39: the memory of `MAXFILES` and `INIT "COM1:"` is released at the start.
- D-40 to D-53 corrected, smaller program.
- The current file is marked with a small double arrow.

## 27.3.0 (2026-12-26)
- VIE: viewer for text and hexadecimal, forward and backward. It replaces HEX.

## 27.2.0 (2026-12-26)
- The directories of the MEP are shown in the list of `S3:`.
- TCH sets date and time of files. CTRL hides and shows the menu line.
- `DWX.CFG` may have 512 bytes instead of 1024.

## 27.1.0 (2026-12-25)
- Sorted file list, search with SHIFT + letter, `MENU=n` in `DWX.CFG`.

## 27.0.0 (2026-12-25)
- Disk copy, formatting and the setup of the serial interface removed.
- Many corrections, question before a file is overwritten, text input with cursor keys.

## 2.0re (2025-07-11)
- Source code recovered from the last binary of DiskWorks 2.0 with a disassembler and changed to zasm.
- English texts, `S3:` (MEP) is the default target.

## 2.0 (1993)
- Last version of the 1990s.
