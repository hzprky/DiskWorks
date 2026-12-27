# DiskWorks – Toolchain Proposal

Status: revision 4, 2026-12-25. Nothing has been switched over. Conversion checked again with `cuasm` 1.4.0-pre.

## 1. What was tried

| Test | Result |
|---|---|
| Build `dwx.asm` with `zasm` 4.5.0 | no errors, 5958 bytes |
| Convert to Calc-U-Asm with `cuasm convert --from zasm`, version 1.4.0-pre | works with `dwx.asm` and `df.asm` as separate files, each converted in its own run |
| Build the converted source with `cuasm` | **byte-identical** to the `zasm` binary. Needs `dwx.asm` as of 2026-12-25, in which the second `DISKCP` label has been removed |
| Run DWX in the windowless Calc-U-1600, with scripted keys, display and memory checks | works; used for the analysis |
| `debug.pc1600` with the current Calc-U source | rejected: `format-version:` is required (preset format 2). A new version is in `tools/debug.pc1600`; it loads and starts DWX in the emulator (tested with a plain CE-1600M in place of `superRAM_saved`) |

Up to 1.3.0 the converter refused calls of macros defined in an included file. Version 1.4.0-pre fixes this.

Conversion, with the results under their old names in a new folder so that the `include` line still fits:

```
cuasm convert --from zasm dwx.asm -o new/dwx.asm
cuasm convert --from zasm df.asm  -o new/df.asm
cuasm new/dwx.asm -o new/dwx.bin --debug
cmp new/dwx.bin dwx.bin
```

The warning "df.asm is included: convert it as well" is only a reminder. Two include files must not define different macros under one name; `zasm` refuses that too, and DWX has no such case.

## 2. Options

| | A: stay with zasm | B: move to cuasm |
|---|---|---|
| Source changes | none | one conversion, provably without a change to the binary |
| Editor | Z80 Macro-Assembler extension | Calc-U Debugger extension; its manual names VSCodium as supported |
| Breakpoints in the source | needs a debug-info file that zasm does not write directly | supported directly |
| Stepping into the ROM | commented ROM listings available in the debugger | same |
| Dependency | mature, independent project | young project tied to Calc-U |

**Preferred: B** (agreed in principle 2026-12-24), because source-level debugging is what this project gains most from. Keep the last `zasm` source as a tag, so the way back stays open. Converting would be a step of its own, with the byte comparison as its acceptance test.

## 3. Suggested set-up

- **Git** from the start: first commit is the source as of 2026-12-25.
- **Layout:** see section 4; `tests/` follows with O-40, `build/` is not versioned. Manuals and ROMs stay outside the public repository because of their copyright.
- **Build script:** split `dwa` into "build" and "copy to USB stick", so a build no longer waits for a stick.
- **Regression tests:** scripted Calc-U runs, one per confirmed defect. Each must fail before the fix and pass after it.
- **Real hardware:** remains the final check for MEP, CE-1600F and serial port.

## 4. The repository

https://github.com/hzprky/DiskWorks

| Folder | Content |
|---|---|
| `binary/` | `DWX.BIN`, the program, and `DWX.CFG`, an example with macros and settings |
| `src/` | `dwx.asm`, `df.asm`, the source for `zasm`; `dwa`, a script for Linux |
| `documentation/` | the user manual and the manual of `zasm` |
| `documentation/development/` | analysis, requirements, decisions, tests and routines |
| `tools/seektest/` | test program: can a drive read any block of a file? |

`.gitattributes` keeps Git from changing line ends in binaries and in `DWX.CFG`. ROM files, scanned system manuals and private test files must never be committed; `.gitignore` leaves out `roms/` and `private/`.

One commit per defect, with its number in the message: `D-54: ...`. A release is a tag with the version number, `v27.5.0`.

## 6. Order of work

1. Review requirements and open items.
2. Set up the repository, convert to `cuasm`, build the first tests.
3. Remove disk copy, format and serial setup.
4. Fix critical defects, then major ones, one at a time.
5. Comment the source, write the routine reference.
6. Simplify.
7. New functions according to the release plan.

Removal comes before fixing, so that no work goes into code that disappears (D-09, D-25, S-01).

## 7. Versions used

zasm 4.5.0 (`3580ebb`), Calc-U `903bff2` (reports 1.2.0), Calc-U-SDK 1.3.0 (`c7060a8`), Calc-U-Asm 1.4.0-pre (`21d743a`, reports 1.4.0). Calc-U was built from its development state, not from a release.
