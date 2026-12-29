# DiskWorks (DWX) for the Sharp PC-1600

DWX is a file manager for the pocket computer Sharp PC-1600, written in Z80 assembler. It has 6357 bytes.

```
»GAMES   /    CLOCK   !BIN
 DWX     .BIN DWX     .BIN
 README  .TXT FINANZ  .BAS
 INF CPY KIL MSK S3: S2:
```

- Copy, delete, rename, protect and view files, one or many at once
- RAM disks `S1:` and `S2:`, USB drive `S3:` of the MEP with its directories, floppy drive CE-1600F (`X:`, `Y:`), serial interface `COM1:`
- Normal list with sizes, or two panels side by side
- Viewer for text and hexadecimal
- Starts BASIC and machine language programs
- Macros: your own key sequences on one key

It runs with the old and the new ROM, even without a memory module, as long as there is a drive with files.

## Start

1. Copy `binary/DWX.BIN` to the PC-1600, best to `S2:`. If you want macros or settings, put a `DWX.CFG` on `S2:` as well (without `S2:` DWX reads it from `S3:` or `X:`); `binary/DWX.CFG` is an example, change it to your needs.
2. Start it:

   ```
   BLOAD"S2:DWX.BIN"
   ```

MODE leaves DWX, `CALL &D000` starts it again. Without `DWX.CFG` a message appears at the start, press any key.

**DWX uses the internal memory from `&CC00` up, and the BASIC variables are lost.** Please keep a backup of your files.

The [user manual](documentation/DiskWorks-Manual.pdf) explains everything else.

## Build

The source is written for [zasm](https://github.com/Megatokio/zasm) 4.4:

```
cd src
zasm --z80 -u -b -w dwx.asm
```

This gives `dwx.bin`, the same file as `binary/DWX.BIN`. The manual of zasm 4.4 is in `documentation`. For Linux there is the small script `src/dwa`: it assembles DWX and copies it to a USB stick. Change the path of the stick in it to your needs.

More about the tools, the design and the ROM routines is in `documentation/development`.

## Errors

Please open an [issue](https://github.com/hzprky/DiskWorks/issues). Tell me the version, the keys you pressed and what the display showed. A photo of the display is welcome.

## Licence

Copyright (c) 1992-2026 Christian Becker

- **Program, source code and tools:** [PolyForm Noncommercial License 1.0.0](LICENSE)
- **Texts in `documentation`:** [CC BY-NC-SA 4.0](documentation/LICENSE.txt), except the zasm manual, which is copyright Günter Woigk

You may use, change and share DWX for any noncommercial purpose. The source is available, but because of this limit DWX is not "open source" in the usual sense. For commercial use, for example together with a product that is sold, please ask first.

The older versions in this repository keep the licences they were published with.

## Older versions

The tag `v2.0re` holds DiskWorks 2.0, recovered from the binary, with its English and German manuals. The tag `v1.0` holds the files from before that, with the binaries of 1.0 and 2.0 and the source code that is left from the 1990s.

## Thanks

- Martin Erzberger for the emulator [Calc-U](https://github.com/tinue/Calc-U) and [Sharp-Data-Exchange](https://github.com/tinue/Sharp-Data-Exchange)
- spellbound, the developer of the MEP
- This version was made together with Claude, the AI model from Anthropic
