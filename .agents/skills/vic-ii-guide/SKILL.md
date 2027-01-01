---
name: vic-ii-guide
description: >-
  Cycle-accurate MOS 6567/6569 VIC-II hardware reference and step-by-step
  mentoring guide based on Christian Bauer's VIC-II specification. Use when
  designing, implementing, reviewing, debugging, or testing lib/vic.ml and
  VIC-II bus/framebuffer integration in OCaml64.
---

# VIC-II Implementation & Mentoring Guide (OCaml64)

Guide the user through implementing a cycle-accurate **MOS 6569 (PAL)** / **6567 (NTSC)** VIC-II chip in `lib/vic.ml` and integrating it into `lib/c64.ml` and `bin/gui.ml`.

## Mentoring & Collaboration Rules
1. **Explain Before Editing (Learning Mode):** Do **not** edit or create project source files (`lib/`, `bin/`) unless the user explicitly asks you to modify code. Explain hardware rules, review the user's code line by line, point out subtle cycle/polarity bugs, and suggest focused OCaml snippets and `ppx_expect` tests so the user implements it themselves.
2. **Progressive Reference Loading:** Only read the specific reference file(s) needed for the current milestone to keep context lean:
   * **Registers, IRQs, Lightpen & Palette:** [registers.md](./references/registers.md)
   * **PAL/NTSC Dimensions, 63-Cycle Line Schedule, BA/AEC, Bad Lines & VC/RC:** [timing_and_badlines.md](./references/timing_and_badlines.md)
   * **All 8 Graphics Modes, Sequencer, XSCROLL & Border Flip-Flops:** [graphics_and_borders.md](./references/graphics_and_borders.md)
   * **Sprites (DMA, Shift Registers, X/Y Expansion, Priority & Collisions):** [sprites.md](./references/sprites.md)
   * **Full Source Spec (for edge cases / demo effects like FLD, FLI, VSP, Sprite Crunch):** [VIC-Article.txt](./references/VIC-Article.txt)
3. **OCaml64 Architecture Alignment:**
   * Follow the same `chip` record + `create` / `read` / `write` / `tick` pattern as `lib/cia.ml` and `lib/c6510.ml`.
   * Keep `lib/vic.ml` 100% UI-agnostic (write 8 pixels/cycle into a `Stdlib.Bigarray` RGBA framebuffer; `bin/gui.ml` uploads it once per VBlank when `frame_done` pulses).
   * Remember system wiring in `lib/c64.ml`:
     * VIC-II `/IRQ` and CIA1 `/IRQ` combine into 6510 `irq`; CIA2 `/IRQ` connects to 6510 `nmi`.
     * VIC-II drives `aec` and `ba` (`ba` → 6510 `rdy` and PLA `~ba`; ensure 6510 stalls on `rdy = false` during read cycles).
     * VIC-II 14-bit address combines with inverted CIA2 `PA0..1` for the 16 KB bank, and Color RAM (`D8..11`) is read simultaneously on `c-access`.

## Incremental Milestones

Guide the user through one milestone at a time, verifying each with `ppx_expect` tests in `lib/c64.ml` and visual checks in `bin/gui.ml`:

1. **Milestone 1 — Registers, Raster Counter & Raster IRQ**
   * Load: [registers.md](./references/registers.md) + Section 1 of [timing_and_badlines.md](./references/timing_and_badlines.md).
   * Scope: `Vic.chip`, `$D000–$D02E` read/write (including unused `1` bits, `$D02F–$D03F = $FF`, `$D019` write-1-to-clear), `cycle` (`1..63` PAL) & `raster_y` (`0..311`), `$D011`/`$D012` 9-bit raster read & compare IRQ (`cycle 1`, `cycle 2` on line 0, max once per line), `frame_done`.
   * Verification: expect test for register masking + raster IRQ trigger/ack; in GUI, `POKE 53280, 0` / `POKE 53281, 0` changes border/background colors.

2. **Milestone 2 — Bad Lines, VC/RC, Standard Text Mode & Border Unit**
   * Load: [timing_and_badlines.md](./references/timing_and_badlines.md) + [graphics_and_borders.md](./references/graphics_and_borders.md).
   * Scope: `DEN` latch at line `$30`, Bad Line Condition, `BA`/`AEC` 3-cycle lead time, `c-access` (40×12-bit line buffer) & `g-access` (`VC`/`VCBASE`/`RC`/`VMLI`), Idle vs. Display state (`$3FFF`), `main_border_ff` & `vert_border_ff` (Rules 1–6), `XSCROLL`, 8 px/cycle rendering into `fb`, replacing `render_text_screen` in `bin/gui.ml`.
   * Verification: expect tests for Bad Line `BA`/`AEC` timing & border flip-flops; visual test of `C= + Shift` charset switch (`$D018`), raster bars, and opening borders.

3. **Milestone 3 — All 8 Graphics Modes**
   * Load: [graphics_and_borders.md](./references/graphics_and_borders.md).
   * Scope: Multicolor Text (`0/0/1`), Standard Bitmap (`0/1/0`), Multicolor Bitmap (`0/1/1`), ECM Text (`1/0/0`), and the 3 invalid modes (`1/0/1`, `1/1/0`, `1/1/1` outputting black while still tracking BG/FG for sprite collisions).
   * Verification: expect tests for `g-access` address generation (including ECM forcing `A10=0, A9=0`) and BG/FG classification by `MCM`.

4. **Milestone 4 — Hardware Sprites, Priority & Collisions**
   * Load: [sprites.md](./references/sprites.md).
   * Scope: `p-access` / `s-access` DMA (cycles 58–63, 1–10 on PAL), `MC`/`MCBASE`/advance-line FF (Rules 1–7a), 24-bit shift registers, X/Y expansion, hires & multicolor sprites, `MxDP` priority inheritance, `$D01E`/`$D01F` clear-on-read collision registers & first-collision IRQs.
   * Verification: expect tests for sprite DMA cycles, priority inheritance, and collision IRQ `0 → non-zero` gating; visual test with BASIC sprite `POKE`s.
