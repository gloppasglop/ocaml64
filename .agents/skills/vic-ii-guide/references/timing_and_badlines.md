# VIC-II Timing, Bus Mastering, Bad Lines & VC/RC (MOS 6567/6569)

Extracted from [VIC-Article.txt](./VIC-Article.txt) (Sections 2.4, 3.4, 3.5, 3.6, 3.7.1, 3.7.2, 3.10, 3.13).

---

## 1. Chip Dimensions (PAL vs. NTSC)

| Chip | System | Total Lines | Visible Lines | Cycles/Line | Visible Px/Line | VBlank Lines | First X of Line | Visible X Range |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| **6569** | **PAL-B** | **312** (`0..311`) | **284** | **63** (`1..63`) | **403** | `300..15` | `404` (`$194`) | `$1E0..$17C` |
| 6567R8 | NTSC-M | 263 (`0..262`) | 235 | 65 (`1..65`) | 418 | `13..40` | `412` (`$19C`) | `$1E9..$18C` |
| 6567R56A | NTSC-M | 262 (`0..261`) | 234 | 64 (`1..64`) | 411 | `13..40` | `412` (`$19C`) | `$1E8..$184` |

* **8 pixels per clock cycle** (`ϕIN = 8 × ϕ0`).
* **X coordinate wrap:** On **6569 (PAL)**, X counts `$194` (cycle 1, ϕ1) up to **`$1F7`** (cycle 13), then wraps to **`$000`** (cycle 14) and continues up to `$193` (cycle 63). Coordinates `$1F8..$1FF` never occur on 6569.
* **Raster line 0 exception:** On line 0, `RASTER` reset to `0` and raster IRQ check happen on **cycle 2** instead of cycle 1.

---

## 2. VIC Memory View & 12-Bit Data Bus
* VIC drives a **14-bit address (`$0000–$3FFF`)**; CIA2 Port A bits 0–1 (inverted) supply `A15..A14` to select one of four 16 KB banks:
  `vicaddr = (((lnot cia2_pa) land 0x03) lsl 14) lor (vic_addr land 0x3FFF)`
* **Char ROM** is mapped by the PLA at VIC `$1000–$1FFF` in Bank 0 (`$1000–$1FFF`) and Bank 2 (`$9000–$9FFF`).
* **Color RAM (`D8–D11`):** Addressed directly by the lower 10 bits of the VIC address (`$D800 + (vic_addr land 0x03FF)`) during every `c-access`, in all 4 banks.

---

## 3. Bus Sharing (`ϕ1` / `ϕ2`, `BA`, `AEC`)
* **Normal cycles:** `ϕ1` (`phy2 = false`) → `AEC = 0`, VIC accesses bus. `ϕ2` (`phy2 = true`) → `AEC = 1`, 6510 accesses bus.
* **DMA takeover (Bad Lines & Sprite `s-access`):**
  1. VIC pulls **`BA = 0`** **3 cycles** before taking over `ϕ2` (`BA` → 6510 `RDY`).
  2. During those 3 cycles, `AEC` still goes high in `ϕ2`; the 6510 may execute writes (up to 3 in a row) and halts on its first read.
  3. After 3 cycles of `BA = 0`, VIC holds **`AEC = 0` during `ϕ2` too** and performs `c-access` or `s-access` in `ϕ2`.
  4. **DMA-delay / FLI quirk:** If a Bad Line starts late so `c-access` runs while `AEC` is still `1` (within the 3-cycle lead time), VIC's `D0–D7` gates are closed (reads `$FF`) while `D8–D11` read the low 4 bits of the bus byte!

---

## 4. Exact 63-Cycle PAL (6569) Raster Line Schedule

| Cycle(s) | `ϕ1` (VIC) | `ϕ2` (CPU or VIC DMA) | Internal Events |
| :---: | :--- | :--- | :--- |
| **1** | `p3` (sprite 3 ptr) | `s3` if DMA3, else CPU | Raster line increments & Raster IRQ check (line 0: cycle 2). |
| **2** | `s3` if DMA3, else `i` | `s3` if DMA3, else CPU | Line 0: `RASTER` resets to 0 & Raster IRQ check. |
| **3–4** | `p4` / `s4` (or `i`) | `s4` if DMA4, else CPU | Sprite 4 `p/s`-access. |
| **5–6** | `p5` / `s5` (or `i`) | `s5` if DMA5, else CPU | Sprite 5 `p/s`-access. |
| **7–8** | `p6` / `s6` (or `i`) | `s6` if DMA6, else CPU | Sprite 6 `p/s`-access. |
| **9–10** | `p7` / `s7` (or `i`) | `s7` if DMA7, else CPU | Sprite 7 `p/s`-access. |
| **11** | `r` (DRAM refresh) | CPU | Refresh 1 (`$3F00 lor ref`, `ref--`). |
| **12** | `r` (DRAM refresh) | CPU | Refresh 2. **Bad Line: `BA` goes LOW** if Bad Line Condition. |
| **13** | `r` (DRAM refresh) | CPU | Refresh 3. X wraps `$1F7 → $000` at end of cycle 13. |
| **14** | `r` (DRAM refresh) | CPU | Refresh 4. **`ϕ1`: `VC <- VCBASE`, `VMLI <- 0`; if Bad Line Condition, `RC <- 0`.** |
| **15** | `r` (DRAM refresh) | **`c0`** if Bad Line, else CPU | Refresh 5. First `c-access` (`ϕ2`) if Bad Line! |
| **16** | **`g0`** | **`c1`** if Bad Line, else CPU | **`ϕ1`: Sprite Rule 7** (advance `MCBASE <- MC` if advance-FF set; if `MCBASE = 63` turn off DMA). |
| **17–54** | **`g1..g38`** | **`c2..c39`** if Bad Line, else CPU | 40 display columns (`g`-access in `ϕ1`, `c`-access in `ϕ2` on Bad Lines). After each `g`-access in display state: `VC++`, `VMLI++`. |
| **55** | **`g39`** | CPU | **`ϕ1`: Sprite Rule 2** (check `MxE` & `MxY = raster_y[7:0]` → turn on DMA, `MCBASE <- 0`, advance-FF <- 1). `BA` goes HIGH after cycle 54 (unless sprite 0 DMA). |
| **56** | `i` (idle `$3FFF`) | CPU | **`ϕ1`: Sprite Rule 2** (re-checked). **`ϕ2`: Sprite Rule 3** (if `MxYE` & DMA on → invert advance-FF). |
| **57** | `i` (idle `$3FFF`) | CPU | Idle access. |
| **58** | `p0` (sprite 0 ptr) | `s0` if DMA0, else CPU | **`ϕ1`: VC/RC Rule 5** (if `RC = 7` → idle state & `VCBASE <- VC`; if still display state → `RC++`). **`ϕ1`: Sprite Rule 4** (`MC <- MCBASE`; enable/disable sprite display). |
| **59** | `s0` if DMA0, else `i` | `s0` if DMA0, else CPU | Sprite 0 `s`-accesses. |
| **60–61** | `p1` / `s1` (or `i`) | `s1` if DMA1, else CPU | Sprite 1 `p/s`-access. |
| **62–63** | `p2` / `s2` (or `i`) | `s2` if DMA2, else CPU | Sprite 2 `p/s`-access. **Cycle 63: Vertical border check** (Rules 2 & 3). |

*Note:* Idle accesses (`i`) always read `$3FFF` (result discarded). DRAM refresh reads `$3F00 lor ref` with `ref` reset to `$FF` on line 0 and decremented after each refresh access (wrapping `$00 → $FF`).

---

## 5. Bad Line Condition & `DEN` Latch (Exact Rule)
> A **Bad Line Condition** holds in any clock cycle if, at the negative edge of `ϕ0` at the start of the cycle:
> 1. `0x30 <= raster_y <= 0xF7` (`48..247`)
> 2. `(raster_y land 0x07) = yscroll` (`$D011` bits 2..0)
> 3. `badline_enabled = true`, where `badline_enabled` is cleared at line 0 and **latched `true` if `DEN` (`$D011` bit 4) was `1` during any cycle of raster line `$30` (48)**.

* Modifying `YSCROLL` mid-line can trigger or cancel a Bad Line Condition dynamically (basis of FLD, FLI, Linecrunch, VSP).

---

## 6. Idle vs. Display State & `VC` / `VCBASE` / `RC` / `VMLI` Rules
1. **Line 0 (outside `$30..$F7`):** `VCBASE <- 0` (and `badline_enabled <- false`, `ref <- 0xFF`).
2. **Any cycle with Bad Line Condition:** Display logic transitions from **Idle → Display state** immediately.
3. **Cycle 14 (`ϕ1`):** `VC <- VCBASE`; `VMLI <- 0`; if Bad Line Condition, **`RC <- 0`**.
4. **Cycles 12–54:** If Bad Line Condition, `BA <- false` and `c-access` runs in `ϕ2` of cycles `15..54`, storing the 12-bit read into `c_line.(VMLI)`.
5. **Each `g-access` (`ϕ1` of cycles `16..55`):**
   * In **Display state:** reads `c_line.(VMLI)`, fetches `g-data`, then increments **`VC <- (VC + 1) land 0x3FF`** and **`VMLI <- VMLI + 1`**.
   * In **Idle state:** fetches from **`$3FFF`** (`$39FF` if `ECM = 1`), treats `c-data` as all `0`s, does **not** increment `VC` or `VMLI`.
6. **Cycle 58 (`ϕ1`):**
   * If `RC = 7`: transition to **Idle state** (unless a Bad Line Condition is currently active!) and **`VCBASE <- VC`**.
   * If still in **Display state**: **`RC <- (RC + 1) land 0x07`**.
