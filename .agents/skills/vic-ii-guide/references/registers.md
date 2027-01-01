# VIC-II Registers, Interrupts & Palette (MOS 6567/6569)

Extracted from [VIC-Article.txt](./VIC-Article.txt) (Sections 3.2, 3.3, 3.10, 3.11, 3.12).

---

## 1. Address Decoding & Read/Write Quirks
* **Base range:** `$D000–$D3FF` (1 KB from `74LS139`), mirrored every **64 bytes** (`rs = addr land 0x3F`).
* **Unused addresses (`rs = 0x2F..0x3F`):** Reads always return **`0xFF`**; writes are ignored.
* **Unconnected register bits (marked `-` below):** Always read back as **`1`**.
  * `$D016`: bits 7–6 read `1` (`lor 0xC0`)
  * `$D018`: bit 0 reads `1` (`lor 0x01`)
  * `$D019`: bits 6–4 read `1` (`lor 0x70`)
  * `$D01A`: bits 7–4 read `1` (`lor 0xF0`)
  * `$D020–$D02E` (all 4-bit color registers): bits 7–4 read `1` (`lor 0xF0`)
* **`$D01E` and `$D01F` (collision registers):** Read-only (writes ignored); **automatically cleared to `0x00` on CPU read**.
* **`$D016` bit 5 (`RES`):** No function on 6567/6569 (only used on 6566).

---

## 2. Complete 47-Register Map (`$D000–$D02E`)

| `rs` | Addr | Bits (7..0) | Name & Behavior |
| :---: | :---: | :--- | :--- |
| `0x00..0x0E` (even) | `$D000..$D00E` | `MxX[7:0]` | Sprite 0–7 X coordinate (low 8 bits) |
| `0x01..0x0F` (odd) | `$D001..$D00F` | `MxY[7:0]` | Sprite 0–7 Y coordinate (8 bits) |
| `0x10` | `$D010` | `M7X8..M0X8` | Sprite 0–7 X coordinate MSB (bit 8 → 9-bit X `0..511`) |
| `0x11` | `$D011` | `RST8 \| ECM \| BMM \| DEN \| RSEL \| YSCROLL[2:0]` | Control Register 1. **Read bit 7:** current `raster_y` bit 8. **Write bit 7:** `raster_cmp` bit 8. |
| `0x12` | `$D012` | `RASTER[7:0]` | **Read:** current `raster_y` low 8 bits. **Write:** `raster_cmp` low 8 bits. |
| `0x13` | `$D013` | `LPX[7:0]` | Light pen X (upper 8 bits of 9-bit X coordinate, 2 px resolution) |
| `0x14` | `$D014` | `LPY[7:0]` | Light pen Y (lower 8 bits of 9-bit Y coordinate) |
| `0x15` | `$D015` | `M7E..M0E` | Sprite 0–7 enable |
| `0x16` | `$D016` | `1 \| 1 \| RES \| MCM \| CSEL \| XSCROLL[2:0]` | Control Register 2 |
| `0x17` | `$D017` | `M7YE..M0YE` | Sprite 0–7 Y-expansion (2× height) |
| `0x18` | `$D018` | `VM13..VM10 \| CB13..CB11 \| 1` | Memory pointers: screen base `(VM << 10)`, char/bitmap base `(CB << 11)` |
| `0x19` | `$D019` | `IRQ \| 1 \| 1 \| 1 \| ILP \| IMMC \| IMBC \| IRST` | Interrupt latch. **Write `1` to bits 0–3 clears them.** Bit 7 = inverted `/IRQ` output (`1` if any enabled flag is set). |
| `0x1A` | `$D01A` | `1 \| 1 \| 1 \| 1 \| ELP \| EMMC \| EMBC \| ERST` | Interrupt enable mask (bits 0–3) |
| `0x1B` | `$D01B` | `M7DP..M0DP` | Sprite data priority (`0` = in front of FG, `1` = behind FG) |
| `0x1C` | `$D01C` | `M7MC..M0MC` | Sprite multicolor mode (`0` = hires, `1` = multicolor) |
| `0x1D` | `$D01D` | `M7XE..M0XE` | Sprite X-expansion (2× width) |
| `0x1E` | `$D01E` | `M7M..M0M` | Sprite–Sprite collision (read-only, cleared on read) |
| `0x1F` | `$D01F` | `M7D..M0D` | Sprite–Data collision (read-only, cleared on read) |
| `0x20` | `$D020` | `1111 \| EC[3:0]` | Border color |
| `0x21` | `$D021` | `1111 \| B0C[3:0]` | Background color 0 |
| `0x22` | `$D022` | `1111 \| B1C[3:0]` | Background color 1 |
| `0x23` | `$D023` | `1111 \| B2C[3:0]` | Background color 2 |
| `0x24` | `$D024` | `1111 \| B3C[3:0]` | Background color 3 |
| `0x25` | `$D025` | `1111 \| MM0[3:0]` | Sprite multicolor 0 |
| `0x26` | `$D026` | `1111 \| MM1[3:0]` | Sprite multicolor 1 |
| `0x27..0x2E` | `$D027..$D02E` | `1111 \| MxC[3:0]` | Sprite 0–7 individual colors |

---

## 3. Interrupts (`$D019` / `$D01A` / `/IRQ`)

* `/IRQ` output pin (`irqb`, active-low):
  * `active = (irq_flags land irq_mask land 0x0F) <> 0`
  * `irqb = not active`
  * Bit 7 of `$D019` reads as `1` when `active` is `true`, `0` otherwise.
* **Acknowledging interrupts:** CPU writes `1` to the bit(s) in `$D019` to clear them:
  `irq_flags <- irq_flags land (lnot (value land 0x0F))`
  (Recompute `irqb` immediately on writes to `$D019` and `$D01A`!)
* **Interrupt sources:**
  * **Bit 0 (`IRST` / `ERST` — Raster):** Checked on **cycle 1** of every line (for **line 0, on cycle 2**). Writing `$D011`/`$D012` so `raster_cmp` equals the current `raster_y` can also trigger it immediately, **but never more than once per raster line** (track a `raster_irq_fired` boolean reset on each new line!).
  * **Bit 1 (`IMBC` / `EMBC` — Sprite–Background collision):** Triggers **only on the first collision** (when `$D01F` transitions from `0` → non-zero). Further collisions don't re-trigger until CPU clears `$D01F` by reading it.
  * **Bit 2 (`IMMC` / `EMMC` — Sprite–Sprite collision):** Same—triggers **only when `$D01E` transitions from `0` → non-zero**.
  * **Bit 3 (`ILP` / `ELP` — Lightpen):** Negative edge on `LP` pin (shared with CIA1 `PB4`), latches `LPX`/`LPY`, recognized **at most once per frame** (re-armed at start of next frame).

---

## 4. 16-Color Palette Indices
`0` Black, `1` White, `2` Red, `3` Cyan, `4` Purple/Pink, `5` Green, `6` Blue, `7` Yellow, `8` Orange, `9` Brown, `10` Light Red, `11` Dark Gray, `12` Medium Gray, `13` Light Green, `14` Light Blue, `15` Light Gray.
