# VIC-II Sprites: DMA, Sequencer, Priority & Collisions (MOS 6569)

Extracted from [VIC-Article.txt](./VIC-Article.txt) (Sections 3.8.1, 3.8.2, 3.12, 3.14.7).

---

## 1. Per-Sprite Internal State (8 Sprites: `0..7`)
Each sprite `n` has:
* `dma : bool` — Whether `s-access` DMA is active for this sprite.
* `display : bool` — Whether the sprite sequencer is active for this line.
* `mc : int` — 6-bit MOB Data Counter (`0..63`).
* `mcbase : int` — 6-bit MOB Data Counter Base (`0..63`).
* `y_exp_ff : bool` — "Advance line" flip-flop (controls Y-expansion).
* `shift_reg : int` — 24-bit pixel shift register (loaded by 3 `s-access` bytes: byte 0 → bits 23..16, byte 1 → bits 15..8, byte 2 → bits 7..0).
* `x_exp_toggle : bool` — Divides shift clock by 2 when `MxXE = 1`.
* `mc_toggle : bool` — Holds each 2-bit pixel for 2 pixels when `MxMC = 1`.
* `ptr : int` — 8-bit sprite pointer read during `p-access`.

---

## 2. Sprite Memory Access Addresses
* **`p-access` (always performed every line, even when sprite is disabled!):**
  ```text
  addr = vm lor 0x03F8 lor sprite_num   (* VM13..10 | 1111111 | n[2:0] *)
  ```
* **`s-access` (3 consecutive half-cycles after `p-access`, only if `dma = true`):**
  ```text
  addr = (ptr lsl 6) lor (mc land 0x3F) (* MP7..0 | MC5..0 *)
  ```
  * Byte 0 in `ϕ2` of `p-access` cycle; Byte 1 in `ϕ1` of next cycle; Byte 2 in `ϕ2` of next cycle.
  * `mc <- (mc + 1) land 0x3F` after each `s-access`.
  * **`BA` goes LOW 3 cycles before the first `s-access`** (if sprite `dma = true`).

### PAL (6569) `p-access` Cycle Numbers
| Sprite | `p-access` (`ϕ1`) | `s0` (`ϕ2`) | `s1` (`ϕ1`) | `s2` (`ϕ2`) |
| :---: | :---: | :---: | :---: | :---: |
| **0** | 58 | 58 | 59 | 59 |
| **1** | 60 | 60 | 61 | 61 |
| **2** | 62 | 62 | 63 | 63 |
| **3** | 1 | 1 | 2 | 2 |
| **4** | 3 | 3 | 4 | 4 |
| **5** | 5 | 5 | 6 | 6 |
| **6** | 7 | 7 | 8 | 8 |
| **7** | 9 | 9 | 10 | 10 |

*(Sprites 0–2 fetch on the end of the previous raster line; Sprites 3–7 fetch at the start of the current raster line.)*

---

## 3. Sprite State Machine Rules (PAL 6569, Bauer Section 3.8.1)

1. **Continuous:** Whenever `MxYE = 0` (`$D017` bit `n` cleared), **`y_exp_ff <- true`**.
2. **Cycles 55 & 56 (`ϕ1`):** For each sprite `n`: if `MxE = 1` AND `MxY = (raster_y land 0xFF)` AND `dma = false`:
   * `dma <- true`
   * `mcbase <- 0`
   * `y_exp_ff <- true`
3. **Cycle 56 (`ϕ2`):** For each sprite `n`: if `MxYE = 1` AND `dma = true`:
   * **`y_exp_ff <- not y_exp_ff`**
4. **Cycle 58 (`ϕ1`):** For each sprite `n`:
   * **`mc <- mcbase`**
   * If `dma = true` AND `MxY = (raster_y land 0xFF)`: **`display <- true`**
   * Else if `dma = false`: **`display <- false`**
5. **Assigned `p/s` cycles:** Always do `p-access`. If `dma = true`, do 3 `s-access`es loading `shift_reg` (24 bits) and incrementing `mc` after each.
6. **Pixel shifting:** If `display = true`, start shifting `shift_reg` left once `beam_x = sprite_x` (9-bit):
   * If `MxXE = 1`, shift every 2nd pixel (2× width, 48 px).
   * If `MxMC = 0` (hires): `0` = transparent, `1` = `MxC` (`$D027 + n`).
   * If `MxMC = 1` (multicolor, 2 bits/2 px): `00` = transparent, `01` = `MM0` (`$D025`), `10` = `MxC`, `11` = `MM1` (`$D026`).
   * On 6569, X coordinates `$1F8..$1FF` are never reached (sprite invisible).
7. **Cycle 16 (`ϕ1`):** For each sprite `n`:
   * If `y_exp_ff = true`: **`mcbase <- mc`**.
   * Then if **`mcbase = 63`**: **`dma <- false`**.
   * **Rule 7a (Sprite Crunch quirk):** If CPU cleared `MxYE` on cycle 15 while `y_exp_ff = false`, then on cycle 16 `mcbase <- (0b101010 land (mcbase land mc)) lor (0b010101 land (mcbase lor mc))`.

---

## 4. Priority & Collision Detection

### Sprite–Sprite & Sprite–Foreground Priority
* **Sprite hierarchy:** Sprite **0** has highest priority, Sprite **7** lowest. Find the lowest-numbered sprite `n` outputting a non-transparent pixel at the current X.
* **Sprite vs. Graphics (`MxDP`, `$D01B` bit `n`):**
  * If no sprite is opaque → show graphics pixel (BG or FG).
  * If sprite `n` (highest-priority opaque sprite) has **`MxDP = 0`** → show **sprite `n`** (in front of both BG and FG).
  * If sprite `n` has **`MxDP = 1`**:
    * Over **BG** graphics → show **sprite `n`**.
    * Over **FG** graphics → show **FG graphics**! *(Crucial hardware quirk: because priority is decided using the highest-priority opaque sprite `n`, a behind-FG Sprite 0 **masks out** an in-front-of-FG Sprite 1 underneath it where FG is present!)*
* **Screen border (`main_border_ff = true`):** Always highest priority (covers both graphics and sprites).

### Collisions (`$D01E`, `$D01F`)
* **Sprite–Sprite (`$D01E`):** If **≥ 2** sprites output a non-transparent pixel at the same pixel (even outside visible area / under border):
  * Set all colliding sprite bits in `$D01E`.
  * If `$D01E` was **`0x00`** before this collision, set `IMMC` (bit 2 of `$D019`).
* **Sprite–Data (`$D01F`):** If **≥ 1** sprite outputs a non-transparent pixel AND graphics sequencer outputs a **FG** pixel (note: graphics sequencer is off when `vert_border_ff = true`):
  * Set all colliding sprite bits in `$D01F`.
  * If `$D01F` was **`0x00`** before this collision, set `IMBC` (bit 1 of `$D019`).
