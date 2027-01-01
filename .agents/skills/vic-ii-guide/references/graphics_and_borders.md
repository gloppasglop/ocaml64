# VIC-II Graphics Modes, Sequencer & Border Unit (MOS 6567/6569)

Extracted from [VIC-Article.txt](./VIC-Article.txt) (Sections 3.4, 3.7.3, 3.8.2, 3.9, 3.14.1).

---

## 1. Address Generation (`c-access` and `g-access`)

Let `vm = ($D018 land 0xF0) lsl 6` (`VM13..10` in bits `13..10`) and `cb = ($D018 land 0x0E) lsl 10` (`CB13..11` in bits `13..11`).

* **`c-access` (all display modes, 12-bit read: 8-bit `c_char` + 4-bit `c_color`):**
  ```text
  addr = vm lor vc    (* bits: VM13..VM10 | VC9..VC0 *)
  ```
* **`g-access` (8-bit read):**
  * **Idle state:** `0x3FFF` (if `ECM = 0`) or `0x39FF` (if `ECM = 1`).
  * **Display state, Text (`BMM = 0`):**
    ```text
    addr = cb lor (c_char lsl 3) lor rc   (* CB13..11 | D7..D0 | RC2..0 *)
    if ecm then addr <- addr land (lnot 0x0600)  (* ECM forces A10=0, A9=0! *)
    ```
  * **Display state, Bitmap (`BMM = 1`):**
    ```text
    addr = ((cb land 0x2000) lor (vc lsl 3) lor rc)  (* CB13 | VC9..0 | RC2..0 *)
    if ecm then addr <- addr land (lnot 0x0600)      (* ECM forces A10=0, A9=0! *)
    ```

---

## 2. All 8 Graphics Modes (`ECM`, `BMM`, `MCM`)

* `ECM` = `$D011` bit 6, `BMM` = `$D011` bit 5, `MCM` = `$D016` bit 4.
* **Foreground vs. Background rule (for sprite priority & collision):**
  Determined **solely by `MCM`** (even in idle state or invalid modes!):
  * `MCM = 0` (1 bpp, 8 px/byte): `0` = Background, `1` = Foreground.
  * `MCM = 1` (2 bpp, 4 double-wide px/byte): `00` and `01` = **Background**, `10` and `11` = **Foreground**.

| `ECM/BMM/MCM` | Mode | Pixel Decoding (`g_data` MSB-first) |
| :---: | :--- | :--- |
| **`0/0/0`** | **Standard Text** | 1 bpp: `0` → `B0C` (`$D021`), `1` → `c_color[3:0]` |
| **`0/0/1`** | **Multicolor Text** | If `c_color` bit 3 = `0`: hires 1 bpp (`0` → `B0C`, `1` → `c_color[2:0]`). If bit 3 = `1`: 2 bpp (`00` → `B0C`, `01` → `B1C`, `10` → `B2C`, `11` → `c_color[2:0]`). |
| **`0/1/0`** | **Standard Bitmap** | 1 bpp: `0` → `c_char[3:0]`, `1` → `c_char[7:4]` (`c_color` unused). |
| **`0/1/1`** | **Multicolor Bitmap** | 2 bpp: `00` → `B0C`, `01` → `c_char[7:4]`, `10` → `c_char[3:0]`, `11` → `c_color[3:0]`. |
| **`1/0/0`** | **ECM Text** | 1 bpp, 64 chars (`D5..0`): `0` → `B0C..B3C` selected by `c_char[7:6]`, `1` → `c_color[3:0]`. |
| **`1/0/1`** | **Invalid Text** | Outputs **Black** for all pixels, but still generates BG/FG flags for sprite collisions! (`c_color` bit 3 selects 1 bpp vs 2 bpp). |
| **`1/1/0`** | **Invalid Bitmap 1** | Outputs **Black** for all pixels; 1 bpp BG/FG flags for sprite collisions (A10/A9 forced `0`). |
| **`1/1/1`** | **Invalid Bitmap 2** | Outputs **Black** for all pixels; 2 bpp BG/FG flags for sprite collisions (`00`/`01` = BG, `10`/`11` = FG). |
| *(Idle)* | **Idle State** | Same mode rules with `c_char = 0, c_color = 0` and `g_data` from `$3FFF`/`$39FF` (so `0`→`B0C` in text/MC-bitmap, `1`/`10`/`11`→Black FG). |

---

## 3. Graphics Data Sequencer & `XSCROLL`
* Core is an 8-bit shift register shifted 1 bit/pixel and reloaded after each `g-access` (there is a ~12-pixel pipeline delay from `g-access` to display).
* **`XSCROLL` (`$D016` bits 2..0):** Delays reloading by `0..7` pixels, shifting graphics right by `0..7` pixels inside the display window.
* When **`vert_border_ff = true`** (or outside the display column), the graphics sequencer output is turned off (outputs background color only → **no sprite–background collisions in upper/lower border**).

---

## 4. The Border Unit (Two Flip-Flops)

Two flip-flops control the border:
* **`main_border_ff`:** If `true`, pixel output is **`border_color` (`$D020`)** (highest priority—covers graphics and sprites). If `false`, pixel comes from the graphics/sprite priority MUX.
* **`vert_border_ff`:** If `true`, `main_border_ff` **cannot be reset** and graphics sequencer output is suppressed.

### Exact Comparator Values (Equality Check Only — No Intervals!)
| Axis | Flag = `0` | Flag = `1` |
| :--- | :--- | :--- |
| **Horizontal Left** (`CSEL`) | `X = 31` (`$1F`, 38 cols) | `X = 24` (`$18`, 40 cols) |
| **Horizontal Right** (`CSEL`) | `X = 335` (`$14F`, 38 cols) | `X = 344` (`$158`, 40 cols) |
| **Vertical Top** (`RSEL`) | `Y = 55` (`$37`, 24 rows) | `Y = 51` (`$33`, 25 rows) |
| **Vertical Bottom** (`RSEL`) | `Y = 247` (`$F7`, 24 rows) | `Y = 251` (`$FB`, 25 rows) |

### Exact Flip-Flop Rules (Rules 1–6)
1. When `X = right_cmp`: **`main_border_ff <- true`**.
2. In **cycle 63**, if `Y = bottom_cmp`: **`vert_border_ff <- true`**.
3. In **cycle 63**, if `Y = top_cmp` and **`DEN = 1`**: **`vert_border_ff <- false`**.
4. When `X = left_cmp` and `Y = bottom_cmp`: **`vert_border_ff <- true`**.
5. When `X = left_cmp` and `Y = top_cmp` and **`DEN = 1`**: **`vert_border_ff <- false`**.
6. When `X = left_cmp` and **`vert_border_ff = false`**: **`main_border_ff <- false`**.

*(Because these are exact equality comparisons, clearing `RSEL` at lines 248–250 skips `251` and opens the top/bottom border; clearing `CSEL` on cycle 56 skips `344` and opens the side borders!)*
