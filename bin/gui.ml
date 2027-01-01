open Base
open Ocaml64
open C64

let screen_w = 320
let screen_h = 200
let border_x = 32
let border_y = 36
let fb_w = screen_w + (2 * border_x)
let fb_h = screen_h + (2 * border_y)
let window_w = 1160
let window_h = 608
let panel_w = 344
let status_bar_h = 26
let target_fps = 50
let cycles_per_frame = 19_705

(* Classic Colodore / Pepto C64 16-color RGB palette *)
let c64_palette =
  [| 0x00, 0x00, 0x00 (*  0: Black *)
   ; 0xFF, 0xFF, 0xFF (*  1: White *)
   ; 0x81, 0x33, 0x38 (*  2: Red *)
   ; 0x75, 0xCE, 0xC8 (*  3: Cyan *)
   ; 0x8E, 0x3C, 0x97 (*  4: Purple *)
   ; 0x56, 0xAC, 0x4D (*  5: Green *)
   ; 0x2E, 0x2C, 0x9B (*  6: Blue *)
   ; 0xED, 0xF1, 0x71 (*  7: Yellow *)
   ; 0x8E, 0x50, 0x29 (*  8: Orange *)
   ; 0x55, 0x38, 0x00 (*  9: Brown *)
   ; 0xC4, 0x6C, 0x71 (* 10: Light Red *)
   ; 0x4A, 0x4A, 0x4A (* 11: Dark Grey *)
   ; 0x7B, 0x7B, 0x7B (* 12: Medium Grey *)
   ; 0xA9, 0xFF, 0x9F (* 13: Light Green *)
   ; 0x70, 0x6D, 0xEB (* 14: Light Blue *)
   ; 0xB2, 0xB2, 0xB2 (* 15: Light Grey *)
  |]
;;

let key_bindings : (Raylib.Key.t * Computer.key list) list =
  let open Raylib.Key in
  let open Computer in
  [ A, [ KEY_A ]
  ; B, [ KEY_B ]
  ; C, [ KEY_C ]
  ; D, [ KEY_D ]
  ; E, [ KEY_E ]
  ; F, [ KEY_F ]
  ; G, [ KEY_G ]
  ; H, [ KEY_H ]
  ; I, [ KEY_I ]
  ; J, [ KEY_J ]
  ; K, [ KEY_K ]
  ; L, [ KEY_L ]
  ; M, [ KEY_M ]
  ; N, [ KEY_N ]
  ; O, [ KEY_O ]
  ; P, [ KEY_P ]
  ; Q, [ KEY_Q ]
  ; R, [ KEY_R ]
  ; S, [ KEY_S ]
  ; T, [ KEY_T ]
  ; U, [ KEY_U ]
  ; V, [ KEY_V ]
  ; W, [ KEY_W ]
  ; X, [ KEY_X ]
  ; Y, [ KEY_Y ]
  ; Z, [ KEY_Z ]
  ; Zero, [ KEY_0 ]
  ; One, [ KEY_1 ]
  ; Two, [ KEY_2 ]
  ; Three, [ KEY_3 ]
  ; Four, [ KEY_4 ]
  ; Five, [ KEY_5 ]
  ; Six, [ KEY_6 ]
  ; Seven, [ KEY_7 ]
  ; Eight, [ KEY_8 ]
  ; Nine, [ KEY_9 ]
  ; Kp_0, [ KEY_0 ]
  ; Kp_1, [ KEY_1 ]
  ; Kp_2, [ KEY_2 ]
  ; Kp_3, [ KEY_3 ]
  ; Kp_4, [ KEY_4 ]
  ; Kp_5, [ KEY_5 ]
  ; Kp_6, [ KEY_6 ]
  ; Kp_7, [ KEY_7 ]
  ; Kp_8, [ KEY_8 ]
  ; Kp_9, [ KEY_9 ]
  ; Space, [ KEY_SPACE ]
  ; Enter, [ KEY_RETURN ]
  ; Kp_enter, [ KEY_RETURN ]
  ; Backspace, [ KEY_INSERTDELETE ]
  ; Delete, [ KEY_INSERTDELETE ]
  ; Left_shift, [ KEY_SHIFTLOCK ]
  ; Right_shift, [ KEY_RIGHTSHIFT ]
  ; Left_control, [ KEY_CONTROL ]
  ; Right_control, [ KEY_CONTROL ]
  ; Tab, [ KEY_COMMODORE ]
  ; Left_alt, [ KEY_COMMODORE ]
  ; Escape, [ KEY_RUNSTOP ]
  ; Home, [ KEY_CLEARHOME ]
  ; Down, [ KEY_CURSOR_UPDOWN ]
  ; Up, [ KEY_SHIFTLOCK; KEY_CURSOR_UPDOWN ]
  ; Right, [ KEY_CURSOR_LEFTRIGHT ]
  ; Left, [ KEY_SHIFTLOCK; KEY_CURSOR_LEFTRIGHT ]
  ; F1, [ KEY_F1 ]
  ; F3, [ KEY_F3 ]
  ; F5, [ KEY_F5 ]
  ; F7, [ KEY_F7 ]
  ; Minus, [ KEY_MINUS ]
  ; Equal, [ KEY_EQUAL ]
  ; Left_bracket, [ KEY_AT ]
  ; Right_bracket, [ KEY_ASTERISK ]
  ; Semicolon, [ KEY_COLON ]
  ; Apostrophe, [ KEY_SEMICOLON ]
  ; Comma, [ KEY_COMMA ]
  ; Period, [ KEY_PERIOD ]
  ; Slash, [ KEY_SLASH ]
  ; Grave, [ KEY_LEFTARROW ]
  ; Backslash, [ KEY_POUND ]
  ; Kp_add, [ KEY_PLUS ]
  ; Kp_subtract, [ KEY_MINUS ]
  ; Kp_multiply, [ KEY_ASTERISK ]
  ; Kp_divide, [ KEY_SLASH ]
  ]
;;

let poll_keyboard () =
  List.fold key_bindings ~init:[] ~f:(fun acc (rk, c64_keys) ->
    if Raylib.is_key_down rk then List.rev_append c64_keys acc else acc)
;;

let create_boot_computer () =
  let mem =
    Computer.Mem.create
      None
      (Some "basic-901226-01.bin")
      (Some "kernal-901227-03.bin")
      (Some "chargen-901225-01.bin")
  in
  let computer = Computer.create mem in
  { computer with
    cpu =
      { computer.cpu with
        reset = true
      ; pc = 0x0400
      ; address = 0x0400
      ; data = 0xD8
      ; ioport = 0x37
      }
  ; bus = { address = 0x0400; data = 0xD8 }
  }
;;

let step_cycles computer n =
  let half_cycles = 2 * n in
  let rec loop remaining comp executed =
    if remaining <= 0
    then comp, executed, false
    else (
      match Computer.fetch_decode_execute comp with
      | None -> comp, executed, true
      | Some comp' -> loop (remaining - 1) comp' (executed + 1))
  in
  let comp', half_executed, halted = loop half_cycles computer 0 in
  comp', half_executed / 2, halted
;;

let set_pixel fb x y (r, g, b) =
  let idx = ((y * fb_w) + x) * 4 in
  fb.{idx} <- r;
  fb.{idx + 1} <- g;
  fb.{idx + 2} <- b;
  fb.{idx + 3} <- 0xFF
;;

(* Render screen until the VIC-II is implemented *)
let render_text_screen fb (computer : Computer.t) =
  (* Fill the screen with Default C64 border (light blue = 14) and background (blue = 6) until VIC-II regs exist *)
  let border_rgb = c64_palette.(14) in
  let bg_rgb = c64_palette.(6) in
  for y = 0 to fb_h - 1 do
    if y < border_y || y >= border_y + screen_h
    then
      for x = 0 to fb_w - 1 do
        set_pixel fb x y border_rgb
      done
    else (
      for x = 0 to border_x - 1 do
        set_pixel fb x y border_rgb
      done;
      for x = border_x + screen_w to fb_w - 1 do
        set_pixel fb x y border_rgb
      done)
  done;
  let mem = computer.mem in
  (* Read the screen memory at 1024 (0x0400) and the character color in the color ram 0xD800 *)
  for row = 0 to 24 do
    for col = 0 to 39 do
      let cell = (row * 40) + col in
      (* get the character screen code *)
      let screen_code = Computer.Mem.read_pla mem Computer.Ram (0x0400 + cell) in
      (* get the character foreground color *)
      let fg_idx =
        Computer.Mem.read_pla mem (Computer.Io { write = false }) (0xD800 + cell)
        land 0x0F
      in
      (* set the RGB color from the palette *)
      let fg_rgb = c64_palette.(fg_idx) in
      let base_x = border_x + (col * 8) in
      let base_y = border_y + (row * 8) in
      (*
        Read the character glyph from the character ROM
        Each character glyph is 8x8 bits. Each line of the glyph is stored consecutively
        The index of the character in the character rom is the screen_code.
        So the address where the character pixels are stored is screen_code *8
        (or screen_code lsl 3)

        Example: A has screen_code 1 and will be stored at offset 8 of the character ROM
          cy=0  addr  8:  00011000  ->    ##
          cy=1  addr  9:  00111100  ->   ####
          cy=2  addr 10:  01100110  ->  ##  ##
          cy=3  addr 11:  01111110  ->  ######
          cy=4  addr 12:  01100110  ->  ##  ##
          cy=5  addr 13:  01100110  ->  ##  ##
          cy=6  addr 14:  01100110  ->  ##  ##
          cy=7  addr 15:  00000000  -> 
      *)
      for cy = 0 to 7 do
        let glyph = Computer.Mem.read_pla mem Computer.Charom ((screen_code lsl 3) + cy) in
        let py = base_y + cy in
        for cx = 0 to 7 do
          let bit = (glyph lsr (7 - cx)) land 1 in
          set_pixel fb (base_x + cx) py (if bit = 1 then fg_rgb else bg_rgb)
        done
      done
    done
  done
;;

let sr_flags_string sr =
  let bit i ch = if sr land (1 lsl i) <> 0 then ch else Char.lowercase ch in
  Printf.sprintf
    "%c%c-%c%c%c%c%c"
    (bit 7 'N')
    (bit 6 'V')
    (bit 4 'B')
    (bit 3 'D')
    (bit 2 'I')
    (bit 1 'Z')
    (bit 0 'C')
;;

let rect x y w h =
  Raylib.Rectangle.create (Float.of_int x) (Float.of_int y) (Float.of_int w) (Float.of_int h)
;;

let candidate_fonts =
  [ "/usr/share/fonts/liberation-mono-fonts/LiberationMono-Regular.ttf"
  ; "/usr/share/fonts/dejavu-sans-mono-fonts/DejaVuSansMono.ttf"
  ; "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"
  ; "/usr/share/fonts/truetype/liberation/LiberationMono-Regular.ttf"
  ; "/usr/share/fonts/TTF/DejaVuSansMono.ttf"
  ]
;;

let load_ui_font () =
  match List.find candidate_fonts ~f:Stdlib.Sys.file_exists with
  | Some path ->
    let font = Raylib.load_font_ex path 32 None in
    Raylib.set_texture_filter (Raylib.Font.texture font) Raylib.TextureFilter.Bilinear;
    font, true
  | None -> Raylib.get_font_default (), false
;;

let draw_debug_panel ~win_w ~win_h ~font ~font_size ~computer ~paused ~halted ~total_cycles =
  let pw = panel_w in
  let px = Int.max 16 (win_w - pw - 16) in
  let next_paused = ref paused in
  let next_computer = ref computer in
  let next_halted = ref halted in
  let next_cycles = ref total_cycles in
  (* Controls *)
  Raygui.group_box (rect px 24 pw 112) "Controls";
  let run_label = if !next_paused then "Run" else "Pause" in
  if Raygui.button (rect (px + 12) 44 100 30) run_label
  then next_paused := not !next_paused;
  if Raygui.button (rect (px + 122) 44 100 30) "Reset"
  then (
    next_computer := create_boot_computer ();
    next_halted := false;
    next_cycles := 0);
  if Raygui.button (rect (px + 232) 44 100 30) "Step 1"
  then (
    next_paused := true;
    let comp, c, h = step_cycles !next_computer 1 in
    next_computer := comp;
    next_cycles := !next_cycles + c;
    next_halted := h);
  if Raygui.button (rect (px + 12) 86 154 30) "Step 100"
  then (
    next_paused := true;
    let comp, c, h = step_cycles !next_computer 100 in
    next_computer := comp;
    next_cycles := !next_cycles + c;
    next_halted := h);
  if Raygui.button (rect (px + 178) 86 154 30) "Step Frame"
  then (
    next_paused := true;
    let comp, c, h = step_cycles !next_computer cycles_per_frame in
    next_computer := comp;
    next_cycles := !next_cycles + c;
    next_halted := h);
  let comp = !next_computer in
  let cpu = comp.cpu in
  (* CPU 6510 *)
  Raygui.group_box (rect px 150 pw 182) "MOS 6510 CPU";
  let fg = Raylib.Color.create 0xF0 0xF4 0xF8 0xFF in
  let draw_line y s =
    Raylib.draw_text_ex
      font
      s
      (Raylib.Vector2.create (Float.of_int (px + 14)) (Float.of_int y))
      font_size
      0.5
      fg
  in
  draw_line 168 (Printf.sprintf "PC: $%04X   SP: $%02X" cpu.pc cpu.sp);
  draw_line 191 (Printf.sprintf "A:  $%02X     X:  $%02X   Y: $%02X" cpu.a cpu.x cpu.y);
  draw_line 214 (Printf.sprintf "SR: $%02X  [%s]" cpu.sr (sr_flags_string cpu.sr));
  draw_line 237 (Printf.sprintf "AB: $%04X   DB: $%02X" comp.bus.address comp.bus.data);
  draw_line
    260
    (Printf.sprintf
       "RW: %s    IO($01): $%02X"
       (if cpu.rw then "R" else "W")
       cpu.ioport);
  draw_line 283 (Printf.sprintf "IRQ: %-5b  NMI: %b" cpu.irq cpu.nmi);
  draw_line 306 (Printf.sprintf "Cycles: %d" !next_cycles);
  (* CIA1 *)
  let cia1 = comp.cia1 in
  Raygui.group_box (rect px 346 pw 120) "CIA1 ($DC00)";
  draw_line 364 (Printf.sprintf "PRA:$%02X DDRA:$%02X PA:$%02X" cia1.pra cia1.ddra cia1.pa);
  draw_line 387 (Printf.sprintf "PRB:$%02X DDRB:$%02X PB:$%02X" cia1.prb cia1.ddrb cia1.pb);
  draw_line 410 (Printf.sprintf "TA:$%04X L:$%04X ICR:$%02X" cia1.ta cia1.tal cia1.icr);
  draw_line
    433
    (Printf.sprintf "IRQB: %-5b  Keys: %d" cia1.irqb (List.length comp.pressed_keys));
  (* CIA2 *)
  let cia2 = comp.cia2 in
  Raygui.group_box (rect px 480 pw 96) "CIA2 ($DD00)";
  draw_line 498 (Printf.sprintf "PRA:$%02X DDRA:$%02X PA:$%02X" cia2.pra cia2.ddra cia2.pa);
  draw_line 521 (Printf.sprintf "PRB:$%02X DDRB:$%02X PB:$%02X" cia2.prb cia2.ddrb cia2.pb);
  draw_line 544 (Printf.sprintf "TA:$%04X ICR:$%02X IRQB:%b" cia2.ta cia2.icr cia2.irqb);
  (* Status bar *)
  let state_str =
    if !next_halted then "HALTED" else if !next_paused then "PAUSED" else "RUNNING"
  in
  Raygui.status_bar
    (rect 0 (win_h - status_bar_h) win_w status_bar_h)
    (Printf.sprintf
       " OCaml64 | %s | FPS: %d | ESC = RUN/STOP | TAB = C= | Close window to exit"
       state_str
       (Raylib.get_fps ()));
  !next_computer, !next_paused, !next_halted, !next_cycles
;;

let compute_screen_dest ~win_w ~win_h =
  let margin = 16 in
  let avail_w = Float.of_int (Int.max 64 (win_w - panel_w - (margin * 3))) in
  let avail_h = Float.of_int (Int.max 64 (win_h - status_bar_h - (margin * 2))) in
  let fbw = Float.of_int fb_w in
  let fbh = Float.of_int fb_h in
  let s = Float.min (avail_w /. fbw) (avail_h /. fbh) in
  let draw_w = fbw *. s in
  let draw_h = fbh *. s in
  let x = Float.of_int margin +. ((avail_w -. draw_w) /. 2.0) in
  let y = Float.of_int margin +. ((avail_h -. draw_h) /. 2.0) in
  Raylib.Rectangle.create x y draw_w draw_h
;;

let () =
  Raylib.set_config_flags Raylib.ConfigFlags.window_resizable;
  Raylib.init_window window_w window_h "OCaml64 - Commodore 64 Emulator";
  Raylib.set_exit_key Raylib.Key.Null;
  Raylib.set_target_fps target_fps;
  let font, is_custom_font = load_ui_font () in
  let font_size = if is_custom_font then 17.0 else 20.0 in
  Raygui.set_font font;
  (* Dark theme styling for Raygui *)
  Raygui.set_style (Default `Background_color) 0x20222AFF;
  Raygui.set_style (Default `Line_color) 0x555B6EFF;
  Raygui.set_style (Default `Text_color_normal) 0xF0F4F8FF;
  Raygui.set_style (Default `Text_color_focused) 0xFFFFFFFF;
  Raygui.set_style (Default `Text_color_pressed) 0xFFFFFFFF;
  Raygui.set_style (Default `Border_color_normal) 0x555B6EFF;
  Raygui.set_style (Default `Base_color_normal) 0x2E3240FF;
  Raygui.set_style (Default `Base_color_focused) 0x3D4357FF;
  Raygui.set_style (Default `Base_color_pressed) 0x505875FF;
  Raygui.set_style (Default `Text_size) (if is_custom_font then 16 else 20);
  let init_img = Raylib.gen_image_color fb_w fb_h Raylib.Color.black in
  let texture = Raylib.load_texture_from_image init_img in
  Raylib.unload_image init_img;
  Raylib.set_texture_filter texture Raylib.TextureFilter.Point;
  let fb =
    Stdlib.Bigarray.Array1.create
      Stdlib.Bigarray.int8_unsigned
      Stdlib.Bigarray.c_layout
      (fb_w * fb_h * 4)
  in
  let fb_ptr = Ctypes.to_voidp (Ctypes.bigarray_start Ctypes.array1 fb) in
  let src_rect = rect 0 0 fb_w fb_h in
  let origin = Raylib.Vector2.create 0.0 0.0 in
  let rec loop computer paused halted total_cycles =
    if Raylib.window_should_close ()
    then ()
    else (
      let pressed_keys = poll_keyboard () in
      let computer = { computer with Computer.pressed_keys } in
      let computer, total_cycles, halted =
        if (not paused) && not halted
        then (
          let comp', executed, h = step_cycles computer cycles_per_frame in
          comp', total_cycles + executed, h)
        else computer, total_cycles, halted
      in
      render_text_screen fb computer;
      Raylib.update_texture texture fb_ptr;
      let win_w = Raylib.get_screen_width () in
      let win_h = Raylib.get_screen_height () in
      let dst_rect = compute_screen_dest ~win_w ~win_h in
      Raylib.begin_drawing ();
      Raylib.clear_background (Raylib.Color.create 0x18 0x1A 0x20 0xFF);
      Raylib.draw_texture_pro texture src_rect dst_rect origin 0.0 Raylib.Color.white;
      let computer, paused, halted, total_cycles =
        draw_debug_panel
          ~win_w
          ~win_h
          ~font
          ~font_size
          ~computer
          ~paused
          ~halted
          ~total_cycles
      in
      Raylib.end_drawing ();
      loop computer paused halted total_cycles)
  in
  let computer = create_boot_computer () in
  loop computer false false 0;
  if is_custom_font then Raylib.unload_font font;
  Raylib.unload_texture texture;
  Raylib.close_window ()
;;
