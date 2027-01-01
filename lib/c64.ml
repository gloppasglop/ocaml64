open Base
open Stdio

module Computer = struct
  open C6510.Cpu
  open Cia

  type bus =
    { data : int
    ; address : int
    }

  type key =
    | KEY_A
    | KEY_B
    | KEY_C
    | KEY_D
    | KEY_E
    | KEY_F
    | KEY_G
    | KEY_H
    | KEY_I
    | KEY_J
    | KEY_K
    | KEY_L
    | KEY_M
    | KEY_N
    | KEY_O
    | KEY_P
    | KEY_Q
    | KEY_R
    | KEY_S
    | KEY_T
    | KEY_U
    | KEY_V
    | KEY_W
    | KEY_X
    | KEY_Y
    | KEY_Z
    | KEY_0
    | KEY_1
    | KEY_2
    | KEY_3
    | KEY_4
    | KEY_5
    | KEY_6
    | KEY_7
    | KEY_8
    | KEY_9
    | KEY_SLASH
    | KEY_COMMA
    | KEY_RUNSTOP
    | KEY_SHIFTLOCK
    | KEY_CURSOR_UPDOWN
    | KEY_CURSOR_LEFTRIGHT
    | KEY_UPARROW
    | KEY_AT
    | KEY_F1
    | KEY_F3
    | KEY_F5
    | KEY_F7
    | KEY_COMMODORE
    | KEY_EQUAL
    | KEY_COLON
    | KEY_SPACE
    | KEY_RIGHTSHIFT
    | KEY_PERIOD
    | KEY_CLEARHOME
    | KEY_MINUS
    | KEY_CONTROL
    | KEY_SEMICOLON
    | KEY_LEFTARROW
    | KEY_ASTERISK
    | KEY_RETURN
    | KEY_POUND
    | KEY_PLUS
    | KEY_INSERTDELETE

  (*
    PLA (906114-01)
    INPUTS:
      - cpuaddr : full 16-bit CPU address (A15..A12 used)
      - vicaddr : full 16-bit VIC-II address including CIA2 bank bits (VA14..VA12 used)
      - aec     : set by VIC-II; true = CPU owns bus, false = VIC-II owns bus
      - rw      : true = Read, false = Write
      - ba      : Bus Available from VIC-II; gates I/O reads when low (stalled CPU)
      - ncas    : active-low DRAM Column Address Strobe (false = asserted)
      - ioport  : 6510 port $01 (low 3 bits: bit0=LORAM, bit1=HIRAM, bit2=CHAREN)
      - nexrom  : active-low cartridge /EXROM (true = high / no cartridge)
      - ngame   : active-low cartridge /GAME  (true = high / no cartridge)
    OUTPUT (mutually exclusive chip-select target):
      - Basic    : BASIC ROM 0xA000-0xBFFF
      - Kernal   : KERNAL ROM 0xE000-0xFFFF
      - Charom   : Character ROM (0xD000-0xDFFF for CPU; 0x1000-0x1FFF/0x9000-0x9FFF for VIC-II)
      - Io       : I/O Block 0xD000-0xDFFF (write = true corresponds to /GRW low for Color RAM)
      - Roml     : Cartridge ROML 0x8000-0x9FFF
      - Romh     : Cartridge ROMH 0xA000-0xBFFF (16K cart) or 0xE000-0xFFFF / VIC $3/$7/$B/$F (Ultimax)
      - Ram      : 64 KB DRAM (/CASRAM active, gated by ncas)
      - Open_bus : No internal/cartridge target selected
  *)
  type pla_output =
    | Basic
    | Kernal
    | Charom
    | Io of { write : bool }
    | Roml
    | Romh
    | Ram
    | Open_bus

  type io_device =
    | Vic
    | Sid
    | Color_ram
    | Cia1
    | Cia2
    | Io1
    | Io2

  (*
    For I/O memory is between 0xD000 and 0xDFFF
    The second hex digit will tells whcih I/ device
    is addressed
    
  *)
  let decode_io addr =
    match (addr lsr 8) land 0xF with
    | 0x0 | 0x1 | 0x2 | 0x3 -> Vic
    | 0x4 | 0x5 | 0x6 | 0x7 -> Sid
    | 0x8 | 0x9 | 0xA | 0xB -> Color_ram
    | 0xC -> Cia1
    | 0xD -> Cia2
    | 0xE -> Io1
    | 0xF -> Io2
    | _ -> failwith "Impossible device in decode_io"
  ;;

  let pla ~cpuaddr ~vicaddr ~aec ~rw ~ba ~ncas ~ioport ~nexrom ~ngame =
    let loram = ioport land 0b001 <> 0 in
    let hiram = ioport land 0b010 <> 0 in
    let charen = ioport land 0b100 <> 0 in
    let cpu_top = (cpuaddr lsr 12) land 0xF in
    let vic_top = (vicaddr lsr 12) land 0b111 in
    let ultimax = nexrom && not ngame in
    let ram_or_open = if ncas then Open_bus else Ram in
    if not aec
    then (
      match ultimax, vic_top with
      | true, (0b011 | 0b111) -> Romh
      | false, 0b001 -> Charom
      | _ -> ram_or_open)
    else if ultimax
    then (
      match cpu_top, rw, ba with
      | 0x0, _, _ -> ram_or_open
      | (0x8 | 0x9), true, _ -> Roml
      | 0xD, false, _ -> Io { write = true }
      | 0xD, true, true -> Io { write = false }
      | (0xE | 0xF), true, _ -> Romh
      | _ -> Open_bus)
    else (
      match cpu_top, rw with
      | (0x8 | 0x9), true when (not nexrom) && loram && hiram -> Roml
      | (0xA | 0xB), true when ngame && loram && hiram -> Basic
      | (0xA | 0xB), true when (not nexrom) && (not ngame) && hiram -> Romh
      | 0xD, _ when hiram || (loram && ngame) ->
        if charen
        then if ba || not rw then Io { write = not rw } else ram_or_open
        else if rw
        then Charom
        else ram_or_open
      | (0xE | 0xF), true when hiram -> Kernal
      | _ -> ram_or_open)
  ;;

  module Bank = struct
    module T = struct
      type t =
        | RAM
        | BASIC
        | KERNAL
        | CHARGEN
      [@@deriving compare, sexp_of]
    end

    include T
    include Comparator.Make (T)
  end

  module type MMU = sig
    type t

    val create : string option -> string option -> string option -> string option -> t
    val read_pla : t -> pla_output -> int -> int
    val write_pla : t -> pla_output -> int -> int -> unit
    val read : t -> int -> int
    val write : t -> int -> int -> unit
    val to_string : pla_output -> string
  end

  module Mem : MMU = struct
    type t =
      { ram : int array (* 65566 bytes - 64 KB main RAM *)
      ; basic : int array (* 8192 bytes - Basic ROM *)
      ; kernal : int array (* 8192 bytes - Kernal ROM *)
      ; chargen : int array (* 4096 bytes - Character ROM *)
      ; color_ram : int array (* 1024 bytes - Color RAM*)
      ; roml : int array (* 8192 bytes - Cartridge *)
      ; romh : int array (* 8192 bytes -  Cartridge *)
      }

    (* TODO: Adjust sizes *)
    (* TODO: Check out of bound writes *)
    let load_bin filename arr =
      match filename with
      | None -> arr
      | Some filename ->
        let data = In_channel.read_all filename in
        String.iteri data ~f:(fun i byte -> arr.(i) <- Char.to_int byte);
        arr
    ;;

    let create ram_file basic_rom_file kernal_rom_file chargen_rom_file =
      let ram = load_bin ram_file (Array.create ~len:65536 0xFF) in
      let basic = load_bin basic_rom_file (Array.create ~len:8192 0xFF) in
      let kernal = load_bin kernal_rom_file (Array.create ~len:8192 0xFF) in
      let chargen = load_bin chargen_rom_file (Array.create ~len:4096 0xFF) in
      let color_ram = Array.create ~len:1024 0x00 in
      let roml = Array.create ~len:8192 0x00 in
      let romh = Array.create ~len:8192 0x00 in
      { ram; basic; kernal; chargen; color_ram; roml; romh }
    ;;

    let to_string pla_out =
      match pla_out with
      | Ram -> "RAM"
      | Basic -> "BASIC"
      | Kernal -> "KERNAL"
      | Charom -> "CHAROM"
      | Roml -> "ROML"
      | Romh -> "ROMH"
      | Open_bus -> "OPEN_BUS"
      | Io _ -> "IO"
    ;;

    let read_pla mem pla_out addr =
      (* printf "--- read_pla --- %s %04X\n" (to_string pla_out) addr; *)
      (* pla_output_to_string pla_out; *)
      match pla_out with
      | Ram -> mem.ram.(addr)
      | Basic -> mem.basic.(addr land 0x1FFF)
      | Kernal -> mem.kernal.(addr land 0x1FFF)
      | Charom -> mem.chargen.(addr land 0x0FFF)
      | Roml -> mem.roml.(addr land 0x1FFF)
      | Romh -> mem.romh.(addr land 0x1FFF)
      | Open_bus -> 0XFF (* TODO This may not be correct. *)
      | Io _ ->
        (match decode_io addr with
         | Color_ram -> mem.color_ram.(addr land 0x03FF)
         | Vic | Sid | Cia1 | Cia2 | Io1 | Io2 ->
           failwith "IO case should have been handled elsewhere")
    ;;

    let read mem addr = read_pla mem Ram addr

    let write_pla mem pla_out addr value =
      (* printf *)
      (* "Writing to %s addr: %04X value: %02X\n" *)
      (* (pla_output_to_string pla_out) *)
      (* addr *)
      (* value; *)
      match pla_out with
      | Ram -> mem.ram.(addr) <- value
      | Basic | Kernal | Charom | Roml | Romh | Open_bus -> ()
      | Io { write = false } -> ()
      | Io { write = true } ->
        (match decode_io addr with
         | Color_ram -> mem.color_ram.(addr land 0x3FF) <- value land 0x0F
         | Vic | Sid | Cia1 | Cia2 | Io1 | Io2 -> ())
    ;;

    let write mem addr value = write_pla mem Ram addr value
    (* let ram = Map.find_exn mem Bank.RAM in *)
    (* let cpu_control_lines = ram.(1) land 0b0000_0111 in *)
    (* let page = i land 0xFF00 in *)
    (* match cpu_control_lines with *)
    (* | 0b0111 -> *)
    (* (match page with *)
    (* | p when p < 0xD000 -> ram.(i) <- value *)
    (* | p when p < 0xE000 -> failwith "WRITE TO I/O DEVICES" *)
    (* | p when p < 0xE000 -> ram.(i) <- value *)
    (* | p when p < 0x10000 -> ram.(i) <- value *)
    (* | _ -> failwith "Impossible page cannot be greater than 255") *)
    (* | 0b0110 -> *)
    (* (match page with *)
    (* | p when p < 0xD000 -> ram.(i) <- value *)
    (* | p when p < 0xE000 -> failwith "WRITE TO I/O DEVICES" *)
    (* | p when p < 0xE000 -> ram.(i) <- value *)
    (* | p when p < 0x10000 -> ram.(i) <- value *)
    (* | _ -> failwith "Impossible page cannot be greater than 255") *)
    (* | 0b0101 -> *)
    (* (match page with *)
    (* | p when p < 0xD000 -> ram.(i) <- value *)
    (* | p when p < 0xE000 -> failwith "WRITE TO I/O DEVICES" *)
    (* | p when p < 0xE000 -> ram.(i) <- value *)
    (* | p when p < 0x10000 -> ram.(i) <- value *)
    (* | _ -> failwith "Impossible page cannot be greater than 255") *)
    (* | 0b0100 | 0b0011 | 0b0010 | 0b0001 | 0b0000 -> ram.(i) <- value *)
    (* | _ -> *)
    (* failwith *)
    (* (Printf.sprintf *)
    (* "Impossible value for cpu control line : %04X" *)
    (* cpu_control_lines) *)
    (* ;; *)
  end

  type t =
    { cpu : chip
    ; operand : int
    ; bus : bus
    ; mem : Mem.t
    ; cia1 : Cia.chip
    ; cia2 : Cia.chip
    ; pressed_keys : key list
    }

  let create mem =
    { cpu =
        { rdy = true
        ; irq = false
        ; nmi = false
        ; phy1 = true
        ; phy2 = false
        ; aec = true
        ; rw = true
        ; reset = true
        ; address = 0x00FF
        ; data = 0x00
        ; ioport = 0
        ; a = 0
        ; x = 0
        ; y = 0
        ; sr = 0b0010_0100
        ; pc = 0x00FF
        ; sp = 0x00
        ; ir =
            (match decode 0x00 with
             | Some i -> i
             | None -> failwith "Impossible")
        ; cycle = 1
        ; pcl = 0
        ; pch = 0
        }
        (* End of CPU record *)
    ; bus = { address = 0x00FF; data = 0x00 }
    ; mem
    ; operand = 0x0000
    ; cia1 = Cia.create 1
    ; cia2 = Cia.create 2
    ; pressed_keys = []
    }
  ;;

  let keypressed_to_masks = function
    (* | 'A' -> porta land 0b1111_1101, portb land 0b1111_1011 *)
    (* COLUMN 1 - PORT A Bit 7 *)
    | KEY_RUNSTOP -> 0b0111_1111, 0b0111_1111
    | KEY_Q -> 0b0111_1111, 0b1011_1111
    | KEY_COMMODORE -> 0b0111_1111, 0b1101_1111
    | KEY_SPACE -> 0b0111_1111, 0b1110_1111
    | KEY_2 -> 0b0111_1111, 0b1111_0111
    | KEY_CONTROL -> 0b0111_1111, 0b1111_1011
    | KEY_LEFTARROW -> 0b0111_1111, 0b1111_1101
    | KEY_1 -> 0b0111_1111, 0b1111_1110
    (* COLUMN 2 - PORT A Bit 6 *)
    | KEY_SLASH -> 0b1011_1111, 0b0111_1111
    | KEY_UPARROW -> 0b1011_1111, 0b1011_1111
    | KEY_EQUAL -> 0b1011_1111, 0b1101_1111
    | KEY_RIGHTSHIFT -> 0b1011_1111, 0b1110_1111
    | KEY_CLEARHOME -> 0b1011_1111, 0b1111_0111
    | KEY_SEMICOLON -> 0b1011_1111, 0b1111_1011
    | KEY_ASTERISK -> 0b1011_1111, 0b1111_1101
    | KEY_POUND -> 0b1011_1111, 0b1111_1110
    (* COLUMN 3 - PORT A Bit 5 *)
    | KEY_COMMA -> 0b1101_1111, 0b0111_1111
    | KEY_AT -> 0b1101_1111, 0b1011_1111
    | KEY_COLON -> 0b1101_1111, 0b1101_1111
    | KEY_PERIOD -> 0b1101_1111, 0b1110_1111
    | KEY_MINUS -> 0b1101_1111, 0b1111_0111
    | KEY_L -> 0b1101_1111, 0b1111_1011
    | KEY_P -> 0b1101_1111, 0b1111_1101
    | KEY_PLUS -> 0b1101_1111, 0b1111_1110
    (* COLUMN 4 - PORT A Bit 4 *)
    | KEY_N -> 0b1110_1111, 0b0111_1111
    | KEY_O -> 0b1110_1111, 0b1011_1111
    | KEY_K -> 0b1110_1111, 0b1101_1111
    | KEY_M -> 0b1110_1111, 0b1110_1111
    | KEY_0 -> 0b1110_1111, 0b1111_0111
    | KEY_J -> 0b1110_1111, 0b1111_1011
    | KEY_I -> 0b1110_1111, 0b1111_1101
    | KEY_9 -> 0b1110_1111, 0b1111_1110
    (* COLUMN 5 - PORT A Bit 3 *)
    | KEY_V -> 0b1111_0111, 0b0111_1111
    | KEY_U -> 0b1111_0111, 0b1011_1111
    | KEY_H -> 0b1111_0111, 0b1101_1111
    | KEY_B -> 0b1111_0111, 0b1110_1111
    | KEY_8 -> 0b1111_0111, 0b1111_0111
    | KEY_G -> 0b1111_0111, 0b1111_1011
    | KEY_Y -> 0b1111_0111, 0b1111_1101
    | KEY_7 -> 0b1111_0111, 0b1111_1110
    (* COLUMN 6 - PORT A Bit 2 *)
    | KEY_X -> 0b1111_1011, 0b0111_1111
    | KEY_T -> 0b1111_1011, 0b1011_1111
    | KEY_F -> 0b1111_1011, 0b1101_1111
    | KEY_C -> 0b1111_1011, 0b1110_1111
    | KEY_6 -> 0b1111_1011, 0b1111_0111
    | KEY_D -> 0b1111_1011, 0b1111_1011
    | KEY_R -> 0b1111_1011, 0b1111_1101
    | KEY_5 -> 0b1111_1011, 0b1111_1110
    (* COLUMN 7 - PORT A Bit 1 *)
    | KEY_SHIFTLOCK -> 0b1111_1101, 0b0111_1111
    | KEY_E -> 0b1111_1101, 0b1011_1111
    | KEY_S -> 0b1111_1101, 0b1101_1111
    | KEY_Z -> 0b1111_1101, 0b1110_1111
    | KEY_4 -> 0b1111_1101, 0b1111_0111
    | KEY_A -> 0b1111_1101, 0b1111_1011
    | KEY_W -> 0b1111_1101, 0b1111_1101
    | KEY_3 -> 0b1111_1101, 0b1111_1110
    (* COLUMN 8 - PORT A Bit 0 *)
    | KEY_CURSOR_UPDOWN -> 0b1111_1110, 0b0111_1111
    | KEY_F5 -> 0b1111_1110, 0b1011_1111
    | KEY_F3 -> 0b1111_1110, 0b1101_1111
    | KEY_F1 -> 0b1111_1110, 0b1110_1111
    | KEY_F7 -> 0b1111_1110, 0b1111_0111
    | KEY_CURSOR_LEFTRIGHT -> 0b1111_1110, 0b1111_1011
    | KEY_RETURN -> 0b1111_1110, 0b1111_1101
    | KEY_INSERTDELETE -> 0b1111_1110, 0b1111_1110
  ;;

  let scan_keyboard ~pra ~ddra ~prb ~ddrb keys =
    (*

      The keyboard can be seen as an 8x8 matrix. A ke pressed is just a hysical switch
      connecting pin PA[col] to PBþrow].
      The CIA uses an acive-low logic with pull-up resistor so the switch can only pill
      a HIGH pin down to LOW if the other side of the switch is driven LOW

      keys is a list of all pressed keys with col_mask and row_mask
      we loop over all key and start with initial values all 1s fo portA and PortB
      (pa_in, pb_in). 

      If a key is pressed and the port is driven low by the CIA, we also pull the bit low
      on the other port that is connected by the keyboard matrix
      
      if ddra = 0, this is an input and pra is ignored, pullups holds the pin HIGH
      if ddra = 1, this is an output and CIA actiely drives the pin High or LOW
                   depending on pra value

      pra land ddra keeps pra only for outputs pin (ddra = 1)
      lnot ddra land 0xFF inverts the ddra bits so than input bits are set to 1
      (pra land ddra) lor (lnot ddra land 0xFF) computes the driven value of Port A (pa)
      This should correspond to the following truth table
 	    ddra │ pra │ Physical pin state                          │ pa_driven
      ─────┼─────┼─────────────────────────────────────────────┼─────────────────
	    0    │ 0   │ Input — pra ignored, pull-up holds pin HIGH │ 1
  	  0    │ 1   │ Input — pull-up holds pin HIGH              │ 1
  	  1    │ 0   │ Output — CIA actively drives pin LOW (0V)   │ 0
  	  1    │ 1   │ Output — CIA drives pin HIGH (+5V)          │ 1
    *)
    let pa_driven = pra land ddra lor (lnot ddra land 0xFF) in
    let pb_driven = prb land ddrb lor (lnot ddrb land 0xFF) in
    List.fold keys ~init:(0xFF, 0xFF) ~f:(fun (pa_in, pb_in) key ->
      (*
      If CIA is driving the column of the keypressed LOW on port A LOW, then the closed switch
      will also set the column of the keypresse to LOW on port B otherwise we leave pb unchanged
    *)
      let col_mask, row_mask = keypressed_to_masks key in
      let pb_in =
        if pa_driven land (lnot col_mask land 0xFF) = 0
        then pb_in land row_mask
        else pb_in
      in
      let pa_in =
        if pb_driven land (lnot row_mask land 0xFF) = 0
        then pa_in land col_mask
        else pa_in
      in
      pa_in, pb_in)
  ;;

  let get_bank bank mem = Map.find_exn mem bank

  let fetch_decode_execute { cpu; bus; mem; operand; cia1; cia2; pressed_keys } =
    (* During the first cycle of an struction we need to read from memory we take the value on the bus put it on the data pins of the cpu *)
    (* TODO: Add a mapping function to access the correct bank *)
    let cia1_pa, cia1_pb =
      scan_keyboard
        ~pra:cia1.pra
        ~ddra:cia1.ddra
        ~prb:cia1.prb
        ~ddrb:cia1.ddrb
        pressed_keys
    in
    let phy2 = cpu.phy2 in
    (* let bus' = { bus with address = cpu.address } in *)
    (*
      TODO: AEC should be driven by the VIC
            phy2 low: vic drives aec to low
            phy2 high - normal cycle: vic drives aec to high
            phy2 high - badline/sprite fetch: after pulling BA low 3 cycle before to halt CPU
                                              via RDY, vic holds aec to low so that it has both
                                              cycles for itself
    *)
    let aec = phy2 in
    let computer =
      (*
        TODO:
          - Handle ioport correcly
          - Handle ba (by the Vic)
          - Handle ncas
          - Handle nexrom and ngame
       *)
      match phy2 with
      | false ->
        (* VIC-II Phase *)
        let _pla_out =
          pla
            ~cpuaddr:bus.address
            ~vicaddr:0xFF
            ~aec
            ~rw:cpu.rw
            ~ba:true
            ~ncas:false
            ~ioport:cpu.ioport
            ~nexrom:true
            ~ngame:true
        in
        (* VIC-II Phase *)
        (*
           • Bus ownership (AEC = Low): The VIC-II pulls AEC (Address Enable Control) LOW,
            which puts the 6510’s address bus (A0–A15) and R/W line into high-impedance
            (tri-state; a board pull-up keeps R/W high = read).
           • VIC-II bus activity: The VIC-II places its own address on the bus
             (14 bits from VIC-II + 2 ban bits from CIA2 Port A)
             to fetch character/bitmap/sprite data or perform a DRAM refresh, and reads
             the resulting byte from the data bus (D0–D7).
           • 6510 internal work: Meanwhile, the 6510 processes the byte it latched at the end
             of the previous cycle, computes the next address and R/W state internally,
             and prepares to drive them.  
        *)

        (* TODO : Call VIC-II *)
        let rw = true in
        let aec = false in
        let _ =
          tick (Some { cpu with phy2; rw; aec; data = bus.data; address = bus.address })
        in
        let rs = cpu.address land 0x000F in
        let cia1 =
          Cia.tick
            { cia1 with
              phy2
            ; csb = true
            ; pa = cia1_pa
            ; pb = cia1_pb
            ; rw = cpu.rw
            ; rs
            ; data = bus.data
            }
        in
        let cia2 =
          Cia.tick { cia2 with phy2; csb = true; rw = cpu.rw; rs; data = bus.data }
        in
        let irq = (not cia1.irqb) || not cia2.irqb in
        Some
          { cpu = { cpu with phy2 = true; irq }
          ; bus = { bus with address = cpu.address }
          ; mem
          ; operand
          ; cia1
          ; cia2
          ; pressed_keys
          }
      | true ->
        (* CPU Phase *)
        (* TODO: Handle RDY correctly . See VIC-II timing info*)
        let aec = true in
        let cpu' =
          tick (Some { cpu with phy2; aec; data = bus.data; address = bus.address })
        in
        (match cpu' with
         | None -> None
         | Some cpu' ->
           let pla_out =
             pla
               ~cpuaddr:cpu'.address
               ~vicaddr:0xFF
               ~aec
               ~rw:cpu'.rw
               ~ba:true
               ~ncas:false
               ~ioport:cpu'.ioport
               ~nexrom:true
               ~ngame:true
           in
           let io_dev =
             match pla_out with
             | Io _ -> Some (decode_io cpu'.address)
             | _ -> None
           in
           let cia1_csb =
             match io_dev with
             | Some Cia1 -> false
             | _ -> true
           in
           let cia2_csb =
             match io_dev with
             | Some Cia2 -> false
             | _ -> true
           in
           let operand =
             if cpu.cycle = 1
             then (
               (* Read the next two bytes from memory *)
               (* Even if it makes no sense. This is just for debug instruction printing *)
               let oplow = Mem.read_pla mem pla_out ((bus.address + 1) land 0xFFFF) in
               let ophigh = Mem.read_pla mem pla_out ((bus.address + 2) land 0xFFFF) in
               (ophigh lsl 8) lor oplow)
             else operand
           in
           (* printf *)
           (* "PLA %s: rw: %b addr: %04X \n" *)
           (* (Mem.to_string pla_out) *)
           (* cpu.rw *)
           (* bus.address; *)
           let rs = cpu'.address land 0x000F in
           let cia1 =
             Cia.tick
               { cia1 with
                 phy2
               ; csb = cia1_csb
               ; rw = cpu'.rw
               ; pa = cia1_pa
               ; pb = cia1_pb
               ; rs
               ; data = cpu'.data
               }
           in
           let cia2 =
             Cia.tick
               { cia2 with phy2; csb = cia2_csb; rw = cpu'.rw; rs; data = cpu'.data }
           in
           let irq = (not cia1.irqb) || not cia2.irqb in
           let data =
             match cpu'.rw with
             | true ->
               (* TODO: Not sure Color_ram is handled correctly *)
               (match pla_out with
                | Io _ ->
                  (match decode_io cpu'.address with
                   | Vic ->
                     0
                     (* TODO: Vic.read , return 0 makes sure kernal check on raster
                  pass until we implement Vic *)
                   | Sid -> bus.data (* TODO: implement sid.read *)
                   | Color_ram ->
                     Mem.read_pla mem pla_out cpu'.address lor (bus.data land 0xF0)
                   | Cia1 -> cia1.data
                   | Cia2 -> cia2.data
                   | Io1 | Io2 -> bus.data (* TODO: Check if this is correct *))
                | Open_bus -> bus.data
                | Ram | Basic | Kernal | Charom | Roml | Romh ->
                  Mem.read_pla mem pla_out cpu'.address)
             | false ->
               (* TODO: Not sure Color_ram is handled correctly *)
               (match pla_out with
                | Io { write = true } ->
                  (match decode_io cpu'.address with
                   | Color_ram -> Mem.write_pla mem pla_out cpu'.address cpu'.data
                   | Cia1 | Cia2 -> () (* Already Handled by Cia tick *)
                   | Vic | Sid | Io1 | Io2 ->
                     () (* TODO: Implement sid, vic and io writes *))
                | Io { write = false } -> ()
                | Ram | Basic | Kernal | Charom | Roml | Romh | Open_bus ->
                  Mem.write_pla mem pla_out cpu'.address cpu'.data);
               cpu'.data
           in
           Some
             { cpu = { cpu' with phy2 = false; address = cpu'.address; data; irq }
             ; bus = { address = cpu'.address; data }
             ; mem
             ; operand
             ; cia1
             ; cia2
             ; pressed_keys
             })
    in
    computer
  ;;
end

let load_pgm banks offset pgm =
  List.iteri pgm ~f:(fun i data ->
    Computer.Mem.write_pla banks Computer.Ram (offset + i) data)
;;

let execute_cycles cycles computer =
  let half_cycles = 2 * cycles in
  let rec aux n acc computer =
    if n = 0
    then Some computer :: acc
    else (
      match Computer.fetch_decode_execute computer with
      | None -> acc
      | Some computer' -> aux (n - 1) (Some computer :: acc) computer')
  in
  aux half_cycles [] computer
;;

let init_test_computer program_start pgm =
  let mem = Computer.Mem.create None None None None in
  Computer.Mem.write_pla mem Computer.Ram 1 0;
  let address = program_start in
  let data = List.hd_exn pgm in
  let bus = Computer.{ data; address } in
  load_pgm mem program_start pgm;
  let computer = Computer.create mem in
  { computer with
    cpu =
      { computer.cpu with
        reset = false
      ; pc = address
      ; sp = 0xFF
      ; sr = 0x02
      ; address
      ; data
      }
  ; bus
  }
;;

let dump_execution (computer : Computer.t option) =
  match computer with
  | None -> printf "jjjjjj"
  | Some computer ->
    printf
      "ab: 0x%04X db: 0x%02X %s\n"
      computer.bus.address
      computer.bus.data
      (C6510.Cpu.cpu_to_string computer.cpu computer.operand)
;;

let dump_executions = List.iter ~f:dump_execution
let dump_last_execution executions = List.hd_exn executions |> dump_execution

let dump_last_execution_mem (executions : Computer.t option list) mem =
  let last_computer = List.hd_exn executions in
  List.iter mem ~f:(fun m ->
    match last_computer with
    | None -> printf "Mem: 0x%04X : 0x%02X\n" m 0xDEAD
    | Some c -> printf "Mem: 0x%04X : 0x%02X\n" m (Computer.Mem.read c.mem m))
;;

module Cpu = C6510.Cpu

let%expect_test "testing NOP IMPLIED (0xEA)" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  let pgm = [ 0xEA ] in
  let computer = init_test_computer 0x1000 pgm in
  (* printf "%s" (C6510.M.cpu_to_string computer.cpu); *)
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1001 inst: NOP |}]
;;

let%expect_test "testing LDA IMMEDIATE (0xA9) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  let pgm = [ 0xA9; 0x01 ] in
  let computer = init_test_computer 0x1000 pgm in
  (* printf "%s" (Cpu.cpu_to_string computer.cpu); *)
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: LDA #$01 |}]
;;

let%expect_test "testing LDA IMMEDIATE (0xA9) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  let pgm = [ 0xA9; 0x81 ] in
  let computer = init_test_computer 0x1000 pgm in
  (* printf "%s" (Cpu.cpu_to_string computer.cpu); *)
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x81 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: LDA #$81 |}]
;;

let%expect_test "testing LDA IMMEDIATE (0xA9) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  let pgm = [ 0xA9; 0x00 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x01; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: LDA #$00 |}]
;;

let%expect_test "testing LDX IMMEDIATE (0xA2) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  let pgm = [ 0xA2; 0x01 ] in
  let computer = init_test_computer 0x1000 pgm in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x01 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: LDX #$01 |}]
;;

let%expect_test "testing LDX IMMEDIATE (0xA2) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  let pgm = [ 0xA2; 0x81 ] in
  let computer = init_test_computer 0x1000 pgm in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x81 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: LDX #$81 |}]
;;

let%expect_test "testing LDX IMMEDIATE (0xA2) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  let pgm = [ 0xA2; 0x00 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with x = 0x01; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: LDX #$00 |}]
;;

let%expect_test "testing LDY IMMEDIATE (0xA0) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  let pgm = [ 0xA0; 0x01 ] in
  let computer = init_test_computer 0x1000 pgm in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x01 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: LDY #$01 |}]
;;

let%expect_test "testing LDY IMMEDIATE (0xA0) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  let pgm = [ 0xA0; 0x81 ] in
  let computer = init_test_computer 0x1000 pgm in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x81 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: LDY #$81 |}]
;;

let%expect_test "testing LDY IMMEDIATE (0xA0) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  let pgm = [ 0xA0; 0x00 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with y = 0x01; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: LDY #$00 |}]
;;

let%expect_test "testing LDA ZEROPAGE (0xA5) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0xA5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x044 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: LDA $44 |}]
;;

let%expect_test "testing LDA ZEROPAGE (0xA5) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0xA5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x044 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: LDA $44 |}]
;;

let%expect_test "testing LDA ZEROPAGE (0xA5) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0xA5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x044 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: LDA $44 |}]
;;

let%expect_test "testing LDX ZEROPAGE (0xA6) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0xA6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x044 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x01 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: LDX $44 |}]
;;

let%expect_test "testing LDX ZEROPAGE (0xA6) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0xA6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x044 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x80 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: LDX $44 |}]
;;

let%expect_test "testing LDX ZEROPAGE (0xA6) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0xA6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x044 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: LDX $44 |}]
;;

let%expect_test "testing LDY ZEROPAGE (0xA4) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0xA4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x044 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x01 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: LDY $44 |}]
;;

let%expect_test "testing LDY ZEROPAGE (0xA4) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0xA4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x044 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x80 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: LDY $44 |}]
;;

let%expect_test "testing LDY ZEROPAGE (0xA4) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0xA4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x044 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: LDY $44 |}]
;;

let%expect_test "testing EOR ZEROPAGE (0x45) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x45; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x044 0b0000_0001;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: EOR $44 |}]
;;

let%expect_test "testing EOR ZEROPAGE (0x45) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x45; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x044 0b1000_0001;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x83 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: EOR $44 |}]
;;

let%expect_test "testing EOR ZEROPAGE (0x45) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x45; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x044 0b0000_0010;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: EOR $44 |}]
;;

let%expect_test "testing AND ZEROPAGE (0x25) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x25; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x044 0b0000_0011;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: AND $44 |}]
;;

let%expect_test "testing AND ZEROPAGE (0x25) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x25; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b1000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x044 0b1000_0001;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: AND $44 |}]
;;

let%expect_test "testing AND ZEROPAGE (0x25) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x25; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0001; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x044 0b0000_0010;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: AND $44 |}]
;;

let%expect_test "testing ORA ZEROPAGE (0x05) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x05; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x044 0b0000_0011;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: ORA $44 |}]
;;

let%expect_test "testing ORA ZEROPAGE (0x05) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x05; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b1000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x044 0b1000_0001;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x83 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: ORA $44 |}]
;;

let%expect_test "testing ORA ZEROPAGE (0x05) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x05; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0000; sr = 0x02 } }
  in
  Computer.Mem.write computer.mem 0x044 0b0000_0000;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: ORA $44 |}]
;;

let%expect_test "testing ADC Binary ZEROPAGE (0x65) No flags" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x65; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x02; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x44 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: ADC $44 |}]
;;

let%expect_test "testing ADC Binary ZEROPAGE (0x65) with incomming Carry " =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x65; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x02; sr = 0x01 } } in
  Computer.Mem.write computer.mem 0x44 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x06 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: ADC $44 |}]
;;

let%expect_test "testing ADC Binary ZEROPAGE (0x65) Generating Carry " =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x65; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x01; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x44 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: ADC $44 |}]
;;

let%expect_test "testing ADC Binary ZEROPAGE (0x65) Pos+Pos=Neg " =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x65; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x7F; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x44 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x00 y: 0x00 sp: 0xFF sr: NV-bdizc pc: 0x1002 inst: ADC $44 |}]
;;

let%expect_test "testing ADC Binary ZEROPAGE (0x65) Neg+Neg=Pos " =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x65; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x80; sr = 0x80 } } in
  Computer.Mem.write computer.mem 0x44 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x7F x: 0x00 y: 0x00 sp: 0xFF sr: nV-bdizC pc: 0x1002 inst: ADC $44 |}]
;;

let%expect_test "testing ADC Binary ZEROPAGE (0x65) Pos+Neg " =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x65; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x7F; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x44 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: ADC $44 |}]
;;

let%expect_test "testing STA ZEROPAGE (0x85)" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x85; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x01; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  (match List.last_exn executions with
   | None -> printf "Invalid"
   | Some c -> printf "Mem: 0x%04X : 0x%02X" 0x44 (Computer.Mem.read c.mem 0x44));
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: STA $44
    Mem: 0x0044 : 0x01
    |}]
;;

let%expect_test "testing STX ZEROPAGE (0x86)" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x86; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: STX $44
    Mem: 0x0044 : 0x02
    |}]
;;

let%expect_test "testing STY ZEROPAGE (0x84)" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0x84; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: STY $44
    Mem: 0x0044 : 0x03
    |}]
;;

let%expect_test "testing ASL ZEROPAGE Basic (0x06)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x06; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x01;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: ASL $44
    Mem: 0x0044 : 0x02
    |}]
;;

let%expect_test "testing ASL ZEROPAGE Shift Out (0x06)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x06; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x80;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: ASL $44
    Mem: 0x0044 : 0x00
    |}]
;;

let%expect_test "testing ASL ZEROPAGE Negative FLag  (0x06)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x06; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x40;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: ASL $44
    Mem: 0x0044 : 0x80
    |}]
;;

let%expect_test "testing LSR ZEROPAGE Basic (0x46)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x46; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x02;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x01 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: LSR $44
    Mem: 0x0044 : 0x01
    |}]
;;

let%expect_test "testing LSR ZEROPAGE Shift Into (0x46)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x46; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x01;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: LSR $44
    Mem: 0x0044 : 0x00
    |}]
;;

let%expect_test "testing LSR ZEROPAGE Hign Bit clear  (0x46)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x46; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x80;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x01 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: LSR $44
    Mem: 0x0044 : 0x40
    |}]
;;

let%expect_test "testing ROR ZEROPAGE Carry to Bit 7 (0x66)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x66; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x00;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x03 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: ROR $44
    Mem: 0x0044 : 0x80
    |}]
;;

let%expect_test "testing ROR ZEROPAGE Bit 0 to Carry (0x66)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x66; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x01;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: ROR $44
    Mem: 0x0044 : 0x00
    |}]
;;

let%expect_test "testing ROR ZEROPAGE Negative Flag (0x66)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x66; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x7F;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x01 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizC pc: 0x1002 inst: ROR $44
    Mem: 0x0044 : 0xBF
    |}]
;;

let%expect_test "testing ROL ZEROPAGE Carry to bit 0 (0x26)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x26; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x00;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x03 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: ROL $44
    Mem: 0x0044 : 0x01
    |}]
;;

let%expect_test "testing ROL ZEROPAGE Bit 7 to Carry (0x26)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x26; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x80;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: ROL $44
    Mem: 0x0044 : 0x00
    |}]
;;

let%expect_test "testing ROL ZEROPAGE Negative Flag (0x26)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x26; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x40;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: ROL $44
    Mem: 0x0044 : 0x80
    |}]
;;

let%expect_test "testing INC ZEROPAGE Add 1 (0xE6)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0xE6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x01;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: INC $44
    Mem: 0x0044 : 0x02
    |}]
;;

let%expect_test "testing INC ZEROPAGE Negative Flag (0xE6)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0xE6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x7F;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: INC $44
    Mem: 0x0044 : 0x80
    |}]
;;

let%expect_test "testing INC ZEROPAGE OverFlow (0xE6)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0xE6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0xFF;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: INC $44
    Mem: 0x0044 : 0x00
    |}]
;;

let%expect_test "testing DEC ZEROPAGE dec 1 (0xC6)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0xC6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x02;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: DEC $44
    Mem: 0x0044 : 0x01
    |}]
;;

let%expect_test "testing DEC ZEROPAGE set Negative Flag (0xC6)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0xC6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x00;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x02 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: DEC $44
    Mem: 0x0044 : 0xFF
    |}]
;;

let%expect_test "testing DEC ZEROPAGE Unset negative (0xC6)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0xC6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x80;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: DEC $44
    Mem: 0x0044 : 0x7F
    |}]
;;

let%expect_test "testing DEC ZEROPAGE dec to zero (0xC6)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0xC6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x01;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x44 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: DEC $44
    Mem: 0x0044 : 0x00
    |}]
;;

let%expect_test "testing SBC Binary ZEROPAGE (0xE5) No borrow" =
  (* 2 cycles , 1 byte *)
  let cycles = 3 in
  (* LDA $44 *)
  let pgm = [ 0xE5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x05; sr = 0x01 } } in
  Computer.Mem.write computer.mem 0x44 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizC pc: 0x1002 inst: SBC $44 |}]
;;

let%expect_test "testing SBC Binary ZEROPAGE (0xE5) Substraction with Borrow " =
  let cycles = 3 in
  let pgm = [ 0xE5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x05; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x44 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizC pc: 0x1002 inst: SBC $44 |}]
;;

let%expect_test "testing SBC Binary ZEROPAGE (0xE5) Underflow " =
  let cycles = 3 in
  let pgm = [ 0xE5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x01; sr = 0x01 } } in
  Computer.Mem.write computer.mem 0x44 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: SBC $44 |}]
;;

let%expect_test "testing SBC Binary ZEROPAGE (0xE5) Overflow " =
  let cycles = 3 in
  let pgm = [ 0xE5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x80; sr = 0x01 } } in
  Computer.Mem.write computer.mem 0x44 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x7F x: 0x00 y: 0x00 sp: 0xFF sr: nV-bdizC pc: 0x1002 inst: SBC $44 |}]
;;

let%expect_test "testing CMP ZEROPAGE (0xC5) Equality " =
  let cycles = 3 in
  let pgm = [ 0xC5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x42; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x44 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x42 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: CMP $44 |}]
;;

let%expect_test "testing CMP ZEROPAGE (0xC5) Greater than" =
  let cycles = 3 in
  let pgm = [ 0xC5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0xFF; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x44 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizC pc: 0x1002 inst: CMP $44 |}]
;;

let%expect_test "testing CMP ZEROPAGE (0xC5) less than" =
  let cycles = 3 in
  let pgm = [ 0xC5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x02; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x44 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: CMP $44 |}]
;;

let%expect_test "testing BIT ZEROPAGE (0x24) specific bit" =
  let cycles = 3 in
  let pgm = [ 0x24; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x08; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x44 0x0F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x08 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: BIT $44 |}]
;;

let%expect_test "testing BIT ZEROPAGE (0x24) Negative/Overflow" =
  let cycles = 3 in
  let pgm = [ 0x24; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x00; sr = 0x02 } } in
  Computer.Mem.write computer.mem 0x44 0xC0;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: NV-bdiZc pc: 0x1002 inst: BIT $44 |}]
;;

let%expect_test "testing BIT ZEROPAGE (0x24) Masking" =
  let cycles = 3 in
  let pgm = [ 0x24; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x01; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x44 0xFE;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x00 y: 0x00 sp: 0xFF sr: NV-bdiZc pc: 0x1002 inst: BIT $44 |}]
;;

let%expect_test "testing CPX ZEROPAGE (0xE4) Equality " =
  let cycles = 3 in
  let pgm = [ 0xE4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x42; y = 0x03; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x44 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x42 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: CPX $44 |}]
;;

let%expect_test "testing CPX ZEROPAGE (0xE4) Overflow " =
  let cycles = 3 in
  let pgm = [ 0xE4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x80; y = 0x03; sr = 0x30 } }
  in
  Computer.Mem.write computer.mem 0x44 0x7F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x80 y: 0x03 sp: 0xFF sr: nv-BdizC pc: 0x1002 inst: CPX $44 |}]
;;

let%expect_test "testing CPX ZEROPAGE (0xE4) Greater than" =
  let cycles = 3 in
  let pgm = [ 0xE4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x44 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFF sr: Nv-bdizC pc: 0x1002 inst: CPX $44 |}]
;;

let%expect_test "testing CPX ZEROPAGE (0xE4) less than" =
  let cycles = 3 in
  let pgm = [ 0xE4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x44 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: CPX $44 |}]
;;

let%expect_test "testing CPY ZEROPAGE (0xC4) Equality " =
  let cycles = 3 in
  let pgm = [ 0xC4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x42; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x44 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x42 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: CPY $44 |}]
;;

let%expect_test "testing CPY ZEROPAGE (0xC4) Greater than" =
  let cycles = 3 in
  let pgm = [ 0xC4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x44 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0xFF sp: 0xFF sr: Nv-bdizC pc: 0x1002 inst: CPY $44 |}]
;;

let%expect_test "testing CPY ZEROPAGE (0xC4) less than" =
  let cycles = 3 in
  let pgm = [ 0xC4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x02; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x44 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x02 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: CPY $44 |}]
;;

let%expect_test "testing ADC Binary IMMEDIATE (0x69) No flags" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x69; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x02; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: ADC #$03 |}]
;;

let%expect_test "testing ADC Binary IMMEDIATE (0x69) with incomming Carry " =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x69; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x02; sr = 0x01 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x06 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: ADC #$03 |}]
;;

let%expect_test "testing ADC Binary IMMEDIATE (0x69) Generating Carry " =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x69; 0xFF ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x01; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: ADC #$FF |}]
;;

let%expect_test "testing ADC Binary IMMEDIATE (0x69) Pos+Pos=Neg " =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x69; 0x01 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x7F; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x00 y: 0x00 sp: 0xFF sr: NV-bdizc pc: 0x1002 inst: ADC #$01 |}]
;;

let%expect_test "testing ADC Binary IMMEDIATE (0x69) Neg+Neg=Pos " =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x69; 0xFF ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x80; sr = 0x80 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x7F x: 0x00 y: 0x00 sp: 0xFF sr: nV-bdizC pc: 0x1002 inst: ADC #$FF |}]
;;

let%expect_test "testing ADC Binary IMMEDIATE (0x69) Pos+Neg " =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x69; 0x80 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x7F; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: ADC #$80 |}]
;;

let%expect_test "testing AND IMMEDIATE (0x29) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x29; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: AND #$03 |}]
;;

let%expect_test "testing AND IMMEDIATE (0x29) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x29; 0x81 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b1000_0010; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: AND #$81 |}]
;;

let%expect_test "testing AND IMMEDIATE (0x29) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x29; 0x02 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0001; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x44 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: AND #$02 |}]
;;

let%expect_test "testing CMP ZEROPAGE (0xC9) Equality " =
  let cycles = 2 in
  let pgm = [ 0xC9; 0x42 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x42; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x42 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: CMP #$42 |}]
;;

let%expect_test "testing CMP ZEROPAGE (0xC9) Greater than" =
  let cycles = 2 in
  let pgm = [ 0xC9; 0x01 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0xFF; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizC pc: 0x1002 inst: CMP #$01 |}]
;;

let%expect_test "testing CMP ZEROPAGE (0xC9) less than" =
  let cycles = 2 in
  let pgm = [ 0xC9; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x02; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: CMP #$03 |}]
;;

let%expect_test "testing CPX IMMEDIATE (0xE0) Equality " =
  let cycles = 2 in
  let pgm = [ 0xE0; 0x42 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x42; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x42 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: CPX #$42 |}]
;;

let%expect_test "testing CPX IMMEDIATE (0xE0) Equality Wit Decimal flag set" =
  let cycles = 2 in
  let pgm = [ 0xE0; 0xFE ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0xFE; y = 0x03; sr = 0x08 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFE y: 0x03 sp: 0xFF sr: nv-bDiZC pc: 0x1002 inst: CPX #$FE |}]
;;

let%expect_test "testing CPX IMMEDIATE (0xE0) Greater than" =
  let cycles = 2 in
  let pgm = [ 0xE0; 0x01 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFF sr: Nv-bdizC pc: 0x1002 inst: CPX #$01 |}]
;;

let%expect_test "testing CPX IMMEDIATE (0xE0) less than" =
  let cycles = 2 in
  let pgm = [ 0xE0; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: CPX #$03 |}]
;;

let%expect_test "testing CPY IMMEDIATE (0xC0) Equality " =
  let cycles = 2 in
  let pgm = [ 0xC0; 0x42 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x42; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x42 sp: 0xFF sr: nv-bdiZC pc: 0x1002 inst: CPY #$42 |}]
;;

let%expect_test "testing CPY IMMEDIATE (0xC0) Greater than" =
  let cycles = 2 in
  let pgm = [ 0xC0; 0x01 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0xFF sp: 0xFF sr: Nv-bdizC pc: 0x1002 inst: CPY #$01 |}]
;;

let%expect_test "testing CPY IMMEDIATE (0xC0) less than" =
  let cycles = 2 in
  let pgm = [ 0xC0; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x02; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x02 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: CPY #$03 |}]
;;

let%expect_test "testing EOR IMMEDIATE (0x49) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x49; 0x01 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: EOR #$01 |}]
;;

let%expect_test "testing EOR IMMEDIATE (0x49) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x49; 0x81 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x83 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: EOR #$81 |}]
;;

let%expect_test "testing EOR IMMEDIATE (0x49) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x49; 0x02 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: EOR #$02 |}]
;;

let%expect_test "testing ORA IMMEDIATE (0x09) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x09; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1002 inst: ORA #$03 |}]
;;

let%expect_test "testing ORA IMMEDIATE (0x09) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x09; 0x81 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b1000_0010; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x83 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1002 inst: ORA #$81 |}]
;;

let%expect_test "testing ORA IMMEDIATE (0x09) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 2 in
  (* LDA $44 *)
  let pgm = [ 0x09; 0x00 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0000; sr = 0x02 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1002 inst: ORA #$00 |}]
;;

let%expect_test "testing LDA ABSOLUTE (0xAD) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0xAD; 0x69; 0x42 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4269 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: LDA $4269 |}]
;;

let%expect_test "testing LDA ABSOLUTE (0xAD) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0xAD; 0x69; 0x42 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4269 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x80 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: LDA $4269 |}]
;;

let%expect_test "testing LDA ABSOLUTE (0xAD) zero" =
  let cycles = 4 in
  let pgm = [ 0xAD; 0x69; 0x42 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4269 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1003 inst: LDA $4269 |}]
;;

let%expect_test "testing LDX ABSOLUTE (0xAE) non-zero positive" =
  let cycles = 4 in
  (*69 LDA $44 *)
  let pgm = [ 0xAE; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x01 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: LDX $4469 |}]
;;

let%expect_test "testing LDX ABSOLUTE (0xAE) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0xAE; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x80 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: LDX $4469 |}]
;;

let%expect_test "testing LDX ABSOLUTE (0xAE) zero" =
  let cycles = 4 in
  let pgm = [ 0xAE; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1003 inst: LDX $4469 |}]
;;

let%expect_test "testing LDY IMMEDIATE (0xAC) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0xAC; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x00 y: 0x01 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: LDY $4469 |}]
;;

let%expect_test "testing LDY IMMEDIATE (0xAC) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0xAC; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x00 y: 0x80 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: LDY $4469 |}]
;;

let%expect_test "testing LDY IMMEDIATE (0xAC) zero" =
  let cycles = 4 in
  let pgm = [ 0xAC; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1003 inst: LDY $4469 |}]
;;

let%expect_test "testing ORA ABSOLUTE (0x0D) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x0D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x03 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: ORA $4469 |}]
;;

let%expect_test "testing ORA ABSOLUTE (0x0D) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x0D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b1000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x81;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x83 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: ORA $4469 |}]
;;

let%expect_test "testing ORA ABSOLUTE (0x0D) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x0D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0000; sr = 0x02 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1003 inst: ORA $4469 |}]
;;

let%expect_test "testing ADC Binary ABSOLUTE (0x6D) No flags" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x6D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x02; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x4469 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x05 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: ADC $4469 |}]
;;

let%expect_test "testing ADC Binary ABSOLUTE (0x6D) with incomming Carry " =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x6D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x02; sr = 0x01 } } in
  Computer.Mem.write computer.mem 0x4469 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x06 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: ADC $4469 |}]
;;

let%expect_test "testing ADC Binary ABSOLUTE (0x6D) Generating Carry " =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x6D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x01; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x4469 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZC pc: 0x1003 inst: ADC $4469 |}]
;;

let%expect_test "testing ADC Binary ABSOLUTE (0x6D) Pos+Pos=Neg " =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x6D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x7F; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x80 x: 0x00 y: 0x00 sp: 0xFF sr: NV-bdizc pc: 0x1003 inst: ADC $4469 |}]
;;

let%expect_test "testing ADC Binary ABSOLUTE (0x6D) Neg+Neg=Pos " =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x6D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x80; sr = 0x80 } } in
  Computer.Mem.write computer.mem 0x4469 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x7F x: 0x00 y: 0x00 sp: 0xFF sr: nV-bdizC pc: 0x1003 inst: ADC $4469 |}]
;;

let%expect_test "testing ADC Binary ABSOLUTE (0x6D) Pos+Neg " =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x6D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x7F; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x4469 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0xFF x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: ADC $4469 |}]
;;

let%expect_test "testing AND ABSOLUTE (0x2D) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x2D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x02 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: AND $4469 |}]
;;

let%expect_test "testing AND ABSOLUTE (0x2D) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x2D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b1000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x81;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x80 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: AND $4469 |}]
;;

let%expect_test "testing AND ABSOLUTE (0x2D) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x2D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0001; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1003 inst: AND $4469 |}]
;;

let%expect_test "testing BIT ABSOLUTE (0x2C) specific bit" =
  let cycles = 4 in
  let pgm = [ 0x2C; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x08; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x4469 0x0F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x08 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: BIT $4469 |}]
;;

let%expect_test "testing BIT ABSOLUTE (0x2C) Negative/Overflow" =
  let cycles = 4 in
  let pgm = [ 0x2C; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x00; sr = 0x02 } } in
  Computer.Mem.write computer.mem 0x4469 0xC0;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: NV-bdiZc pc: 0x1003 inst: BIT $4469 |}]
;;

let%expect_test "testing BIT ABSOLUTE (0x2C) Masking" =
  let cycles = 4 in
  let pgm = [ 0x2C; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x01; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x4469 0xFE;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x00 y: 0x00 sp: 0xFF sr: NV-bdiZc pc: 0x1003 inst: BIT $4469 |}]
;;

let%expect_test "testing CMP ABSOLUTE (0xCD) Equality " =
  let cycles = 4 in
  let pgm = [ 0xCD; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x42; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x4469 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x42 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZC pc: 0x1003 inst: CMP $4469 |}]
;;

let%expect_test "testing CMP ABSOLUTE (0xCD) Greater than" =
  let cycles = 4 in
  let pgm = [ 0xCD; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0xFF; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0xFF x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizC pc: 0x1003 inst: CMP $4469 |}]
;;

let%expect_test "testing CMP ABSOLUTE (0xCD) less than" =
  let cycles = 4 in
  let pgm = [ 0xCD; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x02; sr = 0x00 } } in
  Computer.Mem.write computer.mem 0x4469 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x02 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: CMP $4469 |}]
;;

let%expect_test "testing CPX ABSOLUTE (0xEC) Equality " =
  let cycles = 4 in
  let pgm = [ 0xEC; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x42; y = 0x03; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x42 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1003 inst: CPX $4469 |}]
;;

let%expect_test "testing CPX ABSOLUTE (0xEC) Greater than" =
  let cycles = 4 in
  let pgm = [ 0xEC; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFF sr: Nv-bdizC pc: 0x1003 inst: CPX $4469 |}]
;;

let%expect_test "testing CPX ZEROPAGE (0xEC) less than" =
  let cycles = 4 in
  let pgm = [ 0xEC; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: CPX $4469 |}]
;;

let%expect_test "testing CPY ABSOLUTE (0xCC) Equality " =
  let cycles = 4 in
  let pgm = [ 0xCC; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x42; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x42 sp: 0xFF sr: nv-bdiZC pc: 0x1003 inst: CPY $4469 |}]
;;

let%expect_test "testing CPY ABSOLUTE (0xCC) Greater than" =
  let cycles = 4 in
  let pgm = [ 0xCC; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0xFF sp: 0xFF sr: Nv-bdizC pc: 0x1003 inst: CPY $4469 |}]
;;

let%expect_test "testing CPY ABSOLUTE (0xCC) less than" =
  let cycles = 4 in
  let pgm = [ 0xCC; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x02; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x02 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: CPY $4469 |}]
;;

let%expect_test "testing EOR ABSOLUTE (0x4D) non-zero positive" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x4D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x03 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: EOR $4469 |}]
;;

let%expect_test "testing EOR ABSOLUTE (0x4D) non-zero negative" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x4D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x81;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x83 x: 0x00 y: 0x00 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: EOR $4469 |}]
;;

let%expect_test "testing EOR ABSOLUTE (0x4D) zero" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x4D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0b0000_0010; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x4469 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1003 inst: EOR $4469 |}]
;;

let%expect_test "testing STA IMMEDIATE (0x8D)" =
  let cycles = 4 in
  let pgm = [ 0x8D; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer = { computer with cpu = { computer.cpu with a = 0x01; sr = 0x00 } } in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x00 y: 0x00 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: STA $4469
    Mem: 0x4469 : 0x01
    |}]
;;

let%expect_test "testing STX IMMEDIATE (0x8E)" =
  let cycles = 4 in
  let pgm = [ 0x8E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: STX $4469
    Mem: 0x4469 : 0x02
    |}]
;;

let%expect_test "testing STY IMMEDIATE (0x8C)" =
  let cycles = 4 in
  let pgm = [ 0x8C; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: STY $4469
    Mem: 0x4469 : 0x03
    |}]
;;

let%expect_test "testing DEC ABSOLUTE dec 1 (0xCE)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0xCE; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x02;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: DEC $4469
    Mem: 0x4469 : 0x01
    |}]
;;

let%expect_test "testing DEC ABSOLUTE set Negative Flag (0xCE)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0xCE; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x00;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x02 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: DEC $4469
    Mem: 0x4469 : 0xFF
    |}]
;;

let%expect_test "testing DEC ABSOLUTE Unset negative (0xCE)" =
  let cycles = 6 in
  let pgm = [ 0xCE; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x80;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: DEC $4469
    Mem: 0x4469 : 0x7F
    |}]
;;

let%expect_test "testing DEC ABSOLUTE dec to zero (0xCE)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0xCE; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZc pc: 0x1003 inst: DEC $4469
    Mem: 0x4469 : 0x00
    |}]
;;

let%expect_test "testing ASL IMMEDIATE Basic (0x0E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x0E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: ASL $4469
    Mem: 0x4469 : 0x02
    |}]
;;

let%expect_test "testing ASL IMMEDIATE Shift Out (0x0E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x0E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x80;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1003 inst: ASL $4469
    Mem: 0x4469 : 0x00
    |}]
;;

let%expect_test "testing ASL IMMEDIATE Negative FLag  (0x0E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x0E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x40;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: ASL $4469
    Mem: 0x4469 : 0x80
    |}]
;;

let%expect_test "testing INC ABSOLUTE Add 1 (0xEE)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0xEE; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: INC $4469
    Mem: 0x4469 : 0x02
    |}]
;;

let%expect_test "testing INC ABSOLUTE Negative Flag (0xEE)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0xEE; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x7F;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: INC $4469
    Mem: 0x4469 : 0x80
    |}]
;;

let%expect_test "testing INC ABSOLUTE OverFlow (0xEE)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0xEE; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4269 0xFF;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZc pc: 0x1003 inst: INC $4469
    Mem: 0x4469 : 0x00
    |}]
;;

let%expect_test "testing LSR IMMEDIATE Basic (0x4E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x4E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x02;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x01 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: LSR $4469
    Mem: 0x4469 : 0x01
    |}]
;;

let%expect_test "testing LSR IMMEDIATE Shift Into (0x4E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x4E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1003 inst: LSR $4469
    Mem: 0x4469 : 0x00
    |}]
;;

let%expect_test "testing LSR IMMEDIATE Hign Bit clear  (0x4E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x4E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x80;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x01 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: LSR $4469
    Mem: 0x4469 : 0x40
    |}]
;;

let%expect_test "testing ROL ABSOLUTE Carry to bit 0 (0x2E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x2E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x00;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x03 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1003 inst: ROL $4469
    Mem: 0x4469 : 0x01
    |}]
;;

let%expect_test "testing ROL ABSOLUTE Bit 7 to Carry (0x2E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x2E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x80;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1003 inst: ROL $4469
    Mem: 0x4469 : 0x00
    |}]
;;

let%expect_test "testing ROL ABSOLUTE Negative Flag (0x2E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x2E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x40;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: ROL $4469
    Mem: 0x4469 : 0x80
    |}]
;;

let%expect_test "testing ROR ABSOLUTE Carry to Bit 7 (0x6E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x6E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x00;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x03 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1003 inst: ROR $4469
    Mem: 0x4469 : 0x80
    |}]
;;

let%expect_test "testing ROR ABSOLUTE Bit 0 to Carry (0x6E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x6E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x01;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1003 inst: ROR $4469
    Mem: 0x4469 : 0x00
    |}]
;;

let%expect_test "testing ROR ABSOLUTE Negative Flag (0x6E)" =
  (* 5 cycles , 2 byte *)
  (* z=0,n=0,c=0, 0b0000_0001(0x01) -> z=0,n=0,c=0, 0b0000_0010(0x02) *)
  let cycles = 6 in
  (* LDA $44 *)
  let pgm = [ 0x6E; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x4469 0x7F;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x01 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x4469 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizC pc: 0x1003 inst: ROR $4469
    Mem: 0x4469 : 0xBF
    |}]
;;

let%expect_test "testing JMP ABSOLUTE Normal (0x4C)" =
  let cycles = 3 in
  (* JMP $0x4469 *)
  let pgm = [ 0x4C; 0x69; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x4469 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x4469 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x4469 inst: JMP $4469 |}]
;;

let%expect_test "testing ASL ACCUMULATOR Basic (0x0A)" =
  let cycles = 2 in
  let pgm = [ 0x0A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: ASL A |}]
;;

let%expect_test "testing ASL ACCUMULATOR Shift Out (0x0A)" =
  let cycles = 2 in
  let pgm = [ 0x0A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1001 inst: ASL A |}]
;;

let%expect_test "testing ASL ACCUMULATOR Negative FLag  (0x0A)" =
  let cycles = 2 in
  let pgm = [ 0x0A ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x40;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x40; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: ASL A |}]
;;

let%expect_test "testing LSR ACCUMULATOR Basic (0x4A)" =
  let cycles = 2 in
  let pgm = [ 0x4A ] in
  let computer = init_test_computer 0x1000 pgm in
  Computer.Mem.write computer.mem 0x44 0x02;
  let computer =
    { computer with cpu = { computer.cpu with a = 0x02; x = 0x02; y = 0x03; sr = 0x01 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: LSR A |}]
;;

let%expect_test "testing LSR ACCUMULATOR Shift Into (0x4A)" =
  let cycles = 2 in
  let pgm = [ 0x4A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1001 inst: LSR A |}]
;;

let%expect_test "testing LSR ACCUMULATOR Hign Bit clear  (0x4A)" =
  let cycles = 2 in
  let pgm = [ 0x4A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x40 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: LSR A |}]
;;

let%expect_test "testing ROR ACCUMULATOR Carry to Bit 7 (0x6A)" =
  let cycles = 2 in
  let pgm = [ 0x6A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x00; x = 0x02; y = 0x03; sr = 0x03 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: ROR A |}]
;;

let%expect_test "testing ROR ACCUMULATOR Bit 0 to Carry (0x6A)" =
  let cycles = 2 in
  let pgm = [ 0x6A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1001 inst: ROR A |}]
;;

let%expect_test "testing ROR ACCUMULATOR Negative Flag (0x6A)" =
  let cycles = 2 in
  let pgm = [ 0x6A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sr = 0x01 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0xBF x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizC pc: 0x1001 inst: ROR A |}]
;;

let%expect_test "testing ROL ACCUMULATOR Carry to bit 0 (0x2A)" =
  let cycles = 2 in
  let pgm = [ 0x2A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x00; x = 0x02; y = 0x03; sr = 0x03 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: ROL A |}]
;;

let%expect_test "testing ROL ACCUMULATOR Bit 7 to Carry (0x2A)" =
  let cycles = 2 in
  let pgm = [ 0x2A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdiZC pc: 0x1001 inst: ROL A |}]
;;

let%expect_test "testing ROL ACCUMULATOR Negative Flag (0x2A)" =
  let cycles = 2 in
  let pgm = [ 0x2A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x40; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: ROL A |}]
;;

let%expect_test "testing INX IMPLIED Add 1 (0xE8)" =
  let cycles = 2 in
  let pgm = [ 0xE8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x01; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: INX |}]
;;

let%expect_test "testing INC IMPLIED Negative Flag (0xE8)" =
  let cycles = 2 in
  let pgm = [ 0xE8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x7F; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x80 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: INX |}]
;;

let%expect_test "testing INC IMPLIED OverFlow (0xE8)" =
  let cycles = 2 in
  let pgm = [ 0xE8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x00 y: 0x03 sp: 0xFF sr: nv-bdiZc pc: 0x1001 inst: INX |}]
;;

let%expect_test "testing INY IMPLIED Add 1 (0xC8)" =
  let cycles = 2 in
  let pgm = [ 0xC8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x01; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x02 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: INY |}]
;;

let%expect_test "testing INY IMPLIED Negative Flag (0xC8)" =
  let cycles = 2 in
  let pgm = [ 0xC8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x7F; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x80 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: INY |}]
;;

let%expect_test "testing INY IMPLIED OverFlow (0xC8)" =
  let cycles = 2 in
  let pgm = [ 0xC8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1001 inst: INY |}]
;;

let%expect_test "testing DEX IMPLIED dec 1 (0xCA)" =
  let cycles = 2 in
  let pgm = [ 0xCA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x01 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: DEX |}]
;;

let%expect_test "testing DEX IMPLIED set Negative Flag (0xCA)" =
  let cycles = 2 in
  let pgm = [ 0xCA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x00; y = 0x03; sr = 0x02 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: DEX |}]
;;

let%expect_test "testing DEX IMPLIED Unset negative (0xCA)" =
  let cycles = 2 in
  let pgm = [ 0xCA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x80; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x7F y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: DEX |}]
;;

let%expect_test "testing DEX IMPLIED dec to zero (0xCA)" =
  let cycles = 2 in
  let pgm = [ 0xCA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x01; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x00 y: 0x03 sp: 0xFF sr: nv-bdiZc pc: 0x1001 inst: DEX |}]
;;

let%expect_test "testing DEY IMPLIED dec 1 (0x88)" =
  let cycles = 2 in
  let pgm = [ 0x88 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x02; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x01 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: DEY |}]
;;

let%expect_test "testing DEY IMPLIED set Negative Flag (0x88)" =
  let cycles = 2 in
  let pgm = [ 0x88 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x00; sr = 0x02 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0xFF sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: DEY |}]
;;

let%expect_test "testing DEY IMPLIED Unset negative (0x88)" =
  let cycles = 2 in
  let pgm = [ 0x88 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x80; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x7F sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: DEY |}]
;;

let%expect_test "testing DEY IMPLIED dec to zero (0x88)" =
  let cycles = 2 in
  let pgm = [ 0x88 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x01; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1001 inst: DEY |}]
;;

let%expect_test "testing CLC IMPLIED standard (0x18)" =
  let cycles = 2 in
  let pgm = [ 0x18 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x81 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: CLC |}]
;;

let%expect_test "testing CLC IMPLIED No-Op (0x18)" =
  let cycles = 2 in
  let pgm = [ 0x18 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: CLC |}]
;;

let%expect_test "testing CLD IMPLIED standard (0xD8)" =
  let cycles = 2 in
  let pgm = [ 0xD8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x88 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: CLD |}]
;;

let%expect_test "testing CLD IMPLIED No-Op (0xD8)" =
  let cycles = 2 in
  let pgm = [ 0xD8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: CLD |}]
;;

let%expect_test "testing CLI IMPLIED standard (0x58)" =
  let cycles = 2 in
  let pgm = [ 0x58 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x84 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: CLI |}]
;;

let%expect_test "testing CLI IMPLIED No-Op (0x58)" =
  let cycles = 2 in
  let pgm = [ 0x58 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: CLI |}]
;;

let%expect_test "testing CLV IMPLIED standard (0xB8)" =
  let cycles = 2 in
  let pgm = [ 0xB8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x44 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdIzc pc: 0x1001 inst: CLV |}]
;;

let%expect_test "testing CLV IMPLIED No-Op (0xB8)" =
  let cycles = 2 in
  let pgm = [ 0xB8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: CLV |}]
;;

let%expect_test "testing SEC IMPLIED standard (0x38)" =
  let cycles = 2 in
  let pgm = [ 0x38 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizC pc: 0x1001 inst: SEC |}]
;;

let%expect_test "testing SEC IMPLIED No-Op (0x38)" =
  let cycles = 2 in
  let pgm = [ 0x38 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x81 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdizC pc: 0x1001 inst: SEC |}]
;;

let%expect_test "testing SED IMPLIED standard (0xF8)" =
  let cycles = 2 in
  let pgm = [ 0xF8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bDizc pc: 0x1001 inst: SED |}]
;;

let%expect_test "testing SED IMPLIED No-Op (0xF8)" =
  let cycles = 2 in
  let pgm = [ 0xF8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x88 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bDizc pc: 0x1001 inst: SED |}]
;;

let%expect_test "testing SEI IMPLIED standard (0x78)" =
  let cycles = 2 in
  let pgm = [ 0x78 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdIzc pc: 0x1001 inst: SEI |}]
;;

let%expect_test "testing SEI IMPLIED No-Op (0x78)" =
  let cycles = 2 in
  let pgm = [ 0x78 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x84 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: Nv-bdIzc pc: 0x1001 inst: SEI |}]
;;

let%expect_test "testing TAX IMPLIED Positive (0xAA)" =
  let cycles = 2 in
  let pgm = [ 0xAA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x42; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x42 x: 0x42 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: TAX |}]
;;

let%expect_test "testing TAX IMPLIED Negative (0xAA)" =
  let cycles = 2 in
  let pgm = [ 0xAA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x80 x: 0x80 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: TAX |}]
;;

let%expect_test "testing TAX IMPLIED Zero flag (0xAA)" =
  let cycles = 2 in
  let pgm = [ 0xAA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x00; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x00 x: 0x00 y: 0x03 sp: 0xFF sr: nv-bdiZc pc: 0x1001 inst: TAX |}]
;;

let%expect_test "testing TXA IMPLIED Positive (0x8A)" =
  let cycles = 2 in
  let pgm = [ 0x8A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x42; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x42 x: 0x42 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: TXA |}]
;;

let%expect_test "testing TXA IMPLIED Negative (0x8A)" =
  let cycles = 2 in
  let pgm = [ 0x8A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x80; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x80 x: 0x80 y: 0x03 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: TXA |}]
;;

let%expect_test "testing TXA IMPLIED Zero flag (0x8A)" =
  let cycles = 2 in
  let pgm = [ 0x8A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x00; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x00 x: 0x00 y: 0x03 sp: 0xFF sr: nv-bdiZc pc: 0x1001 inst: TXA |}]
;;

let%expect_test "testing TAY IMPLIED Positive (0xA8)" =
  let cycles = 2 in
  let pgm = [ 0xA8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x42; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x42 x: 0x02 y: 0x42 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: TAY |}]
;;

let%expect_test "testing TAY IMPLIED Negative (0xA8)" =
  let cycles = 2 in
  let pgm = [ 0xA8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x80 x: 0x02 y: 0x80 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: TAY |}]
;;

let%expect_test "testing TAY IMPLIED Zero flag (0xA8)" =
  let cycles = 2 in
  let pgm = [ 0xA8 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x00; x = 0x02; y = 0x03; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x00 x: 0x02 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1001 inst: TAY |}]
;;

let%expect_test "testing TYA IMPLIED Positive (0x98)" =
  let cycles = 2 in
  let pgm = [ 0x98 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x42; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x42 x: 0x02 y: 0x42 sp: 0xFF sr: nv-bdizc pc: 0x1001 inst: TYA |}]
;;

let%expect_test "testing TYA IMPLIED Negative (0x98)" =
  let cycles = 2 in
  let pgm = [ 0x98 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x80; sr = 0x00 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x80 x: 0x02 y: 0x80 sp: 0xFF sr: Nv-bdizc pc: 0x1001 inst: TYA |}]
;;

let%expect_test "testing TYA IMPLIED Zero flag (0x98)" =
  let cycles = 2 in
  let pgm = [ 0x98 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x00; sr = 0x80 } }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x00 x: 0x02 y: 0x00 sp: 0xFF sr: nv-bdiZc pc: 0x1001 inst: TYA |}]
;;

let%expect_test "testing TXS IMPLIED Positive (0x9A)" =
  let cycles = 2 in
  let pgm = [ 0x9A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x42; y = 0x03; sp = 0xFF; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x42 y: 0x03 sp: 0x42 sr: nv-bdizc pc: 0x1001 inst: TXS |}]
;;

let%expect_test "testing TXS IMPLIED Negative (0x9A)" =
  let cycles = 2 in
  let pgm = [ 0x9A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x80; y = 0x03; sp = 0xFF; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x80 y: 0x03 sp: 0x80 sr: nv-bdizc pc: 0x1001 inst: TXS |}]
;;

let%expect_test "testing TXS IMPLIED Zero flag (0x9A)" =
  let cycles = 2 in
  let pgm = [ 0x9A ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x00; y = 0x03; sp = 0xFF; sr = 0x80 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x00 y: 0x03 sp: 0x00 sr: Nv-bdizc pc: 0x1001 inst: TXS |}]
;;

let%expect_test "testing TSX IMPLIED Positive (0xBA)" =
  let cycles = 2 in
  let pgm = [ 0xBA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0x42; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x42 y: 0x03 sp: 0x42 sr: nv-bdizc pc: 0x1001 inst: TSX |}]
;;

let%expect_test "testing TSX IMPLIED Negative (0xBA)" =
  let cycles = 2 in
  let pgm = [ 0xBA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0x80; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x80 y: 0x03 sp: 0x80 sr: Nv-bdizc pc: 0x1001 inst: TSX |}]
;;

let%expect_test "testing TSX IMPLIED Zero flag (0xBA)" =
  let cycles = 2 in
  let pgm = [ 0xBA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0x00; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x00 y: 0x03 sp: 0x00 sr: nv-bdiZc pc: 0x1001 inst: TSX |}]
;;

let%expect_test "testing PHA IMPLIED (0x48)" =
  let cycles = 3 in
  let pgm = [ 0x48 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFE; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1001 inst: PHA
    Mem: 0x01FC : 0xFF
    Mem: 0x01FD : 0xFF
    Mem: 0x01FE : 0x01
    Mem: 0x01FF : 0xFF
    |}]
;;

let%expect_test "testing PHP IMPLIED (0x08)" =
  let cycles = 3 in
  let pgm = [ 0x08 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFE; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1001 inst: PHP
    Mem: 0x01FC : 0xFF
    Mem: 0x01FD : 0xFF
    Mem: 0x01FE : 0x30
    Mem: 0x01FF : 0xFF
    |}]
;;

let%expect_test "testing PLA IMPLIED Positive (0x68)" =
  let cycles = 4 in
  let pgm = [ 0x68 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x1FC 0x0C;
  Computer.Mem.write computer.mem 0x1FD 0x1D;
  Computer.Mem.write computer.mem 0x1FE 0x10;
  Computer.Mem.write computer.mem 0x1FF 0x1F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x10 x: 0x02 y: 0x03 sp: 0xFE sr: nv-bdizc pc: 0x1001 inst: PLA |}]
;;

let%expect_test "testing PLA IMPLIED Negative (0x68)" =
  let cycles = 4 in
  let pgm = [ 0x68 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x1FC 0x1C;
  Computer.Mem.write computer.mem 0x1FD 0x1D;
  Computer.Mem.write computer.mem 0x1FE 0x80;
  Computer.Mem.write computer.mem 0x1FF 0x1F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFE sr: Nv-bdizc pc: 0x1001 inst: PLA |}]
;;

let%expect_test "testing PLA IMPLIED Zero (0x68)" =
  let cycles = 4 in
  let pgm = [ 0x68 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x1FC 0x1C;
  Computer.Mem.write computer.mem 0x1FD 0x1D;
  Computer.Mem.write computer.mem 0x1FE 0x00;
  Computer.Mem.write computer.mem 0x1FF 0x1F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFE sr: nv-bdiZc pc: 0x1001 inst: PLA |}]
;;

let%expect_test "testing PLP IMPLIED (0x28)" =
  let cycles = 4 in
  let pgm = [ 0x28 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x1FC 0x1C;
  Computer.Mem.write computer.mem 0x1FD 0x1D;
  Computer.Mem.write computer.mem 0x1FE 0b1100_0011;
  Computer.Mem.write computer.mem 0x1FF 0x1F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1001 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFE sr: NV-bdiZC pc: 0x1001 inst: PLP |}]
;;

let%expect_test "testing LDA ZEROPAGEX (0xB5) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0xB5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x04 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LDA $44,X |}]
;;

let%expect_test "testing LDA ZEROPAGEX (0xB5) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0xB5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x84 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: LDA $44,X |}]
;;

let%expect_test "testing LDA ZEROPAGEX (0xB5) zero " =
  let cycles = 4 in
  let pgm = [ 0xB5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: LDA $44,X |}]
;;

let%expect_test "testing LDA ZEROPAGEX (0xB5) wrap around" =
  let cycles = 4 in
  let pgm = [ 0xB5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x04 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LDA $44,X |}]
;;

let%expect_test "testing LDY ZEROPAGEX (0xB4) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0xB4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x04 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LDY $44,X |}]
;;

let%expect_test "testing LDY ZEROPAGEX (0xB4) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0xB4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x84 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: LDY $44,X |}]
;;

let%expect_test "testing LDY ZEROPAGEX (0xB4) zero " =
  let cycles = 4 in
  let pgm = [ 0xB4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x00 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: LDY $44,X |}]
;;

let%expect_test "testing LDY ZEROPAGEX (0xB4) wrap around" =
  let cycles = 4 in
  let pgm = [ 0xB4; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x04 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LDY $44,X |}]
;;

let%expect_test "testing EOR ZEROPAGEX (0x55) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x55; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: EOR $44,X |}]
;;

let%expect_test "testing EOR ZEROPAGEX (0x55) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0x55; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x85 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: EOR $44,X |}]
;;

let%expect_test "testing EOR ZEROPAGEX (0x55) zero " =
  let cycles = 4 in
  let pgm = [ 0x55; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: EOR $44,X |}]
;;

let%expect_test "testing EOR ZEROPAGEX (0x55) wrap around" =
  let cycles = 4 in
  let pgm = [ 0x55; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: EOR $44,X |}]
;;

let%expect_test "testing AND ZEROPAGEX (0x35) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x35; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: AND $44,X |}]
;;

let%expect_test "testing AND ZEROPAGEX (0x35) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0x35; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x81; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: AND $44,X |}]
;;

let%expect_test "testing AND ZEROPAGEX (0x35) zero " =
  let cycles = 4 in
  let pgm = [ 0x35; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: AND $44,X |}]
;;

let%expect_test "testing AND ZEROPAGEX (0x35) wrap around" =
  let cycles = 4 in
  let pgm = [ 0x35; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: AND $44,X |}]
;;

let%expect_test "testing ORA ZEROPAGEX (0x15) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x15; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ORA $44,X |}]
;;

let%expect_test "testing ORA ZEROPAGEX (0x15) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0x15; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x84 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: ORA $44,X |}]
;;

let%expect_test "testing ORA ZEROPAGEX (0x15) zero " =
  let cycles = 4 in
  let pgm = [ 0x15; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x00; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: ORA $44,X |}]
;;

let%expect_test "testing ORA ZEROPAGEX (0x15) wrap around" =
  let cycles = 4 in
  let pgm = [ 0x15; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ORA $44,X |}]
;;

let%expect_test "testing ADC ZEROPAGEX (0x75) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x75; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x06 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ADC $44,X |}]
;;

let%expect_test "testing ADC ZEROPAGEX (0x75) Incoming carry" =
  let cycles = 4 in
  let pgm = [ 0x75; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x07 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ADC $44,X |}]
;;

let%expect_test "testing ADC ZEROPAGEX (0x75) Genrating Carry " =
  let cycles = 4 in
  let pgm = [ 0x75; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: ADC $44,X |}]
;;

let%expect_test "testing ADC ZEROPAGEX (0x75) Pos+Pos=Neg" =
  let cycles = 4 in
  let pgm = [ 0x75; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFD sr: NV-bdizc pc: 0x1002 inst: ADC $44,X |}]
;;

let%expect_test "testing ADC ZEROPAGEX (0x75) Pos+Neg" =
  let cycles = 4 in
  let pgm = [ 0x75; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: ADC $44,X |}]
;;

let%expect_test "testing ADC ZEROPAGEX (0x75) Neg+Neg=Pos" =
  let cycles = 4 in
  let pgm = [ 0x75; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1002 inst: ADC $44,X |}]
;;

let%expect_test "testing ADC ZEROPAGEX (0x75) wrap around" =
  let cycles = 4 in
  let pgm = [ 0x75; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x06 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ADC $44,X |}]
;;

let%expect_test "testing SBC ZEROPAGEX (0xF5) No Borrow" =
  let cycles = 4 in
  let pgm = [ 0xF5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC $44,X |}]
;;

let%expect_test "testing SBC ZEROPAGEX (0xF5) with borrow" =
  let cycles = 4 in
  let pgm = [ 0xF5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC $44,X |}]
;;

let%expect_test "testing SBC ZEROPAGEX (0xF5) Underflow" =
  let cycles = 4 in
  let pgm = [ 0xF5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: SBC $44,X |}]
;;

let%expect_test "testing SBC ZEROPAGEX (0xF5) Overflow" =
  let cycles = 4 in
  let pgm = [ 0xF5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1002 inst: SBC $44,X |}]
;;

let%expect_test "testing SBC ZEROPAGEX (0xF5) wrap around" =
  let cycles = 4 in
  let pgm = [ 0xF5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC $44,X |}]
;;

let%expect_test "testing STA ZEROPAGEX (0x95)" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x95; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: STA $44,X
    Mem: 0x0046 : 0x01
    |}]
;;

let%expect_test "testing STA ZEROPAGEX wrap around (0x95)" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x95; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x43 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: STA $44,X
    Mem: 0x0043 : 0x01
    |}]
;;

let%expect_test "testing STY ZEROPAGEX (0x94)" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x94; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: STY $44,X
    Mem: 0x0046 : 0x03
    |}]
;;

let%expect_test "testing STY ZEROPAGEX wrap around (0x94)" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x94; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x43 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: STY $44,X
    Mem: 0x0043 : 0x03
    |}]
;;

let%expect_test "testing ASL ZEROPAGEX (0x16) Basic" =
  let cycles = 6 in
  let pgm = [ 0x16; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ASL $44,X
    Mem: 0x0046 : 0x04
    |}]
;;

let%expect_test "testing ASL ZEROPAGEX (0x16) Shift out" =
  let cycles = 6 in
  let pgm = [ 0x16; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: ASL $44,X
    Mem: 0x0046 : 0x00
    |}]
;;

let%expect_test "testing ASL ZEROPAGEX (0x16) Negative Flag" =
  let cycles = 6 in
  let pgm = [ 0x16; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x40;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: ASL $44,X
    Mem: 0x0046 : 0x80
    |}]
;;

let%expect_test "testing ASL ZEROPAGEX (0x16) Wrap around" =
  let cycles = 6 in
  let pgm = [ 0x16; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x43 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ASL $44,X
    Mem: 0x0043 : 0x04
    |}]
;;

let%expect_test "testing LSR ZEROPAGEX (0x56) Basic" =
  let cycles = 6 in
  let pgm = [ 0x56; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LSR $44,X
    Mem: 0x0046 : 0x01
    |}]
;;

let%expect_test "testing LSR ZEROPAGEX (0x56) Shift out" =
  let cycles = 6 in
  let pgm = [ 0x56; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: LSR $44,X
    Mem: 0x0046 : 0x00
    |}]
;;

let%expect_test "testing LSR ZEROPAGEX (0x56) High bit clear" =
  let cycles = 6 in
  let pgm = [ 0x56; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LSR $44,X
    Mem: 0x0046 : 0x40
    |}]
;;

let%expect_test "testing LSR ZEROPAGEX (0x56) Wrap around" =
  let cycles = 6 in
  let pgm = [ 0x56; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x43 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LSR $44,X
    Mem: 0x0043 : 0x01
    |}]
;;

let%expect_test "testing ROL ZEROPAGEX (0x36) Carry to bit 0" =
  let cycles = 6 in
  let pgm = [ 0x36; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x03 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ROL $44,X
    Mem: 0x0046 : 0x01
    |}]
;;

let%expect_test "testing ROL ZEROPAGEX (0x36) bit 7 to carry" =
  let cycles = 6 in
  let pgm = [ 0x36; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x80 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: ROL $44,X
    Mem: 0x0046 : 0x00
    |}]
;;

let%expect_test "testing ROL ZEROPAGEX (0x36) Negative Flag" =
  let cycles = 6 in
  let pgm = [ 0x36; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x40;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: ROL $44,X
    Mem: 0x0046 : 0x80
    |}]
;;

let%expect_test "testing ROL ZEROPAGEX (0x36) Wrap Around" =
  let cycles = 6 in
  let pgm = [ 0x36; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x03 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x43 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ROL $44,X
    Mem: 0x0043 : 0x01
   |}]
;;

let%expect_test "testing ROR ZEROPAGEX (0x76) carry to bit 7" =
  let cycles = 6 in
  let pgm = [ 0x76; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x03 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: ROR $44,X
    Mem: 0x0046 : 0x80
    |}]
;;

let%expect_test "testing ROR ZEROPAGEX (0x76) bit 0 to carry" =
  let cycles = 6 in
  let pgm = [ 0x76; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: ROR $44,X
    Mem: 0x0046 : 0x00
    |}]
;;

let%expect_test "testing ROR ZEROPAGEX (0x76) Negative Flag" =
  let cycles = 6 in
  let pgm = [ 0x76; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x7F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizC pc: 0x1002 inst: ROR $44,X
    Mem: 0x0046 : 0xBF
    |}]
;;

let%expect_test "testing ROR ZEROPAGEX (0x76) Wrap Around" =
  let cycles = 6 in
  let pgm = [ 0x76; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x03 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x43 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: ROR $44,X
    Mem: 0x0043 : 0x80
    |}]
;;

let%expect_test "testing CMP ZEROPAGEX (0xD5) Equality " =
  let cycles = 4 in
  let pgm = [ 0xD5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x42; x = 0x02; y = 0x03; sp = 0xFD; sr = 0xC0 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x42 x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdiZC pc: 0x1002 inst: CMP $44,X |}]
;;

let%expect_test "testing CMP ZEROPAGEX (0xD5) Greater than" =
  let cycles = 4 in
  let pgm = [ 0xD5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0xFF; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizC pc: 0x1002 inst: CMP $44,X |}]
;;

let%expect_test "testing CMP ZEROPAGEX (0xD5) Less than" =
  let cycles = 4 in
  let pgm = [ 0xD5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x02; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: CMP $44,X |}]
;;

let%expect_test "testing CMP ZEROPAGEX (0xD5) wrap around" =
  let cycles = 4 in
  let pgm = [ 0xD5; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x42; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x42 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: CMP $44,X |}]
;;

let%expect_test "testing DEC ZEROPAGEX (0xD6) Dec 1" =
  let cycles = 6 in
  let pgm = [ 0xD6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: DEC $44,X
    Mem: 0x0046 : 0x01
    |}]
;;

let%expect_test "testing DEC ZEROPAGEX (0xD6) Set negative flag" =
  let cycles = 6 in
  let pgm = [ 0xD6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: DEC $44,X
    Mem: 0x0046 : 0xFF
    |}]
;;

let%expect_test "testing DEC ZEROPAGEX (0xD6) Unset negative flag" =
  let cycles = 6 in
  let pgm = [ 0xD6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: DEC $44,X
    Mem: 0x0046 : 0x7F
    |}]
;;

let%expect_test "testing DEC ZEROPAGEX (0xD6) Dec to zero" =
  let cycles = 6 in
  let pgm = [ 0xD6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: DEC $44,X
    Mem: 0x0046 : 0x00
    |}]
;;

let%expect_test "testing DEC ZEROPAGEX (0xD6) Wrap around" =
  let cycles = 6 in
  let pgm = [ 0xD6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x43 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: DEC $44,X
    Mem: 0x0043 : 0x01
    |}]
;;

let%expect_test "testing INC ZEROPAGEX (0xF6) Inc 1" =
  let cycles = 6 in
  let pgm = [ 0xF6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: INC $44,X
    Mem: 0x0046 : 0x03
    |}]
;;

let%expect_test "testing INC ZEROPAGEX (0xF6) Set negative flag" =
  let cycles = 6 in
  let pgm = [ 0xF6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x7F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: INC $44,X
    Mem: 0x0046 : 0x80
    |}]
;;

let%expect_test "testing INC ZEROPAGEX (0xF6) Overflow" =
  let cycles = 6 in
  let pgm = [ 0xF6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x46 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: INC $44,X
    Mem: 0x0046 : 0x00
    |}]
;;

let%expect_test "testing INC ZEROPAGEX (0xF6) Wrap around" =
  let cycles = 6 in
  let pgm = [ 0xF6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x43 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: INC $44,X
    Mem: 0x0043 : 0x03
    |}]
;;

let%expect_test "testing LDX ZEROPAGEY (0xB6) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0xB6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x02; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x04 y: 0x02 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LDX $44,Y |}]
;;

let%expect_test "testing LDX ZEROPAGEY (0xB6) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0xB6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x02; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x84 y: 0x02 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: LDX $44,Y |}]
;;

let%expect_test "testing LDX ZEROPAGEY (0xB6) zero " =
  let cycles = 4 in
  let pgm = [ 0xB6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x02; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x00 y: 0x02 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: LDX $44,Y |}]
;;

let%expect_test "testing LDX ZEROPAGEY (0xB6) wrap around" =
  let cycles = 4 in
  let pgm = [ 0xB6; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  (*p  0x44 <- 0x50
  x register = 0xFF
  LDA $0x44,X will read 0x50 and add 0xFF => 0x4F
  and a register should be the value ad 0x4F
*)
  Computer.Mem.write computer.mem 0x43 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x04 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LDX $44,Y |}]
;;

let%expect_test "testing STX ZEROPAGEY (0x96)" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x96; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x47 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x47 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: STX $44,Y
    Mem: 0x0047 : 0x02
    |}]
;;

let%expect_test "testing STX ZEROPAGEY wrap around (0x96)" =
  (* 2 cycles , 1 byte *)
  let cycles = 4 in
  (* LDA $44 *)
  let pgm = [ 0x96; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x43 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x43 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: STX $44,Y
    Mem: 0x0043 : 0x02
    |}]
;;

let%expect_test "testing LDA ABSOLUTEX (0xBD) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0xBD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x04 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LDA $6944,X |}]
;;

let%expect_test "testing LDA ABSOLUTEX (0xBD) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0xBD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x84 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: LDA $6944,X |}]
;;

let%expect_test "testing LDA ABSOLUTEX (0xBD) zero" =
  let cycles = 4 in
  let pgm = [ 0xBD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: LDA $6944,X |}]
;;

let%expect_test "testing LDA ABSOLUTEX (0xBD) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0xBD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x04 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LDA $6944,X |}]
;;

let%expect_test "testing LDY ABSOLUTEX (0xBC) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0xBC; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x04 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LDY $6944,X |}]
;;

let%expect_test "testing LDY ABSOLUTEX (0xBC) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0xBC; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x84 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: LDY $6944,X |}]
;;

let%expect_test "testing LDY ZEROPAGEX (0xBC) zero " =
  let cycles = 4 in
  let pgm = [ 0xBC; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x00 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: LDY $6944,X |}]
;;

let%expect_test "testing LDY ABSOLUTE (0xBC) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0xBc; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0xFF y: 0x04 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LDY $6944,X |}]
;;

let%expect_test "testing EOR ABSOLUTEX (0x5D) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x5D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: EOR $6944,X |}]
;;

let%expect_test "testing EOR ABSOLUTEX (0x5D) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0x5D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x85 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: EOR $6944,X |}]
;;

let%expect_test "testing EOR ABSOLUTEX (0x5D) zero " =
  let cycles = 4 in
  let pgm = [ 0x5D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: EOR $6944,X |}]
;;

let%expect_test "testing EOR ABSOLUTEX (0x5D) wrap around" =
  let cycles = 5 in
  let pgm = [ 0x5D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x05 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: EOR $6944,X |}]
;;

let%expect_test "testing AND ABSOLUTEX (0x3D) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x3D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: AND $6944,X |}]
;;

let%expect_test "testing AND ABSOLUTEX (0x3D) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0x3D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x81; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: AND $6944,X |}]
;;

let%expect_test "testing AND ABSOLUTEX (0x3D) zero " =
  let cycles = 4 in
  let pgm = [ 0x3D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: AND $6944,X |}]
;;

let%expect_test "testing AND ABSOLUTEX (0x3D) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0x3D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6943 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: AND $6944,X |}]
;;

let%expect_test "testing ORA ABSOLUTEX (0x1D) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x1D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ORA $6944,X |}]
;;

let%expect_test "testing ORA ABSOLUTEX (0x1D) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0x1D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x84 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: ORA $6944,X |}]
;;

let%expect_test "testing ORA ABSOLUTEX (0x1D) zero " =
  let cycles = 4 in
  let pgm = [ 0x1D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x00; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: ORA $6944,X |}]
;;

let%expect_test "testing ORA ABSOLUTEX (0x1D) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0x1D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x05 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ORA $6944,X |}]
;;

let%expect_test "testing ADC ABSOLUTEX (0x7D) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x7D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x06 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ADC $6944,X |}]
;;

let%expect_test "testing ADC ABSOLUTEX (0x7D) Incoming carry" =
  let cycles = 4 in
  let pgm = [ 0x7D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x07 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ADC $6944,X |}]
;;

let%expect_test "testing ADC ABSOLUTEX (0x7D) Genrating Carry " =
  let cycles = 4 in
  let pgm = [ 0x7D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1003 inst: ADC $6944,X |}]
;;

let%expect_test "testing ADC ABSOLUTEX (0x7D) Pos+Pos=Neg" =
  let cycles = 4 in
  let pgm = [ 0x7D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFD sr: NV-bdizc pc: 0x1003 inst: ADC $6944,X |}]
;;

let%expect_test "testing ADC ABSOLUTEX (0x7D) Pos+Neg" =
  let cycles = 4 in
  let pgm = [ 0x7D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: ADC $6944,X |}]
;;

let%expect_test "testing ADC ABSOLUTEX (0x7D) Neg+Neg=Pos" =
  let cycles = 4 in
  let pgm = [ 0x7D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1003 inst: ADC $6944,X |}]
;;

let%expect_test "testing ADC ABSOLUTEX (0x7D) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0x7D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x06 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ADC $6944,X |}]
;;

let%expect_test "testing STA ABSOLUTEX (0x9D)" =
  (* 2 cycles , 1 byte *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x9D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: STA $6944,X
    Mem: 0x6946 : 0x01
    |}]
;;

let%expect_test "testing STA ABSOLUTEX (0x9D) Cross PAge" =
  (* 2 cycles , 1 byte *)
  let cycles = 5 in
  (* LDA $44 *)
  let pgm = [ 0x9D; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6943 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6A43 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: STA $6944,X
    Mem: 0x6A43 : 0x01
    |}]
;;

let%expect_test "testing ASL ABSOLUTEX (0x1E) Basic" =
  let cycles = 7 in
  let pgm = [ 0x1E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ASL $6944,X
    Mem: 0x6946 : 0x04
    |}]
;;

let%expect_test "testing ASL ABSOLUTEX (0x1E) Shift out" =
  let cycles = 7 in
  let pgm = [ 0x1E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1003 inst: ASL $6944,X
    Mem: 0x6946 : 0x00
    |}]
;;

let%expect_test "testing ASL ABSOLUTEX (0x1E) Negative Flag" =
  let cycles = 7 in
  let pgm = [ 0x1E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x40;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: ASL $6944,X
    Mem: 0x6946 : 0x80
    |}]
;;

let%expect_test "testing ASL ABSOLUTEX (0x1E) Cross Page" =
  let cycles = 7 in
  let pgm = [ 0x1E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6A43 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ASL $6944,X
    Mem: 0x6A43 : 0x04
    |}]
;;

let%expect_test "testing CMP ABSOLUTEX (0xDD) Equality " =
  let cycles = 4 in
  let pgm = [ 0xDD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x42; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x42 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1003 inst: CMP $6944,X |}]
;;

let%expect_test "testing CMP ABSOLUTEX (0xDD) Greater than" =
  let cycles = 4 in
  let pgm = [ 0xDD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0xFF; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizC pc: 0x1003 inst: CMP $6944,X |}]
;;

let%expect_test "testing CMP ABSOLUTEX (0xDD) Less than" =
  let cycles = 4 in
  let pgm = [ 0xDD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x02; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: CMP $6944,X |}]
;;

let%expect_test "testing CMP ABSOLUTEX (0xDD) PAge Cross" =
  let cycles = 5 in
  let pgm = [ 0xDD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x42; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x42 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1003 inst: CMP $6944,X |}]
;;

let%expect_test "testing DEC ABSOLUTEX (0xDE) Dec 1" =
  let cycles = 7 in
  let pgm = [ 0xDE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: DEC $6944,X
    Mem: 0x6946 : 0x01
    |}]
;;

let%expect_test "testing DEC ABSOLUTEX (0xDE) Set negative flag" =
  let cycles = 7 in
  let pgm = [ 0xDE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: DEC $6944,X
    Mem: 0x6946 : 0xFF
    |}]
;;

let%expect_test "testing DEC ABSOLUTEX (0xDE) Unset negative flag" =
  let cycles = 7 in
  let pgm = [ 0xDE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: DEC $6944,X
    Mem: 0x6946 : 0x7F
    |}]
;;

let%expect_test "testing DEC ABSOLUTEX (0xDE) Dec to zero" =
  let cycles = 7 in
  let pgm = [ 0xDE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: DEC $6944,X
    Mem: 0x6946 : 0x00
    |}]
;;

let%expect_test "testing DEC ABSOLUTEX (0xDE) Page Cross" =
  let cycles = 7 in
  let pgm = [ 0xDE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6A43 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: DEC $6944,X
    Mem: 0x6A43 : 0x01
    |}]
;;

let%expect_test "testing INC ABSOLUTEX (0xFE) Inc 1" =
  let cycles = 7 in
  let pgm = [ 0xFE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: INC $6944,X
    Mem: 0x6946 : 0x03
    |}]
;;

let%expect_test "testing INC ABSOLUTEX (0xFE) Set negative flag" =
  let cycles = 7 in
  let pgm = [ 0xFE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x7F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: INC $6944,X
    Mem: 0x6946 : 0x80
    |}]
;;

let%expect_test "testing INC ABSOLUTEX (0xFE) Overflow" =
  let cycles = 7 in
  let pgm = [ 0xFE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: INC $6944,X
    Mem: 0x6946 : 0x00
    |}]
;;

let%expect_test "testing INC ABSOLUTEX (0xFE) Page Cross" =
  let cycles = 7 in
  let pgm = [ 0xFE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6A43 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: INC $6944,X
    Mem: 0x6A43 : 0x03
    |}]
;;

let%expect_test "testing ROR ABSOLUTEX (0x7E) carry to bit 7" =
  let cycles = 7 in
  let pgm = [ 0x7E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x03 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: ROR $6944,X
    Mem: 0x6946 : 0x80
    |}]
;;

let%expect_test "testing ROR ABSOLUTEX (0x7E) bit 0 to carry" =
  let cycles = 7 in
  let pgm = [ 0x7E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1003 inst: ROR $6944,X
    Mem: 0x6946 : 0x00
    |}]
;;

let%expect_test "testing ROR ABSOLUTEX (0x7E) Negative Flag" =
  let cycles = 7 in
  let pgm = [ 0x7E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x7F;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizC pc: 0x1003 inst: ROR $6944,X
    Mem: 0x6946 : 0xBF
    |}]
;;

let%expect_test "testing ROR ABSOLUTEX (0x7E) Page Cross" =
  let cycles = 7 in
  let pgm = [ 0x7E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x03 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6A43 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: ROR $6944,X
    Mem: 0x6A43 : 0x80
    |}]
;;

let%expect_test "testing ROL ABSOLUTEX (0x3E) Carry to bit 0" =
  let cycles = 7 in
  let pgm = [ 0x3E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x03 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ROL $6944,X
    Mem: 0x6946 : 0x01
    |}]
;;

let%expect_test "testing ROL ABSOLUTEX (0x3E) bit 7 to carry" =
  let cycles = 7 in
  let pgm = [ 0x3E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x80 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1003 inst: ROL $6944,X
    Mem: 0x6946 : 0x00
    |}]
;;

let%expect_test "testing ROL ABSOLUTEX (0x3E) Negative Flag" =
  let cycles = 7 in
  let pgm = [ 0x3E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x40;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: ROL $6944,X
    Mem: 0x6946 : 0x80
    |}]
;;

let%expect_test "testing ROL ABSOLUTEX (0x3E) Wrap Around" =
  let cycles = 7 in
  let pgm = [ 0x3E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x03 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6A43 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ROL $6944,X
    Mem: 0x6A43 : 0x01
    |}]
;;

let%expect_test "testing LSR ABSOLUTEX (0x5E) Basic" =
  let cycles = 7 in
  let pgm = [ 0x5E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LSR $6944,X
    Mem: 0x6946 : 0x01
    |}]
;;

let%expect_test "testing LSR ABSOLUTEX (0x5E) Shift out" =
  let cycles = 7 in
  let pgm = [ 0x5E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1003 inst: LSR $6944,X
    Mem: 0x6946 : 0x00
    |}]
;;

let%expect_test "testing LSR ABSOLUTEX (0x5E) High bit clear" =
  let cycles = 7 in
  let pgm = [ 0x5E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6946 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LSR $6944,X
    Mem: 0x6946 : 0x40
    |}]
;;

let%expect_test "testing LSR ABSOLUTEX (0x5E) Page Cross" =
  let cycles = 7 in
  let pgm = [ 0x5E; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6A43 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LSR $6944,X
    Mem: 0x6A43 : 0x01
    |}]
;;

let%expect_test "testing ADC ABSOLUTEY (0x79) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x79; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x06 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ADC $6944,Y |}]
;;

let%expect_test "testing ADC ABSOLUTEY (0x79) Incoming carry" =
  let cycles = 4 in
  let pgm = [ 0x79; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x07 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ADC $6944,Y |}]
;;

let%expect_test "testing ADC ABSOLUTEY (0x79) Genrating Carry " =
  let cycles = 4 in
  let pgm = [ 0x79; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1003 inst: ADC $6944,Y |}]
;;

let%expect_test "testing ADC ABSOLUTEY (0x79) Pos+Pos=Neg" =
  let cycles = 4 in
  let pgm = [ 0x79; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFD sr: NV-bdizc pc: 0x1003 inst: ADC $6944,Y |}]
;;

let%expect_test "testing ADC ABSOLUTEY (0x79) Pos+Neg" =
  let cycles = 4 in
  let pgm = [ 0x79; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: ADC $6944,Y |}]
;;

let%expect_test "testing ADC ABSOLUTEY (0x79) Neg+Neg=Pos" =
  let cycles = 4 in
  let pgm = [ 0x79; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1003 inst: ADC $6944,Y |}]
;;

let%expect_test "testing ADC ABSOLUTEY (0x79) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0x79; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x06 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ADC $6944,Y |}]
;;

let%expect_test "testing STA ABSOLUTEY (0x99)" =
  let cycles = 5 in
  let pgm = [ 0x99; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6947 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: STA $6944,Y
    Mem: 0x6947 : 0x01
    |}]
;;

let%expect_test "testing STA ABSOLUTEY (0x99) Cross PAge" =
  let cycles = 5 in
  let pgm = [ 0x99; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x6A43 ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: STA $6944,Y
    Mem: 0x6A43 : 0x01
    |}]
;;

let%expect_test "testing ORA ABSOLUTEY (0x19) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x19; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ORA $6944,Y |}]
;;

let%expect_test "testing ORA ABSOLUTEY (0x19) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0x19; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x84 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: ORA $6944,Y |}]
;;

let%expect_test "testing ORA ABSOLUTEY (0x19) zero " =
  let cycles = 4 in
  let pgm = [ 0x19; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x00; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: ORA $6944,Y |}]
;;

let%expect_test "testing ORA ABSOLUTEY (0x19) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0x19; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x05 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: ORA $6944,Y |}]
;;

let%expect_test "testing AND ABSOLUTEY (0x39) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x39; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: AND $6944,Y |}]
;;

let%expect_test "testing AND ABSOLUTEY (0x39) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0x39; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x81; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: AND $6944,Y |}]
;;

let%expect_test "testing AND ABSOLUTEY (0x39) zero " =
  let cycles = 4 in
  let pgm = [ 0x39; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: AND $6944,Y |}]
;;

let%expect_test "testing AND ABSOLUTEY (0x39) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0x39; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: AND $6944,Y |}]
;;

let%expect_test "testing EOR ABSOLUTEY (0x59) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0x59; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: EOR $6944,Y |}]
;;

let%expect_test "testing EOR ABSOLUTEY (0x59) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0x59; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x85 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: EOR $6944,Y |}]
;;

let%expect_test "testing EOR ABSOLUTEY (0x59) zero " =
  let cycles = 4 in
  let pgm = [ 0x59; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: EOR $6944,Y |}]
;;

let%expect_test "testing EOR ABSOLUTEY (0x59) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0x59; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x05 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: EOR $6944,Y |}]
;;

let%expect_test "testing CMP ABSOLUTEY (0xD9) Equality " =
  let cycles = 4 in
  let pgm = [ 0xD9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x42; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x42 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1003 inst: CMP $6944,Y |}]
;;

let%expect_test "testing CMP ABSOLUTEY (0xD9) Greater than" =
  let cycles = 4 in
  let pgm = [ 0xD9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0xFF; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizC pc: 0x1003 inst: CMP $6944,Y |}]
;;

let%expect_test "testing CMP ABSOLUTEY (0xD9) Less than" =
  let cycles = 4 in
  let pgm = [ 0xD9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x02; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: CMP $6944,Y |}]
;;

let%expect_test "testing CMP ABSOLUTEY (0xD9) PAge Cross" =
  let cycles = 5 in
  let pgm = [ 0xD9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x42; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x42 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdiZC pc: 0x1003 inst: CMP $6944,Y |}]
;;

let%expect_test "testing LDA ABSOLUTEX (0xB9) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0xB9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x04 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LDA $6944,Y |}]
;;

let%expect_test "testing LDA ABSOLITEX (0xB9) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0xB9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x84 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: LDA $6944,Y |}]
;;

let%expect_test "testing LDA ABSOLITEX (0xB9) zero" =
  let cycles = 4 in
  let pgm = [ 0xB9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: LDA $6944,Y |}]
;;

let%expect_test "testing LDA ABSOLITEX (0xB9) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0xB9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x04 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LDA $6944,Y |}]
;;

let%expect_test "testing LDX ABSOLUTEY (0xBE) non-zero positive" =
  let cycles = 4 in
  let pgm = [ 0xBE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x04 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LDX $6944,Y |}]
;;

let%expect_test "testing LDX ABSOLUTEY (0xBE) non-zero negative" =
  let cycles = 4 in
  let pgm = [ 0xBE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x84 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: LDX $6944,Y |}]
;;

let%expect_test "testing LDX ABSOLUTEY (0xBE) zero " =
  let cycles = 4 in
  let pgm = [ 0xBE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x00 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1003 inst: LDX $6944,Y |}]
;;

let%expect_test "testing LDX ABSOLUTEY (0xBE) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0xBE; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x04 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: LDX $6944,Y |}]
;;

let%expect_test "testing SBC ABSOLUTEY (0xF9) No Borrow" =
  let cycles = 4 in
  let pgm = [ 0xF9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x03 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1003 inst: SBC $6944,Y |}]
;;

let%expect_test "testing SBC ABSOLUTEY (0xF9) with borrow" =
  let cycles = 4 in
  let pgm = [ 0xF9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1003 inst: SBC $6944,Y |}]
;;

let%expect_test "testing SBC ABSOLUTEY (0xF9) Underflow" =
  let cycles = 4 in
  let pgm = [ 0xF9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: SBC $6944,Y |}]
;;

let%expect_test "testing SBC ABSOLUTEY (0xF9) Overflow" =
  let cycles = 4 in
  let pgm = [ 0xF9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6947 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1003 inst: SBC $6944,Y |}]
;;

let%expect_test "testing SBC ABSOLUTEY (0xF9) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0xF9; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x03 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizC pc: 0x1003 inst: SBC $6944,Y |}]
;;

let%expect_test "testing SBC ABSOLUTE (0xED) No Borrow" =
  let cycles = 4 in
  let pgm = [ 0xED; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6944 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x03 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1003 inst: SBC $6944 |}]
;;

let%expect_test "testing SBC ABSOLUTE (0xED) with borrow" =
  let cycles = 4 in
  let pgm = [ 0xED; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6944 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1003 inst: SBC $6944 |}]
;;

let%expect_test "testing SBC ABSOLUTE (0xED) Underflow" =
  let cycles = 4 in
  let pgm = [ 0xED; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6944 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: SBC $6944 |}]
;;

let%expect_test "testing SBC ABSOLUTE (0xED) Overflow" =
  let cycles = 4 in
  let pgm = [ 0xED; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6944 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1003 inst: SBC $6944 |}]
;;

let%expect_test "testing SBC ABSOLUTEX (0xFD) No Borrow" =
  let cycles = 4 in
  let pgm = [ 0xFD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x03 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1003 inst: SBC $6944,X |}]
;;

let%expect_test "testing SBC ABSOLUTEX (0xFD) with borrow" =
  let cycles = 4 in
  let pgm = [ 0xFD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1003 inst: SBC $6944,X |}]
;;

let%expect_test "testing SBC ABSOLUTEX (0xFD) Underflow" =
  let cycles = 4 in
  let pgm = [ 0xFD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1003 inst: SBC $6944,X |}]
;;

let%expect_test "testing SBC ABSOLUTEX (0xFD) Overflow" =
  let cycles = 4 in
  let pgm = [ 0xFD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6946 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1003 inst: SBC $6944,X |}]
;;

let%expect_test "testing SBC ABSOLUTEX (0xFD) Page Cross" =
  let cycles = 5 in
  let pgm = [ 0xFD; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0xFF; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x6A43 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x03 x: 0xFF y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1003 inst: SBC $6944,X |}]
;;

let%expect_test "testing SBC Binary IMMEDIATE (0xE9) No Borrow" =
  let cycles = 2 in
  let pgm = [ 0xE9; 0x02 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC #$02 |}]
;;

let%expect_test "testing SBC Binary IMMEDIATE (0xE9) With Borrow" =
  let cycles = 2 in
  let pgm = [ 0xE9; 0x02 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC #$02 |}]
;;

let%expect_test "testing SBC Binary IMMEDIATE (0xE9) Underflow" =
  let cycles = 2 in
  let pgm = [ 0xE9; 0x02 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: SBC #$02 |}]
;;

let%expect_test "testing SBC Binary IMMEDIATE (0xE9) Overflow" =
  let cycles = 2 in
  let pgm = [ 0xE9; 0x01 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1002 inst: SBC #$01 |}]
;;

let%expect_test "testing LDA INDEXEDINDIRECT (0xA1) non-zero positive" =
  let cycles = 6 in
  let pgm = [ 0xA1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x04 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LDA ($44,X) |}]
;;

let%expect_test "testing LDA INDEXEDINDIRECT (0xA1) non-zero negative" =
  let cycles = 6 in
  let pgm = [ 0xA1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x84 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: LDA ($44,X) |}]
;;

let%expect_test "testing LDA INDEXEDINDIRECT (0xA1) zero" =
  let cycles = 6 in
  let pgm = [ 0xA1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: LDA ($44,X) |}]
;;

let%expect_test "testing LDA INDEXEDINDIRECT (0xA1) End of page" =
  let cycles = 6 in
  let pgm = [ 0xA1; 0xFD ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0xFF 0x10;
  Computer.Mem.write computer.mem 0x00 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x04 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LDA ($FD,X) |}]
;;

let%expect_test "testing EOR INDEXEDINDIRECT (0x41) non-zero positive" =
  let cycles = 6 in
  let pgm = [ 0x41; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: EOR ($44,X) |}]
;;

let%expect_test "testing EOR INDEXEDINDIRECT (0x41) non-zero negative" =
  let cycles = 6 in
  let pgm = [ 0x41; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x85 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: EOR ($44,X) |}]
;;

let%expect_test "testing EOR INDEXEDINDIRECT (0x41) zero" =
  let cycles = 6 in
  let pgm = [ 0x41; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: EOR ($44,X) |}]
;;

let%expect_test "testing EOR INDEXEDINDIRECT (0x41) End of page" =
  let cycles = 6 in
  let pgm = [ 0x41; 0xFD ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0xFF 0x10;
  Computer.Mem.write computer.mem 0x00 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: EOR ($FD,X) |}]
;;

let%expect_test "testing AND INDEXEDINDIRECT (0x21) non-zero positive" =
  let cycles = 6 in
  let pgm = [ 0x21; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: AND ($44,X) |}]
;;

let%expect_test "testing AND INDEXEDINDIRECT (0x21) non-zero negative" =
  let cycles = 6 in
  let pgm = [ 0x21; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x81; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: AND ($44,X) |}]
;;

let%expect_test "testing AND INDEXEDINDIRECT (0x21) zero" =
  let cycles = 6 in
  let pgm = [ 0x21; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: AND ($44,X) |}]
;;

let%expect_test "testing AND INDEXEDINDIRECT (0x21) End of page" =
  let cycles = 6 in
  let pgm = [ 0x21; 0xFD ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0xFF 0x10;
  Computer.Mem.write computer.mem 0x00 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: AND ($FD,X) |}]
;;

let%expect_test "testing ORA INDEXEDINDIRECT (0x01) non-zero positive" =
  let cycles = 6 in
  let pgm = [ 0x01; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ORA ($44,X) |}]
;;

let%expect_test "testing ORA INDEXEDINDIRECT (0x01) non-zero negative" =
  let cycles = 6 in
  let pgm = [ 0x01; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x84 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: ORA ($44,X) |}]
;;

let%expect_test "testing ORA INDEXEDINDIRECT (0x01) zero" =
  let cycles = 6 in
  let pgm = [ 0x01; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x00; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: ORA ($44,X) |}]
;;

let%expect_test "testing ORA INDEXEDINDIRECT (0x01) End of page" =
  let cycles = 6 in
  let pgm = [ 0x01; 0xFD ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0xFF 0x10;
  Computer.Mem.write computer.mem 0x00 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ORA ($FD,X) |}]
;;

let%expect_test "testing ADC INDEXEDINDIRECT (0x61) non-zero positive" =
  let cycles = 6 in
  let pgm = [ 0x61; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x06 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ADC ($44,X) |}]
;;

let%expect_test "testing ADC INDEXEDINDIRECT (0x61) Incoming carry" =
  let cycles = 6 in
  let pgm = [ 0x61; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x07 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ADC ($44,X) |}]
;;

let%expect_test "testing ADC INDEXEDINDIRECT (0x61) Generating Carry" =
  let cycles = 6 in
  let pgm = [ 0x61; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: ADC ($44,X) |}]
;;

let%expect_test "testing ADC INDEXEDINDIRECT (0x61) Pos+Pos=Neg" =
  let cycles = 6 in
  let pgm = [ 0x61; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFD sr: NV-bdizc pc: 0x1002 inst: ADC ($44,X) |}]
;;

let%expect_test "testing ADC INDEXEDINDIRECT (0x61) Pos+Neg" =
  let cycles = 6 in
  let pgm = [ 0x61; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: ADC ($44,X) |}]
;;

let%expect_test "testing ADC INDEXEDINDIRECT (0x61) Neg+Neg=Pos" =
  let cycles = 6 in
  let pgm = [ 0x61; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1002 inst: ADC ($44,X) |}]
;;

let%expect_test "testing ADC INDEXEDINDIRECT (0x61) End of Page" =
  let cycles = 6 in
  let pgm = [ 0x61; 0xFD ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0xFF 0x10;
  Computer.Mem.write computer.mem 0x00 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x06 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ADC ($FD,X) |}]
;;

let%expect_test "testing STA INDEXEDINDIRECT (0x81)" =
  let cycles = 6 in
  let pgm = [ 0x81; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0xC010 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: STA ($44,X)
    Mem: 0xC010 : 0x01
    |}]
;;

let%expect_test "testing CMP INDEXEDINDIRECT (0xC1) Equality" =
  let cycles = 6 in
  let pgm = [ 0xC1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x42; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x42 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: CMP ($44,X) |}]
;;

let%expect_test "testing CMP INDEXEDINDIRECT (0xC1) Greater Than" =
  let cycles = 6 in
  let pgm = [ 0xC1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0xFF; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizC pc: 0x1002 inst: CMP ($44,X) |}]
;;

let%expect_test "testing CMP INDEXEDINDIRECT (0xC1) Less Than" =
  let cycles = 6 in
  let pgm = [ 0xC1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x02; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: CMP ($44,X) |}]
;;

let%expect_test "testing CMP INDEXEDINDIRECT (0xC1) End of Page" =
  let cycles = 6 in
  let pgm = [ 0xC1; 0xFD ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x42; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0xFF 0x10;
  Computer.Mem.write computer.mem 0x00 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x42 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: CMP ($FD,X) |}]
;;

let%expect_test "testing SBC INDEXEDINDIRECT (0xE1) No Borrow" =
  let cycles = 6 in
  let pgm = [ 0xE1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC ($44,X) |}]
;;

let%expect_test "testing SBC INDEXEDINDIRECT (0xE1) With  Borrow" =
  let cycles = 6 in
  let pgm = [ 0xE1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC ($44,X) |}]
;;

let%expect_test "testing SBC INDEXEDINDIRECT (0xE1) Underflow" =
  let cycles = 6 in
  let pgm = [ 0xE1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: SBC ($44,X) |}]
;;

let%expect_test "testing SBC INDEXEDINDIRECT (0xE1) Overflow" =
  let cycles = 6 in
  let pgm = [ 0xE1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x46 0x10;
  Computer.Mem.write computer.mem 0x47 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1002 inst: SBC ($44,X) |}]
;;

let%expect_test "testing SBC INDEXEDINDIRECT (0xE1) End of Page" =
  let cycles = 6 in
  let pgm = [ 0xE1; 0xFD ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0xFF 0x10;
  Computer.Mem.write computer.mem 0x00 0xC0;
  Computer.Mem.write computer.mem 0xC010 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC ($FD,X) |}]
;;

let%expect_test "testing LDA INDIRECTINDEXED (0xB1) non-zero positive" =
  let cycles = 5 in
  let pgm = [ 0xB1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x04 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LDA ($44),Y |}]
;;

let%expect_test "testing LDA INDIRECTINDEXED (0xB1) Page Cross" =
  let cycles = 6 in
  let pgm = [ 0xB1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC10F 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x04 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: LDA ($44),Y |}]
;;

let%expect_test "testing LDA INDIRECTINDEXED (0xB1) non-zero negative" =
  let cycles = 5 in
  let pgm = [ 0xB1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x84 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: LDA ($44),Y |}]
;;

let%expect_test "testing LDA INDIRECTINDEXED (0xB1) zero" =
  let cycles = 5 in
  let pgm = [ 0xB1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: LDA ($44),Y |}]
;;

let%expect_test "testing EOR INDIRECTINDEXED (0x51) non-zero positive" =
  let cycles = 5 in
  let pgm = [ 0x51; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: EOR ($44),Y |}]
;;

let%expect_test "testing EOR INDIRECTINDEXED (0x51) Page Cross" =
  let cycles = 6 in
  let pgm = [ 0x51; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC10F 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: EOR ($44),Y |}]
;;

let%expect_test "testing EOR INDIRECTINDEXED (0x51) non-zero negative" =
  let cycles = 5 in
  let pgm = [ 0x51; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x85 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: EOR ($44),Y |}]
;;

let%expect_test "testing EOR INDIRECTINDEXED (0x51) zero" =
  let cycles = 5 in
  let pgm = [ 0x51; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: EOR ($44),Y |}]
;;

let%expect_test "testing AND INDIRECTINDEXED (0x31) non-zero positive" =
  let cycles = 5 in
  let pgm = [ 0x31; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: AND ($44),Y |}]
;;

let%expect_test "testing AND INDIRECTINDEXED (0x31) page cross" =
  let cycles = 6 in
  let pgm = [ 0x31; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC10F 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: AND ($44),Y |}]
;;

let%expect_test "testing AND INDIRECTINDEXED (0x31) non-zero negative" =
  let cycles = 5 in
  let pgm = [ 0x31; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x81; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x84;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: AND ($44),Y |}]
;;

let%expect_test "testing AND INDEXEDINDIRECT (0x31) zero" =
  let cycles = 5 in
  let pgm = [ 0x31; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: AND ($44),Y |}]
;;

let%expect_test "testing ORA INDIRECTINDEXED (0x11) non-zero positive" =
  let cycles = 5 in
  let pgm = [ 0x11; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ORA ($44),Y |}]
;;

let%expect_test "testing ORA INDIRECTINDEXED (0x11) page cross" =
  let cycles = 6 in
  let pgm = [ 0x11; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC10F 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x05 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ORA ($44),Y |}]
;;

let%expect_test "testing ORA INDIRECTINDEXED (0x11) non-zero negative" =
  let cycles = 5 in
  let pgm = [ 0x11; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x04;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x84 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: ORA ($44),Y |}]
;;

let%expect_test "testing ORA INDIRECTINDEXED (0x11) zero" =
  let cycles = 5 in
  let pgm = [ 0x11; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x00; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x00;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: ORA ($44),Y |}]
;;

let%expect_test "testing ADC INDIRECTINDEXED (0x71) non-zero positive" =
  let cycles = 5 in
  let pgm = [ 0x71; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x06 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ADC ($44),Y |}]
;;

let%expect_test "testing ADC INDIRECTINDEXED (0x71) page cross" =
  let cycles = 6 in
  let pgm = [ 0x71; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC10F 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x06 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ADC ($44),Y |}]
;;

let%expect_test "testing ADC INDIRECTINDEXED (0x71) Incoming carry" =
  let cycles = 5 in
  let pgm = [ 0x71; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x05;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x07 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: ADC ($44),Y |}]
;;

let%expect_test "testing ADC INDIRECTINDEXED (0x71) Generating Carry" =
  let cycles = 5 in
  let pgm = [ 0x71; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x00 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: ADC ($44),Y |}]
;;

let%expect_test "testing ADC INDIRECTINDEXED (0x71) Pos+Pos=Neg" =
  let cycles = 5 in
  let pgm = [ 0x71; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x80 x: 0x02 y: 0x03 sp: 0xFD sr: NV-bdizc pc: 0x1002 inst: ADC ($44),Y |}]
;;

let%expect_test "testing ADC INDIRECTINDEXED (0x71) Pos+Neg" =
  let cycles = 5 in
  let pgm = [ 0x71; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x7F; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: ADC ($44),Y |}]
;;

let%expect_test "testing ADC INDIRECTINDEXED (0x71) Neg+Neg=Pos" =
  let cycles = 5 in
  let pgm = [ 0x71; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0xFF;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1002 inst: ADC ($44),Y |}]
;;

let%expect_test "testing STA INDIRECTINDEXED (0x91)" =
  let cycles = 6 in
  let pgm = [ 0x91; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0xC013 ];
  [%expect
    {|
    ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: STA ($44),Y
    Mem: 0xC013 : 0x01
    |}]
;;

let%expect_test "testing CMP INDIRECTINDEXED (0xD1) Equality" =
  let cycles = 5 in
  let pgm = [ 0xD1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x42; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x42 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: CMP ($44),Y |}]
;;

let%expect_test "testing CMP INDIRECTINDEXED (0xD1) page cross" =
  let cycles = 6 in
  let pgm = [ 0xD1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x42; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC10F 0x42;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x42 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdiZC pc: 0x1002 inst: CMP ($44),Y |}]
;;

let%expect_test "testing CMP INDIRECTINDEXED (0xD1) Greater Than" =
  let cycles = 5 in
  let pgm = [ 0xD1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0xFF; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizC pc: 0x1002 inst: CMP ($44),Y |}]
;;

let%expect_test "testing CMP INDIRECTINDEXED (0xD1) Less Than" =
  let cycles = 5 in
  let pgm = [ 0xD1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x02; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x03;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: CMP ($44),Y |}]
;;

let%expect_test "testing SBC INDIRECTINDEXED (0xF1) No Borrow" =
  let cycles = 5 in
  let pgm = [ 0xF1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC ($44),Y |}]
;;

let%expect_test "testing SBC INDIRECTINDEXED (0xF1) Page Cross" =
  let cycles = 6 in
  let pgm = [ 0xF1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0xFF; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC10F 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x03 x: 0x02 y: 0xFF sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC ($44),Y |}]
;;

let%expect_test "testing SBC INDIRECTINDEXED (0xF1) With  Borrow" =
  let cycles = 5 in
  let pgm = [ 0xF1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x05; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x02 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: SBC ($44),Y |}]
;;

let%expect_test "testing SBC INDIRECTINDEXED (0xF1) Underflow" =
  let cycles = 5 in
  let pgm = [ 0xF1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x02;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0xFF x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: SBC ($44),Y |}]
;;

let%expect_test "testing SBC INDIRECTINDEXED (0xF1) Overflow" =
  let cycles = 5 in
  let pgm = [ 0xF1; 0x44 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x80; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x44 0x10;
  Computer.Mem.write computer.mem 0x45 0xC0;
  Computer.Mem.write computer.mem 0xC013 0x01;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x7F x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x1002 inst: SBC ($44),Y |}]
;;

let%expect_test "testing BCC RELATIVE (0x90) branch not taken" =
  let cycles = 2 in
  let pgm = [ 0x90; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: BCC $03 |}]
;;

let%expect_test "testing BCC RELATIVE (0x90) branch taken same page pos" =
  let cycles = 3 in
  let pgm = [ 0x90; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1005 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1005 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1005 inst: BCC $03 |}]
;;

let%expect_test "testing BCC RELATIVE (0x90) branch taken same page neg" =
  let cycles = 3 in
  let pgm = [ 0x90; 0xF0 ] in
  let computer = init_test_computer 0x1010 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: BCC $F0 |}]
;;

let%expect_test "testing BCC RELATIVE (0x90) branch taken pos page cross" =
  let cycles = 4 in
  let pgm = [ 0x90; 0x05 ] in
  let computer = init_test_computer 0x10FE pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1105 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1105 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1105 inst: BCC $05 |}]
;;

let%expect_test "testing BCC RELATIVE (0x90) branch taken neg page cross" =
  let cycles = 4 in
  let pgm = [ 0x90; 0xFA ] in
  let computer = init_test_computer 0x1001 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x0FFD db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x0FFD data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x0FFD inst: BCC $FA |}]
;;

let%expect_test "testing BCS RELATIVE (0xB0) branch not taken" =
  let cycles = 2 in
  let pgm = [ 0xB0; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: BCS $03 |}]
;;

let%expect_test "testing BCS RELATIVE (0xB0) branch taken same page pos" =
  let cycles = 3 in
  let pgm = [ 0xB0; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1005 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1005 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1005 inst: BCS $03 |}]
;;

let%expect_test "testing BCS RELATIVE (0xB0) branch taken same page neg" =
  let cycles = 3 in
  let pgm = [ 0xB0; 0xF0 ] in
  let computer = init_test_computer 0x1010 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1002 inst: BCS $F0 |}]
;;

let%expect_test "testing BCS RELATIVE (0xB0) branch taken pos page cross" =
  let cycles = 4 in
  let pgm = [ 0xB0; 0x05 ] in
  let computer = init_test_computer 0x10FE pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1105 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1105 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x1105 inst: BCS $05 |}]
;;

let%expect_test "testing BCS RELATIVE (0xB0) branch taken neg page cross" =
  let cycles = 4 in
  let pgm = [ 0xB0; 0xFA ] in
  let computer = init_test_computer 0x1001 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x01 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x0FFD db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x0FFD data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizC pc: 0x0FFD inst: BCS $FA |}]
;;

let%expect_test "testing BNE RELATIVE (0xD0) branch not taken" =
  let cycles = 2 in
  let pgm = [ 0xD0; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x02 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: BNE $03 |}]
;;

let%expect_test "testing BNE RELATIVE (0xD0) branch taken same page pos" =
  let cycles = 3 in
  let pgm = [ 0xD0; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1005 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1005 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1005 inst: BNE $03 |}]
;;

let%expect_test "testing BNE RELATIVE (0xD0) branch taken same page neg" =
  let cycles = 3 in
  let pgm = [ 0xD0; 0xF0 ] in
  let computer = init_test_computer 0x1010 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: BNE $F0 |}]
;;

let%expect_test "testing BNE RELATIVE (0xD0) branch taken pos page cross" =
  let cycles = 4 in
  let pgm = [ 0xD0; 0x05 ] in
  let computer = init_test_computer 0x10FE pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1105 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1105 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1105 inst: BNE $05 |}]
;;

let%expect_test "testing BNE RELATIVE (0xD0) branch taken neg page cross" =
  let cycles = 4 in
  let pgm = [ 0xD0; 0xFA ] in
  let computer = init_test_computer 0x1001 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x0FFD db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x0FFD data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x0FFD inst: BNE $FA |}]
;;

let%expect_test "testing BEQ RELATIVE (0xF0) branch not taken" =
  let cycles = 2 in
  let pgm = [ 0xF0; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: BEQ $03 |}]
;;

let%expect_test "testing BEQ RELATIVE (0xF0) branch taken same page pos" =
  let cycles = 3 in
  let pgm = [ 0xF0; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x02 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1005 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1005 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1005 inst: BEQ $03 |}]
;;

let%expect_test "testing BEQ RELATIVE (0xF0) branch taken same page neg" =
  let cycles = 3 in
  let pgm = [ 0xF0; 0xF0 ] in
  let computer = init_test_computer 0x1010 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x02 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1002 inst: BEQ $F0 |}]
;;

let%expect_test "testing BEQ RELATIVE (0xF0) branch taken pos page cross" =
  let cycles = 4 in
  let pgm = [ 0xF0; 0x05 ] in
  let computer = init_test_computer 0x10FE pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x02 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1105 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1105 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x1105 inst: BEQ $05 |}]
;;

let%expect_test "testing BEQ RELATIVE (0xF0) branch taken neg page cross" =
  let cycles = 4 in
  let pgm = [ 0xF0; 0xFA ] in
  let computer = init_test_computer 0x1001 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x02 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x0FFD db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x0FFD data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdiZc pc: 0x0FFD inst: BEQ $FA |}]
;;

let%expect_test "testing BPL RELATIVE (0x10) branch not taken" =
  let cycles = 2 in
  let pgm = [ 0x10; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x80 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: BPL $03 |}]
;;

let%expect_test "testing BPL RELATIVE (0x10) branch taken same page pos" =
  let cycles = 3 in
  let pgm = [ 0x10; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1005 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1005 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1005 inst: BPL $03 |}]
;;

let%expect_test "testing BPL RELATIVE (0x10) branch taken same page neg" =
  let cycles = 3 in
  let pgm = [ 0x10; 0xF0 ] in
  let computer = init_test_computer 0x1010 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: BPL $F0 |}]
;;

let%expect_test "testing BPL RELATIVE (0x10) branch taken pos page cross" =
  let cycles = 4 in
  let pgm = [ 0x10; 0x05 ] in
  let computer = init_test_computer 0x10FE pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1105 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1105 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1105 inst: BPL $05 |}]
;;

let%expect_test "testing BPL RELATIVE (0x10) branch taken neg page cross" =
  let cycles = 4 in
  let pgm = [ 0x10; 0xFA ] in
  let computer = init_test_computer 0x1001 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x0FFD db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x0FFD data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x0FFD inst: BPL $FA |}]
;;

let%expect_test "testing BMI RELATIVE (0x30) branch not taken" =
  let cycles = 2 in
  let pgm = [ 0x30; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: BMI $03 |}]
;;

let%expect_test "testing BMI RELATIVE (0x30) branch taken same page pos" =
  let cycles = 3 in
  let pgm = [ 0x30; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x80 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1005 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1005 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1005 inst: BMI $03 |}]
;;

let%expect_test "testing BMI RELATIVE (0x30) branch taken same page neg" =
  let cycles = 3 in
  let pgm = [ 0x30; 0xF0 ] in
  let computer = init_test_computer 0x1010 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x80 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1002 inst: BMI $F0 |}]
;;

let%expect_test "testing BMI RELATIVE (0x30) branch taken pos page cross" =
  let cycles = 4 in
  let pgm = [ 0x30; 0x05 ] in
  let computer = init_test_computer 0x10FE pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x80 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1105 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1105 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x1105 inst: BMI $05 |}]
;;

let%expect_test "testing BMI RELATIVE (0x30) branch taken neg page cross" =
  let cycles = 4 in
  let pgm = [ 0x30; 0xFA ] in
  let computer = init_test_computer 0x1001 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x80 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x0FFD db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x0FFD data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: Nv-bdizc pc: 0x0FFD inst: BMI $FA |}]
;;

let%expect_test "testing BVC RELATIVE (0x50) branch not taken" =
  let cycles = 2 in
  let pgm = [ 0x50; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x40 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizc pc: 0x1002 inst: BVC $03 |}]
;;

let%expect_test "testing BVC RELATIVE (0x50) branch taken same page pos" =
  let cycles = 3 in
  let pgm = [ 0x50; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1005 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1005 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1005 inst: BVC $03 |}]
;;

let%expect_test "testing BVC RELATIVE (0x50) branch taken same page neg" =
  let cycles = 3 in
  let pgm = [ 0x50; 0xF0 ] in
  let computer = init_test_computer 0x1010 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: BVC $F0 |}]
;;

let%expect_test "testing BVC RELATIVE (0x50) branch taken pos page cross" =
  let cycles = 4 in
  let pgm = [ 0x50; 0x05 ] in
  let computer = init_test_computer 0x10FE pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1105 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1105 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1105 inst: BVC $05 |}]
;;

let%expect_test "testing BVC RELATIVE (0x50) branch taken neg page cross" =
  let cycles = 4 in
  let pgm = [ 0x50; 0xFA ] in
  let computer = init_test_computer 0x1001 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x0FFD db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x0FFD data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x0FFD inst: BVC $FA |}]
;;

let%expect_test "testing BVS RELATIVE (0x70) branch not taken" =
  let cycles = 2 in
  let pgm = [ 0x70; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1002 inst: BVS $03 |}]
;;

let%expect_test "testing BVS RELATIVE (0x70) branch taken same page pos" =
  let cycles = 3 in
  let pgm = [ 0x70; 0x03 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x40 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1005 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1005 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizc pc: 0x1005 inst: BVS $03 |}]
;;

let%expect_test "testing BVS RELATIVE (0x70) branch taken same page neg" =
  let cycles = 3 in
  let pgm = [ 0x70; 0xF0 ] in
  let computer = init_test_computer 0x1010 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x40 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizc pc: 0x1002 inst: BVS $F0 |}]
;;

let%expect_test "testing BVS RELATIVE (0x70) branch taken pos page cross" =
  let cycles = 4 in
  let pgm = [ 0x70; 0x05 ] in
  let computer = init_test_computer 0x10FE pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x40 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x1105 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1105 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizc pc: 0x1105 inst: BVS $05 |}]
;;

let%expect_test "testing BVS RELATIVE (0x70) branch taken neg page cross" =
  let cycles = 4 in
  let pgm = [ 0x70; 0xFA ] in
  let computer = init_test_computer 0x1001 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x40 }
    }
  in
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x0FFD db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x0FFD data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizc pc: 0x0FFD inst: BVS $FA |}]
;;

let%expect_test "testing JSR ABSOLUTE (0x20)" =
  let cycles = 6 in
  let pgm = [ 0x20; 0x69; 0x42 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFD; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x4269 0xEA;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FB; 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0x4269 db: 0xEA phy2: 0 cycle: 1 rw:  true address: 0x4269 data: 0xEA a: 0x01 x: 0x02 y: 0x03 sp: 0xFB sr: nv-bdizc pc: 0x4269 inst: JSR $4269
    Mem: 0x01FB : 0xFF
    Mem: 0x01FC : 0x02
    Mem: 0x01FD : 0x10
    Mem: 0x01FE : 0xFF
    Mem: 0x01FF : 0xFF
    |}]
;;

let%expect_test "testing RTS IMPLIED (0x60)" =
  let cycles = 6 in
  let pgm = [ 0x60 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFB; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x01FB 0xFF;
  Computer.Mem.write computer.mem 0x01FC 0x02;
  Computer.Mem.write computer.mem 0x01FD 0x10;
  Computer.Mem.write computer.mem 0x01FE 0x81;
  Computer.Mem.write computer.mem 0x01FF 0x82;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FB; 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0x1003 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x1003 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdizc pc: 0x1003 inst: RTS
    Mem: 0x01FB : 0xFF
    Mem: 0x01FC : 0x02
    Mem: 0x01FD : 0x10
    Mem: 0x01FE : 0x81
    Mem: 0x01FF : 0x82
    |}]
;;

let%expect_test "testing RTI IMPLIED (0x40)" =
  let cycles = 6 in
  let pgm = [ 0x40 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFA; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x01FB 0b0100_0001;
  Computer.Mem.write computer.mem 0x01FC 0x02;
  Computer.Mem.write computer.mem 0x01FD 0x20;
  Computer.Mem.write computer.mem 0x01FE 0x81;
  Computer.Mem.write computer.mem 0x01FF 0x82;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FB; 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0x2002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x2002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x2002 inst: RTI
    Mem: 0x01FB : 0x41
    Mem: 0x01FC : 0x02
    Mem: 0x01FD : 0x20
    Mem: 0x01FE : 0x81
    Mem: 0x01FF : 0x82
    |}]
;;

let%expect_test "testing RTI IMPLIED (0x40) should clear break flag" =
  let cycles = 6 in
  let pgm = [ 0x40 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFA; sr = 0x00 }
    }
  in
  Computer.Mem.write computer.mem 0x01FB 0b0101_0001;
  Computer.Mem.write computer.mem 0x01FC 0x02;
  Computer.Mem.write computer.mem 0x01FD 0x20;
  Computer.Mem.write computer.mem 0x01FE 0x81;
  Computer.Mem.write computer.mem 0x01FF 0x82;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FB; 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0x2002 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x2002 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nV-bdizC pc: 0x2002 inst: RTI
    Mem: 0x01FB : 0x51
    Mem: 0x01FC : 0x02
    Mem: 0x01FD : 0x20
    Mem: 0x01FE : 0x81
    Mem: 0x01FF : 0x82
    |}]
;;

let%expect_test "testing JMP INDIRECT Normal (0x6C)" =
  let cycles = 5 in
  (* JMP $0x4469 *)
  let pgm = [ 0x6C; 0x44; 0x69 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sr = 0x00 } }
  in
  Computer.Mem.write computer.mem 0x6944 0xC4;
  Computer.Mem.write computer.mem 0x6945 0x80;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  [%expect
    {| ab: 0x80C4 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0x80C4 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFF sr: nv-bdizc pc: 0x80C4 inst: JMP ($6944) |}]
;;

let%expect_test "testing BRK IMPLIED (0x00)" =
  let cycles = 7 in
  let pgm = [ 0x00 ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu = { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFE; sr = 0x01 }
    }
  in
  Computer.Mem.write computer.mem 0x01FB 0x85;
  Computer.Mem.write computer.mem 0x01FC 0x84;
  Computer.Mem.write computer.mem 0x01FD 0x83;
  Computer.Mem.write computer.mem 0x01FE 0x82;
  Computer.Mem.write computer.mem 0x01FF 0x81;
  Computer.Mem.write computer.mem 0xFFFE 0x10;
  Computer.Mem.write computer.mem 0xFFFF 0xC0;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FB; 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0xC010 db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0xC010 data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFB sr: nv-BdIzC pc: 0xC010 inst: BRK
    Mem: 0x01FB : 0x85
    Mem: 0x01FC : 0x31
    Mem: 0x01FD : 0x02
    Mem: 0x01FE : 0x10
    Mem: 0x01FF : 0x81
    |}]
;;

let%expect_test "testing IRQ masked" =
  let cycles = 2 in
  let pgm = [ 0xEA; 0xEA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu =
        { computer.cpu with
          irq = true
        ; a = 0x01
        ; x = 0x02
        ; y = 0x03
        ; sp = 0xFE
        ; sr = 0b0000_0100
        }
    }
  in
  Computer.Mem.write computer.mem 0x01FB 0x85;
  Computer.Mem.write computer.mem 0x01FC 0x84;
  Computer.Mem.write computer.mem 0x01FD 0x83;
  Computer.Mem.write computer.mem 0x01FE 0x82;
  Computer.Mem.write computer.mem 0x01FF 0x81;
  Computer.Mem.write computer.mem 0xFFFA 0xFA;
  Computer.Mem.write computer.mem 0xFFFB 0xC0;
  Computer.Mem.write computer.mem 0xFFFC 0xFC;
  Computer.Mem.write computer.mem 0xFFFD 0xC0;
  Computer.Mem.write computer.mem 0xFFFE 0xFE;
  Computer.Mem.write computer.mem 0xFFFF 0xC0;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FB; 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0x1001 db: 0xEA phy2: 0 cycle: 1 rw:  true address: 0x1001 data: 0xEA a: 0x01 x: 0x02 y: 0x03 sp: 0xFE sr: nv-bdIzc pc: 0x1001 inst: NOP
    Mem: 0x01FB : 0x85
    Mem: 0x01FC : 0x84
    Mem: 0x01FD : 0x83
    Mem: 0x01FE : 0x82
    Mem: 0x01FF : 0x81
    |}]
;;

let%expect_test "testing IRQ unmasked" =
  let cycles = 9 in
  let pgm = [ 0xEA; 0xEA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu =
        { computer.cpu with a = 0x01; x = 0x02; y = 0x03; sp = 0xFE; sr = 0b0000_0000 }
    ; cia1 = { computer.cia1 with irqb = false }
    }
  in
  Computer.Mem.write computer.mem 0x01FB 0x85;
  Computer.Mem.write computer.mem 0x01FC 0x84;
  Computer.Mem.write computer.mem 0x01FD 0x83;
  Computer.Mem.write computer.mem 0x01FE 0x82;
  Computer.Mem.write computer.mem 0x01FF 0x81;
  (* NMI *)
  Computer.Mem.write computer.mem 0xFFFA 0xFA;
  Computer.Mem.write computer.mem 0xFFFB 0xC0;
  (* RESET *)
  Computer.Mem.write computer.mem 0xFFFC 0xFC;
  Computer.Mem.write computer.mem 0xFFFD 0xC0;
  (* IRQ and BRK *)
  Computer.Mem.write computer.mem 0xFFFE 0xFE;
  Computer.Mem.write computer.mem 0xFFFF 0xC0;
  let executions = execute_cycles cycles computer in
  (* dump_executions executions; *)
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FB; 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0xC0FE db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0xC0FE data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFB sr: nv-bdIzc pc: 0xC0FE inst: BRK
    Mem: 0x01FB : 0x85
    Mem: 0x01FC : 0x04
    Mem: 0x01FD : 0x00
    Mem: 0x01FE : 0x10
    Mem: 0x01FF : 0x81
    |}]
;;

let%expect_test "testing NMI unmasked" =
  let cycles = 10 in
  let pgm = [ 0xEA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu =
        { computer.cpu with
          nmi = true
        ; a = 0x01
        ; x = 0x02
        ; y = 0x03
        ; sp = 0xFE
        ; sr = 0b0000_0000
        }
    }
  in
  Computer.Mem.write computer.mem 0x01FB 0x85;
  Computer.Mem.write computer.mem 0x01FC 0x84;
  Computer.Mem.write computer.mem 0x01FD 0x83;
  Computer.Mem.write computer.mem 0x01FE 0x82;
  Computer.Mem.write computer.mem 0x01FF 0x81;
  (* NMI *)
  Computer.Mem.write computer.mem 0xFFFA 0xFA;
  Computer.Mem.write computer.mem 0xFFFB 0xC0;
  (* RESET *)
  Computer.Mem.write computer.mem 0xFFFC 0xFC;
  Computer.Mem.write computer.mem 0xFFFD 0xC0;
  (* IRQ and BRK *)
  Computer.Mem.write computer.mem 0xFFFE 0xFE;
  Computer.Mem.write computer.mem 0xFFFF 0xC0;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FB; 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0xC0FA db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0xC0FA data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFB sr: nv-bdizc pc: 0xC0FA inst: BRK
    Mem: 0x01FB : 0x85
    Mem: 0x01FC : 0x00
    Mem: 0x01FD : 0x02
    Mem: 0x01FE : 0x10
    Mem: 0x01FF : 0x81
    |}]
;;

let%expect_test "testing NMI masked" =
  let cycles = 10 in
  let pgm = [ 0xEA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu =
        { computer.cpu with
          nmi = true
        ; a = 0x01
        ; x = 0x02
        ; y = 0x03
        ; sp = 0xFE
        ; sr = 0b0000_0100
        }
    }
  in
  Computer.Mem.write computer.mem 0x01FB 0x85;
  Computer.Mem.write computer.mem 0x01FC 0x84;
  Computer.Mem.write computer.mem 0x01FD 0x83;
  Computer.Mem.write computer.mem 0x01FE 0x82;
  Computer.Mem.write computer.mem 0x01FF 0x81;
  (* NMI *)
  Computer.Mem.write computer.mem 0xFFFA 0xFA;
  Computer.Mem.write computer.mem 0xFFFB 0xC0;
  (* RESET *)
  Computer.Mem.write computer.mem 0xFFFC 0xFC;
  Computer.Mem.write computer.mem 0xFFFD 0xC0;
  (* IRQ and BRK *)
  Computer.Mem.write computer.mem 0xFFFE 0xFE;
  Computer.Mem.write computer.mem 0xFFFF 0xC0;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FB; 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0xC0FA db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0xC0FA data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFB sr: nv-bdIzc pc: 0xC0FA inst: BRK
    Mem: 0x01FB : 0x85
    Mem: 0x01FC : 0x04
    Mem: 0x01FD : 0x02
    Mem: 0x01FE : 0x10
    Mem: 0x01FF : 0x81
    |}]
;;

let%expect_test "testing RESET unmasked" =
  let cycles = 10 in
  let pgm = [ 0xEA ] in
  let computer = init_test_computer 0x1000 pgm in
  let computer =
    { computer with
      cpu =
        { computer.cpu with
          reset = true
        ; a = 0x01
        ; x = 0x02
        ; y = 0x03
        ; sp = 0x00
        ; sr = 0b0000_0000
        }
    }
  in
  Computer.Mem.write computer.mem 0x01FB 0x85;
  Computer.Mem.write computer.mem 0x01FC 0x84;
  Computer.Mem.write computer.mem 0x01FD 0x83;
  Computer.Mem.write computer.mem 0x01FE 0x82;
  Computer.Mem.write computer.mem 0x01FF 0x81;
  Computer.Mem.write computer.mem 0xFFFA 0xFA;
  Computer.Mem.write computer.mem 0xFFFB 0xC0;
  Computer.Mem.write computer.mem 0xFFFC 0xFC;
  Computer.Mem.write computer.mem 0xFFFD 0xC0;
  Computer.Mem.write computer.mem 0xFFFE 0xFE;
  Computer.Mem.write computer.mem 0xFFFF 0xC0;
  let executions = execute_cycles cycles computer in
  dump_last_execution executions;
  dump_last_execution_mem executions [ 0x1FB; 0x1FC; 0x1FD; 0x1FE; 0x1FF ];
  [%expect
    {|
    ab: 0xC0FC db: 0xFF phy2: 0 cycle: 1 rw:  true address: 0xC0FC data: 0xFF a: 0x01 x: 0x02 y: 0x03 sp: 0xFD sr: nv-bdIzc pc: 0xC0FC inst: BRK
    Mem: 0x01FB : 0x85
    Mem: 0x01FC : 0x84
    Mem: 0x01FD : 0x83
    Mem: 0x01FE : 0x82
    Mem: 0x01FF : 0x81
    |}]
;;

let%expect_test "testing PLA address decoding" =
  let show ?(ba = true) label cpuaddr vicaddr aec rw ncas ioport nexrom ngame =
    let target =
      match Computer.pla ~cpuaddr ~vicaddr ~aec ~rw ~ba ~ncas ~ioport ~nexrom ~ngame with
      | Basic -> "BASIC"
      | Kernal -> "KERNAL"
      | Charom -> "CHAROM"
      | Io { write = false } -> "IO"
      | Io { write = true } -> "IO,GRW"
      | Roml -> "ROML"
      | Romh -> "ROMH"
      | Ram -> "CASRAM"
      | Open_bus -> "NONE"
    in
    printf "%-28s -> %s\n" label target
  in
  (* Default boot ($37 = 0b111, no cart) *)
  show "CPU R $0400 $37" 0x0400 0x0000 true true false 0x37 true true;
  show "CPU R $A000 $37" 0xA000 0x0000 true true false 0x37 true true;
  show "CPU W $A000 $37" 0xA000 0x0000 true false false 0x37 true true;
  show "CPU R $D000 $37" 0xD000 0x0000 true true false 0x37 true true;
  show "CPU W $D000 $37" 0xD000 0x0000 true false false 0x37 true true;
  show "CPU R $E000 $37" 0xE000 0x0000 true true false 0x37 true true;
  show "CPU W $E000 $37" 0xE000 0x0000 true false false 0x37 true true;
  (* Char ROM ($33 = 0b011) and All-RAM ($30 = 0b000) *)
  show "CPU R $D000 $33" 0xD000 0x0000 true true false 0x33 true true;
  show "CPU W $D000 $33" 0xD000 0x0000 true false false 0x33 true true;
  show "CPU R $D000 $31" 0xD000 0x0000 true true false 0x31 true true;
  show "CPU R $A000 $30" 0xA000 0x0000 true true false 0x30 true true;
  show "CPU R $D000 $30" 0xD000 0x0000 true true false 0x30 true true;
  show "CPU R $E000 $30" 0xE000 0x0000 true true false 0x30 true true;
  (* /CAS inactive *)
  show "CPU R $0400 ncas=1" 0x0400 0x0000 true true true 0x37 true true;
  (* VIC-II cycles (no cart) *)
  show "VIC R $0400 bank0" 0xA000 0x0400 false true false 0x37 true true;
  show "VIC R $1000 bank0" 0xA000 0x1000 false true false 0x37 true true;
  show "VIC R $5000 bank1" 0xA000 0x5000 false true false 0x37 true true;
  show "VIC R $9000 bank2" 0xA000 0x9000 false true false 0x37 true true;
  show "VIC R $D000 bank3" 0xA000 0xD000 false true false 0x37 true true;
  (* 8KB cart (nexrom=false, ngame=true) *)
  show "8K  R $8000 $37" 0x8000 0x0000 true true false 0x37 false true;
  show "8K  R $A000 $37" 0xA000 0x0000 true true false 0x37 false true;
  (* 16KB cart (nexrom=false, ngame=false) *)
  show "16K R $8000 $37" 0x8000 0x0000 true true false 0x37 false false;
  show "16K R $A000 $37" 0xA000 0x0000 true true false 0x37 false false;
  show "16K R $E000 $37" 0xE000 0x0000 true true false 0x37 false false;
  show "16K R $D000 $31" 0xD000 0x0000 true true false 0x31 false false;
  show "16K R $D000 $35" 0xD000 0x0000 true true false 0x35 false false;
  (* Ultimax (nexrom=true, ngame=false) *)
  show "ULT R $0400 $30" 0x0400 0x0000 true true false 0x30 true false;
  show "ULT R $1000 $30" 0x1000 0x0000 true true false 0x30 true false;
  show "ULT R $8000 $30" 0x8000 0x0000 true true false 0x30 true false;
  show "ULT W $8000 $30" 0x8000 0x0000 true false false 0x30 true false;
  show "ULT R $D000 $30" 0xD000 0x0000 true true false 0x30 true false;
  show "ULT R $E000 $30" 0xE000 0x0000 true true false 0x30 true false;
  show "ULT VIC $1000" 0x0000 0x1000 false true false 0x30 true false;
  show "ULT VIC $3000" 0x0000 0x3000 false true false 0x30 true false;
  (* BA low (stalled CPU before VIC-II DMA) *)
  show ~ba:false "BA=0 R $D000 $37" 0xD000 0x0000 true true false 0x37 true true;
  show ~ba:false "BA=0 W $D000 $37" 0xD000 0x0000 true false false 0x37 true true;
  show ~ba:false "BA=0 ULT R $D000" 0xD000 0x0000 true true false 0x30 true false;
  show ~ba:false "BA=0 ULT W $D000" 0xD000 0x0000 true false false 0x30 true false;
  [%expect
    {|
    CPU R $0400 $37              -> CASRAM
    CPU R $A000 $37              -> BASIC
    CPU W $A000 $37              -> CASRAM
    CPU R $D000 $37              -> IO
    CPU W $D000 $37              -> IO,GRW
    CPU R $E000 $37              -> KERNAL
    CPU W $E000 $37              -> CASRAM
    CPU R $D000 $33              -> CHAROM
    CPU W $D000 $33              -> CASRAM
    CPU R $D000 $31              -> CHAROM
    CPU R $A000 $30              -> CASRAM
    CPU R $D000 $30              -> CASRAM
    CPU R $E000 $30              -> CASRAM
    CPU R $0400 ncas=1           -> NONE
    VIC R $0400 bank0            -> CASRAM
    VIC R $1000 bank0            -> CHAROM
    VIC R $5000 bank1            -> CASRAM
    VIC R $9000 bank2            -> CHAROM
    VIC R $D000 bank3            -> CASRAM
    8K  R $8000 $37              -> ROML
    8K  R $A000 $37              -> BASIC
    16K R $8000 $37              -> ROML
    16K R $A000 $37              -> ROMH
    16K R $E000 $37              -> KERNAL
    16K R $D000 $31              -> CASRAM
    16K R $D000 $35              -> CASRAM
    ULT R $0400 $30              -> CASRAM
    ULT R $1000 $30              -> NONE
    ULT R $8000 $30              -> ROML
    ULT W $8000 $30              -> NONE
    ULT R $D000 $30              -> IO
    ULT R $E000 $30              -> ROMH
    ULT VIC $1000                -> CASRAM
    ULT VIC $3000                -> ROMH
    BA=0 R $D000 $37             -> CASRAM
    BA=0 W $D000 $37             -> IO,GRW
    BA=0 ULT R $D000             -> NONE
    BA=0 ULT W $D000             -> IO,GRW
    |}]
;;

let%expect_test "testing keyboard matrix scan" =
  let show_scan label keys =
    printf "%s:\n" label;
    for col = 0 to 7 do
      let pra = lnot (1 lsl col) land 0xFF in
      let pa, pb =
        Computer.scan_keyboard ~pra ~ddra:0xFF ~prb:0xFF ~ddrb:0x00 keys
      in
      if pb <> 0xFF || pa <> 0xFF
      then printf "  col %d (PRA=$%02X) -> PA=$%02X PB=$%02X\n" col pra pa pb
    done
  in
  show_scan "no keys" [];
  show_scan "KEY_A" [ Computer.KEY_A ];
  show_scan "KEY_A + KEY_RIGHTSHIFT" [ Computer.KEY_A; Computer.KEY_RIGHTSHIFT ];
  show_scan "KEY_SPACE" [ Computer.KEY_SPACE ];
  (* Reverse scan: DDRB=$FF, DDRA=$00, drive row 2 low with KEY_A held *)
  let pa, pb =
    Computer.scan_keyboard ~pra:0xFF ~ddra:0x00 ~prb:0xFB ~ddrb:0xFF [ Computer.KEY_A ]
  in
  printf "reverse KEY_A (PRB=$FB) -> PA=$%02X PB=$%02X\n" pa pb;
  [%expect
    {|
    no keys:
    KEY_A:
      col 1 (PRA=$FD) -> PA=$FF PB=$FB
    KEY_A + KEY_RIGHTSHIFT:
      col 1 (PRA=$FD) -> PA=$FF PB=$FB
      col 6 (PRA=$BF) -> PA=$FF PB=$EF
    KEY_SPACE:
      col 7 (PRA=$7F) -> PA=$FF PB=$EF
    reverse KEY_A (PRB=$FB) -> PA=$FD PB=$FF
    |}]
;;
