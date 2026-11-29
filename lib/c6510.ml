module Cpu = struct
  type instruction =
    | ADC
    | AND
    | ASL
    | BCC
    | BCS
    | BEQ
    | BIT
    | BMI
    | BNE
    | BPL
    | BRK
    | BVC
    | BVS
    | CLC
    | CLD
    | CLI
    | CLV
    | CMP
    | CPX
    | CPY
    | DEC
    | DEX
    | DEY
    | EOR
    | INC
    | INX
    | INY
    | JMP
    | JSR
    | LDA
    | LDX
    | LDY
    | LSR
    | NOP
    | ORA
    | PHA
    | PHP
    | PLA
    | PLP
    | ROL
    | ROR
    | RTI
    | RTS
    | SBC
    | SEC
    | SED
    | SEI
    | STA
    | STX
    | STY
    | TAX
    | TAY
    | TSX
    | TXA
    | TXS
    | TYA
    | JAM
  [@@warning "-37"]

  type addressingmode =
    | ACCUMULATOR
    | ABSOLUTE
    | ABSOLUTEX
    | ABSOLUTEY
    | IMMEDIATE
    | IMPLIED
    | INDIRECT
    | INDEXEDINDIRECT (* X-Indexed, indirect*)
    | INDIRECTINDEXED (* Indirect , Y-Indexed*)
    | RELATIVE
    | ZEROPAGE
    | ZEROPAGEX
    | ZEROPAGEY
    | ILLEGAL

  type decoded_instruction =
    { inst : instruction
    ; mode : addressingmode
    ; bytes : int
    ; cycles : int
    ; opcode : int
    }
  [@@warning "-69"]
  (* [@@deriving sexp] *)

  type chip =
    { (* Pins *)
      rdy : bool (* Ready *)
    ; irq : bool (* IRQ - Inverted *)
    ; nmi : bool (* Non Maskable Interrrupt - Inverted *)
    ; phy1 : bool (* phy1 , IN*)
    ; phy2 : bool (* phy2 , OUT*)
    ; aec : bool (* Address Enable Control *)
    ; rw : bool (* R/W Read/Write *)
    ; reset : bool (* Reset - Inverted *)
    ; address : int (* Pins A0 to A15 *)
    ; data : int (* Pins DB0 to DB7 *)
    ; ioport : int (* Pins P0 to  P7 *)
    ; a : int (* A register *)
    ; x : int (* X register *)
    ; y : int (* Y register *)
    ; sr : int (* Status register *)
    ; pc : int (* Program counter *)
    ; sp : int (* Stack pointer *)
    ; ir : decoded_instruction
    ; cycle : int (* Internal PC High and PC Low*)
    ; pcl : int
    ; pch : int
      (* Internal instruction cycle count *)
      (* Internal instruction register TODO: Should it be directly teh decoded instruction *)
    }
  [@@warning "-69"]

  let instruction_to_string = function
    | ADC -> "ADC"
    | AND -> "AND"
    | ASL -> "ASL"
    | BCC -> "BCC"
    | BCS -> "BCS"
    | BEQ -> "BEQ"
    | BIT -> "BIT"
    | BMI -> "BMI"
    | BNE -> "BNE"
    | BPL -> "BPL"
    | BRK -> "BRK"
    | BVC -> "BVC"
    | BVS -> "BVS"
    | CLC -> "CLC"
    | CLD -> "CLD"
    | CLI -> "CLI"
    | CLV -> "CLV"
    | CMP -> "CMP"
    | CPX -> "CPX"
    | CPY -> "CPY"
    | DEC -> "DEC"
    | DEX -> "DEX"
    | DEY -> "DEY"
    | EOR -> "EOR"
    | INC -> "INC"
    | INX -> "INX"
    | INY -> "INY"
    | JMP -> "JMP"
    | JSR -> "JSR"
    | LDA -> "LDA"
    | LDX -> "LDX"
    | LDY -> "LDY"
    | LSR -> "LSR"
    | NOP -> "NOP"
    | ORA -> "ORA"
    | PHA -> "PHA"
    | PHP -> "PHP"
    | PLA -> "PLA"
    | PLP -> "PLP"
    | ROL -> "ROL"
    | ROR -> "ROR"
    | RTI -> "RTI"
    | RTS -> "RTS"
    | SBC -> "SBC"
    | SEC -> "SEC"
    | SED -> "SED"
    | SEI -> "SEI"
    | STA -> "STA"
    | STX -> "STX"
    | STY -> "STY"
    | TAX -> "TAX"
    | TAY -> "TAY"
    | TSX -> "TSX"
    | TXA -> "TXA"
    | TXS -> "TXS"
    | TYA -> "TYA"
    | JAM -> "JAM"
  [@@deriving sexp]
  ;;

  let inst_to_string inst mode operand =
    match mode with
    | ACCUMULATOR -> Printf.sprintf "%s A" (instruction_to_string inst)
    | ABSOLUTE -> Printf.sprintf "%s $%04X" (instruction_to_string inst) operand
    | ABSOLUTEX -> Printf.sprintf "%s $%04X,X" (instruction_to_string inst) operand
    | ABSOLUTEY -> Printf.sprintf "%s $%04X,Y" (instruction_to_string inst) operand
    | IMMEDIATE ->
      Printf.sprintf "%s #$%02X" (instruction_to_string inst) (operand land 0xFF)
    | IMPLIED -> instruction_to_string inst
    | INDIRECT -> Printf.sprintf "%s ($%04X)" (instruction_to_string inst) operand
    | INDEXEDINDIRECT ->
      Printf.sprintf "%s ($%02X,X)" (instruction_to_string inst) (operand land 0xFF)
    | INDIRECTINDEXED ->
      Printf.sprintf "%s ($%02X),Y" (instruction_to_string inst) (operand land 0xFF)
    | RELATIVE ->
      Printf.sprintf "%s $%02X" (instruction_to_string inst) (operand land 0xFF)
    | ZEROPAGE ->
      Printf.sprintf "%s $%02X" (instruction_to_string inst) (operand land 0xFF)
    | ZEROPAGEX ->
      Printf.sprintf "%s $%02X,X" (instruction_to_string inst) (operand land 0xFF)
    | ZEROPAGEY ->
      Printf.sprintf "%s $%02X,Y" (instruction_to_string inst) (operand land 0xFF)
    | ILLEGAL -> Printf.sprintf "%s" "ILLEGAL"
  ;;

  let decode inst =
    let mnemonic, mode, bytes, cycles =
      match inst with
      | 0x00 -> BRK, IMPLIED, 1, 7
      | 0x01 -> ORA, INDEXEDINDIRECT, 2, 6
      | 0x02 -> JAM, ILLEGAL, 0, 0
      | 0x03 -> JAM, ILLEGAL, 0, 0
      | 0x04 -> JAM, ILLEGAL, 0, 0
      | 0x05 -> ORA, ZEROPAGE, 2, 3
      | 0x06 -> ASL, ZEROPAGE, 2, 5
      | 0x07 -> JAM, ILLEGAL, 0, 0
      | 0x08 -> PHP, IMPLIED, 1, 3
      | 0x09 -> ORA, IMMEDIATE, 2, 2
      | 0x0A -> ASL, ACCUMULATOR, 1, 2
      | 0x0B -> JAM, ILLEGAL, 0, 0
      | 0x0C -> JAM, ILLEGAL, 0, 0
      | 0x0D -> ORA, ABSOLUTE, 3, 4
      | 0x0E -> ASL, ABSOLUTE, 3, 6
      | 0x0F -> JAM, ILLEGAL, 0, 0
      | 0x10 -> BPL, RELATIVE, 2, 2
      | 0x11 -> ORA, INDIRECTINDEXED, 2, 5
      | 0x12 -> JAM, ILLEGAL, 0, 0
      | 0x13 -> JAM, ILLEGAL, 0, 0
      | 0x14 -> JAM, ILLEGAL, 0, 0
      | 0x15 -> ORA, ZEROPAGEX, 2, 4
      | 0x16 -> ASL, ZEROPAGEX, 2, 6
      | 0x17 -> JAM, ILLEGAL, 0, 0
      | 0x18 -> CLC, IMPLIED, 1, 2
      | 0x19 -> ORA, ABSOLUTEY, 3, 4
      | 0x1A -> JAM, ILLEGAL, 0, 0
      | 0x1B -> JAM, ILLEGAL, 0, 0
      | 0x1C -> JAM, ILLEGAL, 0, 0
      | 0x1D -> ORA, ABSOLUTEX, 3, 4
      | 0x1E -> ASL, ABSOLUTEX, 3, 7
      | 0x1F -> JAM, ILLEGAL, 0, 0
      | 0x20 -> JSR, ABSOLUTE, 3, 6
      | 0x21 -> AND, INDEXEDINDIRECT, 2, 6
      | 0x22 -> JAM, ILLEGAL, 0, 0
      | 0x23 -> JAM, ILLEGAL, 0, 0
      | 0x24 -> BIT, ZEROPAGE, 2, 3
      | 0x25 -> AND, ZEROPAGE, 2, 3
      | 0x26 -> ROL, ZEROPAGE, 2, 5
      | 0x27 -> JAM, ILLEGAL, 0, 0
      | 0x28 -> PLP, IMPLIED, 1, 4
      | 0x29 -> AND, IMMEDIATE, 2, 2
      | 0x2A -> ROL, ACCUMULATOR, 1, 2
      | 0x2B -> JAM, ILLEGAL, 0, 0
      | 0x2C -> BIT, ABSOLUTE, 3, 4
      | 0x2D -> AND, ABSOLUTE, 3, 4
      | 0x2E -> ROL, ABSOLUTE, 3, 6
      | 0x30 -> BMI, RELATIVE, 2, 2
      | 0x31 -> AND, INDIRECTINDEXED, 2, 5
      | 0x32 -> JAM, ILLEGAL, 0, 0
      | 0x33 -> JAM, ILLEGAL, 0, 0
      | 0x34 -> JAM, ILLEGAL, 0, 0
      | 0x35 -> AND, ZEROPAGEX, 2, 4
      | 0x36 -> ROL, ZEROPAGEX, 2, 6
      | 0x37 -> JAM, ILLEGAL, 0, 0
      | 0x38 -> SEC, IMPLIED, 1, 2
      | 0x39 -> AND, ABSOLUTEY, 3, 4
      | 0x3A -> JAM, ILLEGAL, 0, 0
      | 0x3B -> JAM, ILLEGAL, 0, 0
      | 0x3C -> JAM, ILLEGAL, 0, 0
      | 0x3D -> AND, ABSOLUTEX, 3, 4
      | 0x3E -> ROL, ABSOLUTEX, 3, 7
      | 0x3F -> JAM, ILLEGAL, 0, 0
      | 0x40 -> RTI, IMPLIED, 1, 6
      | 0x41 -> EOR, INDEXEDINDIRECT, 2, 6
      | 0x42 -> JAM, ILLEGAL, 0, 0
      | 0x43 -> JAM, ILLEGAL, 0, 0
      | 0x44 -> JAM, ILLEGAL, 0, 0
      | 0x45 -> EOR, ZEROPAGE, 2, 3
      | 0x46 -> LSR, ZEROPAGE, 2, 5
      | 0x47 -> JAM, ILLEGAL, 0, 0
      | 0x48 -> PHA, IMPLIED, 1, 3
      | 0x49 -> EOR, IMMEDIATE, 2, 2
      | 0x4A -> LSR, ACCUMULATOR, 1, 2
      | 0x4B -> JAM, ILLEGAL, 0, 0
      | 0x4C -> JMP, ABSOLUTE, 3, 3
      | 0x4D -> EOR, ABSOLUTE, 3, 4
      | 0x4E -> LSR, ABSOLUTE, 3, 6
      | 0x4F -> JAM, ILLEGAL, 0, 0
      | 0x50 -> BVC, RELATIVE, 2, 2
      | 0x51 -> EOR, INDIRECTINDEXED, 2, 5
      | 0x52 -> BVC, RELATIVE, 2, 2
      | 0x53 -> BVC, RELATIVE, 2, 2
      | 0x54 -> BVC, RELATIVE, 2, 2
      | 0x55 -> EOR, ZEROPAGEX, 2, 4
      | 0x56 -> LSR, ZEROPAGEX, 2, 6
      | 0x58 -> CLI, IMPLIED, 1, 2
      | 0x59 -> EOR, ABSOLUTEY, 3, 4
      | 0x5D -> EOR, ABSOLUTEX, 3, 4
      | 0x5E -> LSR, ABSOLUTEX, 3, 7
      | 0x5F -> JAM, ILLEGAL, 0, 0
      | 0x60 -> RTS, IMPLIED, 1, 6
      | 0x61 -> ADC, INDEXEDINDIRECT, 2, 6
      | 0x62 -> JAM, ILLEGAL, 0, 0
      | 0x63 -> JAM, ILLEGAL, 0, 0
      | 0x64 -> JAM, ILLEGAL, 0, 0
      | 0x65 -> ADC, ZEROPAGE, 2, 3
      | 0x66 -> ROR, ZEROPAGE, 2, 5
      | 0x67 -> JAM, ILLEGAL, 0, 0
      | 0x68 -> PLA, IMPLIED, 1, 4
      | 0x69 -> ADC, IMMEDIATE, 2, 2
      | 0x6A -> ROR, ACCUMULATOR, 1, 2
      | 0x6B -> JAM, ILLEGAL, 0, 0
      | 0x6C -> JMP, INDIRECT, 3, 5
      | 0x6D -> ADC, ABSOLUTE, 3, 4
      | 0x6E -> ROR, ABSOLUTE, 3, 6
      | 0x6F -> JAM, ILLEGAL, 0, 0
      | 0x70 -> BVS, RELATIVE, 2, 2
      | 0x71 -> ADC, INDIRECTINDEXED, 2, 5
      | 0x72 -> JAM, ILLEGAL, 0, 0
      | 0x73 -> JAM, ILLEGAL, 0, 0
      | 0x74 -> JAM, ILLEGAL, 0, 0
      | 0x75 -> ADC, ZEROPAGEX, 2, 4
      | 0x76 -> ROR, ZEROPAGEX, 2, 6
      | 0x77 -> JAM, ILLEGAL, 0, 0
      | 0x78 -> SEI, IMPLIED, 1, 2
      | 0x79 -> ADC, ABSOLUTEY, 3, 4
      | 0x7A -> JAM, ILLEGAL, 0, 0
      | 0x7B -> JAM, ILLEGAL, 0, 0
      | 0x7C -> JAM, ILLEGAL, 0, 0
      | 0x7D -> ADC, ABSOLUTEX, 3, 4
      | 0x7E -> ROR, ABSOLUTEX, 3, 7
      | 0x7F -> JAM, ILLEGAL, 0, 0
      | 0x80 -> JAM, ILLEGAL, 0, 0
      | 0x81 -> STA, INDEXEDINDIRECT, 2, 6
      | 0x82 -> JAM, ILLEGAL, 0, 0
      | 0x83 -> JAM, ILLEGAL, 0, 0
      | 0x84 -> STY, ZEROPAGE, 2, 3
      | 0x85 -> STA, ZEROPAGE, 2, 3
      | 0x86 -> STX, ZEROPAGE, 2, 3
      | 0x87 -> JAM, ILLEGAL, 0, 0
      | 0x88 -> DEY, IMPLIED, 1, 2
      | 0x89 -> JAM, ILLEGAL, 0, 0
      | 0x8A -> TXA, IMPLIED, 1, 2
      | 0x8B -> JAM, ILLEGAL, 0, 0
      | 0x8C -> STY, ABSOLUTE, 3, 4
      | 0x8D -> STA, ABSOLUTE, 3, 4
      | 0x8E -> STX, ABSOLUTE, 3, 4
      | 0x8F -> JAM, ILLEGAL, 0, 0
      | 0x90 -> BCC, RELATIVE, 2, 2
      | 0x91 -> STA, INDIRECTINDEXED, 2, 5
      | 0x92 -> JAM, ILLEGAL, 0, 0
      | 0x93 -> JAM, ILLEGAL, 0, 0
      | 0x94 -> STY, ZEROPAGEX, 2, 4
      | 0x95 -> STA, ZEROPAGEX, 2, 4
      | 0x97 -> JAM, ILLEGAL, 0, 0
      | 0x96 -> STX, ZEROPAGEY, 2, 4
      | 0x98 -> TYA, IMPLIED, 1, 2
      | 0x99 -> STA, ABSOLUTEY, 3, 4
      | 0x9A -> TXS, IMPLIED, 1, 2
      | 0x9D -> STA, ABSOLUTEX, 3, 4
      | 0xA0 -> LDY, IMMEDIATE, 2, 2
      | 0xA1 -> LDA, INDEXEDINDIRECT, 2, 6
      | 0xA2 -> LDX, IMMEDIATE, 2, 2
      | 0xA4 -> LDY, ZEROPAGE, 2, 3
      | 0xA5 -> LDA, ZEROPAGE, 2, 3
      | 0xA6 -> LDX, ZEROPAGE, 2, 3
      | 0xA8 -> TAY, IMPLIED, 1, 2
      | 0xA9 -> LDA, IMMEDIATE, 2, 2
      | 0xAA -> TAX, IMPLIED, 1, 2
      | 0xAD -> LDA, ABSOLUTE, 3, 4
      | 0xAE -> LDX, ABSOLUTE, 3, 4
      | 0xAC -> LDY, ABSOLUTE, 3, 4
      | 0xB0 -> BCS, RELATIVE, 2, 2
      | 0xB1 -> LDA, INDIRECTINDEXED, 2, 5
      | 0xB4 -> LDY, ZEROPAGEX, 2, 4
      | 0xB5 -> LDA, ZEROPAGEX, 2, 4
      | 0xB6 -> LDX, ZEROPAGEY, 2, 4
      | 0xB8 -> CLV, IMPLIED, 1, 2
      | 0xB9 -> LDA, ABSOLUTEY, 3, 4
      | 0xBA -> TSX, IMPLIED, 1, 2
      | 0xBC -> LDY, ABSOLUTEX, 3, 4
      | 0xBD -> LDA, ABSOLUTEX, 3, 4
      | 0xBE -> LDX, ABSOLUTEY, 3, 4
      | 0xC0 -> CPY, IMMEDIATE, 2, 2
      | 0xC1 -> CMP, INDEXEDINDIRECT, 2, 6
      | 0xC4 -> CPY, ZEROPAGE, 2, 3
      | 0xC5 -> CMP, ZEROPAGE, 2, 3
      | 0xC6 -> DEC, ZEROPAGE, 2, 5
      | 0xC8 -> INY, IMPLIED, 1, 2
      | 0xC9 -> CMP, IMMEDIATE, 2, 2
      | 0xCA -> DEX, IMPLIED, 1, 2
      | 0xCC -> CPY, ABSOLUTE, 3, 4
      | 0xCD -> CMP, ABSOLUTE, 3, 4
      | 0xCE -> DEC, ABSOLUTE, 3, 6
      | 0xD0 -> BNE, RELATIVE, 2, 2
      | 0xD1 -> CMP, INDIRECTINDEXED, 2, 5
      | 0xD5 -> CMP, ZEROPAGEX, 2, 4
      | 0xD6 -> DEC, ZEROPAGEX, 2, 6
      | 0xD8 -> CLD, IMPLIED, 1, 2
      | 0xD9 -> CMP, ABSOLUTEY, 3, 4
      | 0xDD -> CMP, ABSOLUTEX, 3, 4
      | 0xDE -> DEC, ABSOLUTEX, 3, 7
      | 0xE0 -> CPX, IMMEDIATE, 2, 2
      | 0xE1 -> SBC, INDEXEDINDIRECT, 2, 6
      | 0xE4 -> CPX, ZEROPAGE, 2, 3
      | 0xE5 -> SBC, ZEROPAGE, 2, 3
      | 0xE6 -> INC, ZEROPAGE, 2, 5
      | 0xE8 -> INX, IMPLIED, 1, 2
      | 0xE9 -> SBC, IMMEDIATE, 2, 2
      | 0xEA -> NOP, IMPLIED, 1, 2
      | 0xEC -> CPX, ABSOLUTE, 3, 4
      | 0xED -> SBC, ABSOLUTE, 3, 4
      | 0xEE -> INC, ABSOLUTE, 3, 6
      | 0xF0 -> BEQ, RELATIVE, 2, 2
      | 0xF1 -> SBC, INDIRECTINDEXED, 2, 5
      | 0xF5 -> SBC, ZEROPAGEX, 2, 4
      | 0xF6 -> INC, ZEROPAGEX, 2, 6
      | 0xF8 -> SED, IMPLIED, 1, 2
      | 0xF9 -> SBC, ABSOLUTEY, 3, 4
      | 0xFD -> SBC, ABSOLUTEX, 3, 4
      | 0xFE -> INC, ABSOLUTEX, 3, 7
      | _ -> JAM, ILLEGAL, 0, 0
    in
    match mnemonic with
    | JAM -> None
    | _ -> Some { inst = mnemonic; mode; bytes; cycles; opcode = inst }
  ;;

  let sr_to_string sr =
    (*nv‑BdIZc*)
    let n = if sr land 0b1000_0000 = 0b1000_0000 then "N" else "n" in
    let v = if sr land 0b0100_0000 = 0b0100_0000 then "V" else "v" in
    let b = if sr land 0b0001_0000 = 0b0001_0000 then "B" else "b" in
    let d = if sr land 0b0000_1000 = 0b0000_1000 then "D" else "d" in
    let i = if sr land 0b0000_0100 = 0b0000_0100 then "I" else "i" in
    let z = if sr land 0b0000_0010 = 0b0000_0010 then "Z" else "z" in
    let c = if sr land 0b0000_0001 = 0b0000_0001 then "C" else "c" in
    String.concat "" [ n; v; "-"; b; d; i; z; c ]
  ;;

  let cpu_to_string cpu operand =
    Printf.sprintf
      "phy2: %d cycle: %d rw: %5b address: 0x%04X data: 0x%02X a: 0x%02X x: 0x%02X y: \
       0x%02X sp: 0x%02X sr: %8s pc: 0x%04X inst: %s"
      (if cpu.phy2 then 1 else 0)
      cpu.cycle
      cpu.rw
      cpu.address
      cpu.data
      cpu.a
      cpu.x
      cpu.y
      cpu.sp
      (sr_to_string cpu.sr)
      cpu.pc
      (inst_to_string cpu.ir.inst cpu.ir.mode operand)
  ;;

  (* Set the Negative and zero flag depending on data value *)
  let set_nz sr data =
    (* Status Register Flags (bit 7 to bit 0) *)
    (* N	Negative *)
    (* V	Overflow *)
    (* -	ignored *)
    (* B	Break *)
    (* D	Decimal (use BCD for arithmetics) *)
    (* I	Interrupt (IRQ disable) *)
    (* Z	Zero *)
    (* C	Carry *)
    let sr = if data = 0 then sr lor 0b0000_0010 else sr land lnot 0b0000_0010 in
    if data land 0b1000_0000 = 0b1000_0000
    then sr lor 0b1000_0000
    else sr land lnot 0b1000_0000
  ;;

  (* TODO : Decimal mode *)
  (* Overflow is set if: *)
  (* Positive + Positive = Negative *)
  (* or *)
  (* Negative + Negative = Positive *)
  let inst_adc a m sr =
    if sr land 0b0000_1000 = 0b0000_0000
    then (
      let res = a + m + (sr land 0x01) in
      let carry = (res land 0b1_0000_0000) lsr 8 in
      let res = res land 0xFF in
      let overflow = (a lxor res land (m lxor res) land 0x80) lsr 1 in
      let res = res land 0xFF in
      let sr1 = set_nz sr res in
      let sr2 = sr1 land lnot 0b0000_0001 lor (carry land 0b0000_0001) in
      let sr3 = sr2 land lnot 0b0100_0000 lor (overflow land 0b0100_0000) in
      res land 0xFF, sr3)
    else (
      let a_low = a land 0xF in
      let a_high = a land 0xF0 in
      let m_low = m land 0xF in
      let m_high = m land 0xF0 in
      let res_low = a_low + m_low + (sr land 0x01) in
      let carry_low = if res_low > 9 then 0x06 else 0x00 in
      let res_low = res_low + carry_low in
      let res_high = a_high + m_high + res_low in
      let carry_high = if res_high land 0xFF0 > 0x90 then 0x60 else 0 in
      let res_binary = res_high + carry_high in
      let carry = (res_binary land 0b1_0000_0000) lsr 8 in
      let res_binary = res_binary land 0xFF in
      let overflow = (a lxor res_binary land (m lxor res_binary) land 0x80) lsr 1 in
      let sr = set_nz sr res_binary in
      let sr = sr land lnot 0b0000_0001 lor (carry land 0b0000_0001) in
      let sr = sr land lnot 0b0100_0000 lor (overflow land 0b0100_0000) in
      let res = res_low land 0x0F lor (res_binary land 0xF0) in
      res, sr)
  ;;

  let inst_sbc a m sr =
    let m = (0xFF - m) land 0xFF in
    inst_adc a m sr
  ;;

  let inst_bit a m sr =
    let res = a land m in
    let sr = if res = 0 then sr lor 0b0000_0010 else sr land lnot 0b0000_0010 in
    let sr = sr land lnot 0b1100_0000 lor (m land 0b1100_0000) in
    a, sr
  ;;

  (* let inst_cmp a m _ = *)
  (* let res = (a - m) land 0xFF in *)
  (* let carry = if a >= m then 0b0000_0001 else 0b0000_0000 in *)
  (* res, set_nz carry res *)
  (* ;; *)

  let inst_cmp a m sr =
    let sr' = sr land lnot 0b0000_1001 lor 0b0000_0001 in
    let res, sr'' = inst_sbc a m sr' in
    res, sr'' land 0b1000_0011 lor (sr land 0b0111_1100)
  ;;

  let inst_inc m sr =
    let res = (m + 1) land 0xFF in
    let sr = set_nz sr res in
    res, sr
  ;;

  let inst_dec m sr =
    let res = (m - 1) land 0xFF in
    let sr = set_nz sr res in
    res, sr
  ;;

  let inst_asl a sr =
    let res = a lsl 1 in
    let carry = (res land 0b1_0000_0000) lsr 8 in
    let res = res land 0xFF in
    let sr = set_nz sr res in
    let sr = sr land lnot 0b0000_0001 lor (carry land 0b0000_0001) in
    res, sr
  ;;

  let inst_rol a sr =
    let current_carry = sr land 0b0000_0001 in
    let res = a lsl 1 in
    let carry = (res land 0b1_0000_0000) lsr 8 in
    let res = res land 0xFF land lnot 0b0000_0001 lor (current_carry land 0b0000_0001) in
    let sr = set_nz sr res in
    let sr = sr land lnot 0b0000_0001 lor (carry land 0b0000_0001) in
    res, sr
  ;;

  let inst_lsr a sr =
    let res = a lsr 1 in
    let carry = a land 0b0000_0001 in
    let res = res land 0xFF in
    let sr = set_nz sr res in
    let sr = sr land lnot 0b0000_0001 lor (carry land 0b0000_0001) in
    res, sr
  ;;

  let inst_ror a sr =
    let current_carry = (sr land 0b0000_0001) lsl 7 in
    let res = (a lsr 1) land lnot 0b1000_0000 lor (current_carry land 0b1000_0000) in
    let carry = a land 0b0000_0001 in
    let res = res land 0xFF in
    let sr = set_nz sr res in
    let sr = sr land lnot 0b0000_0001 lor (carry land 0b0000_0001) in
    res, sr
  ;;

  (* TODO : handle R/W and AEC *)

  let tick cpu =
    match cpu with
    | None -> None
    | Some cpu ->
      (match cpu.cycle with
       | 1 ->
         (match decode cpu.data with
          | None -> None
          | Some ir ->
            let pc = cpu.pc + 1 in
            (match ir.inst with
             | BRK ->
               Some
                 { cpu with
                   ir
                 ; address = pc
                 ; pc
                 ; pch = (pc land 0xFF00) lsr 8
                 ; pcl = pc land 0xFF
                 ; sr = cpu.sr
                 ; rw = true
                 ; cycle = 2
                 }
             | _ ->
               (* Check for interupts *)
               let brk =
                 match decode 0x00 with
                 | None -> failwith "Impossible to decode BRK"
                 | Some ir -> ir
               in
               if cpu.nmi || cpu.reset
               then Some { cpu with ir = brk; address = pc; pc; rw = true; cycle = 2 }
               else if cpu.irq && cpu.sr land 0b0000_0100 != 0b0000_0100
               then
                 Some
                   { cpu with
                     ir = brk
                   ; address = pc - 2
                   ; pc = pc - 2 (* ; sr = cpu.sr lor 0b0000_0100 *)
                   ; sr = cpu.sr
                   ; rw = true
                   ; cycle = 2
                   }
               else Some { cpu with ir; address = pc; pc; rw = true; cycle = 2 }))
       | 2 ->
         (match cpu.ir.mode with
          | INDIRECT ->
            let pcl = cpu.data in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | JMP -> Some { cpu with address = pc; pcl; pc; rw = true; cycle = 3 }
             | _ -> failwith "Invalid INDIRECT instruction")
          | IMPLIED ->
            (match cpu.ir.inst with
             | NOP -> Some { cpu with address = cpu.pc; rw = true; cycle = 1 }
             | CLC ->
               Some
                 { cpu with
                   sr = cpu.sr land lnot 0b0000_0001
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | SEC ->
               Some
                 { cpu with
                   sr = cpu.sr lor 0b0000_0001
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | CLD ->
               Some
                 { cpu with
                   sr = cpu.sr land lnot 0b0000_1000
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | SED ->
               Some
                 { cpu with
                   sr = cpu.sr lor 0b0000_1000
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | CLI ->
               Some
                 { cpu with
                   sr = cpu.sr land lnot 0b0000_0100
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | SEI ->
               Some
                 { cpu with
                   sr = cpu.sr lor 0b0000_0100
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | CLV ->
               Some
                 { cpu with
                   sr = cpu.sr land lnot 0b0100_0000
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | INX ->
               let x, sr = inst_inc cpu.x cpu.sr in
               Some { cpu with x; sr; address = cpu.pc; rw = true; cycle = 1 }
             | INY ->
               let y, sr = inst_inc cpu.y cpu.sr in
               Some { cpu with y; sr; address = cpu.pc; rw = true; cycle = 1 }
             | DEX ->
               let x, sr = inst_dec cpu.x cpu.sr in
               Some { cpu with x; sr; address = cpu.pc; rw = true; cycle = 1 }
             | DEY ->
               let y, sr = inst_dec cpu.y cpu.sr in
               Some { cpu with y; sr; address = cpu.pc; rw = true; cycle = 1 }
             | TAX ->
               Some
                 { cpu with
                   x = cpu.a
                 ; sr = set_nz cpu.sr cpu.a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | TXA ->
               Some
                 { cpu with
                   a = cpu.x
                 ; sr = set_nz cpu.sr cpu.x
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | TAY ->
               Some
                 { cpu with
                   y = cpu.a
                 ; sr = set_nz cpu.sr cpu.a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | TYA ->
               Some
                 { cpu with
                   a = cpu.y
                 ; sr = set_nz cpu.sr cpu.y
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | TXS ->
               Some
                 { cpu with
                   sp = cpu.x (* ; sr = set_nz cpu.sr cpu.x *)
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | TSX ->
               Some
                 { cpu with
                   x = cpu.sp
                 ; sr = set_nz cpu.sr cpu.sp
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | PHA ->
               let sp = (cpu.sp - 1) land 0xFF in
               Some
                 { cpu with
                   address = 0x100 + cpu.sp
                 ; data = cpu.a
                 ; sp
                 ; rw = false
                 ; cycle = 3
                 }
             | PLA ->
               let sp = (cpu.sp + 1) land 0xFF in
               (* Some { cpu with address = 0x100 + cpu.sp; sp; rw = true; cycle = 3 } *)
               Some { cpu with address = 0x100 + sp; sp; rw = true; cycle = 3 }
             | RTS -> Some { cpu with address = 0x100 + cpu.sp; rw = true; cycle = 3 }
             | RTI -> Some { cpu with address = 0x100 + cpu.sp; rw = true; cycle = 3 }
             | BRK ->
               let pc = cpu.pc + 1 in
               let pch = (pc land 0xFF00) lsr 8 in
               let pcl = pc land 0xFF in
               let address = 0x0100 + cpu.sp in
               Some { cpu with address; pc; data = pch; pcl; pch; rw = false; cycle = 3 }
             | PLP ->
               let sp = (cpu.sp + 1) land 0xFF in
               Some { cpu with address = 0x100 + sp; sp; rw = true; cycle = 3 }
             | PHP ->
               let sp = (cpu.sp - 1) land 0xFF in
               Some
                 { cpu with
                   address = 0x100 + cpu.sp
                 ; data = cpu.sr lor 0b0011_0000
                 ; sp
                 ; rw = false
                 ; cycle = 3
                 }
             | _ -> failwith "Not Implemented")
          | ACCUMULATOR ->
            let a, sr =
              match cpu.ir.inst with
              | ASL -> inst_asl cpu.a cpu.sr
              | LSR -> inst_lsr cpu.a cpu.sr
              | ROR -> inst_ror cpu.a cpu.sr
              | ROL -> inst_rol cpu.a cpu.sr
              | _ -> failwith "Invalid Accumulator opcode"
            in
            Some { cpu with a; sr; rw = true; cycle = 1 }
          | ZEROPAGE ->
            let operand = cpu.data in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STA ->
               Some
                 { cpu with address = operand; data = cpu.a; pc; rw = false; cycle = 3 }
             | STX ->
               Some
                 { cpu with address = operand; data = cpu.x; pc; rw = false; cycle = 3 }
             | STY ->
               Some
                 { cpu with address = operand; data = cpu.y; pc; rw = false; cycle = 3 }
             | LDA
             | LDX
             | LDY
             | AND
             | ORA
             | EOR
             | ADC
             | SBC
             | ASL
             | LSR
             | ROR
             | INC
             | ROL
             | DEC
             | CMP
             | CPX
             | CPY
             | BIT -> Some { cpu with address = operand; pc; rw = true; cycle = 3 }
             | _ -> failwith "ZEROPAGE Cycle 2 Not implemnetd")
          | ZEROPAGEX ->
            let operand = cpu.data in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STA
             | STY
             | LDA
             | LDY
             | AND
             | ORA
             | EOR
             | ADC
             | SBC
             | ASL
             | LSR
             | ROR
             | INC
             | ROL
             | DEC
             | CMP
             | CPX
             | CPY
             | BIT -> Some { cpu with address = operand; pc; rw = true; cycle = 3 }
             | _ -> failwith "ZEROPAGEX Cycle 2 Not implemnetd")
          | RELATIVE ->
            let offset =
              if cpu.data land 0b1000_0000 = 0b1000_0000 then cpu.data - 256 else cpu.data
            in
            let pcl = (cpu.pc land 0xFF) + offset in
            let branch_taken =
              match cpu.ir.inst with
              | BCC -> not (cpu.sr land 0b0000_0001 = 0b0000_0001)
              | BCS -> cpu.sr land 0b0000_0001 = 0b0000_0001
              | BNE -> not (cpu.sr land 0b0000_0010 = 0b0000_0010)
              | BEQ -> cpu.sr land 0b0000_0010 = 0b0000_0010
              | BPL -> not (cpu.sr land 0b1000_0000 = 0b1000_0000)
              | BMI -> cpu.sr land 0b1000_0000 = 0b1000_0000
              | BVC -> not (cpu.sr land 0b0100_0000 = 0b0100_0000)
              | BVS -> cpu.sr land 0b0100_0000 = 0b0100_0000
              | _ -> failwith "RELATIVE Cycle 2 Not implemnetd"
            in
            if branch_taken
            then (
              let address = cpu.pc land 0xFF00 lor (pcl land 0xFF) in
              Some { cpu with pcl; address; pc = address; rw = true; cycle = 3 })
            else (
              let pc = cpu.pc + 1 in
              Some { cpu with address = pc; pc; rw = true; cycle = 1 })
          | INDEXEDINDIRECT ->
            let operand = cpu.data in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STA | LDA | AND | ORA | EOR | ADC | SBC | CMP ->
               Some { cpu with address = operand; pc; rw = true; cycle = 3 }
             | _ -> failwith "INDEXEDINDIRECT Cycle 2 Not implemnetd")
          | INDIRECTINDEXED ->
            let operand = cpu.data in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STA | LDA | AND | ORA | EOR | ADC | SBC | CMP ->
               Some { cpu with address = operand; pc; rw = true; cycle = 3 }
             | _ -> failwith "INDIRECTINDEXED Cycle 2 Not implemnetd")
          | ABSOLUTEX ->
            let pcl = cpu.data in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STA
             | LDA
             | LDY
             | AND
             | ORA
             | EOR
             | ADC
             | SBC
             | ASL
             | LSR
             | ROR
             | INC
             | ROL
             | DEC
             | CMP -> Some { cpu with address = pc; pcl; pc; rw = true; cycle = 3 }
             | _ -> failwith "ABSOLUTEY Cycle 2 Not implemnetd")
          | ABSOLUTEY ->
            let pcl = cpu.data in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STA | LDA | LDX | AND | ORA | EOR | ADC | SBC | ASL | LSR | CMP ->
               Some { cpu with address = pc; pcl; pc; rw = true; cycle = 3 }
             | _ -> failwith "ABSOLUTEY Cycle 2 Not implemnetd")
          | ZEROPAGEY ->
            let operand = cpu.data in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STX | LDX -> Some { cpu with address = operand; pc; rw = true; cycle = 3 }
             | _ -> failwith "ZEROPAGEY Cycle 2 Not implemnetd")
          | ABSOLUTE ->
            let pcl = cpu.data in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STA
             | STX
             | STY
             | LDA
             | LDX
             | LDY
             | AND
             | ORA
             | EOR
             | ADC
             | SBC
             | ASL
             | LSR
             | ROR
             | INC
             | ROL
             | DEC
             | CMP
             | CPX
             | CPY
             | JMP
             | JSR
             | BIT -> Some { cpu with address = pc; pcl; pc; rw = true; cycle = 3 }
             | _ -> failwith "ABSOLUTE Cycle 2 Not implemnetd")
          | IMMEDIATE ->
            let data = cpu.data in
            let pc = cpu.pc + 1 in
            let a, x, y, sr =
              match cpu.ir.inst with
              | LDA -> data, cpu.x, cpu.y, set_nz cpu.sr data
              | ADC ->
                let a, sr = inst_adc cpu.a data cpu.sr in
                a, cpu.x, cpu.y, sr
              | SBC ->
                let a, sr = inst_sbc cpu.a data cpu.sr in
                a, cpu.x, cpu.y, sr
              | CMP ->
                let _, sr = inst_cmp cpu.a data cpu.sr in
                cpu.a, cpu.x, cpu.y, sr
              | CPX ->
                let _, sr = inst_cmp cpu.x data cpu.sr in
                cpu.a, cpu.x, cpu.y, sr
              | CPY ->
                let _, sr = inst_cmp cpu.y data cpu.sr in
                cpu.a, cpu.x, cpu.y, sr
              | AND ->
                let a = cpu.a land data in
                a, cpu.x, cpu.y, set_nz cpu.sr a
              | EOR ->
                let a = cpu.a lxor data in
                a, cpu.x, cpu.y, set_nz cpu.sr a
              | ORA ->
                let a = cpu.a lor data in
                a, cpu.x, cpu.y, set_nz cpu.sr a
              | LDX -> cpu.a, data, cpu.y, set_nz cpu.sr data
              | LDY -> cpu.a, cpu.x, data, set_nz cpu.sr data
              | _ -> failwith "IMMEDIATE Not implemented"
            in
            Some { cpu with a; x; y; sr; rw = true; address = pc; pc; cycle = 1 }
          | _ -> failwith "Not implemented")
       | 3 ->
         (match cpu.ir.mode with
          | INDIRECT ->
            let pch = cpu.data in
            let pc = cpu.pc + 1 in
            let address = (pch lsl 8) lor cpu.pcl in
            (match cpu.ir.inst with
             | JMP -> Some { cpu with address; pch; pc; rw = true; cycle = 4 }
             | _ -> failwith "Invalid INDIRECT instruction")
          | IMPLIED ->
            (match cpu.ir.inst with
             | PLA | PLP -> Some { cpu with rw = true; cycle = 4 }
             | PHA | PHP -> Some { cpu with address = cpu.pc; rw = true; cycle = 1 }
             | BRK ->
               let sp = (cpu.sp - 1) land 0xFF in
               let address = 0x0100 + sp in
               let sr =
                 if cpu.nmi || cpu.irq || cpu.reset
                 then cpu.sr
                 else cpu.sr lor 0b0011_0000
               in
               let rw = cpu.reset in
               Some { cpu with address; sp; data = cpu.pcl; sr; rw; cycle = 4 }
             | RTS | RTI ->
               let sp = (cpu.sp + 1) land 0xFF in
               Some { cpu with address = sp + 0x0100; sp; rw = true; cycle = 4 }
             | _ -> failwith "Implied cycle 3 not implemented")
          | RELATIVE ->
            (match cpu.ir.inst with
             | BCC | BCS | BNE | BEQ | BMI | BPL | BVS | BVC ->
               (* Stdio.printf "Branch : pc=%04X pcl=%04X pcl= %04X\n" cpu.pc cpu.pcl cpu.pch; *)
               if cpu.pcl > 255
               then (
                 let pc = (cpu.pc + 0x100 + 1) land 0xFFFF in
                 Some { cpu with address = pc; pc; rw = true; cycle = 4 })
               else if cpu.pcl < 0
               then (
                 let pc = (cpu.pc - 0x100 + 1) land 0xFFFF in
                 Some { cpu with address = pc; pc; rw = true; cycle = 4 })
               else (
                 let pc = cpu.pc + 1 in
                 Some { cpu with address = pc; pc; rw = true; cycle = 1 })
             | _ -> failwith "Invalide RELATIVE instruction )")
          | ZEROPAGE ->
            (match cpu.ir.inst with
             | LDA ->
               let data = cpu.data in
               Some
                 { cpu with
                   a = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | LDX ->
               let data = cpu.data in
               Some
                 { cpu with
                   x = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | LDY ->
               let data = cpu.data in
               Some
                 { cpu with
                   y = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | EOR ->
               let data = cpu.data in
               let a = cpu.a lxor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | AND ->
               let data = cpu.data in
               let a = cpu.a land data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ORA ->
               let data = cpu.data in
               let a = cpu.a lor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ADC ->
               let data = cpu.data in
               let a, sr = inst_adc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | SBC ->
               let data = cpu.data in
               let a, sr = inst_sbc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | CMP ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.a data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | CPX ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.x data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | CPY ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.y data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | BIT ->
               let data = cpu.data in
               let _, sr = inst_bit cpu.a data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | STA ->
               let data = cpu.a in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | STX ->
               let data = cpu.x in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | STY ->
               let data = cpu.y in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | ASL | LSR | ROR | ROL | INC | DEC ->
               Some { cpu with data = cpu.data; rw = false; cycle = 4 }
             | _ -> failwith "Not implemened")
          | ZEROPAGEX ->
            let pc = cpu.pc in
            let address = (cpu.address + cpu.x) land 0xFF in
            (match cpu.ir.inst with
             | STA -> Some { cpu with address; data = cpu.a; pc; rw = false; cycle = 4 }
             | STY -> Some { cpu with address; data = cpu.y; pc; rw = false; cycle = 4 }
             | LDA
             | LDY
             | AND
             | ORA
             | EOR
             | ADC
             | SBC
             | ASL
             | LSR
             | ROR
             | INC
             | ROL
             | DEC
             | CMP
             | CPX
             | CPY
             | BIT -> Some { cpu with address; pc; rw = true; cycle = 4 }
             | _ -> failwith "ZEROPAGEX Cycle 3 Not implemnetd")
          | INDEXEDINDIRECT ->
            let pc = cpu.pc in
            let address = (cpu.address + cpu.x) land 0xFF in
            (match cpu.ir.inst with
             | STA | LDA | AND | ORA | EOR | ADC | SBC | CMP ->
               Some { cpu with address; pc; rw = true; cycle = 4 }
             | _ -> failwith "INDEXEDINDIRECT Cycle 3 Not implemnetd")
          | INDIRECTINDEXED ->
            let pcl = cpu.data in
            let pc = cpu.pc in
            let address = (cpu.address + 1) land 0xFF in
            (match cpu.ir.inst with
             | STA | LDA | AND | ORA | EOR | ADC | SBC | CMP ->
               Some { cpu with address; pc; pcl; rw = true; cycle = 4 }
             | _ -> failwith "INDIRECTINDEXED Cycle 3 Not implemnetd")
          | ZEROPAGEY ->
            let pc = cpu.pc in
            let address = (cpu.address + cpu.y) land 0xFF in
            (match cpu.ir.inst with
             | STX -> Some { cpu with address; data = cpu.x; pc; rw = false; cycle = 4 }
             | LDX -> Some { cpu with address; pc; rw = true; cycle = 4 }
             | _ -> failwith "ZEROPAGEX Cycle 3 Not implemnetd")
          | ABSOLUTE ->
            let pch = cpu.data in
            let address = (pch lsl 8) lor cpu.pcl in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STA -> Some { cpu with address; data = cpu.a; pc; rw = false; cycle = 4 }
             | STX -> Some { cpu with address; data = cpu.x; pc; rw = false; cycle = 4 }
             | STY -> Some { cpu with address; data = cpu.y; pc; rw = false; cycle = 4 }
             | JMP -> Some { cpu with address; pc = address; rw = true; cycle = 1 }
             | JSR ->
               Some
                 { cpu with
                   address = 0x0100 + cpu.sp
                 ; pch
                 ; data = (cpu.pc land 0xFF00) lsr 8
                 ; sp = (cpu.sp - 1) land 0xFF
                 ; rw = false
                 ; cycle = 4
                 }
             | LDA
             | LDX
             | LDY
             | AND
             | ORA
             | EOR
             | ADC
             | SBC
             | ASL
             | LSR
             | ROR
             | INC
             | ROL
             | DEC
             | CMP
             | CPX
             | CPY
             | BIT -> Some { cpu with address; pc; rw = true; cycle = 4 }
             | _ -> failwith "ABSOLUTE Cycle 3 Not implemnetd")
          | ABSOLUTEX ->
            let pch = cpu.data in
            let pcl = cpu.pcl + cpu.x in
            let address = (pch lsl 8) lor (pcl land 0xFF) in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STA
             | LDA
             | LDY
             | AND
             | ORA
             | EOR
             | ADC
             | SBC
             | ASL
             | LSR
             | ROR
             | INC
             | ROL
             | DEC
             | CMP -> Some { cpu with address; pch; pcl; pc; rw = true; cycle = 4 }
             | _ -> failwith "ABSOLUTEX Cycle 3 Not implemnetd")
          | ABSOLUTEY ->
            let pch = cpu.data in
            let pcl = cpu.pcl + cpu.y in
            let address = (pch lsl 8) lor (pcl land 0xFF) in
            let pc = cpu.pc + 1 in
            (match cpu.ir.inst with
             | STA | LDA | LDX | AND | ORA | EOR | ADC | SBC | CMP ->
               Some { cpu with address; pch; pcl; pc; rw = true; cycle = 4 }
             | _ -> failwith "ABSOLUTEX Cycle 3 Not implemnetd")
          | _ -> failwith "Addressing Not implemented")
       | 4 ->
         (match cpu.ir.mode with
          | INDIRECT ->
            let pcl = cpu.data in
            let address =
              cpu.address land 0xFF00 lor (((cpu.address land 0xFF) + 1) land 0xFF)
            in
            (match cpu.ir.inst with
             | JMP -> Some { cpu with address; pcl; rw = true; cycle = 5 }
             | _ -> failwith "Invalid INDIRECT instruction")
          | IMPLIED ->
            (match cpu.ir.inst with
             | PLA ->
               Some
                 { cpu with
                   a = cpu.data
                 ; sr = set_nz cpu.sr cpu.data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | PLP ->
               Some
                 { cpu with
                   (* sr = cpu.data land 0b1100_1111 *)
                   sr = cpu.data lor 0b0011_0000 land 0b1110_1111
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | BRK ->
               let sp = (cpu.sp - 1) land 0xFF in
               let address = 0x0100 + sp in
               let sr = cpu.sr lor 0b0000_0100 in
               Some { cpu with address; data = cpu.sr; sr; sp; rw = cpu.reset; cycle = 5 }
             | RTS ->
               let pcl = cpu.data in
               let sp = (cpu.sp + 1) land 0xFF in
               Some { cpu with pcl; address = sp + 0x0100; sp; rw = true; cycle = 5 }
             | RTI ->
               let sr = cpu.data land 0b1110_1111 in
               let sp = (cpu.sp + 1) land 0xFF in
               Some { cpu with sr; address = sp + 0x0100; sp; rw = true; cycle = 5 }
             | _ -> failwith "Inst not implemented")
          | RELATIVE ->
            (match cpu.ir.inst with
             | BCC | BCS | BNE | BEQ | BMI | BPL | BVS | BVC ->
               Some { cpu with address = cpu.pc; rw = true; cycle = 1 }
             | _ -> failwith "Invalide RELATIVE instruction )")
          | ZEROPAGE ->
            let data, sr =
              match cpu.ir.inst with
              | ASL -> inst_asl cpu.data cpu.sr
              | LSR -> inst_lsr cpu.data cpu.sr
              | ROR -> inst_ror cpu.data cpu.sr
              | ROL -> inst_rol cpu.data cpu.sr
              | INC -> inst_inc cpu.data cpu.sr
              | DEC -> inst_dec cpu.data cpu.sr
              | _ -> failwith "Inst not implemented"
            in
            Some { cpu with data; sr; rw = false; cycle = 5 }
          | ZEROPAGEX ->
            (match cpu.ir.inst with
             | LDA ->
               let data = cpu.data in
               Some
                 { cpu with
                   a = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | LDX ->
               let data = cpu.data in
               Some
                 { cpu with
                   x = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | LDY ->
               let data = cpu.data in
               Some
                 { cpu with
                   y = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | EOR ->
               let data = cpu.data in
               let a = cpu.a lxor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | AND ->
               let data = cpu.data in
               let a = cpu.a land data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ORA ->
               let data = cpu.data in
               let a = cpu.a lor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ADC ->
               let data = cpu.data in
               let a, sr = inst_adc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | SBC ->
               let data = cpu.data in
               let a, sr = inst_sbc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | CMP ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.a data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | CPX ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.x data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | CPY ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.y data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | BIT ->
               let data = cpu.data in
               let _, sr = inst_bit cpu.a data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | STA ->
               let data = cpu.a in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | STX ->
               let data = cpu.x in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | STY ->
               let data = cpu.y in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | ASL | LSR | ROR | ROL | INC | DEC ->
               Some { cpu with data = cpu.data; rw = false; cycle = 5 }
             | _ -> failwith "Not implemened")
          | INDEXEDINDIRECT ->
            let pcl = cpu.data in
            let address = (cpu.address + 1) land 0xFF in
            (match cpu.ir.inst with
             | STA | LDA | AND | ORA | EOR | ADC | SBC | CMP ->
               Some { cpu with address; pcl; rw = true; cycle = 5 }
             | _ -> failwith "INDEXEDINDIRECT Cycle 4 Not implemnetd")
          | INDIRECTINDEXED ->
            let pch = cpu.data in
            let pcl = cpu.pcl + cpu.y in
            let address = (pch lsl 8) lor (pcl land 0xFf) in
            (* Stdio.printf "pch: %02X pcl: %02X address: %04X\n" pch pcl address; *)
            (match cpu.ir.inst with
             | STA | LDA | AND | ORA | EOR | ADC | SBC | CMP ->
               Some { cpu with address; pch; pcl; rw = true; cycle = 5 }
             | _ -> failwith "INDIRECTINDEXED Cycle 4 Not implemnetd")
          | ZEROPAGEY ->
            (match cpu.ir.inst with
             | LDX ->
               let data = cpu.data in
               Some
                 { cpu with
                   x = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | STX ->
               let data = cpu.x in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | _ -> failwith "Not implemened")
          | ABSOLUTE ->
            (match cpu.ir.inst with
             | LDA ->
               let data = cpu.data in
               Some
                 { cpu with
                   a = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | LDX ->
               let data = cpu.data in
               Some
                 { cpu with
                   x = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | LDY ->
               let data = cpu.data in
               Some
                 { cpu with
                   y = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | EOR ->
               let data = cpu.data in
               let a = cpu.a lxor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | AND ->
               let data = cpu.data in
               let a = cpu.a land data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ORA ->
               let data = cpu.data in
               let a = cpu.a lor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ADC ->
               let data = cpu.data in
               let a, sr = inst_adc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | SBC ->
               let data = cpu.data in
               let a, sr = inst_sbc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | CMP ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.a data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | CPX ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.x data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | CPY ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.y data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | BIT ->
               let data = cpu.data in
               let _, sr = inst_bit cpu.a data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | STA ->
               let data = cpu.a in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | STX ->
               let data = cpu.x in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | STY ->
               let data = cpu.y in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | JSR ->
               Some
                 { cpu with
                   data = cpu.pc land 0xFF
                 ; address = 0x0100 + cpu.sp
                 ; sp = (cpu.sp - 1) land 0xFF
                 ; rw = false
                 ; cycle = 5
                 }
             | ASL | LSR | ROR | ROL | INC | DEC ->
               Some { cpu with data = cpu.data; rw = false; cycle = 5 }
             | _ -> failwith "Not implemened")
          | ABSOLUTEX ->
            if cpu.pcl land 0x0100 = 0x100
            then (
              (* Stdio.printf "%04X %02X %02X\n" cpu.address cpu.pch cpu.pcl; *)
              let address = (cpu.address + 0x0100) land 0xFFFF in
              (* Stdio.printf "%04X %02X %02X -> %04X\n" cpu.address cpu.pch cpu.pcl address; *)
              match cpu.ir.inst with
              | STA -> Some { cpu with address; data = cpu.a; rw = false; cycle = 5 }
              | LDA
              | LDY
              | AND
              | ORA
              | EOR
              | ADC
              | SBC
              | ASL
              | LSR
              | ROR
              | INC
              | ROL
              | DEC
              | CMP -> Some { cpu with address; rw = true; cycle = 5 }
              | _ -> failwith "ABSOLUTEX Cycle 4 Not implemnetd")
            else (
              match cpu.ir.inst with
              | LDA ->
                let data = cpu.data in
                Some
                  { cpu with
                    a = data
                  ; sr = set_nz cpu.sr data
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | LDY ->
                let data = cpu.data in
                Some
                  { cpu with
                    y = data
                  ; sr = set_nz cpu.sr data
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | EOR ->
                let data = cpu.data in
                let a = cpu.a lxor data in
                Some
                  { cpu with
                    a
                  ; sr = set_nz cpu.sr a
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | AND ->
                let data = cpu.data in
                let a = cpu.a land data in
                Some
                  { cpu with
                    a
                  ; sr = set_nz cpu.sr a
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | ORA ->
                let data = cpu.data in
                let a = cpu.a lor data in
                Some
                  { cpu with
                    a
                  ; sr = set_nz cpu.sr a
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | ADC ->
                let data = cpu.data in
                let a, sr = inst_adc cpu.a data cpu.sr in
                Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
              | SBC ->
                let data = cpu.data in
                let a, sr = inst_sbc cpu.a data cpu.sr in
                Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
              | CMP ->
                let data = cpu.data in
                let _, sr = inst_cmp cpu.a data cpu.sr in
                Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
              | STA -> Some { cpu with data = cpu.a; rw = false; cycle = 5 }
              | ASL | LSR | ROR | ROL | INC | DEC ->
                Some { cpu with data = cpu.data; rw = false; cycle = 5 }
              | _ -> failwith "Not implemened")
          | ABSOLUTEY ->
            if cpu.pcl land 0x0100 = 0x100
            then (
              (* Stdio.printf "%04X %02X %02X\n" cpu.address cpu.pch cpu.pcl; *)
              let address = (cpu.address + 0x0100) land 0xFFFF in
              (* Stdio.printf "%04X %02X %02X -> %04X\n" cpu.address cpu.pch cpu.pcl address; *)
              match cpu.ir.inst with
              | STA -> Some { cpu with address; data = cpu.a; rw = false; cycle = 5 }
              | LDA | LDX | AND | ORA | EOR | ADC | SBC | CMP ->
                Some { cpu with address; rw = true; cycle = 5 }
              | _ -> failwith "ABSOLUTEY Cycle 4 Not implemnetd")
            else (
              match cpu.ir.inst with
              | LDA ->
                let data = cpu.data in
                Some
                  { cpu with
                    a = data
                  ; sr = set_nz cpu.sr data
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | LDX ->
                let data = cpu.data in
                Some
                  { cpu with
                    x = data
                  ; sr = set_nz cpu.sr data
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | EOR ->
                let data = cpu.data in
                let a = cpu.a lxor data in
                Some
                  { cpu with
                    a
                  ; sr = set_nz cpu.sr a
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | AND ->
                let data = cpu.data in
                let a = cpu.a land data in
                Some
                  { cpu with
                    a
                  ; sr = set_nz cpu.sr a
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | ORA ->
                let data = cpu.data in
                let a = cpu.a lor data in
                Some
                  { cpu with
                    a
                  ; sr = set_nz cpu.sr a
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | ADC ->
                let data = cpu.data in
                let a, sr = inst_adc cpu.a data cpu.sr in
                Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
              | SBC ->
                let data = cpu.data in
                let a, sr = inst_sbc cpu.a data cpu.sr in
                Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
              | CMP ->
                let data = cpu.data in
                let _, sr = inst_cmp cpu.a data cpu.sr in
                Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
              | STA -> Some { cpu with data = cpu.a; rw = false; cycle = 5 }
              | _ -> failwith "Not implemened")
          | _ -> failwith "Addressing not implemented")
       | 5 ->
         (match cpu.ir.mode with
          | INDIRECT ->
            let pch = cpu.data in
            let address = (pch lsl 8) lor cpu.pcl in
            (match cpu.ir.inst with
             | JMP -> Some { cpu with address; pc = address; rw = true; cycle = 1 }
             | _ -> failwith "Invalid INDIRECT instruction")
          | IMPLIED ->
            (match cpu.ir.inst with
             | BRK ->
               let sp = (cpu.sp - 1) land 0xFF in
               let sr = if cpu.nmi then cpu.sr else cpu.sr lor 0b0000_0100 in
               let address =
                 if cpu.reset then 0xFFFC else if cpu.nmi then 0xFFFA else 0xFFFE
               in
               Some { cpu with address; sp; sr; rw = true; cycle = 6 }
             | RTS ->
               let pch = cpu.data in
               let pc = (pch lsl 8) lor cpu.pcl in
               Some { cpu with pc; pch; rw = true; cycle = 6 }
             | RTI ->
               let pcl = cpu.data in
               let sp = (cpu.sp + 1) land 0xFF in
               Some { cpu with pcl; address = sp + 0x0100; sp; rw = true; cycle = 6 }
             | _ -> failwith "Inst not implemented")
          | ZEROPAGE ->
            (match cpu.ir.inst with
             | ASL | LSR | ROR | ROL | INC | DEC ->
               Some { cpu with address = cpu.pc; rw = true; cycle = 1 }
             | _ -> failwith "Inst not implemented")
          | ZEROPAGEX ->
            let data, sr =
              match cpu.ir.inst with
              | ASL -> inst_asl cpu.data cpu.sr
              | LSR -> inst_lsr cpu.data cpu.sr
              | ROR -> inst_ror cpu.data cpu.sr
              | ROL -> inst_rol cpu.data cpu.sr
              | INC -> inst_inc cpu.data cpu.sr
              | DEC -> inst_dec cpu.data cpu.sr
              | _ -> failwith "Inst not implemented"
            in
            Some { cpu with data; sr; rw = false; cycle = 6 }
          | INDEXEDINDIRECT ->
            let pch = cpu.data in
            let address = (pch lsl 8) lor cpu.pcl in
            (* Stdio.printf "pch : %02X, pcl: %02X, %04X\n" pch cpu.pcl address; *)
            (match cpu.ir.inst with
             | STA -> Some { cpu with address; data = cpu.a; rw = false; cycle = 6 }
             | LDA | AND | ORA | EOR | ADC | SBC | CMP ->
               Some { cpu with address; rw = true; cycle = 6 }
             | _ -> failwith "INDEXEDINDIRECT Cycle 5 Not implemnetd")
          | INDIRECTINDEXED ->
            if cpu.pcl land 0x100 = 0x100
            then (
              (* Stdio.printf "%04X %02X %02X\n" cpu.address cpu.pch cpu.pcl; *)
              let address = (cpu.address + 0x100) land 0xFFFF in
              (* Stdio.printf "%04X %02X %02X -> %04X\n" cpu.address cpu.pch cpu.pcl address; *)
              match cpu.ir.inst with
              | STA -> Some { cpu with address; data = cpu.a; rw = false; cycle = 6 }
              | LDA | AND | ORA | EOR | ADC | SBC | CMP ->
                Some { cpu with address; rw = true; cycle = 6 }
              | _ -> failwith "INDIRECTINDEXED Cycle 5 Not implemnetd")
            else (
              match cpu.ir.inst with
              | LDA ->
                let data = cpu.data in
                Some
                  { cpu with
                    a = data
                  ; sr = set_nz cpu.sr data
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | EOR ->
                let data = cpu.data in
                let a = cpu.a lxor data in
                Some
                  { cpu with
                    a
                  ; sr = set_nz cpu.sr a
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | AND ->
                let data = cpu.data in
                let a = cpu.a land data in
                Some
                  { cpu with
                    a
                  ; sr = set_nz cpu.sr a
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | ORA ->
                let data = cpu.data in
                let a = cpu.a lor data in
                Some
                  { cpu with
                    a
                  ; sr = set_nz cpu.sr a
                  ; address = cpu.pc
                  ; rw = true
                  ; cycle = 1
                  }
              | ADC ->
                let data = cpu.data in
                let a, sr = inst_adc cpu.a data cpu.sr in
                Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
              | SBC ->
                let data = cpu.data in
                let a, sr = inst_sbc cpu.a data cpu.sr in
                Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
              | CMP ->
                let data = cpu.data in
                let _, sr = inst_cmp cpu.a data cpu.sr in
                Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
              | STA -> Some { cpu with data = cpu.a; rw = false; cycle = 6 }
              | _ -> failwith "Not implemened")
          | ABSOLUTE ->
            let data, sr =
              match cpu.ir.inst with
              | ASL -> inst_asl cpu.data cpu.sr
              | LSR -> inst_lsr cpu.data cpu.sr
              | ROR -> inst_ror cpu.data cpu.sr
              | ROL -> inst_rol cpu.data cpu.sr
              | INC -> inst_inc cpu.data cpu.sr
              | DEC -> inst_dec cpu.data cpu.sr
              | JSR -> cpu.data, cpu.sr
              | _ -> failwith "Inst not implemented"
            in
            Some { cpu with data; sr; rw = false; cycle = 6 }
          | ABSOLUTEX ->
            (match cpu.ir.inst with
             | LDA ->
               let data = cpu.data in
               Some
                 { cpu with
                   a = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | LDY ->
               let data = cpu.data in
               Some
                 { cpu with
                   y = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | EOR ->
               let data = cpu.data in
               let a = cpu.a lxor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | AND ->
               let data = cpu.data in
               let a = cpu.a land data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ORA ->
               let data = cpu.data in
               let a = cpu.a lor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ADC ->
               let data = cpu.data in
               let a, sr = inst_adc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | SBC ->
               let data = cpu.data in
               let a, sr = inst_sbc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | CMP ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.a data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | STA ->
               let data = cpu.a in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | ASL | LSR | ROR | ROL | INC | DEC ->
               Some { cpu with data = cpu.data; rw = false; cycle = 6 }
             | _ -> failwith "Not implemened")
          | ABSOLUTEY ->
            (match cpu.ir.inst with
             | LDA ->
               let data = cpu.data in
               Some
                 { cpu with
                   a = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | LDX ->
               let data = cpu.data in
               Some
                 { cpu with
                   x = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | EOR ->
               let data = cpu.data in
               let a = cpu.a lxor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | AND ->
               let data = cpu.data in
               let a = cpu.a land data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ORA ->
               let data = cpu.data in
               let a = cpu.a lor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ADC ->
               let data = cpu.data in
               let a, sr = inst_adc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | SBC ->
               let data = cpu.data in
               let a, sr = inst_sbc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | CMP ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.a data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | STA ->
               let data = cpu.a in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | _ -> failwith "Not implemened")
          | _ -> failwith "Addressing not implemented")
       | 6 ->
         (match cpu.ir.mode with
          | IMPLIED ->
            (match cpu.ir.inst with
             | BRK ->
               let address =
                 if cpu.reset then 0xFFFD else if cpu.nmi then 0xFFFB else 0xFFFF
               in
               Some
                 { cpu with address; reset = false; pcl = cpu.data; rw = true; cycle = 7 }
             | RTS ->
               let pc = cpu.pc + 1 in
               Some { cpu with pc; address = pc; rw = true; cycle = 1 }
             | RTI ->
               let pch = cpu.data in
               let pc = (pch lsl 8) lor cpu.pcl in
               Some { cpu with address = pc; pc; rw = true; cycle = 1 }
             | _ -> failwith "Inst not implemented")
          | ZEROPAGEX ->
            (match cpu.ir.inst with
             | ASL | LSR | ROR | ROL | INC | DEC ->
               Some { cpu with address = cpu.pc; rw = true; cycle = 1 }
             | _ -> failwith "Inst not implemented")
          | INDEXEDINDIRECT ->
            (match cpu.ir.inst with
             | LDA ->
               let data = cpu.data in
               Some
                 { cpu with
                   a = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | EOR ->
               let data = cpu.data in
               let a = cpu.a lxor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | AND ->
               let data = cpu.data in
               let a = cpu.a land data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ORA ->
               let data = cpu.data in
               let a = cpu.a lor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ADC ->
               let data = cpu.data in
               let a, sr = inst_adc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | SBC ->
               let data = cpu.data in
               let a, sr = inst_sbc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | CMP ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.a data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | STA ->
               let data = cpu.a in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | _ -> failwith "Not implemened")
          | INDIRECTINDEXED ->
            (match cpu.ir.inst with
             | LDA ->
               let data = cpu.data in
               Some
                 { cpu with
                   a = data
                 ; sr = set_nz cpu.sr data
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | EOR ->
               let data = cpu.data in
               let a = cpu.a lxor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | AND ->
               let data = cpu.data in
               let a = cpu.a land data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ORA ->
               let data = cpu.data in
               let a = cpu.a lor data in
               Some
                 { cpu with
                   a
                 ; sr = set_nz cpu.sr a
                 ; address = cpu.pc
                 ; rw = true
                 ; cycle = 1
                 }
             | ADC ->
               let data = cpu.data in
               let a, sr = inst_adc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | SBC ->
               let data = cpu.data in
               let a, sr = inst_sbc cpu.a data cpu.sr in
               Some { cpu with a; sr; address = cpu.pc; rw = true; cycle = 1 }
             | CMP ->
               let data = cpu.data in
               let _, sr = inst_cmp cpu.a data cpu.sr in
               Some { cpu with sr; address = cpu.pc; rw = true; cycle = 1 }
             | STA ->
               let data = cpu.a in
               Some { cpu with data; address = cpu.pc; rw = true; cycle = 1 }
             | _ -> failwith "Not implemened")
          | ABSOLUTE ->
            (match cpu.ir.inst with
             | ASL | LSR | ROR | ROL | INC | DEC ->
               Some { cpu with address = cpu.pc; rw = true; cycle = 1 }
             | JSR ->
               let pc = (cpu.pch lsl 8) lor cpu.pcl in
               Some { cpu with pc; address = pc; rw = true; cycle = 1 }
             | _ -> failwith "Inst not implemented")
          | ABSOLUTEX ->
            let data, sr =
              match cpu.ir.inst with
              | ASL -> inst_asl cpu.data cpu.sr
              | LSR -> inst_lsr cpu.data cpu.sr
              | ROR -> inst_ror cpu.data cpu.sr
              | ROL -> inst_rol cpu.data cpu.sr
              | INC -> inst_inc cpu.data cpu.sr
              | DEC -> inst_dec cpu.data cpu.sr
              | _ -> failwith "Inst not implemented"
            in
            Some { cpu with data; sr; rw = false; cycle = 7 }
          | _ -> failwith "Addressing not implemented")
       | 7 ->
         (match cpu.ir.mode with
          | IMPLIED ->
            (match cpu.ir.inst with
             | BRK ->
               let pch = cpu.data in
               let address = (pch lsl 8) lor cpu.pcl in
               Some { cpu with address; pc = address; rw = true; cycle = 1 }
             | _ -> failwith "Inst not implemented")
          | ABSOLUTEX ->
            (match cpu.ir.inst with
             | ASL | LSR | ROR | ROL | INC | DEC ->
               Some { cpu with address = cpu.pc; rw = true; cycle = 1 }
             | _ -> failwith "Inst not implemented")
          | _ -> failwith "Addressing not implemented")
       | _ -> failwith "Cycle Unimplemented")
  ;;
end
