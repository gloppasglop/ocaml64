module Alu = struct
  (*
      6502 has only PASS, ADD,

      ADD          b     carryin    a+b+carryin  
      SUBSTRACT    ~b    carryin    a+~b+carryin
      INCREMENT    0     1          a+0+1
      COMPARE      ~b    1          a+~b+1
      DECREMENT    255   0          a+255+0
   *)
  type instruction =
    | PASS
    | ADD
    | SUBSTRACT
    | COMPARE
    | AND
    | OR
    | XOR
    | SHIFT_LEFT
    | SHIFT_RIGHT
    | ROTATE_LEFT
    | ROTATE_RIGHT
    | INCREMENT
    | DECREMENT

  type inputs =
    { a : int
    ; b : int
    ; op : instruction
    ; carryin : int
    }

  type outputs =
    { res : int
    ; status : int
    }

  (* Executes arithmentic operation and returns
     results and carry_out, overflow, negative and zero with same bits as the
     status register of the 6502 *)

  let compute alu =
    (* ADD, SUBSTRACT, COMPARE, INCREMENT and DECREMENT just use adder
      with adjusting b and carry depending on the operation
      Just keep the nine first bith. The ninth bit will be the carryout
    *)
    (* Adjust b and carry for ADDER *)
    let a, b, carryin =
      match alu.op with
      | PASS | AND | OR | XOR | SHIFT_LEFT | SHIFT_RIGHT | ROTATE_LEFT | ROTATE_RIGHT ->
        alu.a, alu.b, alu.carryin land 0x01
      | ADD -> alu.a, alu.b, alu.carryin land 0x01
      | SUBSTRACT -> alu.a, lnot alu.b land 0xFF, alu.carryin land 0x01
      | COMPARE -> alu.a, lnot alu.b land 0xFF, 1
      | INCREMENT -> alu.a, 0, 1
      | DECREMENT -> alu.a, 255, 0
    in
    (* TODO: Decimal mode*)
    let result =
      match alu.op with
      | PASS -> a
      | ADD | SUBSTRACT | COMPARE | DECREMENT | INCREMENT -> a + b + carryin
      | AND -> a land b
      | XOR -> a lxor b
      | OR -> a lor b
      | SHIFT_LEFT -> a lsl 1
      | ROTATE_LEFT -> (a lsl 1) lor carryin
      | SHIFT_RIGHT -> a lsr 1
      | ROTATE_RIGHT -> (a lsr 1) lor (carryin lsl 7)
    in
    let carryout =
      match alu.op with
      | ADD | SUBSTRACT | COMPARE -> (result land 0x1FF) lsr 8
      | PASS | DECREMENT | INCREMENT | AND | OR | XOR -> alu.carryin
      | SHIFT_LEFT | ROTATE_LEFT -> a lsr 7
      | SHIFT_RIGHT | ROTATE_RIGHT -> a land 0x01
    in
    let zero = if result land 0xFF = 0 then 0b0000_0010 else 0 in
    let negative = result land 0b1000_0000 in
    let overflow =
      match alu.op with
      | ADD | SUBSTRACT ->
        if
          a land 0b1000_0000 = b land 0b1000_0000
          && a land 0b1000_0000 != result land 0b1000_0000
        then 0b0100_0000
        else 0b0000_0000
      | PASS
      | COMPARE
      | DECREMENT
      | INCREMENT
      | AND
      | OR
      | XOR
      | SHIFT_LEFT
      | ROTATE_LEFT
      | SHIFT_RIGHT
      | ROTATE_RIGHT -> 0
    in
    (* Printf.printf *)
    (* "ALU: a: %d b: %d carryin: %d res: %d carryout: %d zero: %d negative: %d overflow: \ *)
       (* %d\n" *)
    (* a *)
    (* b *)
    (* carryin *)
    (* result *)
    (* carryout *)
    (* zero *)
    (* negative *)
    (* overflow; *)
    result land 0xFF, carryout lor zero lor negative lor overflow
  ;;
end
