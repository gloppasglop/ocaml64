module Cia = struct
  (*
REG
0   PRA
1   PRB
2   DDRA
3   DDRB
4   TA LO
5   TA HI
6   TB LO
7   TB HI
8   TOD 10TH
9   TOD SEC
A   TOD MIN
B   TOD HR
C   SDR
D   ICR
E   CRA
F   CRB
*)

  type chip =
    { (* REGISTERS *)
      pra : int
    ; prb : int
    ; ddra : int
    ; ddrb : int
      (* ; talo : int *)
      (* ; tahi : int *)
    ; ta : int
    ; tb : int
      (* ; tblo : int *)
      (* ; tbhi : int *)
    ; tod10th : int
    ; todsec : int
    ; todmin : int
    ; todhr : int
    ; sdr : int
    ; icr : int
    ; cra : int
    ; crb : int (* LATCHES *)
    ; tal : int
      (* ; tallo : int *)
      (* ; talhi : int *)
    ; tbl : int
      (* ; tbllo : int *)
      (* ; tblhi : int (* PINS *) *)
    ; phy2 : bool (* phy2 , OUT*)
    ; csb : bool (*/CS Chip Select *)
    ; rw : bool (* R/W Read/Write *)
    ; resetb : bool (* /RES - Inverted *)
    ; rs : int (* Pins rs0 to rs3 - Register Select *)
    ; data : int (* Pins DB0 to DB7 *)
    ; irqb : bool (* /IRQ *)
    ; pa : int (* PA0-PA7 *)
    ; pb : int (* PB0-PB7 *)
    ; pcb : bool (* /PC *)
    ; flagb : bool (* /FLAG *)
    ; sp : bool (* Serial port buffer *)
    ; cnt : bool (* Stack pointer *)
    ; cia : int
    }

  let create cia =
    { pra = 0
    ; prb = 0
    ; ddra = 0
    ; ddrb = 0
    ; ta =
        0
        (* ; talo = 0 *)
        (* ; tahi = 0 *)
    ; tb =
        0
        (* ; tblo = 0 *)
        (* ; tbhi = 0 *)
    ; tod10th = 0
    ; todsec = 0
    ; todmin = 0
    ; todhr = 0
    ; sdr = 0
    ; icr = 0
    ; cra = 0
    ; crb = 0 (* LATCHES *)
    ; tal =
        0
        (* ; tallo = 0 *)
        (* ; talhi = 0 *)
    ; tbl =
        0
        (* ; tbllo = 0 *)
        (* ; tblhi = 0 (* PINS *) *)
    ; phy2 = false (* phy2 , OUT*)
    ; csb = true (*/CS Chip Select *)
    ; rw = true (* R/W Read/Write *)
    ; resetb = false (* /RES - Inverted *)
    ; rs = 0 (* Pins rs0 to rs3 - Register Select *)
    ; data = 0
    ; irqb = true (* /IRQ *)
    ; pa = 0 (* PA0-PA7 *)
    ; pb = 0 (* PB0-PB7 *)
    ; pcb = true (* /PC *)
    ; flagb = true (* /FLAG *)
    ; sp = false (* Seria Port Buffer *)
    ; cnt = false
    ; cia
    }
  ;;

  let read chip =
    match chip.rs with
    | 0 ->
      let data = chip.pra land chip.ddra lor (chip.pa land (lnot chip.ddra land 0xFF)) in
      { chip with data; pcb = false }
    | 1 ->
      (* Stdio.printf "READING CIA PRB: %02X\n%!" chip.pb; *)
      let data = chip.prb land chip.ddrb lor (chip.pb land (lnot chip.ddrb land 0xFF)) in
      { chip with data; pcb = true }
      (* TODO: Handle timer than can influence PB7 and PB6 *)
    | 2 -> { chip with data = chip.ddra; pcb = false }
    | 3 -> { chip with data = chip.ddrb; pcb = false }
    | 4 -> { chip with data = chip.ta land 0xFF; pcb = false }
    | 5 -> { chip with data = chip.ta lsr 8; pcb = false }
    | 6 -> { chip with data = chip.tb land 0xFF; pcb = false }
    | 7 -> { chip with data = chip.tb lsr 8; pcb = false }
    | 8 ->
      { chip with data = chip.tod10th; pcb = false }
      (* TODO Read on tod10th should release the latch on TOD *)
    | 9 ->
      { chip with data = chip.todsec; pcb = false }
      (* TODO Should probably use the latchd value *)
    | 10 ->
      { chip with data = chip.todmin; pcb = false }
      (* TODO Should probably use the latchd value *)
    | 11 ->
      { chip with data = chip.todhr; pcb = false }
      (* TODO Read on todhr should latch todh *)
    | 12 -> { chip with data = chip.sdr; pcb = false }
    | 13 ->
      { chip with data = chip.icr land 0b1001_1111; icr = 0; irqb = true; pcb = false }
    | 14 -> { chip with data = chip.cra land 0b1110_1111; pcb = false }
    | 15 -> { chip with data = chip.crb land 0b1110_1111; pcb = false }
    | _ -> failwith "TODO"
  ;;

  let write chip =
    (* TODO : *)
    match chip.rs with
    | 0 ->
      (* PortA = value | (PortA & (~DDRA & 0xFF)); *)
      (* let pa = chip.data lor (chip.pa land (lnot chip.ddra land 0xFF)) in *)
      (* let pa = 0x00 in *)
      (* Stdio.printf *)
      (* "A: Writing %02X Before: pra: %02X ddra: %02X pa: %02X After: pa=pra=%02X\n" *)
      (* chip.data *)
      (* chip.pra *)
      (* chip.ddra *)
      (* chip.pa *)
      (* pa; *)
      (* { chip with pa; pra = pa; pcb = false } *)
      { chip with pra = chip.data; pcb = false }
    | 1 ->
      (* let pb = chip.prb lor (chip.data land chip.ddrb) in *)
      (* let pb = chip.data lor (chip.pb land (lnot chip.ddrb land 0xFF)) in *)
      (* Stdio.printf *)
      (* "B: Writing %02X Before: prb: %02X ddrb: %02X pb: %02X After: pb=prb=%02X\n" *)
      (* chip.data *)
      (* chip.prb *)
      (* chip.ddrb *)
      (* chip.pb *)
      (* pb; *)
      { chip with prb = chip.data; pcb = false }
      (* TODO: Handle timer than can influence PB7 and PB6 *)
    | 2 -> { chip with ddra = chip.data; pcb = false }
    | 3 -> { chip with ddrb = chip.data; pcb = false }
    | 4 ->
      let tal = chip.tal land 0xFF00 lor chip.data in
      { chip with tal; pcb = false }
    | 5 ->
      let tal = chip.tal land 0x00FF lor (chip.data lsl 8) in
      if chip.cra land 0b0000_0001 = 0
      then
        (* The timer is stopped load the time latch*)
        { chip with ta = tal; tal; pcb = false }
      else (* The time is started , just update latch*)
        { chip with tal; pcb = false }
    | 6 ->
      let tbl = chip.tbl land 0xFF00 lor chip.data in
      { chip with tbl; pcb = false }
    | 7 ->
      let tbl = chip.tbl land 0x00FF lor (chip.data lsl 8) in
      if chip.crb land 0b0000_0001 = 0
      then
        (* The timer is stopped load the time latch*)
        { chip with tb = tbl; tbl; pcb = false }
      else (* The time is started , just update latch*)
        { chip with tbl; pcb = false }
    | 8 ->
      { chip with tod10th = chip.data; pcb = false }
      (* TODO More complex than that see datasheet *)
    | 9 ->
      { chip with todsec = chip.data; pcb = false }
      (* TODO More complex than that see datasheet *)
    | 10 ->
      { chip with todmin = chip.data; pcb = false }
      (* TODO More complex than that see datasheet *)
    | 11 ->
      { chip with todhr = chip.data; pcb = false }
      (* TODO More complex than that see datasheet *)
    | 12 ->
      { chip with sdr = chip.data; pcb = false }
      (* TODO More complex than that see datasheet *)
    | 13 ->
      (* Stdio.printf *)
      (* "Writing ICR: icr: %02X data: %02X Set/Clear %b\n" *)
      (* chip.icr *)
      (* chip.data *)
      (* (chip.data land 0x80 = 0x80); *)
      if chip.data land 0x80 = 0x80
      then
        { chip with
          icr = chip.data land 0b0111_1111 lor chip.icr
        ; irqb = true
        ; pcb = false
        }
      else { chip with icr = chip.icr land (lnot chip.data land 0xFF); pcb = false }
    (* TODO: Handle forceload read/write *)
    | 14 ->
      (*
          If we start the timer then we should set the toggle/pulse
          high
          We check if start bit is set. If it was already set then we jist
          load data into cra else we set the toggle bit high in the cra
        *)
      (* Stdio.printf "Writing to CRA : cra: %02X data: %02X\n" chip.cra chip.data; *)
      let cra =
        if chip.data land 0b0000_0001 = 1
        then
          if chip.cra land 0b0000_0001 = 0 then chip.data lor 0b0000_0100 else chip.data
        else chip.data
      in
      (* Stdio.printf *)
      (* "Wrote to CRA : cra before: %02X cra after: %02X data: %02X\n" *)
      (* chip.cra *)
      (* cra *)
      (* chip.data; *)
      { chip with cra; pcb = false }
    | 15 ->
      let crb =
        if chip.data land 0b0000_0001 = 1
        then
          if chip.crb land 0b0000_0001 = 0 then chip.data lor 0b0000_0100 else chip.data
        else chip.data
      in
      { chip with crb; pcb = false }
    | _ -> failwith "TODO"
  ;;

  let handle_timer_a chip =
    (* TIMER A *)
    let cra = chip.cra in
    (* Check if force load and timer started *)
    let chip =
      match cra land 0b0001_0000 with
      | 0 ->
        (* This is Not a force load *)
        (* Check Timer IN Mode *)
        let ta =
          match cra land 0b0010_0001 with
          | 0b0000_0001 ->
            (* Count phy2 pulses *)
            if chip.phy2 then chip.ta - 1 else chip.ta
          | 0b0010_0001 ->
            (* Count CNT *)
            if chip.cnt then chip.ta - 1 else chip.ta
          | _ ->
            (* Timer is stopped *)
            chip.ta
        in
        (* Check if we underflow *)
        (* Stdio.printf "Before Write rs: %02X data: %02X\n" chip.rs chip.data; *)
        (* Stdio.printf "Before Write ta : %02X%02X\n" chip.tahi chip.talo; *)
        (* Stdio.printf "Before Write  tal : %02X%02X\n" chip.talhi chip.tallo; *)
        (* Stdio.printf "Before Write  ta : %04X\n" ta; *)
        if ta < 0
        then (
          (* Underflow *)
          (* PortB output *)
          (* Stdio.printf "UNDERFLOW\n"; *)
          let pb =
            match cra land 0b0000_0010 with
            | 0 ->
              (* PBON not set *)
              chip.pb
            | _ ->
              (* PBON is set *)
              (match cra land 0b0000_0100 with
               | 0 ->
                 (* Pulse mode *)
                 chip.pb lor 0b0100_0000
                 (* TODO: this should be the case for one cycle only *)
               | _ ->
                 (* Toggle mode *)
                 chip.pb lxor 0b0100_0000)
          in
          (* Check Continuous mode *)
          match cra land 0b000_1000 with
          | 0 ->
            (* This is continuous mode *)
            (* reload timerA with latched values *)

            (* set interrupt bit of icr regardless of the mask *)
            (* set irqb to low only if timerA interrupt is not masked *)
            (* set icr bit 8 to high only if timerA interrupt is not masked *)
            let irqb, icr =
              if chip.icr land 0b0000_0001 = 0b0000_0001
              then false, chip.icr lor 0b1000_0001
              else chip.irqb, chip.icr lor 0b0000_0001
            in
            { chip with ta = chip.tal; irqb; pb; icr }, true
          | _ ->
            (* This is on-shot mode. So we stop timer *)
            let irqb, icr =
              if chip.icr land 0b0000_0001 = 0b0000_0001
              then false, chip.icr lor 0b1000_0001
              else chip.irqb, chip.icr lor 0b0000_0001
            in
            ( { chip with
                ta = chip.tal
              ; irqb
              ; icr
              ; cra = chip.cra land 0b1111_1110 (* stop timer *)
              ; pb
              }
            , true ))
        else
          (* No underflow, just store decreased timers *)
          { chip with ta }, false
      | _ ->
        (* This is a force load *)
        { chip with ta = chip.tal; cra = chip.cra land 0b1110_1111 }, false
    in
    chip
  ;;

  let handle_timer_b (chip, underflow) =
    (* TIMER B *)
    let crb = chip.crb in
    (* Check if force load and timer started *)
    let chip =
      match crb land 0b0001_0000 with
      | 0 ->
        (* This is Not a force load *)
        (* Check Timer IN Mode *)
        let tb =
          match crb land 0b0110_0001 with
          | 0b0000_0001 ->
            (* Count phy2 pulses *)
            if chip.phy2 then chip.tb - 1 else chip.tb
          | 0b0010_0001 ->
            (* Count CNT *)
            if chip.cnt then chip.tb - 1 else chip.tb
          | 0b0100_0001 ->
            (* Count TA underflow *)
            if underflow then chip.tb - 1 else chip.tb
          | 0b0110_0001 ->
            (* Count TA underflow while CNT high*)
            if underflow && chip.cnt then chip.tb - 1 else chip.tb
          | _ ->
            (* Timer is stopped *)
            chip.tb
        in
        (* Check if we underflow *)
        if tb < 0
        then (
          (* Underflow *)
          (* PortB output *)
          let pb =
            match crb land 0b0000_0010 with
            | 0 ->
              (* PBON not set *)
              chip.pb
            | _ ->
              (* PBON is set *)
              (match crb land 0b0000_0100 with
               | 0 ->
                 (* Pulse mode *)
                 chip.pb lor 0b1000_0000
                 (* TODO: this should be the case for one cycle only *)
               | _ ->
                 (* Toggle mode *)
                 chip.pb lxor 0b1000_0000)
          in
          (* Check Continuous mode *)
          match crb land 0b000_1000 with
          | 0 ->
            (* This is continuous mode *)
            (* reload timerA with latched values *)

            (* set interrupt bit of icr regardless of the mask *)
            (* set irqb to low only if timerA interrupt is not masked *)
            (* set icr bit 8 to high only if timerA interrupt is not masked *)
            let irqb, icr =
              if chip.icr land 0b0000_0001 = 0b0000_0001
              then false, chip.icr lor 0b1000_0001
              else chip.irqb, chip.icr lor 0b0000_0001
            in
            { chip with tb = chip.tbl; irqb; pb; icr }
          | _ ->
            (* This is on-shot mode. So we stop timer *)
            let irqb, icr =
              if chip.icr land 0b0000_0001 = 0b0000_0001
              then false, chip.icr lor 0b1000_0001
              else chip.irqb, chip.icr lor 0b0000_0001
            in
            { chip with
              tb = chip.tbl
            ; irqb
            ; icr
            ; crb = chip.crb land 0b1111_1110 (* stop timer *)
            ; pb
            })
        else
          (* No underflow, just store decreased timers *)
          { chip with tb }
      | _ ->
        (* This is a force load *)
        { chip with tb = chip.tbl; crb = chip.crb land 0b1110_1111 }
    in
    chip
  ;;

  let tick chip =
    let chip' =
      (* Handle read/write *)
      match chip.csb with
      | true -> chip |> handle_timer_a |> handle_timer_b
      | false ->
        (match chip.phy2 with
         | true ->
           (match chip.rw with
            | true -> chip |> handle_timer_a |> handle_timer_b |> read
            | false ->
              (* Stdio.printf *)
              (* "Tick CIA(%d): phy2: %b csb: %b rw: %b %02X %02X\n" *)
              (* chip.cia *)
              (* chip.phy2 *)
              (* chip.csb *)
              (* chip.rw *)
              (* chip.rs *)
              (* chip.data; *)
              chip |> write |> handle_timer_a |> handle_timer_b)
         | false -> failwith "Not implemented")
    in
    (* Handle TOD *)
    (* Handle RESET *)
    (* Handle Shift Register *)
    (*Handle /FLAG*)
    chip'
  ;;
end
