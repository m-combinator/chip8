val fetch : State.t -> State.t * Opcode.t
val execute : State.t -> Opcode.t -> State.t
val step : State.t -> State.t
val run_steps_per_frame : int -> State.t -> State.t
val tick_timers : State.t -> State.t
