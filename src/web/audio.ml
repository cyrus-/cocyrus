(* Gentle Web Audio API chime synthesizer for Pomodoro completions.
   Zero external audio asset dependencies. *)

open Js_of_ocaml

let play_tone ~ctx ~freq ~start_offset ~duration ~gain_peak =
  let now : float = Js.Unsafe.get ctx (Js.string "currentTime") in
  let t0 = now +. start_offset in
  let osc = Js.Unsafe.meth_call ctx "createOscillator" [||] in
  let gain = Js.Unsafe.meth_call ctx "createGain" [||] in
  let dest = Js.Unsafe.get ctx (Js.string "destination") in
  Js.Unsafe.set osc (Js.string "type") (Js.string "sine");
  let freq_param = Js.Unsafe.get osc (Js.string "frequency") in
  ignore (Js.Unsafe.meth_call freq_param "setValueAtTime" [| Js.Unsafe.inject freq; Js.Unsafe.inject t0 |]);
  let gain_param = Js.Unsafe.get gain (Js.string "gain") in
  ignore (Js.Unsafe.meth_call gain_param "setValueAtTime" [| Js.Unsafe.inject 0.0001; Js.Unsafe.inject t0 |]);
  ignore (Js.Unsafe.meth_call gain_param "exponentialRampToValueAtTime" [| Js.Unsafe.inject gain_peak; Js.Unsafe.inject (t0 +. 0.025) |]);
  ignore (Js.Unsafe.meth_call gain_param "exponentialRampToValueAtTime" [| Js.Unsafe.inject 0.0001; Js.Unsafe.inject (t0 +. duration) |]);
  ignore (Js.Unsafe.meth_call osc "connect" [| gain |]);
  ignore (Js.Unsafe.meth_call gain "connect" [| dest |]);
  ignore (Js.Unsafe.meth_call osc "start" [| Js.Unsafe.inject t0 |]);
  ignore (Js.Unsafe.meth_call osc "stop" [| Js.Unsafe.inject (t0 +. duration +. 0.05) |])

let make_ctx () =
  let g = Js.Unsafe.global in
  let ctor =
    let a = Js.Unsafe.get g (Js.string "AudioContext") in
    if Js.Optdef.test a then a
    else Js.Unsafe.get g (Js.string "webkitAudioContext")
  in
  if Js.Optdef.test ctor then Some (Js.Unsafe.new_obj ctor [||]) else None

let play_focus_complete () =
  try
    match make_ctx () with
    | None -> ()
    | Some ctx ->
        (* Warm C5 -> E5 -> G5 acoustic bell chime *)
        play_tone ~ctx ~freq:523.25 ~start_offset:0.0 ~duration:0.7 ~gain_peak:0.16;
        play_tone ~ctx ~freq:659.25 ~start_offset:0.16 ~duration:0.75 ~gain_peak:0.15;
        play_tone ~ctx ~freq:783.99 ~start_offset:0.32 ~duration:1.1 ~gain_peak:0.14
  with _ -> ()

let play_break_complete () =
  try
    match make_ctx () with
    | None -> ()
    | Some ctx ->
        play_tone ~ctx ~freq:587.33 ~start_offset:0.0 ~duration:0.6 ~gain_peak:0.13;
        play_tone ~ctx ~freq:880.0 ~start_offset:0.18 ~duration:0.8 ~gain_peak:0.12
  with _ -> ()
