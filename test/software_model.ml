open Core
module Precision = Hardcaml_computation_dsl.Precision

(* Fixed-point quantization for inputs: uses round-to-nearest to match driver behavior *)
let quantize_input ~f_bits ~total_bits (f : float) : float =
  let s = Float.of_int (1 lsl f_bits) in
  let scaled = Float.round_nearest (f *. s) in
  (* Clamp to signed range *)
  let max_val = Float.of_int ((1 lsl (total_bits - 1)) - 1) in
  let min_val = Float.of_int (-(1 lsl (total_bits - 1))) in
  let clamped = Float.clamp_exn scaled ~min:min_val ~max:max_val in
  clamped /. s
;;

(* Fixed-point quantization for output: uses floor (round toward -∞) to match hardware's
   default rounding mode in safe_resize *)
let quantize_output ~f_bits ~total_bits (f : float) : float =
  let s = Float.of_int (1 lsl f_bits) in
  let scaled = Float.round_down (f *. s) in
  (* Clamp to signed range *)
  let max_val = Float.of_int ((1 lsl (total_bits - 1)) - 1) in
  let min_val = Float.of_int (-(1 lsl (total_bits - 1))) in
  let clamped = Float.clamp_exn scaled ~min:min_val ~max:max_val in
  clamped /. s
;;

type t =
  { kernel : float array
  ; shift_reg : float array
  ; f_bits : int
  ; total_bits : int
  }

let create (precision : Precision.t) ~kernel =
  let f_bits = precision.f_bits in
  let total_bits = Precision.width precision in
  let window_size = List.length kernel in
  let kernel_quantized =
    Array.of_list (List.map kernel ~f:(quantize_input ~f_bits ~total_bits))
  in
  { kernel = kernel_quantized
  ; shift_reg = Array.create ~len:window_size 0.0
  ; f_bits
  ; total_bits
  }
;;

let clear t =
  let window_size = Array.length t.kernel in
  { t with shift_reg = Array.create ~len:window_size 0.0 }
;;

let push_float t (input : float) =
  let window_size = Array.length t.kernel in
  let f_bits = t.f_bits in
  let total_bits = t.total_bits in
  let input_quantized = quantize_input ~f_bits ~total_bits input in
  (* Shift elements FIRST: oldest drops out, everything shifts down, new input goes to
     end. The hardware pipelines the start signal by 1 cycle, so the computation sees the
     shift register state AFTER the new input has been shifted in. *)
  for i = 0 to window_size - 2 do
    t.shift_reg.(i) <- t.shift_reg.(i + 1)
  done;
  t.shift_reg.(window_size - 1) <- input_quantized;
  (* THEN compute dot product using the updated shift register state *)
  let sum = ref 0.0 in
  for i = 0 to window_size - 1 do
    sum := !sum +. (t.shift_reg.(i) *. t.kernel.(i))
  done;
  (* Quantize output back to element precision using floor rounding to match hardware's
     safe_resize default behavior *)
  quantize_output ~f_bits ~total_bits !sum
;;
