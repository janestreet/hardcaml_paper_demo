(** Software model of the 1D convolution with fixed-point arithmetic modeling. *)

module Precision = Hardcaml_computation_dsl.Precision

type t

(** Create a software model with the given kernel weights. *)
val create : Precision.t -> kernel:float list -> t

(** Clear the shift register state, keeping the same kernel. *)
val clear : t -> t

(** Push a new input value and return the convolution output. Models the fixed-point
    arithmetic including quantization and overflow. *)
val push_float : t -> float -> float
