(* test_oracle.sml -- the table-driven decoder against the bit-at-a-time one.

   `Oracle` (test/oracle.sml) is the decoder as it was before lookup tables and
   bulk copies. On valid streams the two must give the same bytes; on damaged
   streams the same `Inflate` message, since both walk the same bits in the
   same order. *)

structure OracleTests =
struct
  structure I = Inflate
  open Support

  val raws =
    [ ("stored", Fixtures.stored_comp)
    , ("fixed", Fixtures.fixed_comp)
    , ("dynamic", Fixtures.dynamic_comp)
    , ("backref", Fixtures.backref_comp)
    , ("large", Fixtures.large_comp)
    , ("empty", Fixtures.empty_comp)
    , ("mixed", Fixtures.mixed_comp)
    , ("longcode", Fixtures.longcode_comp)
    , ("ff", Fixtures.ff_comp)
    , ("far", Fixtures.far_comp)
    , ("dict_raw", Fixtures.dict_raw_comp)
    , ("ok_dist_edge", Fixtures.ok_dist_edge_comp) ]

  fun same v = outcome (fn () => I.inflate v) = outcome (fn () => Oracle.inflate v)

  (* every single-bit flip of a stream (every `step`-th byte for long ones) *)
  fun flipFailures (v, step) =
    countFailures (Word8Vector.length v * 8,
                   fn k => (k div 8) mod step <> 0 orelse same (flipBit (v, k div 8, k mod 8)))

  fun run () =
    let
      val _ = Harness.section "same output as the bit-at-a-time decoder"
      val () = List.app (fn (name, v) => Harness.check name (same v)) raws
      val () = List.app
                 (fn (name, _, v) => Harness.check ("malformed: " ^ name) (same v))
                 Fixtures.bad_raw

      val _ = Harness.section "same result on every proper prefix"
      val () = List.app
                 (fn (name, v) =>
                    Harness.checkInt name
                      (0, countFailures (Word8Vector.length v, fn n => same (prefix (v, n)))))
                 [ ("stored", Fixtures.stored_comp)
                 , ("fixed", Fixtures.fixed_comp)
                 , ("dynamic", Fixtures.dynamic_comp)
                 , ("backref", Fixtures.backref_comp)
                 , ("empty", Fixtures.empty_comp)
                 , ("mixed", Fixtures.mixed_comp)
                 , ("far", Fixtures.far_comp) ]

      val _ = Harness.section "same result after every single-bit flip"
      val () = List.app
                 (fn (name, v, step) => Harness.checkInt name (0, flipFailures (v, step)))
                 [ ("stored", Fixtures.stored_comp, 1)
                 , ("fixed", Fixtures.fixed_comp, 1)
                 , ("dynamic", Fixtures.dynamic_comp, 1)
                 , ("backref", Fixtures.backref_comp, 1)
                 , ("empty", Fixtures.empty_comp, 1)
                 , ("mixed", Fixtures.mixed_comp, 1)
                 , ("far (every 3rd byte)", Fixtures.far_comp, 3)
                 , ("large (every 7th byte)", Fixtures.large_comp, 7)
                 , ("longcode (every 97th byte)", Fixtures.longcode_comp, 97) ]
    in
      ()
    end
end
