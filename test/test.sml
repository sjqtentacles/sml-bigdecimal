(* Dependency-free test runner for the Decimal structure.
 * Prints one line per assertion and exits non-zero if any assertion fails. *)

structure Tests =
struct

structure D = Decimal

(* Bring the rounding constructors into scope unqualified. *)
val HALF_EVEN = D.HALF_EVEN
val HALF_UP = D.HALF_UP
val FLOOR = D.FLOOR
val CEILING = D.CEILING
val TRUNCATE = D.TRUNCATE

val check = Harness.check

fun raisesDiv (thunk : unit -> 'a) : bool =
    (ignore (thunk ()); false) handle General.Div => true | _ => false

fun raisesOverflow (thunk : unit -> 'a) : bool =
    (ignore (thunk ()); false) handle General.Overflow => true | _ => false

fun raisesDomain (thunk : unit -> 'a) : bool =
    (ignore (thunk ()); false) handle General.Domain => true | _ => false

(* parse a literal for brevity; tests assume fromString works, and there is a
 * dedicated fromString section to pin that down independently via fromInt. *)
fun d s = valOf (D.fromString s)

fun run () =
  let
    (* Construction and toString *)
    val () = check "zero prints 0" (D.toString D.zero = "0")
    val () = check "one prints 1" (D.toString D.one = "1")
    val () = check "fromInt 100 prints 100" (D.toString (D.fromInt 100) = "100")
    val () = check "fromInt ~7 prints -7" (D.toString (D.fromInt ~7) = "-7")

    (* fromString / toString round-trips and formatting *)
    val () = check "fromString 3.14" (D.toString (d "3.14") = "3.14")
    val () = check "fromString -0.001" (D.toString (d "-0.001") = "-0.001")
    val () = check "fromString 100" (D.toString (d "100") = "100")
    val () = check "fromString 0.0 keeps scale" (D.toString (d "0.0") = "0.0")
    val () = check "fromString .5 leading dot" (D.toString (d ".5") = "0.5")
    val () = check "fromString 1e3 exponent" (D.toString (d "1e3") = "1000")
    val () = check "fromString 2.5E-2 neg exponent" (D.toString (d "2.5E-2") = "0.025")
    val () = check "fromString ~7 tilde sign" (D.toString (d "~7") = "-7")
    val () = check "fromString +4.2 plus sign" (D.toString (d "+4.2") = "4.2")
    val () = check "fromString empty is NONE" (not (isSome (D.fromString "")))
    val () = check "fromString abc is NONE" (not (isSome (D.fromString "abc")))
    val () = check "fromString 1.2.3 is NONE" (not (isSome (D.fromString "1.2.3")))
    val () = check "fromString 3. is NONE" (not (isSome (D.fromString "3.")))
    (* Oversized exponent: the old code did an unchecked `Int.fromString` on the
     * exponent, raising `Overflow` under MLton's 32-bit `int` (while Poly/ML
     * accepted it) -- a crash and a cross-compiler divergence. The exponent is
     * now bounded and rejected gracefully (NONE) beyond 2^31-1, identically on
     * both compilers. The coefficient is `IntInf`, so a huge mantissa is exact. *)
    val () = check "fromString huge exponent is NONE (no Overflow)"
                   (not (isSome (D.fromString "1e9999999999")))
    val () = check "fromString exponent 2^31 is NONE"
                   (not (isSome (D.fromString "1e2147483648")))
    val () = check "fromString exponent never raises"
                   ((ignore (D.fromString "1e99999999999999999999"); true) handle _ => false)
    val () = check "fromString huge mantissa is exact"
                   (D.toString (d "123456789012345678901234567890")
                      = "123456789012345678901234567890")

    (* The scale, not just the exponent, is bounded by 2^31-1; and a positive
     * exponent may append at most 1000000 zeros. *)
    val () = check "fromString scale 2^31 is NONE"
                   (not (isSome (D.fromString "0.1e-2147483647")))
    val () = check "fromString scale 2^31-1 is accepted"
                   (D.scale (d "1e-2147483647") = 2147483647)
    val () = check "fromString 1e2147483647 is NONE"
                   (not (isSome (D.fromString "1e2147483647")))
    val () = check "fromString 1e1000001 is NONE"
                   (not (isSome (D.fromString "1e1000001")))
    val () = check "fromString 0.1e100002 appends 100001 zeros"
                   (case D.fromString "0.1e100002" of
                        SOME x => D.scale x = 0
                                  andalso String.size (D.toString x) = 100002
                      | NONE => false)
    val () = check "fromString 0e2147483647 = 0, scale 0"
                   (case D.fromString "0e2147483647" of
                        SOME x => D.toString x = "0"
                      | NONE => false)

    (* scale and coeff accessors *)
    val () = check "scale of 3.14 = 2" (D.scale (d "3.14") = 2)
    val () = check "scale of 100 = 0" (D.scale (d "100") = 0)
    val () = check "coeff of 3.14 = 314" (D.coeff (d "3.14") = IntInf.fromInt 314)
    val () = check "coeff of -0.001 = -1" (D.coeff (d "-0.001") = IntInf.fromInt ~1)

    (* Addition / subtraction promote to max scale *)
    val () = check "2.5 + 1.00 = 3.50" (D.toString (D.+ (d "2.5", d "1.00")) = "3.50")
    val () = check "2.5 - 1.00 = 1.50" (D.toString (D.- (d "2.5", d "1.00")) = "1.50")
    val () = check "0.1 + 0.2 = 0.3 exactly" (D.toString (D.+ (d "0.1", d "0.2")) = "0.3")
    val () = check "5 + 0.25 = 5.25" (D.toString (D.+ (d "5", d "0.25")) = "5.25")
    val () = check "1.00 - 1.00 = 0.00" (D.toString (D.- (d "1.00", d "1.00")) = "0.00")

    (* Multiplication accumulates scale *)
    val () = check "1.5 * 2.0 = 3.00" (D.toString (D.* (d "1.5", d "2.0")) = "3.00")
    val () = check "0.1 * 0.1 = 0.01" (D.toString (D.* (d "0.1", d "0.1")) = "0.01")
    val () = check "12 * 12 = 144" (D.toString (D.* (d "12", d "12")) = "144")
    val () = check "-2.5 * 4 = -10.0" (D.toString (D.* (d "-2.5", d "4")) = "-10.0")

    (* Negation *)
    val () = check "negate 3.14 = -3.14" (D.toString (D.~ (d "3.14")) = "-3.14")
    val () = check "negate -3.14 = 3.14" (D.toString (D.~ (d "-3.14")) = "3.14")
    val () = check "negate 0.00 = 0.00" (D.toString (D.~ (d "0.00")) = "0.00")

    (* Division with explicit scale and rounding *)
    val () = check "1/3 scale 1 HALF_UP = 0.3"
                   (D.toString (D.div HALF_UP 1 (d "1", d "3")) = "0.3")
    val () = check "1/3 scale 4 HALF_UP = 0.3333"
                   (D.toString (D.div HALF_UP 4 (d "1", d "3")) = "0.3333")
    val () = check "2/3 scale 1 HALF_UP = 0.7"
                   (D.toString (D.div HALF_UP 1 (d "2", d "3")) = "0.7")
    val () = check "10/4 scale 2 = 2.50"
                   (D.toString (D.div HALF_UP 2 (d "10", d "4")) = "2.50")
    val () = check "1/3 scale 1 CEILING = 0.4"
                   (D.toString (D.div CEILING 1 (d "1", d "3")) = "0.4")
    val () = check "div by zero raises Div"
                   (raisesDiv (fn () => D.div HALF_UP 2 (d "1", d "0")))

    (* setScale rounding modes *)
    val () = check "setScale HALF_EVEN 0 of 2.5 = 2"
                   (D.toString (D.setScale HALF_EVEN 0 (d "2.5")) = "2")
    val () = check "setScale HALF_EVEN 0 of 3.5 = 4"
                   (D.toString (D.setScale HALF_EVEN 0 (d "3.5")) = "4")
    val () = check "setScale HALF_UP 0 of 2.5 = 3"
                   (D.toString (D.setScale HALF_UP 0 (d "2.5")) = "3")
    val () = check "setScale HALF_UP 0 of 2.4 = 2"
                   (D.toString (D.setScale HALF_UP 0 (d "2.4")) = "2")
    val () = check "setScale FLOOR 0 of 2.9 = 2"
                   (D.toString (D.setScale FLOOR 0 (d "2.9")) = "2")
    val () = check "setScale FLOOR 0 of -2.1 = -3"
                   (D.toString (D.setScale FLOOR 0 (d "-2.1")) = "-3")
    val () = check "setScale CEILING 0 of 2.1 = 3"
                   (D.toString (D.setScale CEILING 0 (d "2.1")) = "3")
    val () = check "setScale CEILING 0 of -2.9 = -2"
                   (D.toString (D.setScale CEILING 0 (d "-2.9")) = "-2")
    val () = check "setScale TRUNCATE 0 of 2.9 = 2"
                   (D.toString (D.setScale TRUNCATE 0 (d "2.9")) = "2")
    val () = check "setScale TRUNCATE 0 of -2.9 = -2"
                   (D.toString (D.setScale TRUNCATE 0 (d "-2.9")) = "-2")
    val () = check "setScale HALF_UP 0 of -2.5 = -3"
                   (D.toString (D.setScale HALF_UP 0 (d "-2.5")) = "-3")
    val () = check "setScale up 2.5 -> 2.500"
                   (D.toString (D.setScale HALF_UP 3 (d "2.5")) = "2.500")
    val () = check "setScale negative raises Domain"
                   (raisesDomain (fn () => D.setScale HALF_UP ~1 (d "2.5")))

    (* equal / compare by value across scales *)
    val () = check "2.5 equal 2.50" (D.equal (d "2.5", d "2.50"))
    val () = check "2.5 not equal 2.51" (not (D.equal (d "2.5", d "2.51")))
    val () = check "0 equal 0.00" (D.equal (d "0", d "0.00"))
    val () = check "compare 1.5 2.00 = LESS" (D.compare (d "1.5", d "2.00") = LESS)
    val () = check "compare 2.00 1.5 = GREATER" (D.compare (d "2.00", d "1.5") = GREATER)
    val () = check "compare 2.5 2.50 = EQUAL" (D.compare (d "2.5", d "2.50") = EQUAL)
    val () = check "compare -0.5 0.5 = LESS" (D.compare (d "-0.5", d "0.5") = LESS)

    (* toReal *)
    val () = check "toReal 0.5 = 0.5" (Real.== (D.toReal (d "0.5"), 0.5))
    val () = check "toReal -0.25 = -0.25" (Real.== (D.toReal (d "-0.25"), ~0.25))

    (* correctly rounded, over the whole range of real *)
    fun toReals name (s, x) = check name (Real.== (D.toReal (d s), x))
    fun twoTo k = Real.fromManExp { man = 1.0, exp = k }
    val half = d "0.5"
    val () = toReals "toReal 7e-23" ("7e-23", 7E~23)
    val () = toReals "toReal 0.1" ("0.1", 0.1)
    val () = toReals "toReal -1.1e-300" ("-1.1e-300", ~1.1E~300)
    val () = toReals "toReal 123456789.123456789" ("123456789.123456789", 123456789.123456789)
    val () = check "toReal 1e-20 at scale 320"
                   (Real.== (D.toReal (D.setScale HALF_UP 320 (d "1e-20")), 1E~20))
    val () = toReals "toReal 2^53 + 1 ties to even" ("9007199254740993", 9007199254740992.0)
    val () = toReals "toReal 2^53 + 3 ties to even" ("9007199254740995", 9007199254740996.0)
    val () = toReals "toReal 2^53 + 1.01 rounds up" ("9007199254740993.01", 9007199254740994.0)
    val () = toReals "toReal 2^54 - 1 carries" ("18014398509481983", 18014398509481984.0)
    val () = check "toReal 2^-1074 is the least subnormal"
                   (Real.== (D.toReal (D.pow (half, 1074)), twoTo ~1074)
                    andalso twoTo ~1074 > 0.0)
    val () = check "toReal 2^-1075 ties to zero"
                   (Real.== (D.toReal (D.pow (half, 1075)), 0.0))
    val () = check "toReal 1.5 * 2^-1075 rounds up"
                   (Real.== (D.toReal (D.* (d "1.5", D.pow (half, 1075))), twoTo ~1074))
    val () = check "toReal 1e-2147483647 is 0" (Real.== (D.toReal (d "1e-2147483647"), 0.0))
    val two1024 = D.pow (d "2", 1024)
    val tieTop = D.- (two1024, D.pow (d "2", 970))
    val () = check "toReal 2^1024 is +inf" (Real.== (D.toReal two1024, Real.posInf))
    val () = check "toReal -(2^1024) is -inf"
                   (Real.== (D.toReal (D.~ two1024), Real.negInf))
    val () = check "toReal 2^1024 - 2^970 rounds to +inf"
                   (Real.== (D.toReal tieTop, Real.posInf))
    val () = check "toReal just below that is the largest real"
                   (Real.== (D.toReal (D.- (tieTop, d "0.1")), Real.maxFinite))

    (* Big-coefficient arithmetic (no overflow; the IntInf base) *)
    val big = "123456789012345678901234567890.12"
    val () = check "big value round-trips" (D.toString (d big) = big)
    val () = check "big + big doubles coeff"
                   (D.toString (D.+ (d big, d big)) =
                    "246913578024691357802469135780.24")

    (* round / roundTo with explicit modes *)
    val () = check "round HALF_EVEN 2.5 = 2" (D.toString (D.round HALF_EVEN (d "2.5")) = "2")
    val () = check "round HALF_UP 2.5 = 3" (D.toString (D.round HALF_UP (d "2.5")) = "3")
    val () = check "round HALF_EVEN 3.5 = 4" (D.toString (D.round HALF_EVEN (d "3.5")) = "4")
    val () = check "round HALF_EVEN 1.5 = 2" (D.toString (D.round HALF_EVEN (d "1.5")) = "2")
    val () = check "roundTo HALF_UP 2 of 1.2345 = 1.23"
                   (D.toString (D.roundTo HALF_UP 2 (d "1.2345")) = "1.23")
    val () = check "roundTo HALF_EVEN 2 of 1.225 = 1.22 (ties to even)"
                   (D.toString (D.roundTo HALF_EVEN 2 (d "1.225")) = "1.22")
    val () = check "roundTo HALF_EVEN 2 of 1.235 = 1.24 (ties to even)"
                   (D.toString (D.roundTo HALF_EVEN 2 (d "1.235")) = "1.24")
    val () = check "roundTo HALF_UP 2 of 1.235 = 1.24"
                   (D.toString (D.roundTo HALF_UP 2 (d "1.235")) = "1.24")
    val () = check "roundTo negative raises Domain"
                   (raisesDomain (fn () => D.roundTo HALF_UP ~1 (d "2.5")))

    (* floor / ceil / truncate to integer scale *)
    val () = check "floor 2.9 = 2" (D.toString (D.floor (d "2.9")) = "2")
    val () = check "floor -2.1 = -3" (D.toString (D.floor (d "-2.1")) = "-3")
    val () = check "ceil 2.1 = 3" (D.toString (D.ceil (d "2.1")) = "3")
    val () = check "ceil -2.9 = -2" (D.toString (D.ceil (d "-2.9")) = "-2")
    val () = check "truncate 2.9 = 2" (D.toString (D.truncate (d "2.9")) = "2")
    val () = check "truncate -2.9 = -2" (D.toString (D.truncate (d "-2.9")) = "-2")

    (* pow: integer exponent, exact scale accumulation *)
    val () = check "pow (1.1, 2) = 1.21" (D.toString (D.pow (d "1.1", 2)) = "1.21")
    val () = check "pow (x, 0) = 1" (D.toString (D.pow (d "3.14", 0)) = "1")
    val () = check "pow (2, 10) = 1024" (D.toString (D.pow (d "2", 10)) = "1024")
    val () = check "pow (0.1, 3) = 0.001" (D.toString (D.pow (d "0.1", 3)) = "0.001")
    val () = check "pow (-2, 3) = -8" (D.toString (D.pow (d "-2", 3)) = "-8")
    val () = check "pow result scale 2^31-1 is accepted"
                   (D.scale (D.pow (d "0.1", 2147483647)) = 2147483647)
    val () = check "pow result scale above 2^31-1 raises Overflow"
                   (raisesOverflow (fn () => D.pow (d "0.01", 2147483647)))
    val () = check "* result scale above 2^31-1 raises Overflow"
                   (raisesOverflow (fn () => D.* (d "1e-2147483647", d "0.1")))
    val () = check "pow negative exponent raises Domain"
                   (raisesDomain (fn () => D.pow (d "2", ~1)))

    (* sqrt: Newton on IntInf, truncated to n places, deterministic *)
    val () = check "sqrt 10 of 2 = 1.4142135623"
                   (D.toString (D.sqrt 10 (d "2")) = "1.4142135623")
    val () = check "sqrt 0 of 4 = 2" (D.toString (D.sqrt 0 (d "4")) = "2")
    val () = check "sqrt 2 of 2 = 1.41" (D.toString (D.sqrt 2 (d "2")) = "1.41")
    val () = check "sqrt 4 of 2 = 1.4142" (D.toString (D.sqrt 4 (d "2")) = "1.4142")
    val () = check "sqrt 5 of 9 = 3.00000" (D.toString (D.sqrt 5 (d "9")) = "3.00000")
    val () = check "sqrt 3 of 0 = 0.000" (D.toString (D.sqrt 3 (d "0")) = "0.000")
    (* sqrt(2)^2 stays within the chosen scale: result^2 <= 2 < (result + ulp)^2 *)
    val approx = D.sqrt 6 (d "2")
    val () = check "sqrt 6 of 2 squared <= 2"
                   (D.compare (D.* (approx, approx), d "2") <> GREATER)
    val () = check "sqrt 6 of 2 squared within 10^-5 of 2"
                   (D.compare (D.- (d "2", D.* (approx, approx)), d "0.00001") = LESS)
    val () = check "sqrt negative raises Domain"
                   (raisesDomain (fn () => D.sqrt 4 (d "-2")))
    val () = check "sqrt negative scale raises Domain"
                   (raisesDomain (fn () => D.sqrt ~1 (d "2")))

    (* ------------- Decimal: properties (sml-check) ------------- *)
    val () = Harness.section "Decimal: properties (sml-check)"

    (* Generator: builds a decimal literal string like "-1234.0067" by hand,
     * digit by digit, with a bounded integer part (<=9 digits, safe as a
     * host int on both compilers) and a fixed-width fractional part of 0..4
     * digits (padded with leading zeros so the resulting scale is exactly
     * `fracDigits`). No reals are ever formatted, so fromString/toString
     * are exact scaled-integer round-trips and cannot diverge between
     * MLton and Poly/ML. *)
    fun padLeft n s = if String.size s >= n then s
                       else padLeft n ("0" ^ s)

    fun pow10 n =
      List.foldl (fn (_, acc) => acc * 10) 1 (List.tabulate (n, fn _ => ()))

    val genDecimalStr : string Check.gen =
      Check.bind Check.bool (fn neg =>
      Check.bind (Check.choose (0, 999999999)) (fn intPart =>
      Check.bind (Check.elements [0, 1, 2, 3, 4]) (fn fracDigits =>
      Check.map
        (fn fracVal =>
           let
             val sign = if neg andalso intPart <> 0 then "-" else ""
             val intStr = Int.toString intPart
             val fracStr =
               if fracDigits = 0 then ""
               else "." ^ padLeft fracDigits (Int.toString fracVal)
           in sign ^ intStr ^ fracStr end)
        (Check.choose (0, (if fracDigits = 0 then 1 else pow10 fracDigits) - 1)))))

    fun genDecimal () : D.t Check.gen =
      Check.map (fn s => valOf (D.fromString s)) genDecimalStr

    val show = D.toString

    (* a + b - b = a *)
    val () =
      Harness.check "prop: a + b - b = a"
        (case Check.quickCheck
                (Check.forAll
                   (Check.tuple2 (genDecimal (), genDecimal ()))
                   (fn (a, b) => show a ^ " " ^ show b)
                   (fn (a, b) => D.equal (D.- (D.+ (a, b), b), a))) of
             Check.Passed _ => true
           | Check.Failed _ => false)

    (* a * b commutes *)
    val () =
      Harness.check "prop: a * b commutes"
        (case Check.quickCheck
                (Check.forAll
                   (Check.tuple2 (genDecimal (), genDecimal ()))
                   (fn (a, b) => show a ^ " " ^ show b)
                   (fn (a, b) => D.equal (D.* (a, b), D.* (b, a)))) of
             Check.Passed _ => true
           | Check.Failed _ => false)

    (* toString/fromString round-trips *)
    val () =
      Harness.check "prop: toString/fromString round-trips"
        (case Check.quickCheck
                (Check.forAll
                   (genDecimal ())
                   show
                   (fn a => D.equal (valOf (D.fromString (D.toString a)), a))) of
             Check.Passed _ => true
           | Check.Failed _ => false)
  in
    Harness.run ()
  end

end
