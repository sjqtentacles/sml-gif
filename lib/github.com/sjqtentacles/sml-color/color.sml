(* color.sml

   Implementation of COLOR. Channels are reals in [0,1]; hue in degrees. *)

structure Color :> COLOR =
struct
  type rgb  = { r : real, g : real, b : real }
  type rgba = { r : real, g : real, b : real, a : real }
  type hsv  = { h : real, s : real, v : real }
  type hsl  = { h : real, s : real, l : real }
  type lab  = { l : real, a : real, b : real }
  type lch  = { l : real, c : real, h : real }

  (* NaN maps to 0.0, so everything downstream (roundEven) stays total. *)
  fun clamp01 (x : real) =
    if x > 1.0 then 1.0 else if x >= 0.0 then x else 0.0
  fun wrapHue h =
    if not (Real.isFinite h) then 0.0
    else
      let
        val m = Real.rem (h, 360.0)
        val w = if m < 0.0 then m + 360.0 else m
      in
        (* a tiny negative m makes the sum round to exactly 360.0 *)
        if w >= 360.0 then 0.0 else w
      end

  fun clampRgb ({r,g,b} : rgb) : rgb =
    { r = clamp01 r, g = clamp01 g, b = clamp01 b }
  fun clampRgba ({r,g,b,a} : rgba) : rgba =
    { r = clamp01 r, g = clamp01 g, b = clamp01 b, a = clamp01 a }

  fun rgbToRgba a ({r,g,b} : rgb) : rgba = { r = r, g = g, b = b, a = a }
  fun rgbaToRgb ({r,g,b,a=_} : rgba) : rgb = { r = r, g = g, b = b }

  fun maxR (a, b) : real = if a > b then a else b
  fun minR (a, b) : real = if a < b then a else b

  (* Hue from rgb given max, min channels and chroma. *)
  fun hueOf (r, g, b, mx, c) =
    if Real.== (c, 0.0) then 0.0
    else
      let
        val h =
          if Real.== (mx, r) then Real.rem ((g - b) / c, 6.0)
          else if Real.== (mx, g) then (b - r) / c + 2.0
          else (r - g) / c + 4.0
      in
        wrapHue (h * 60.0)
      end

  fun rgbToHsv ({r,g,b} : rgb) : hsv =
    let
      val mx = maxR (r, maxR (g, b))
      val mn = minR (r, minR (g, b))
      val c = mx - mn
      val s = if Real.== (mx, 0.0) then 0.0 else c / mx
    in
      { h = hueOf (r, g, b, mx, c), s = s, v = mx }
    end

  fun hsvToRgb ({h,s,v} : hsv) : rgb =
    let
      val h = wrapHue h
      val c = v * s
      val hp = h / 60.0
      val x = c * (1.0 - Real.abs (Real.rem (hp, 2.0) - 1.0))
      val (r1, g1, b1) =
        if hp < 1.0 then (c, x, 0.0)
        else if hp < 2.0 then (x, c, 0.0)
        else if hp < 3.0 then (0.0, c, x)
        else if hp < 4.0 then (0.0, x, c)
        else if hp < 5.0 then (x, 0.0, c)
        else (c, 0.0, x)
      val m = v - c
    in
      { r = r1 + m, g = g1 + m, b = b1 + m }
    end

  fun rgbToHsl ({r,g,b} : rgb) : hsl =
    let
      val mx = maxR (r, maxR (g, b))
      val mn = minR (r, minR (g, b))
      val c = mx - mn
      val l = (mx + mn) / 2.0
      val s =
        if Real.== (c, 0.0) then 0.0
        (* c / (1 - |2l - 1|), written so nothing cancels near black/white *)
        else if l <= 0.5 then c / (mx + mn)
        else c / (2.0 - mx - mn)
    in
      { h = hueOf (r, g, b, mx, c), s = s, l = l }
    end

  fun hslToRgb ({h,s,l} : hsl) : rgb =
    let
      val h = wrapHue h
      val c = (1.0 - Real.abs (2.0 * l - 1.0)) * s
      val hp = h / 60.0
      val x = c * (1.0 - Real.abs (Real.rem (hp, 2.0) - 1.0))
      val (r1, g1, b1) =
        if hp < 1.0 then (c, x, 0.0)
        else if hp < 2.0 then (x, c, 0.0)
        else if hp < 3.0 then (0.0, c, x)
        else if hp < 4.0 then (0.0, x, c)
        else if hp < 5.0 then (x, 0.0, c)
        else (c, 0.0, x)
      val m = l - c / 2.0
    in
      { r = r1 + m, g = g1 + m, b = b1 + m }
    end

  fun srgbToLinear u =
    if u <= 0.04045 then u / 12.92
    else Math.pow ((u + 0.055) / 1.055, 2.4)
  fun linearToSrgb u =
    if u <= 0.0031308 then u * 12.92
    else 1.055 * Math.pow (u, 1.0 / 2.4) - 0.055

  fun rgbToLinear ({r,g,b} : rgb) : rgb =
    { r = srgbToLinear r, g = srgbToLinear g, b = srgbToLinear b }
  fun rgbToSrgb ({r,g,b} : rgb) : rgb =
    { r = linearToSrgb r, g = linearToSrgb g, b = linearToSrgb b }

  (* --- CIE L*a*b* (D65) --- *)

  val pi = 3.14159265358979323846
  fun degToRad d = d * pi / 180.0
  fun radToDeg r = r * 180.0 / pi

  (* D65 white point in the same [0,1]-Y scale the matrices below produce. *)
  val xn = 0.95047
  val yn = 1.0
  val zn = 1.08883

  (* CIE Lab nonlinearity and its inverse. delta = 6/29. *)
  val labDelta  = 6.0 / 29.0
  val labDelta3 = labDelta * labDelta * labDelta            (* (6/29)^3 *)
  fun labF t =
    if t > labDelta3 then Math.pow (t, 1.0 / 3.0)
    else t / (3.0 * labDelta * labDelta) + 4.0 / 29.0
  fun labFinv t =
    if t > labDelta then t * t * t
    else 3.0 * labDelta * labDelta * (t - 4.0 / 29.0)

  fun toLab (c : rgb) : lab =
    let
      val {r, g, b} = rgbToLinear c
      val x = 0.4124564 * r + 0.3575761 * g + 0.1804375 * b
      val y = 0.2126729 * r + 0.7151522 * g + 0.0721750 * b
      val z = 0.0193339 * r + 0.1191920 * g + 0.9503041 * b
      val fx = labF (x / xn)
      val fy = labF (y / yn)
      val fz = labF (z / zn)
    in
      { l = 116.0 * fy - 16.0, a = 500.0 * (fx - fy), b = 200.0 * (fy - fz) }
    end

  fun labToLinear ({l, a, b} : lab) : rgb =
    let
      val fy = (l + 16.0) / 116.0
      val fx = fy + a / 500.0
      val fz = fy - b / 200.0
      val x = xn * labFinv fx
      val y = yn * labFinv fy
      val z = zn * labFinv fz
      val r =  3.2404542 * x - 1.5371385 * y - 0.4985314 * z
      val g = ~0.9692660 * x + 1.8760108 * y + 0.0415560 * z
      val bch = 0.0556434 * x - 0.2040259 * y + 1.0572252 * z
    in
      { r = r, g = g, b = bch }
    end

  fun fromLabUnclamped lab = rgbToSrgb (labToLinear lab)
  fun fromLab lab = clampRgb (fromLabUnclamped lab)

  (* Chroma below this is not a color but the noise `toLab` leaves on a gray: up
     to 1.8E~5, because the Y row of its matrix sums to 1.0000001, not 1. The
     least saturated non-gray 8-bit color is far above it. *)
  val achromatic = 1E~4

  fun labToLch ({l, a, b} : lab) : lch =
    let
      val c = Math.sqrt (a * a + b * b)
      val h = if c < achromatic then 0.0
              else wrapHue (radToDeg (Math.atan2 (b, a)))
    in
      { l = l, c = c, h = h }
    end

  fun lchToLab ({l, c, h} : lch) : lab =
    let val hr = degToRad h
    in { l = l, a = c * Math.cos hr, b = c * Math.sin hr } end

  fun toLch c = labToLch (toLab c)
  fun fromLch lch = fromLab (lchToLab lch)

  fun deltaE76 ({l=l1,a=a1,b=b1} : lab, {l=l2,a=a2,b=b2} : lab) =
    let val dl = l1 - l2 and da = a1 - a2 and db = b1 - b2
    in Math.sqrt (dl * dl + da * da + db * db) end

  fun deltaE (c1, c2) = deltaE76 (toLab c1, toLab c2)

  fun deltaE2000 ({l=l1,a=a1,b=b1} : lab, {l=l2,a=a2,b=b2} : lab) =
    let
      fun pow7 x = Math.pow (x, 7.0)
      val c1 = Math.sqrt (a1 * a1 + b1 * b1)
      val c2 = Math.sqrt (a2 * a2 + b2 * b2)
      val cbar = (c1 + c2) / 2.0
      val cbar7 = pow7 cbar
      val g = 0.5 * (1.0 - Math.sqrt (cbar7 / (cbar7 + pow7 25.0)))
      val a1p = (1.0 + g) * a1
      val a2p = (1.0 + g) * a2
      val c1p = Math.sqrt (a1p * a1p + b1 * b1)
      val c2p = Math.sqrt (a2p * a2p + b2 * b2)
      fun hp (a, b) =
        if Real.== (a, 0.0) andalso Real.== (b, 0.0) then 0.0
        else wrapHue (radToDeg (Math.atan2 (b, a)))
      val h1p = hp (a1p, b1)
      val h2p = hp (a2p, b2)
      val dLp = l2 - l1
      val dCp = c2p - c1p
      val zeroChroma = Real.== (c1p * c2p, 0.0)
      val dhp =
        if zeroChroma then 0.0
        else
          let val d = h2p - h1p
          in if Real.abs d <= 180.0 then d
             else if d > 180.0 then d - 360.0
             else d + 360.0
          end
      val dHp = 2.0 * Math.sqrt (c1p * c2p) * Math.sin (degToRad (dhp / 2.0))
      val Lbarp = (l1 + l2) / 2.0
      val Cbarp = (c1p + c2p) / 2.0
      val hbarp =
        if zeroChroma then h1p + h2p
        else if Real.abs (h1p - h2p) <= 180.0 then (h1p + h2p) / 2.0
        else if (h1p + h2p) < 360.0 then (h1p + h2p + 360.0) / 2.0
        else (h1p + h2p - 360.0) / 2.0
      val t = 1.0
              - 0.17 * Math.cos (degToRad (hbarp - 30.0))
              + 0.24 * Math.cos (degToRad (2.0 * hbarp))
              + 0.32 * Math.cos (degToRad (3.0 * hbarp + 6.0))
              - 0.20 * Math.cos (degToRad (4.0 * hbarp - 63.0))
      val dTheta = 30.0 * Math.exp (~(Math.pow ((hbarp - 275.0) / 25.0, 2.0)))
      val Cbarp7 = pow7 Cbarp
      val Rc = 2.0 * Math.sqrt (Cbarp7 / (Cbarp7 + pow7 25.0))
      val dL50 = Lbarp - 50.0
      val Sl = 1.0 + (0.015 * dL50 * dL50) / Math.sqrt (20.0 + dL50 * dL50)
      val Sc = 1.0 + 0.045 * Cbarp
      val Sh = 1.0 + 0.015 * Cbarp * t
      val Rt = ~(Math.sin (degToRad (2.0 * dTheta))) * Rc
      val tL = dLp / Sl
      val tC = dCp / Sc
      val tH = dHp / Sh
    in
      Math.sqrt (tL * tL + tC * tC + tH * tH + Rt * tC * tH)
    end

  fun approxLab eps ({l=l1,a=a1,b=b1} : lab, {l=l2,a=a2,b=b2} : lab) =
    Real.abs (l1-l2) <= eps andalso Real.abs (a1-a2) <= eps
    andalso Real.abs (b1-b2) <= eps

  (* Nearest int, ties to even, as the Basis defines Real.round; Poly/ML 5.9.2
     on arm64 rounds ties away from zero. *)
  fun roundEven (x : real) : int =
    let
      val n = Real.floor x
      val frac = x - Real.fromInt n
    in
      if frac < 0.5 orelse (Real.== (frac, 0.5) andalso n mod 2 = 0) then n else n + 1
    end

  fun toByte x = Word32.fromInt (roundEven (clamp01 x * 255.0))

  fun pack ({r,g,b,a} : rgba) : Word32.word =
    let
      open Word32
    in
      orb (<< (toByte r, 0w24),
        orb (<< (toByte g, 0w16),
          orb (<< (toByte b, 0w8), toByte a)))
    end

  fun unpack (w : Word32.word) : rgba =
    let
      open Word32
      fun chan shift = Real.fromInt (toInt (andb (>> (w, shift), 0wxFF))) / 255.0
    in
      { r = chan 0w24, g = chan 0w16, b = chan 0w8, a = chan 0w0 }
    end

  (* --- hex --- *)
  fun hexDigit c =
    if Char.isDigit c then SOME (Char.ord c - Char.ord #"0")
    else
      let val lc = Char.toLower c
      in if lc >= #"a" andalso lc <= #"f"
         then SOME (Char.ord lc - Char.ord #"a" + 10)
         else NONE
      end

  fun hexPair (a, b) =
    case (hexDigit a, hexDigit b) of
        (SOME x, SOME y) => SOME (x * 16 + y)
      | _ => NONE

  fun byteToReal n = Real.fromInt n / 255.0

  fun fromHex s0 =
    let
      val s = if String.size s0 > 0 andalso String.sub (s0, 0) = #"#"
              then String.extract (s0, 1, NONE) else s0
      val cs = String.explode s
      fun nib c = Option.map (fn d => d * 16 + d) (hexDigit c)
      fun mk (r, g, b, a) =
        Option.map (fn ((rr,gg),(bb,aa)) =>
          { r = byteToReal rr, g = byteToReal gg,
            b = byteToReal bb, a = byteToReal aa })
          (case (r, g, b, a) of
             (SOME r, SOME g, SOME b, SOME a) => SOME ((r,g),(b,a))
           | _ => NONE)
    in
      case cs of
          [r,g,b] => mk (nib r, nib g, nib b, SOME 255)
        | [r,g,b,a] => mk (nib r, nib g, nib b, nib a)
        | [r1,r2,g1,g2,b1,b2] =>
            mk (hexPair (r1,r2), hexPair (g1,g2), hexPair (b1,b2), SOME 255)
        | [r1,r2,g1,g2,b1,b2,a1,a2] =>
            mk (hexPair (r1,r2), hexPair (g1,g2), hexPair (b1,b2), hexPair (a1,a2))
        | _ => NONE
    end

  fun byteToHex n =
    let
      val s = String.map Char.toLower (Int.fmt StringCvt.HEX n)
    in
      (if String.size s < 2 then "0" ^ s else s)
    end

  fun toHex ({r,g,b,a} : rgba) =
    let
      fun bv x = roundEven (clamp01 x * 255.0)
    in
      "#" ^ byteToHex (bv r) ^ byteToHex (bv g)
          ^ byteToHex (bv b) ^ byteToHex (bv a)
    end
  fun toHexRgb ({r,g,b} : rgb) =
    let fun bv x = roundEven (clamp01 x * 255.0)
    in "#" ^ byteToHex (bv r) ^ byteToHex (bv g) ^ byteToHex (bv b) end

  fun lerp ({r=r1,g=g1,b=b1,a=a1} : rgba, {r=r2,g=g2,b=b2,a=a2} : rgba, t) : rgba =
    { r = r1 + (r2 - r1) * t, g = g1 + (g2 - g1) * t,
      b = b1 + (b2 - b1) * t, a = a1 + (a2 - a1) * t }
  fun mix (c1, c2, t) = lerp (c1, c2, clamp01 t)

  fun approx eps ({r=r1,g=g1,b=b1,a=a1} : rgba, {r=r2,g=g2,b=b2,a=a2} : rgba) =
    Real.abs (r1-r2) <= eps andalso Real.abs (g1-g2) <= eps
    andalso Real.abs (b1-b2) <= eps andalso Real.abs (a1-a2) <= eps
  fun approxRgb eps ({r=r1,g=g1,b=b1} : rgb, {r=r2,g=g2,b=b2} : rgb) =
    Real.abs (r1-r2) <= eps andalso Real.abs (g1-g2) <= eps
    andalso Real.abs (b1-b2) <= eps

  (* ================================================================== *)
  (* Hue and cylindrical clamps                                          *)

  fun clampHsv ({h,s,v} : hsv) : hsv =
    { h = wrapHue h, s = clamp01 s, v = clamp01 v }
  fun clampHsl ({h,s,l} : hsl) : hsl =
    { h = wrapHue h, s = clamp01 s, l = clamp01 l }

  (* ================================================================== *)
  (* Alpha compositing                                                   *)

  val transparentBlack : rgba = { r = 0.0, g = 0.0, b = 0.0, a = 0.0 }

  fun premultiply ({r,g,b,a} : rgba) : rgba =
    { r = r * a, g = g * a, b = b * a, a = a }
  fun unpremultiply ({r,g,b,a} : rgba) : rgba =
    if a > 0.0 then { r = r / a, g = g / a, b = b / a, a = a }
    else transparentBlack

  fun over (src as {r=sr,g=sg,b=sb,a=sa} : rgba,
            dst as {r=dr,g=dg,b=db,a=da} : rgba) : rgba =
    if sa >= 1.0 then src
    else if sa <= 0.0 then dst
    else
      let
        val wd = da * (1.0 - sa)
        val ao = sa + wd
        fun ch (cs, cd) = (cs * sa + cd * wd) / ao
      in
        if ao > 0.0
        then { r = ch (sr, dr), g = ch (sg, dg), b = ch (sb, db), a = ao }
        else transparentBlack
      end

  fun linearRgba ({r,g,b,a} : rgba) : rgba =
    { r = srgbToLinear r, g = srgbToLinear g, b = srgbToLinear b, a = a }
  fun srgbRgba ({r,g,b,a} : rgba) : rgba =
    { r = linearToSrgb r, g = linearToSrgb g, b = linearToSrgb b, a = a }

  fun overLinear (src : rgba, dst : rgba) : rgba =
    if #a src >= 1.0 then src
    else if #a src <= 0.0 then dst
    else
      let val out = over (linearRgba src, linearRgba dst)
      in if #a out > 0.0 then srgbRgba out else transparentBlack end

  fun mixPremul (c1 : rgba, c2 : rgba, t) : rgba =
    let val t = clamp01 t
    in
      if t <= 0.0 then c1
      else if t >= 1.0 then c2
      else unpremultiply (lerp (premultiply c1, premultiply c2, t))
    end

  datatype composite =
      Clear | Copy | Destination
    | SourceOver | DestinationOver
    | SourceIn | DestinationIn
    | SourceOut | DestinationOut
    | SourceAtop | DestinationAtop
    | Xor | Lighter

  (* co = as*Fa*Cs + ab*Fb*Cb, ao = as*Fa + ab*Fb, then un-premultiply. *)
  fun composite oper ({r=sr,g=sg,b=sb,a=sa} : rgba,
                      {r=dr,g=dg,b=db,a=da} : rgba) : rgba =
    let
      val sa = clamp01 sa
      val da = clamp01 da
      val (fa, fb) =
        case oper of
            Clear           => (0.0, 0.0)
          | Copy            => (1.0, 0.0)
          | Destination     => (0.0, 1.0)
          | SourceOver      => (1.0, 1.0 - sa)
          | DestinationOver => (1.0 - da, 1.0)
          | SourceIn        => (da, 0.0)
          | DestinationIn   => (0.0, sa)
          | SourceOut       => (1.0 - da, 0.0)
          | DestinationOut  => (0.0, 1.0 - sa)
          | SourceAtop      => (da, 1.0 - sa)
          | DestinationAtop => (1.0 - da, sa)
          | Xor             => (1.0 - da, 1.0 - sa)
          | Lighter         => (1.0, 1.0)
      val ws = sa * fa
      val wd = da * fb
      val sum = ws + wd
      val ao = if sum > 1.0 then 1.0 else sum          (* only Lighter exceeds 1 *)
      fun ch (cs, cd) =
        let val c = (ws * cs + wd * cd) / ao
        in case oper of Lighter => clamp01 c | _ => c end
    in
      if ao > 0.0
      then { r = ch (sr, dr), g = ch (sg, dg), b = ch (sb, db), a = ao }
      else transparentBlack
    end

  datatype blendMode =
      Normal | Multiply | Screen | Overlay | Darken | Lighten
    | ColorDodge | ColorBurn | HardLight | SoftLight | Difference | Exclusion
    | Hue | Saturation | Color | Luminosity

  (* Separable blend functions B(cb, cs): backdrop first, as in the spec. *)
  fun bMultiply (cb : real, cs) = cb * cs
  fun bScreen (cb : real, cs) = cb + cs - cb * cs
  fun bHardLight (cb, cs) =
    if cs <= 0.5 then bMultiply (cb, 2.0 * cs)
    else bScreen (cb, 2.0 * cs - 1.0)
  fun bColorDodge (cb, cs) =
    if cb <= 0.0 then 0.0
    else if cs >= 1.0 then 1.0
    else minR (1.0, cb / (1.0 - cs))
  fun bColorBurn (cb, cs) =
    if cb >= 1.0 then 1.0
    else if cs <= 0.0 then 0.0
    else 1.0 - minR (1.0, (1.0 - cb) / cs)
  fun bSoftLight (cb, cs) =
    if cs <= 0.5 then cb - (1.0 - 2.0 * cs) * cb * (1.0 - cb)
    else
      let val d = if cb <= 0.25 then ((16.0 * cb - 12.0) * cb + 4.0) * cb
                  else Math.sqrt cb
      in cb + (2.0 * cs - 1.0) * (d - cb) end

  (* Non-separable helpers, spec section 10.2. *)
  fun lum (r, g, b) : real = 0.3 * r + 0.59 * g + 0.11 * b
  fun clipColor (r, g, b) =
    let
      val l = lum (r, g, b)
      val n = minR (r, minR (g, b))
      val x = maxR (r, maxR (g, b))
      fun lo c = if n < 0.0 then l + (c - l) * l / (l - n) else c
      fun hi c = if x > 1.0 then l + (c - l) * (1.0 - l) / (x - l) else c
    in
      (hi (lo r), hi (lo g), hi (lo b))
    end
  fun setLum ((r, g, b), l) =
    let val d = l - lum (r, g, b)
    in clipColor (r + d, g + d, b + d) end
  fun sat (r, g, b) : real = maxR (r, maxR (g, b)) - minR (r, minR (g, b))
  (* max -> s, min -> 0, mid scaled between; a gray becomes black. *)
  fun setSat ((r, g, b), s) =
    let
      val n = minR (r, minR (g, b))
      val x = maxR (r, maxR (g, b))
      fun f c = if x > n then (c - n) * s / (x - n) else 0.0
    in
      (f r, f g, f b)
    end

  fun bOverlay (cb, cs) = bHardLight (cs, cb)
  fun bDifference (cb : real, cs) = Real.abs (cb - cs)
  fun bExclusion (cb : real, cs) = cb + cs - 2.0 * cb * cs

  (* One channel of a separable mode; Normal and the non-separable modes
     never reach this. *)
  fun separable mode (cb : real, cs : real) : real =
    case mode of
        Multiply   => bMultiply (cb, cs)
      | Screen     => bScreen (cb, cs)
      | Overlay    => bOverlay (cb, cs)
      | Darken     => minR (cb, cs)
      | Lighten    => maxR (cb, cs)
      | ColorDodge => bColorDodge (cb, cs)
      | ColorBurn  => bColorBurn (cb, cs)
      | HardLight  => bHardLight (cb, cs)
      | SoftLight  => bSoftLight (cb, cs)
      | Difference => bDifference (cb, cs)
      | Exclusion  => bExclusion (cb, cs)
      | _          => cs

  fun blendSeparable mode (cb : real * real * real, cs : real * real * real) =
    ( separable mode (#1 cb, #1 cs)
    , separable mode (#2 cb, #2 cs)
    , separable mode (#3 cb, #3 cs) )

  fun blendNonSeparable mode (cb : real * real * real, cs : real * real * real) =
    case mode of
        Hue        => setLum (setSat (cs, sat cb), lum cb)
      | Saturation => setLum (setSat (cb, sat cs), lum cb)
      | Color      => setLum (cs, lum cb)
      | _          => setLum (cb, lum cs)                    (* Luminosity *)

  fun isNonSeparable mode =
    case mode of
        Hue => true | Saturation => true | Color => true | Luminosity => true
      | _ => false

  (* Kept as two functions joined by an `if`: with all sixteen modes in one
     `case`, Poly/ML 5.9.2 on arm64 fails to compile it ("asFPReg raised
     while compiling"). *)
  fun blendRgb mode (cb, cs) =
    if isNonSeparable mode then blendNonSeparable mode (cb, cs)
    else blendSeparable mode (cb, cs)

  (* Cs' = (1 - ab)*Cs + ab*B(Cb, Cs), then source-over. *)
  fun blend mode (src as {r=sr,g=sg,b=sb,a=sa} : rgba,
                  {r=dr,g=dg,b=db,a=da} : rgba) : rgba =
    let
      val sa = clamp01 sa
      val da = clamp01 da
      val (mr, mg, mb) = blendRgb mode ((dr, dg, db), (sr, sg, sb))
      val wd = da * (1.0 - sa)
      val ao = sa + wd
      fun ch (cs, m, cd) =
        (sa * ((1.0 - da) * cs + da * m) + wd * cd) / ao
    in
      if ao > 0.0
      then { r = ch (sr, mr, dr), g = ch (sg, mg, dg), b = ch (sb, mb, db),
             a = ao }
      else transparentBlack
    end

  (* ================================================================== *)
  (* Oklab / Oklch                                                       *)

  fun cbrt x =
    if x < 0.0 then ~ (Math.pow (~ x, 1.0 / 3.0)) else Math.pow (x, 1.0 / 3.0)

  (* Ottosson's linear-sRGB -> LMS and LMS' -> Oklab matrices. *)
  fun linearToOklab ({r, g, b} : rgb) : lab =
    let
      val l = cbrt (0.4122214708 * r + 0.5363325363 * g + 0.0514459929 * b)
      val m = cbrt (0.2119034982 * r + 0.6806995451 * g + 0.1073969566 * b)
      val s = cbrt (0.0883024619 * r + 0.2817188376 * g + 0.6299787005 * b)
    in
      { l = 0.2104542553 * l + 0.7936177850 * m - 0.0040720468 * s,
        a = 1.9779984951 * l - 2.4285922050 * m + 0.4505937099 * s,
        b = 0.0259040371 * l + 0.7827717662 * m - 0.8086757660 * s }
    end

  fun oklabToLinear ({l, a, b} : lab) : rgb =
    let
      val l' = l + 0.3963377774 * a + 0.2158037573 * b
      val m' = l - 0.1055613458 * a - 0.0638541728 * b
      val s' = l - 0.0894841775 * a - 1.2914855480 * b
      val l3 = l' * l' * l'
      val m3 = m' * m' * m'
      val s3 = s' * s' * s'
    in
      { r =  4.0767416621 * l3 - 3.3077115913 * m3 + 0.2309699292 * s3,
        g = ~1.2684380046 * l3 + 2.6097574011 * m3 - 0.3413193965 * s3,
        b = ~0.0041960863 * l3 - 0.7034186147 * m3 + 1.7076147010 * s3 }
    end

  fun toOklab c = linearToOklab (rgbToLinear c)
  fun fromOklab lab = rgbToSrgb (oklabToLinear lab)

  (* Oklab chroma of a gray is matrix noise around 1E~8. *)
  val achromaticOk = 1E~6

  fun oklabToOklch ({l, a, b} : lab) : lch =
    let
      val c = Math.sqrt (a * a + b * b)
      val h = if c < achromaticOk then 0.0
              else wrapHue (radToDeg (Math.atan2 (b, a)))
    in
      { l = l, c = c, h = h }
    end

  fun toOklch c = oklabToOklch (toOklab c)
  fun fromOklch lch = fromOklab (lchToLab lch)

  val deltaEOK = deltaE76

  (* --- HWB --- *)
  type hwb = { h : real, w : real, b : real }

  fun rgbToHwb ({r,g,b} : rgb) : hwb =
    let
      val mx = maxR (r, maxR (g, b))
      val mn = minR (r, minR (g, b))
    in
      { h = hueOf (r, g, b, mx, mx - mn), w = mn, b = 1.0 - mx }
    end

  fun hwbToRgb ({h, w, b} : hwb) : rgb =
    if w + b >= 1.0 then
      let val g = w / (w + b) in { r = g, g = g, b = g } end
    else
      let
        val {r, g, b = bl} = hsvToRgb { h = h, s = 1.0, v = 1.0 }
        val k = 1.0 - w - b
      in
        { r = r * k + w, g = g * k + w, b = bl * k + w }
      end

  (* --- CMYK --- *)
  type cmyk = { c : real, m : real, y : real, k : real }

  fun rgbToCmyk ({r,g,b} : rgb) : cmyk =
    let
      val k = 1.0 - maxR (r, maxR (g, b))
      val d = 1.0 - k
    in
      if d > 0.0
      then { c = (d - r) / d, m = (d - g) / d, y = (d - b) / d, k = k }
      else { c = 0.0, m = 0.0, y = 0.0, k = 1.0 }
    end

  fun cmykToRgb ({c, m, y, k} : cmyk) : rgb =
    { r = (1.0 - c) * (1.0 - k), g = (1.0 - m) * (1.0 - k),
      b = (1.0 - y) * (1.0 - k) }

  (* ================================================================== *)
  (* Gamut                                                               *)

  fun fromLchUnclamped lch = fromLabUnclamped (lchToLab lch)

  fun inGamut ({r,g,b} : rgb) =
    r >= 0.0 andalso r <= 1.0 andalso g >= 0.0 andalso g <= 1.0
    andalso b >= 0.0 andalso b <= 1.0

  (* CSS Color 4, 13.2, on an Oklch origin. The iteration cap only matters
     for a non-finite chroma, where the interval never shrinks. *)
  fun gamutMapOklch ({l, c, h} : lch) : rgb =
    if l >= 1.0 then { r = 1.0, g = 1.0, b = 1.0 }
    else if l <= 0.0 then { r = 0.0, g = 0.0, b = 0.0 }
    else
      let
        val jnd = 0.02
        val eps = 0.0001
        fun labAt ch = lchToLab { l = l, c = ch, h = h }
        fun rgbAt ch = fromOklab (labAt ch)
        fun clipAt ch =
          let val cl = clampRgb (rgbAt ch)
          in (cl, deltaEOK (toOklab cl, labAt ch)) end
        fun loop (lo, hi, loIn, n) =
          if n = 0 orelse not (hi - lo > eps) then clampRgb (rgbAt lo)
          else
            let val mid = (lo + hi) / 2.0
            in
              if loIn andalso inGamut (rgbAt mid) then loop (mid, hi, true, n - 1)
              else
                let val (cl, e) = clipAt mid
                in
                  if e < jnd then
                    if jnd - e < eps then cl
                    else loop (mid, hi, false, n - 1)
                  else loop (lo, mid, loIn, n - 1)
                end
            end
        val origin = rgbAt c
        val (cl0, e0) = clipAt c
      in
        if inGamut origin then origin
        else if e0 < jnd then cl0
        else loop (0.0, c, true, 2200)
      end

  fun gamutMap (lch : lch) : rgb =
    let
      val lin = labToLinear (lchToLab lch)
      val direct = rgbToSrgb lin
    in
      if inGamut direct then direct
      else gamutMapOklch (oklabToOklch (linearToOklab lin))
    end

  (* ================================================================== *)
  (* WCAG 2.x contrast                                                   *)

  fun relativeLuminance (c : rgb) =
    let
      val {r, g, b} = clampRgb c
      fun lin u =
        if u <= 0.03928 then u / 12.92
        else Math.pow ((u + 0.055) / 1.055, 2.4)
    in
      0.2126 * lin r + 0.7152 * lin g + 0.0722 * lin b
    end

  fun contrastRatio (c1, c2) =
    let
      val l1 = relativeLuminance c1
      val l2 = relativeLuminance c2
    in
      (maxR (l1, l2) + 0.05) / (minR (l1, l2) + 0.05)
    end

  fun meetsAA {large} pair = contrastRatio pair >= (if large then 3.0 else 4.5)
  fun meetsAAA {large} pair = contrastRatio pair >= (if large then 4.5 else 7.0)

  val black : rgb = { r = 0.0, g = 0.0, b = 0.0 }
  val white : rgb = { r = 1.0, g = 1.0, b = 1.0 }
  val midGray : rgb = { r = 0.5, g = 0.5, b = 0.5 }

  fun bestTextColor c =
    if contrastRatio (c, white) > contrastRatio (c, black) then white else black

  (* ================================================================== *)
  (* Manipulation                                                        *)

  fun withAlpha a ({r,g,b,a=_} : rgba) : rgba = { r = r, g = g, b = b, a = a }

  fun lerpRgb ({r=r1,g=g1,b=b1} : rgb, {r=r2,g=g2,b=b2} : rgb, t) : rgb =
    { r = r1 + (r2 - r1) * t, g = g1 + (g2 - g1) * t, b = b1 + (b2 - b1) * t }

  fun invert ({r,g,b} : rgb) : rgb = { r = 1.0 - r, g = 1.0 - g, b = 1.0 - b }

  fun grayscale (c : rgb) : rgb =
    let
      val {r, g, b} = rgbToLinear c
      val y = linearToSrgb (0.2126 * r + 0.7152 * g + 0.0722 * b)
    in
      { r = y, g = y, b = y }
    end

  fun rotateHue deg c =
    let val {h, s, l} = rgbToHsl c
    in hslToRgb { h = h + deg, s = s, l = l } end
  fun complement c = rotateHue 180.0 c

  fun lighten amt c =
    let val {h, s, l} = rgbToHsl c
    in hslToRgb { h = h, s = s, l = clamp01 (l + amt) } end
  fun darken amt c = lighten (~ amt) c
  fun saturate amt c =
    let val {h, s, l} = rgbToHsl c
    in hslToRgb { h = h, s = clamp01 (s + amt), l = l } end
  fun desaturate amt c = saturate (~ amt) c

  fun tint amt c = lerpRgb (c, white, clamp01 amt)
  fun shade amt c = lerpRgb (c, black, clamp01 amt)
  fun tone amt c = lerpRgb (c, midGray, clamp01 amt)

  fun analogous c = [rotateHue (~30.0) c, c, rotateHue 30.0 c]
  fun triadic c = [c, rotateHue 120.0 c, rotateHue 240.0 c]
  fun tetradic c = [c, rotateHue 90.0 c, rotateHue 180.0 c, rotateHue 270.0 c]
  fun splitComplementary c = [c, rotateHue 150.0 c, rotateHue 210.0 c]

  (* ================================================================== *)
  (* Interpolation in a chosen space                                     *)

  datatype space = Srgb | LinearSrgb | Hsl | Hsv | Lab | Lch | Oklab | Oklch
  datatype hueArc = Shorter | Longer | Increasing | Decreasing

  (* Polar spaces are laid out (hue, chroma-like, lightness-like). The second
     slot at or below the threshold makes the hue powerless. *)
  fun polarThreshold sp =
    case sp of
        Hsl => SOME 0.0
      | Hsv => SOME 0.0
      | Lch => SOME achromatic
      | Oklch => SOME achromaticOk
      | _ => NONE

  fun toTriple sp (c : rgb) : real * real * real =
    case sp of
        Srgb => (#r c, #g c, #b c)
      | LinearSrgb => let val {r, g, b} = rgbToLinear c in (r, g, b) end
      | Hsl => let val {h, s, l} = rgbToHsl c in (h, s, l) end
      | Hsv => let val {h, s, v} = rgbToHsv c in (h, s, v) end
      | Lab => let val {l, a, b} = toLab c in (l, a, b) end
      | Lch => let val {l, c, h} = toLch c in (h, c, l) end
      | Oklab => let val {l, a, b} = toOklab c in (l, a, b) end
      | Oklch => let val {l, c, h} = toOklch c in (h, c, l) end

  fun fromTriple sp (x, y, z) : rgb =
    case sp of
        Srgb => { r = x, g = y, b = z }
      | LinearSrgb => rgbToSrgb { r = x, g = y, b = z }
      | Hsl => hslToRgb { h = x, s = y, l = z }
      | Hsv => hsvToRgb { h = x, s = y, v = z }
      | Lab => fromLabUnclamped { l = x, a = y, b = z }
      | Lch => fromLchUnclamped { l = z, c = y, h = x }
      | Oklab => fromOklab { l = x, a = y, b = z }
      | Oklch => fromOklch { l = z, c = y, h = x }

  (* CSS Color 4, 12.4; both angles are already in [0, 360). *)
  fun fixHue arc (h1 : real, h2 : real) =
    let val d = h2 - h1
    in
      case arc of
          Shorter =>
            if d > 180.0 then (h1 + 360.0, h2)
            else if d < ~180.0 then (h1, h2 + 360.0)
            else (h1, h2)
        | Longer =>
            if 0.0 < d andalso d < 180.0 then (h1 + 360.0, h2)
            else if ~180.0 < d andalso d <= 0.0 then (h1, h2 + 360.0)
            else (h1, h2)
        | Increasing => if h2 < h1 then (h1, h2 + 360.0) else (h1, h2)
        | Decreasing => if h1 < h2 then (h1 + 360.0, h2) else (h1, h2)
    end

  fun mixIn sp arc (c1 : rgba, c2 : rgba, t) : rgba =
    let val t = clamp01 t
    in
      if t <= 0.0 then c1
      else if t >= 1.0 then c2
      else
        let
          val a1 = #a c1
          val a2 = #a c2
          val a = a1 + (a2 - a1) * t
          val (x1, y1, z1) = toTriple sp (rgbaToRgb c1)
          val (x2, y2, z2) = toTriple sp (rgbaToRgb c2)
          fun pm (v1, v2) =
            let val p1 = v1 * a1 and p2 = v2 * a2
            in (p1 + (p2 - p1) * t) / a end
          val triple =
            case polarThreshold sp of
                NONE => (pm (x1, x2), pm (y1, y2), pm (z1, z2))
              | SOME thr =>
                  let
                    val gray1 = y1 <= thr
                    val gray2 = y2 <= thr
                    val (h1, h2) =
                      if gray1 andalso gray2 then (0.0, 0.0)
                      else if gray1 then (x2, x2)
                      else if gray2 then (x1, x1)
                      else fixHue arc (x1, x2)
                  in
                    (wrapHue (h1 + (h2 - h1) * t), pm (y1, y2), pm (z1, z2))
                  end
        in
          if a > 0.0 then rgbToRgba a (fromTriple sp triple)
          else transparentBlack
        end
    end

  exception EmptyGradient

  fun gradient sp stops (t : real) : rgba =
    case stops of
        [] => raise EmptyGradient
      | (p0, c0) :: rest =>
          let
            (* invariant: t > p *)
            fun go (_, c) [] = c
              | go (p, c) ((p1, c1) :: more) =
                  if t <= p1 then mixIn sp Shorter (c, c1, (t - p) / (p1 - p))
                  else go (p1, c1) more
          in
            if t > p0 then go (p0, c0) rest else c0
          end

  fun samples n f =
    if n <= 0 then []
    else if n = 1 then [f 0.0]
    else List.tabulate (n, fn i => f (Real.fromInt i / Real.fromInt (n - 1)))

  (* ================================================================== *)
  (* More packed layouts                                                 *)

  fun byteOf x = roundEven (clamp01 x * 255.0)

  fun toInts ({r,g,b,a} : rgba) = (byteOf r, byteOf g, byteOf b, byteOf a)
  fun fromInts (r, g, b, a) : rgba =
    let fun cl n = byteToReal (if n < 0 then 0 else if n > 255 then 255 else n)
    in { r = cl r, g = cl g, b = cl b, a = cl a } end

  fun toBytes c =
    let val (r, g, b, a) = toInts c
    in (Word8.fromInt r, Word8.fromInt g, Word8.fromInt b, Word8.fromInt a) end
  fun fromBytes (r, g, b, a) : rgba =
    { r = byteToReal (Word8.toInt r), g = byteToReal (Word8.toInt g),
      b = byteToReal (Word8.toInt b), a = byteToReal (Word8.toInt a) }

  (* Four clamped channels, most significant byte first. *)
  fun pack4 (c3 : real, c2 : real, c1 : real, c0 : real) : Word32.word =
    Word32.orb (Word32.<< (toByte c3, 0w24),
      Word32.orb (Word32.<< (toByte c2, 0w16),
        Word32.orb (Word32.<< (toByte c1, 0w8), toByte c0)))
  fun unpack4 (w : Word32.word) : real * real * real * real =
    let
      fun chan shift =
        byteToReal (Word32.toInt (Word32.andb (Word32.>> (w, shift), 0wxFF)))
    in
      (chan 0w24, chan 0w16, chan 0w8, chan 0w0)
    end

  fun packArgb ({r,g,b,a} : rgba) = pack4 (a, r, g, b)
  fun unpackArgb w : rgba =
    let val (a, r, g, b) = unpack4 w in { r = r, g = g, b = b, a = a } end
  fun packAbgr ({r,g,b,a} : rgba) = pack4 (a, b, g, r)
  fun unpackAbgr w : rgba =
    let val (a, b, g, r) = unpack4 w in { r = r, g = g, b = b, a = a } end
  fun packBgra ({r,g,b,a} : rgba) = pack4 (b, g, r, a)
  fun unpackBgra w : rgba =
    let val (b, g, r, a) = unpack4 w in { r = r, g = g, b = b, a = a } end

  fun packRgb565 ({r,g,b} : rgb) : Word32.word =
    let fun q (x, top) = Word32.fromInt (roundEven (clamp01 x * top))
    in
      Word32.orb (Word32.<< (q (r, 31.0), 0w11),
        Word32.orb (Word32.<< (q (g, 63.0), 0w5), q (b, 31.0)))
    end

  fun unpackRgb565 (w : Word32.word) : rgb =
    let
      val r5 = Word32.toInt (Word32.andb (Word32.>> (w, 0w11), 0wx1F))
      val g6 = Word32.toInt (Word32.andb (Word32.>> (w, 0w5), 0wx3F))
      val b5 = Word32.toInt (Word32.andb (w, 0wx1F))
    in
      { r = byteToReal (r5 * 8 + r5 div 4),
        g = byteToReal (g6 * 4 + g6 div 16),
        b = byteToReal (b5 * 8 + b5 div 4) }
    end

  fun toHexShort (c : rgba) =
    let
      val (r, g, b, a) = toInts c
      fun dup n = n mod 17 = 0
      fun nib n = String.extract (byteToHex n, 1, NONE)
      val short = dup r andalso dup g andalso dup b
    in
      if a = 255 then
        if short then "#" ^ nib r ^ nib g ^ nib b
        else "#" ^ byteToHex r ^ byteToHex g ^ byteToHex b
      else if short andalso dup a then "#" ^ nib r ^ nib g ^ nib b ^ nib a
      else "#" ^ byteToHex r ^ byteToHex g ^ byteToHex b ^ byteToHex a
    end

  (* ================================================================== *)
  (* CSS color strings                                                   *)

  (* (name, 0xRRGGBBAA), sorted by name for the binary search in fromName. *)
  val namedWords : (string * Word32.word) vector =
    let
      fun n (name, rgb24 : Word32.word) =
        (name, Word32.orb (Word32.<< (rgb24, 0w8), 0wxFF))
    in
      Vector.fromList
        [ n ("aliceblue", 0wxF0F8FF), n ("antiquewhite", 0wxFAEBD7)
        , n ("aqua", 0wx00FFFF), n ("aquamarine", 0wx7FFFD4)
        , n ("azure", 0wxF0FFFF), n ("beige", 0wxF5F5DC)
        , n ("bisque", 0wxFFE4C4), n ("black", 0wx000000)
        , n ("blanchedalmond", 0wxFFEBCD), n ("blue", 0wx0000FF)
        , n ("blueviolet", 0wx8A2BE2), n ("brown", 0wxA52A2A)
        , n ("burlywood", 0wxDEB887), n ("cadetblue", 0wx5F9EA0)
        , n ("chartreuse", 0wx7FFF00), n ("chocolate", 0wxD2691E)
        , n ("coral", 0wxFF7F50), n ("cornflowerblue", 0wx6495ED)
        , n ("cornsilk", 0wxFFF8DC), n ("crimson", 0wxDC143C)
        , n ("cyan", 0wx00FFFF), n ("darkblue", 0wx00008B)
        , n ("darkcyan", 0wx008B8B), n ("darkgoldenrod", 0wxB8860B)
        , n ("darkgray", 0wxA9A9A9), n ("darkgreen", 0wx006400)
        , n ("darkgrey", 0wxA9A9A9), n ("darkkhaki", 0wxBDB76B)
        , n ("darkmagenta", 0wx8B008B), n ("darkolivegreen", 0wx556B2F)
        , n ("darkorange", 0wxFF8C00), n ("darkorchid", 0wx9932CC)
        , n ("darkred", 0wx8B0000), n ("darksalmon", 0wxE9967A)
        , n ("darkseagreen", 0wx8FBC8F), n ("darkslateblue", 0wx483D8B)
        , n ("darkslategray", 0wx2F4F4F), n ("darkslategrey", 0wx2F4F4F)
        , n ("darkturquoise", 0wx00CED1), n ("darkviolet", 0wx9400D3)
        , n ("deeppink", 0wxFF1493), n ("deepskyblue", 0wx00BFFF)
        , n ("dimgray", 0wx696969), n ("dimgrey", 0wx696969)
        , n ("dodgerblue", 0wx1E90FF), n ("firebrick", 0wxB22222)
        , n ("floralwhite", 0wxFFFAF0), n ("forestgreen", 0wx228B22)
        , n ("fuchsia", 0wxFF00FF), n ("gainsboro", 0wxDCDCDC)
        , n ("ghostwhite", 0wxF8F8FF), n ("gold", 0wxFFD700)
        , n ("goldenrod", 0wxDAA520), n ("gray", 0wx808080)
        , n ("green", 0wx008000), n ("greenyellow", 0wxADFF2F)
        , n ("grey", 0wx808080), n ("honeydew", 0wxF0FFF0)
        , n ("hotpink", 0wxFF69B4), n ("indianred", 0wxCD5C5C)
        , n ("indigo", 0wx4B0082), n ("ivory", 0wxFFFFF0)
        , n ("khaki", 0wxF0E68C), n ("lavender", 0wxE6E6FA)
        , n ("lavenderblush", 0wxFFF0F5), n ("lawngreen", 0wx7CFC00)
        , n ("lemonchiffon", 0wxFFFACD), n ("lightblue", 0wxADD8E6)
        , n ("lightcoral", 0wxF08080), n ("lightcyan", 0wxE0FFFF)
        , n ("lightgoldenrodyellow", 0wxFAFAD2), n ("lightgray", 0wxD3D3D3)
        , n ("lightgreen", 0wx90EE90), n ("lightgrey", 0wxD3D3D3)
        , n ("lightpink", 0wxFFB6C1), n ("lightsalmon", 0wxFFA07A)
        , n ("lightseagreen", 0wx20B2AA), n ("lightskyblue", 0wx87CEFA)
        , n ("lightslategray", 0wx778899), n ("lightslategrey", 0wx778899)
        , n ("lightsteelblue", 0wxB0C4DE), n ("lightyellow", 0wxFFFFE0)
        , n ("lime", 0wx00FF00), n ("limegreen", 0wx32CD32)
        , n ("linen", 0wxFAF0E6), n ("magenta", 0wxFF00FF)
        , n ("maroon", 0wx800000), n ("mediumaquamarine", 0wx66CDAA)
        , n ("mediumblue", 0wx0000CD), n ("mediumorchid", 0wxBA55D3)
        , n ("mediumpurple", 0wx9370DB), n ("mediumseagreen", 0wx3CB371)
        , n ("mediumslateblue", 0wx7B68EE), n ("mediumspringgreen", 0wx00FA9A)
        , n ("mediumturquoise", 0wx48D1CC), n ("mediumvioletred", 0wxC71585)
        , n ("midnightblue", 0wx191970), n ("mintcream", 0wxF5FFFA)
        , n ("mistyrose", 0wxFFE4E1), n ("moccasin", 0wxFFE4B5)
        , n ("navajowhite", 0wxFFDEAD), n ("navy", 0wx000080)
        , n ("oldlace", 0wxFDF5E6), n ("olive", 0wx808000)
        , n ("olivedrab", 0wx6B8E23), n ("orange", 0wxFFA500)
        , n ("orangered", 0wxFF4500), n ("orchid", 0wxDA70D6)
        , n ("palegoldenrod", 0wxEEE8AA), n ("palegreen", 0wx98FB98)
        , n ("paleturquoise", 0wxAFEEEE), n ("palevioletred", 0wxDB7093)
        , n ("papayawhip", 0wxFFEFD5), n ("peachpuff", 0wxFFDAB9)
        , n ("peru", 0wxCD853F), n ("pink", 0wxFFC0CB)
        , n ("plum", 0wxDDA0DD), n ("powderblue", 0wxB0E0E6)
        , n ("purple", 0wx800080), n ("rebeccapurple", 0wx663399)
        , n ("red", 0wxFF0000), n ("rosybrown", 0wxBC8F8F)
        , n ("royalblue", 0wx4169E1), n ("saddlebrown", 0wx8B4513)
        , n ("salmon", 0wxFA8072), n ("sandybrown", 0wxF4A460)
        , n ("seagreen", 0wx2E8B57), n ("seashell", 0wxFFF5EE)
        , n ("sienna", 0wxA0522D), n ("silver", 0wxC0C0C0)
        , n ("skyblue", 0wx87CEEB), n ("slateblue", 0wx6A5ACD)
        , n ("slategray", 0wx708090), n ("slategrey", 0wx708090)
        , n ("snow", 0wxFFFAFA), n ("springgreen", 0wx00FF7F)
        , n ("steelblue", 0wx4682B4), n ("tan", 0wxD2B48C)
        , n ("teal", 0wx008080), n ("thistle", 0wxD8BFD8)
        , n ("tomato", 0wxFF6347), ("transparent", 0wx00000000)
        , n ("turquoise", 0wx40E0D0), n ("violet", 0wxEE82EE)
        , n ("wheat", 0wxF5DEB3), n ("white", 0wxFFFFFF)
        , n ("whitesmoke", 0wxF5F5F5), n ("yellow", 0wxFFFF00)
        , n ("yellowgreen", 0wx9ACD32) ]
    end

  val namedColors : (string * rgba) vector =
    Vector.map (fn (name, w) => (name, unpack w)) namedWords

  fun fromName s =
    let
      val key = String.map Char.toLower s
      fun search (lo, hi) =                      (* candidates in [lo, hi) *)
        if lo >= hi then NONE
        else
          let
            val mid = (lo + hi) div 2
            val (name, w) = Vector.sub (namedWords, mid)
          in
            case String.compare (key, name) of
                EQUAL => SOME (unpack w)
              | LESS => search (lo, mid)
              | GREATER => search (mid + 1, hi)
          end
    in
      search (0, Vector.length namedWords)
    end

  fun toName (c : rgba) =
    let val w = pack c
    in Option.map #1 (Vector.find (fn (_, w') => w' = w) namedWords) end

  (* A CSS <number> at the head of a char list: [+-]? digits? (. digits)?
     ([eE] [+-]? digits)?, with at least one mantissa digit. *)
  fun cssNumber (cs : char list) : (real * char list) option =
    let
      val (neg, cs) =
        case cs of
            #"-" :: r => (true, r)
          | #"+" :: r => (false, r)
          | _ => (false, cs)
      (* Only the first 20 significant digits are accumulated: a longer
         mantissa would overflow the real to infinity. `sg` counts them,
         `n` counts the digits read, `fr` the fraction digits accumulated
         and `dr` the integer digits dropped (each is a factor of ten). *)
      fun digits frac (st as {acc, sg, n, fr, dr}, c :: r) =
            if Char.isDigit c then
              let
                val d = Char.ord c - 48
                val st' =
                  if sg >= 20 then
                    { acc = acc, sg = sg, n = n + 1, fr = fr,
                      dr = if frac then dr else dr + 1 }
                  else
                    { acc = acc * 10.0 + Real.fromInt d,
                      sg = if sg > 0 orelse d > 0 then sg + 1 else 0,
                      n = n + 1, fr = if frac then fr + 1 else fr, dr = dr }
              in
                digits frac (st', r)
              end
            else (st, c :: r)
        | digits _ (st, []) = (st, [])
      val (st, cs) = digits false ({ acc = 0.0, sg = 0, n = 0, fr = 0, dr = 0 }, cs)
      val (st, cs) =
        case cs of
            #"." :: (r as d :: _) =>
              if Char.isDigit d then digits true (st, r) else (st, cs)
          | _ => (st, cs)
      val {acc = m, n = nd, fr = nf, dr, ...} = st
      (* exponent, saturated so a long digit string cannot overflow int *)
      fun expDigits (acc, c :: r) =
            if Char.isDigit c
            then expDigits (if acc > 9999 then acc
                            else acc * 10 + (Char.ord c - 48), r)
            else (acc, c :: r)
        | expDigits (acc, []) = (acc, [])
      fun isD (d :: _) = Char.isDigit d
        | isD [] = false
      val (ex, cs) =
        case cs of
            c :: r =>
              if c = #"e" orelse c = #"E" then
                (case r of
                     #"-" :: r' =>
                       if isD r' then
                         let val (e, rest) = expDigits (0, r') in (~ e, rest) end
                       else (0, cs)
                   | #"+" :: r' =>
                       if isD r' then expDigits (0, r') else (0, cs)
                   | _ => if isD r then expDigits (0, r) else (0, cs))
              else (0, cs)
          | [] => (0, cs)
      fun pow10 (k, acc : real) =
        if k <= 0 orelse not (acc < 1E308) then acc     (* stop at infinity *)
        else pow10 (k - 1, acc * 10.0)
      val e = ex + dr - nf
      val v = if e >= 0 then m * pow10 (e, 1.0) else m / pow10 (~ e, 1.0)
    in
      if nd = 0 then NONE
      else SOME (if neg then ~ v else v, cs)
    end

  datatype cssArg = Num of real | Pct of real

  fun cssArg (s : string) : cssArg option =
    case cssNumber (String.explode s) of
        SOME (v, []) => SOME (Num v)
      | SOME (v, [#"%"]) => SOME (Pct v)
      | _ => NONE

  fun trim s =
    let
      val ss = Substring.dropl Char.isSpace (Substring.full s)
    in
      Substring.string (Substring.dropr Char.isSpace ss)
    end

  fun cssAlpha arg =
    case arg of
        Num v => clamp01 v
      | Pct v => clamp01 (v / 100.0)

  fun cssFunction (name, args : cssArg list) : rgba option =
    let
      fun withA (c : rgb, alpha) = SOME (rgbToRgba alpha c)
      fun rgbOf (Num r, Num g, Num b) =
            SOME { r = clamp01 (r / 255.0), g = clamp01 (g / 255.0),
                   b = clamp01 (b / 255.0) }
        | rgbOf (Pct r, Pct g, Pct b) =
            SOME { r = clamp01 (r / 100.0), g = clamp01 (g / 100.0),
                   b = clamp01 (b / 100.0) }
        | rgbOf _ = NONE
      fun hslOf (Num h, Pct s, Pct l) =
            SOME (hslToRgb { h = h, s = clamp01 (s / 100.0),
                             l = clamp01 (l / 100.0) })
        | hslOf _ = NONE
      fun build f =
        case args of
            [x, y, z] => Option.mapPartial (fn c => withA (c, 1.0)) (f (x, y, z))
          | [x, y, z, a] =>
              Option.mapPartial (fn c => withA (c, cssAlpha a)) (f (x, y, z))
          | _ => NONE
    in
      if name = "rgb" orelse name = "rgba" then build rgbOf
      else if name = "hsl" orelse name = "hsla" then build hslOf
      else NONE
    end

  fun parseCss s0 =
    let
      val s = String.map Char.toLower (trim s0)
      val n = String.size s
    in
      if n = 0 then NONE
      else if String.sub (s, 0) = #"#" then fromHex s
      else if String.sub (s, n - 1) = #")" then
        let
          val (name, rest) =
            Substring.splitl (fn c => c <> #"(") (Substring.full s)
        in
          if Substring.size rest < 2 then NONE
          else
            let
              (* drop "(" and the final ")" *)
              val inner = Substring.string
                            (Substring.slice (rest, 1, SOME (Substring.size rest - 2)))
              val parts = List.map (cssArg o trim)
                            (String.fields (fn c => c = #",") inner)
            in
              if List.all Option.isSome parts
              then cssFunction (Substring.string name, List.map valOf parts)
              else NONE
            end
        end
      else fromName s
    end

  (* k / den with den a power of ten, trailing zeros dropped. *)
  fun decimal (k, den) =
    let
      val whole = Int.toString (k div den)
      fun frac (rem, d, acc) =
        if rem = 0 orelse d = 1 then acc
        else
          let val d' = d div 10
          in frac (rem mod d', d', acc ^ Int.toString (rem div d')) end
      val f = frac (k mod den, den, "")
    in
      if f = "" then whole else whole ^ "." ^ f
    end

  fun toCss (c : rgba) =
    let
      val (r, g, b, a) = toInts c
      val body = Int.toString r ^ ", " ^ Int.toString g ^ ", " ^ Int.toString b
    in
      if a = 255 then "rgb(" ^ body ^ ")"
      else
        let
          val x = Real.fromInt a / 255.0
          val k2 = roundEven (x * 100.0)
          (* k2/100 must read back as this byte whether the reader rounds a
             tie to even (this library) or up (browsers): 0.3 * 255 = 76.5
             and 0.7 * 255 = 178.5 are exact ties, so 76, 77, 178 and 179
             take three decimals. *)
          val two = roundEven (Real.fromInt k2 / 100.0 * 255.0) = a
                    andalso (k2 * 510 + 100) div 200 = a
          val alpha = if two then decimal (k2, 100)
                      else decimal (roundEven (x * 1000.0), 1000)
        in
          "rgba(" ^ body ^ ", " ^ alpha ^ ")"
        end
    end
end
