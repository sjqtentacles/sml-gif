(* color.sig

   Pure color-space types and conversions. All channel values are reals in
   [0, 1] unless stated otherwise; hue is in degrees [0, 360). Functions are
   total (the one exception, `gradient`, says so) and deterministic.

   MLton and Poly/ML agree bit for bit on everything built from + - * / and
   comparisons alone: HSV, HSL, HWB, CMYK, packing, hex, CSS strings, lerp,
   compositing, provided any hue given is below 1E15 in magnitude. (Hues are
   wrapped with `Real.rem`; beyond about 1E17, where neighbouring reals are
   more than 16 degrees apart and a hue means nothing, the two compilers
   return different remainders.) Functions that go through `Math.pow`,
   `atan2`, `exp`, `sin` or `cos` (the sRGB transfer function, Lab, LCh,
   Oklab, CIEDE2000, WCAG luminance) inherit the host libm, so their last
   bits may differ between compilers and platforms; compare those with a
   tolerance. *)

signature COLOR =
sig
  (* Channels in [0,1]. *)
  type rgb  = { r : real, g : real, b : real }
  type rgba = { r : real, g : real, b : real, a : real }
  (* h in [0,360), s,v,l in [0,1]. *)
  type hsv  = { h : real, s : real, v : real }
  type hsl  = { h : real, s : real, l : real }

  (* CIE L*a*b* (D65). L* in [0,100]; a*,b* roughly [-128,127] but unbounded. *)
  type lab  = { l : real, a : real, b : real }
  (* Cylindrical Lab: L* as above, chroma c >= 0, hue h in degrees [0,360). *)
  type lch  = { l : real, c : real, h : real }

  (* Clamp every channel to [0,1]; NaN becomes 0. (For HSV / HSL, where the
     hue is wrapped instead, see `clampHsv` / `clampHsl`.) *)
  val clampRgb  : rgb  -> rgb
  val clampRgba : rgba -> rgba

  val rgbToRgba : real -> rgb -> rgba          (* supply alpha *)
  val rgbaToRgb : rgba -> rgb                  (* drop alpha *)

  (* HSV / HSL conversions. Achromatic inputs (s = 0) yield hue 0. *)
  val rgbToHsv : rgb -> hsv
  val hsvToRgb : hsv -> rgb
  val rgbToHsl : rgb -> hsl
  val hslToRgb : hsl -> rgb

  (* sRGB <-> linear transfer functions (per-channel). 0 maps to 0 exactly in
     both directions and `srgbToLinear 1.0` is exactly 1.0; `linearToSrgb 1.0`
     is 1.055 - 0.055 in floating point, i.e. 1.0 - 2^~53, one ulp short. *)
  val srgbToLinear : real -> real
  val linearToSrgb : real -> real
  val rgbToLinear  : rgb -> rgb
  val rgbToSrgb    : rgb -> rgb

  (* sRGB <-> CIE L*a*b*, via linearization, the sRGB/D65 XYZ matrix and the
     D65 white point (Xn,Yn,Zn) = (0.95047, 1.0, 1.08883). `toLab` does not
     clamp its input; `fromLab` clamps the recovered sRGB channels to [0,1]. *)
  val toLab   : rgb -> lab
  val fromLab : lab -> rgb

  (* Lab <-> LCh(ab): the polar form of a*,b*. Achromatic colors
     (chroma below 1E~4) get hue 0. *)
  val labToLch : lab -> lch
  val lchToLab : lch -> lab
  val toLch    : rgb -> lch
  val fromLch  : lch -> rgb

  (* Perceptual color difference in Lab.
       deltaE76  -- CIE76, the plain Euclidean distance in L*a*b*.
       deltaE2000 -- CIEDE2000.
       deltaE    -- convenience: CIE76 between two sRGB colors. *)
  val deltaE76   : lab * lab -> real
  val deltaE2000 : lab * lab -> real
  val deltaE     : rgb * rgb -> real

  val approxLab : real -> lab * lab -> bool

  (* 32-bit packing, channel order 0xRRGGBBAA (R is the most significant byte).
     pack clamps to [0,1] (NaN counts as 0) and rounds to nearest, ties to the
     even byte (0.3 * 255 = 76.5 packs to 0x4C). *)
  val pack   : rgba -> Word32.word
  val unpack : Word32.word -> rgba

  (* Hex strings. Parses "#rgb", "#rgba", "#rrggbb", "#rrggbbaa" (leading '#'
     optional, case-insensitive); returns NONE on malformed input. *)
  val fromHex : string -> rgba option
  val toHex   : rgba -> string                 (* canonical lowercase "#rrggbbaa" *)
  val toHexRgb : rgb -> string                 (* "#rrggbb" *)

  (* Interpolation. lerp is unclamped; mix = lerp with t clamped to [0,1]. *)
  val lerp : rgba * rgba * real -> rgba
  val mix  : rgba * rgba * real -> rgba

  val approx : real -> rgba * rgba -> bool
  val approxRgb : real -> rgb * rgb -> bool

  (* ------------------------------------------------------------------ *)
  (* Hue and cylindrical clamps.                                         *)

  (* Wrap an angle in degrees into [0, 360); a non-finite angle gives 0. The
     result is always in range, but for |angle| above about 1E17 its value
     depends on the compiler (see the note at the top). *)
  val wrapHue  : real -> real
  (* Wrap the hue and clamp the other two channels to [0,1]. *)
  val clampHsv : hsv -> hsv
  val clampHsl : hsl -> hsl

  (* ------------------------------------------------------------------ *)
  (* Alpha compositing. Colors are straight (non-premultiplied) alpha
     unless a name says otherwise.                                       *)

  (* Multiply r,g,b by alpha / divide them by it. `unpremultiply` of a color
     whose alpha is not positive is transparent black {0,0,0,0}. *)
  val premultiply   : rgba -> rgba
  val unpremultiply : rgba -> rgba

  (* Source-over, W3C Compositing 1: `over (source, backdrop)`. An opaque
     source (a >= 1) is returned as is, a fully transparent one (a <= 0)
     returns the backdrop as is. `overLinear` does the same arithmetic on
     linearized channels (the result is sRGB-encoded again). *)
  val over       : rgba * rgba -> rgba
  val overLinear : rgba * rgba -> rgba

  (* Interpolate in premultiplied space, t clamped to [0,1]: a transparent
     endpoint does not darken the other one. Endpoints (t <= 0, t >= 1) are
     returned as is. *)
  val mixPremul : rgba * rgba * real -> rgba

  (* The Porter-Duff operators of W3C Compositing and Blending 1, section 9,
     plus `Lighter` (plus). `Copy` is the spec's "source". *)
  datatype composite =
      Clear | Copy | Destination
    | SourceOver | DestinationOver
    | SourceIn | DestinationIn
    | SourceOut | DestinationOut
    | SourceAtop | DestinationAtop
    | Xor | Lighter

  (* `composite operator (source, backdrop)`. Alphas are clamped to [0,1];
     a result with zero coverage is transparent black. *)
  val composite : composite -> rgba * rgba -> rgba

  (* Blend modes of the same spec, section 10: Normal, the separable modes,
     and the four non-separable ones (Hue, Saturation, Color, Luminosity). *)
  datatype blendMode =
      Normal | Multiply | Screen | Overlay | Darken | Lighten
    | ColorDodge | ColorBurn | HardLight | SoftLight | Difference | Exclusion
    | Hue | Saturation | Color | Luminosity

  (* `blend mode (source, backdrop)`: blend the two colors where both cover,
     then composite source-over. Alphas are clamped to [0,1]. `blend Normal`
     equals `over` to within rounding for in-range alphas. *)
  val blend : blendMode -> rgba * rgba -> rgba

  (* ------------------------------------------------------------------ *)
  (* Oklab / Oklch (Ottosson 2020, as used by CSS Color 4). They reuse the
     `lab` / `lch` records with L in [0,1]; a,b and chroma are roughly within
     [-0.4, 0.4]. `fromOklab` / `fromOklch` do not clamp. `toOklch` reports
     hue 0 when chroma is below 1E~6. *)
  val toOklab   : rgb -> lab
  val fromOklab : lab -> rgb
  val toOklch   : rgb -> lch
  val fromOklch : lch -> rgb
  (* Euclidean distance in Oklab. *)
  val deltaEOK  : lab * lab -> real

  (* HWB (CSS Color 4): hue as in HSV, whiteness, blackness. When w + b >= 1
     the color is the gray w / (w + b). *)
  type hwb = { h : real, w : real, b : real }
  val rgbToHwb : rgb -> hwb
  val hwbToRgb : hwb -> rgb

  (* Naive (device, profile-free) CMYK. Black is {c=0,m=0,y=0,k=1}. *)
  type cmyk = { c : real, m : real, y : real, k : real }
  val rgbToCmyk : rgb -> cmyk
  val cmykToRgb : cmyk -> rgb

  (* ------------------------------------------------------------------ *)
  (* Gamut. `fromLab` / `fromLch` hard-clamp each channel, which shifts hue
     and lightness of an out-of-gamut color; the Unclamped forms return the
     raw sRGB-encoded channels instead (below 0 the transfer function is
     continued linearly). *)
  val fromLabUnclamped : lab -> rgb
  val fromLchUnclamped : lch -> rgb
  (* Every channel within [0,1] (NaN is out of gamut). *)
  val inGamut : rgb -> bool
  (* CIE LCh -> in-gamut sRGB by the CSS Color 4 section 13.2 method: keep
     lightness and hue, reduce Oklch chroma by binary search until clipping
     moves the color by less than deltaE-OK 0.02. An in-gamut input is
     returned unchanged (and unclamped). *)
  val gamutMap : lch -> rgb

  (* ------------------------------------------------------------------ *)
  (* WCAG 2.x contrast. Channels are clamped to [0,1] first. The relative
     luminance uses the WCAG text literally (linearization threshold 0.03928,
     weights 0.2126 / 0.7152 / 0.0722). *)
  val relativeLuminance : rgb -> real
  (* (L_lighter + 0.05) / (L_darker + 0.05), symmetric, in [1, 21]. *)
  val contrastRatio : rgb * rgb -> real
  (* AA needs 4.5 (3.0 for large text); AAA needs 7.0 (4.5 for large text). *)
  val meetsAA  : { large : bool } -> rgb * rgb -> bool
  val meetsAAA : { large : bool } -> rgb * rgb -> bool
  (* Black or white, whichever contrasts more with the argument (black on a
     tie). *)
  val bestTextColor : rgb -> rgb

  (* ------------------------------------------------------------------ *)
  (* Manipulation. Amounts are absolute channel offsets or fractions, not
     percentages; results of the HSL-based helpers stay in [0,1], to within
     rounding (a channel can come out as -3E~17), for in-range input.      *)
  val withAlpha : real -> rgba -> rgba
  val lerpRgb   : rgb * rgb * real -> rgb       (* unclamped, like `lerp` *)
  val invert    : rgb -> rgb                    (* 1 - channel *)
  (* Gray of the same luminance: weights 0.2126/0.7152/0.0722 applied in
     linear light, re-encoded to sRGB. *)
  val grayscale : rgb -> rgb
  (* Rotate the HSL hue by a number of degrees. *)
  val rotateHue  : real -> rgb -> rgb
  val complement : rgb -> rgb                   (* rotateHue 180 *)
  (* Add to / subtract from HSL lightness or saturation, clamped to [0,1]. *)
  val lighten    : real -> rgb -> rgb
  val darken     : real -> rgb -> rgb
  val saturate   : real -> rgb -> rgb
  val desaturate : real -> rgb -> rgb
  (* Mix towards white / black / mid-gray by a fraction clamped to [0,1]. *)
  val tint  : real -> rgb -> rgb
  val shade : real -> rgb -> rgb
  val tone  : real -> rgb -> rgb
  (* Harmonies by HSL hue rotation; the argument itself is always a member,
     returned as is.
       analogous          [-30, c, +30]
       triadic            [c, +120, +240]
       tetradic           [c, +90, +180, +270]
       splitComplementary [c, +150, +210] *)
  val analogous          : rgb -> rgb list
  val triadic            : rgb -> rgb list
  val tetradic           : rgb -> rgb list
  val splitComplementary : rgb -> rgb list

  (* ------------------------------------------------------------------ *)
  (* Interpolation in a chosen space (CSS Color 4 section 12).            *)
  datatype space = Srgb | LinearSrgb | Hsl | Hsv | Lab | Lch | Oklab | Oklch
  (* How a hue travels between two angles (section 12.4). *)
  datatype hueArc = Shorter | Longer | Increasing | Decreasing

  (* `mixIn space arc (c1, c2, t)`, t clamped to [0,1]. Non-hue components
     are interpolated premultiplied by alpha; the hue of an achromatic
     endpoint is taken from the other endpoint; `arc` only matters in Hsl,
     Hsv, Lch and Oklch. Endpoints (t <= 0, t >= 1) are returned as is. The
     result is not clamped: Lab, Lch, Oklab and Oklch can leave the sRGB
     gamut between two in-gamut colors. Lab and Lch are this library's D65
     Lab, so the numbers differ from CSS `color-mix(in lab, ...)`, which is
     D50. *)
  val mixIn : space -> hueArc -> rgba * rgba * real -> rgba

  (* Raised by `gradient` when the stop list is empty. *)
  exception EmptyGradient
  (* `gradient space stops t`: piecewise `mixIn space Shorter` over stops
     (position, color) sorted by ascending position. t at or before the first
     stop gives the first color, at or after the last gives the last; of two
     stops at the same position the later one wins to the right of it. *)
  val gradient : space -> (real * rgba) list -> real -> rgba
  (* `samples n f` = f at n evenly spaced points of [0,1], both ends
     included; n = 1 gives [f 0.0], n <= 0 gives []. *)
  val samples : int -> (real -> 'a) -> 'a list

  (* ------------------------------------------------------------------ *)
  (* CSS color strings, legacy (CSS Color 3) forms.                       *)

  (* The 148 CSS named colors plus "transparent", sorted by name. *)
  val namedColors : (string * rgba) vector
  (* Case-insensitive lookup; no trimming. *)
  val fromName : string -> rgba option
  (* Name of a color whose 8-bit channels equal a named color's. Of two names
     for one color the alphabetically first is returned ("aqua", "fuchsia",
     "gray"). Only fully transparent black is "transparent". *)
  val toName : rgba -> string option

  (* Parses, ignoring case and surrounding white space:
       "#rgb" "#rgba" "#rrggbb" "#rrggbbaa"   (the '#' is required here)
       a named color or "transparent"
       rgb(r, g, b)  rgba(r, g, b, a)    r,g,b all numbers 0-255 or all
                                         percentages
       hsl(h, s%, l%)  hsla(h, s%, l%, a)   h a number of degrees
     Alpha is a number or a percentage; the 3- and 4-argument forms are
     accepted under either function name. Out-of-range values are clamped.
     Anything else is NONE. *)
  val parseCss : string -> rgba option
  (* "rgb(r, g, b)" when the alpha byte is 255, else "rgba(r, g, b, a)".
     Channels are clamped and rounded to bytes. Alpha is printed with 2
     decimals when that reads back as the same byte, else with 3, the CSS
     serialization rule. "Reads back" holds for `parseCss` (ties to even) and
     for browsers (ties up) alike, so the bytes 76, 77, 178 and 179, which sit
     next to the ties 0.3 * 255 and 0.7 * 255, print as 0.298, 0.302, 0.698
     and 0.702; a browser prints 0.3 for 77 and 0.7 for 179, the same value
     in other digits. *)
  val toCss : rgba -> string

  (* ------------------------------------------------------------------ *)
  (* More packed layouts. All clamp to [0,1] (NaN counts as 0) and round to
     nearest, ties to even, like `pack`.                                  *)
  val packArgb   : rgba -> Word32.word          (* 0xAARRGGBB *)
  val unpackArgb : Word32.word -> rgba
  val packAbgr   : rgba -> Word32.word          (* 0xAABBGGRR *)
  val unpackAbgr : Word32.word -> rgba
  val packBgra   : rgba -> Word32.word          (* 0xBBGGRRAA *)
  val unpackBgra : Word32.word -> rgba

  (* (r, g, b, a) as bytes / as ints 0-255. `fromInts` clamps each int to
     0-255. *)
  val toBytes   : rgba -> Word8.word * Word8.word * Word8.word * Word8.word
  val fromBytes : Word8.word * Word8.word * Word8.word * Word8.word -> rgba
  val toInts    : rgba -> int * int * int * int
  val fromInts  : int * int * int * int -> rgba

  (* 16-bit 5-6-5 in the low bits (0bRRRRRGGGGGGBBBBB). `unpackRgb565` ignores
     the high 16 bits and widens by bit replication, so 31 -> 255. *)
  val packRgb565   : rgb -> Word32.word
  val unpackRgb565 : Word32.word -> rgb

  (* Shortest lossless hex: "#rgb" / "#rgba" when every byte has two equal
     nibbles, else "#rrggbb" / "#rrggbbaa"; alpha is omitted when its byte is
     255. *)
  val toHexShort : rgba -> string
end
