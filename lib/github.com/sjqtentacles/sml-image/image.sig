(* image.sig

   Pure-SML raster image codecs over a single in-memory representation:
   8-bit RGBA, row-major, top-left origin, 4 bytes per pixel.

   Supported containers:
     - PPM/PGM  decode P2/P3 (ascii) and P5/P6 (binary), maxval 255;
                encode P6 and P5
     - BMP      decode 1/4/8-bit palettised (also BI_RLE8 / BI_RLE4),
                16-bit (5-5-5, or BI_BITFIELDS such as 5-6-5), 24-bit and
                32-bit (BI_RGB or BI_BITFIELDS); bottom-up and top-down;
                header sizes 12 (BITMAPCOREHEADER) and 40 or more;
                encode 32-bit top-down (keeps alpha) or 24-bit bottom-up
     - TGA      uncompressed truecolor (type 2), 24/32-bit, either origin;
                encode 32-bit
     - PNG      decode every standard image: grayscale, RGB, palette,
                grayscale+alpha and RGBA at every legal bit depth (1, 2, 4, 8,
                16), tRNS transparency, all five filters, Adam7 interlace;
                encode 8-bit RGBA

   Everything is deterministic and byte-identical across MLton and Poly/ML.
   Malformed input raises `Image`, and so does an image whose RGBA data would
   exceed 2^31-1 bytes. No function raises anything else on bad input.
   A run-length (BI_RLE8 / BI_RLE4) BMP declaring more than 2^26 pixels is
   refused with `Image`: such a file can be a few bytes long.

   Conversions to RGBA8:
     - PNG 16-bit samples keep their high byte; 1/2/4-bit gray samples are
       stretched to 0..255 (multiplied by 255 div (2^depth - 1)).
     - PNG tRNS: a palette entry takes its alpha from the chunk; in grayscale
       and RGB images the one colour it names (compared at full depth) becomes
       alpha 0. tRNS is ignored where the image has an alpha channel.
     - BMP: palettised, 16-bit BI_RGB and 24-bit pixels are opaque. The fourth
       byte of a 32-bit BI_RGB pixel is alpha unless it is 0 in every pixel
       (then the image is opaque). BI_BITFIELDS channels of any width are
       rescaled to 8 bits; alpha comes from the alpha mask when the header has
       one (56 bytes or more).
     - `encodePgm` writes luma (77*r + 150*g + 29*b) div 256 and drops alpha;
       `encodePpm` and `encodeBmp24` drop alpha. *)

signature IMAGE =
sig
  exception Image of string

  (* RGBA8, row-major, top-left origin. `data` length must be 4*width*height. *)
  type image = { width : int, height : int, data : Word8Vector.vector }

  (* --- pixel access (no bounds surprises: out of range, or `data` of the
         wrong length, raises Image) --- *)
  type rgba8 = { r : Word8.word, g : Word8.word, b : Word8.word, a : Word8.word }
  val getPixel : image -> int * int -> rgba8
  val setPixel : image -> int * int -> rgba8 -> image   (* functional update *)
  val fill     : int * int -> rgba8 -> image            (* w,h -> solid image *)

  (* --- construction and whole-image traversal --- *)

  (* `make (width, height, data)` is the record itself, after checking that
     `data` holds exactly 4*width*height bytes and that 4*width*height (a zero
     side counted as 1) does not exceed 2^31-1; raises Image otherwise. *)
  val make : int * int * Word8Vector.vector -> image

  (* `tabulate (w, h) f` builds an image from `f (x, y)`, called once per
     pixel in row-major order (y = 0 first, x ascending within a row). Linear
     time, unlike repeated `setPixel`. Raises Image like `fill`. *)
  val tabulate : int * int -> (int * int -> rgba8) -> image

  (* Apply a list of `((x, y), pixel)` updates with a single copy of the data.
     A later entry for the same pixel wins. Any coordinate out of range raises
     Image and no image is returned. *)
  val setPixels : image -> ((int * int) * rgba8) list -> image

  (* Fold over the pixels in row-major order; `f ((x, y), pixel, acc)`. *)
  val foldPixels : ((int * int) * rgba8 * 'a -> 'a) -> 'a -> image -> 'a

  (* A new image of the same size; `f ((x, y), pixel)` is called once per
     pixel in row-major order. *)
  val mapPixels : ((int * int) * rgba8 -> rgba8) -> image -> image

  (* --- Netpbm --- *)
  val decodePnm : Word8Vector.vector -> image           (* P2/P3/P5/P6, maxval 255 *)
  val encodePpm : image -> Word8Vector.vector           (* binary P6 (drops alpha) *)
  val encodePgm : image -> Word8Vector.vector           (* binary P5 (luma) *)

  (* --- BMP --- *)
  val decodeBmp : Word8Vector.vector -> image
  val encodeBmp : image -> Word8Vector.vector           (* 32-bit top-down; V4 header with alpha mask unless fully opaque *)
  val encodeBmp24 : image -> Word8Vector.vector         (* 24-bit bottom-up, padded rows, 40-byte header; drops alpha *)

  (* --- TGA --- *)
  val decodeTga : Word8Vector.vector -> image
  val encodeTga : image -> Word8Vector.vector           (* 32-bit truecolor; sides <= 65535 *)

  (* --- PNG --- *)
  val decodePng : Word8Vector.vector -> image
  val encodePng : image -> Word8Vector.vector           (* 8-bit RGBA, filter None; sides > 0 *)

  (* --- format-sniffing convenience --- *)
  datatype format = PNM | BMP | TGA | PNG
  val detect : Word8Vector.vector -> format option
  val decode : Word8Vector.vector -> image              (* dispatch on detect *)
end
