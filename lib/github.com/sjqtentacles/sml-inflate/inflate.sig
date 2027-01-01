(* inflate.sig

   Pure-SML DEFLATE / zlib / gzip decompression plus CRC-32 and Adler-32
   checksums. Operates on `Word8Vector.vector`. Total and deterministic;
   byte-identical across MLton and Poly/ML.

   Malformed or truncated input raises `Inflate` with a message, rather than
   a generic pattern-match failure; the `...With` functions return the reason
   as a value instead.

   Everything is one-shot: the whole input is given and the whole output is
   built in memory (a buffer that doubles as it fills, then one copy into the
   result vector), so peak memory can reach about three times the output
   size. Use `maxOutput` to bound it for untrusted input. *)

signature INFLATE =
sig
  (* Raised by `inflate`, `zlib`, `gunzip`, `inflateWithDict` and
     `zlibWithDict`. The messages are:

       DEFLATE   "unexpected end of input", "invalid block type",
                 "stored block length mismatch",
                 "too many length or distance codes",
                 "invalid code-length code lengths", "bad repeat at start",
                 "code length repeat too long", "missing end-of-block code",
                 "invalid literal/length code lengths",
                 "invalid distance code lengths", "invalid Huffman code",
                 "invalid length symbol", "invalid distance symbol",
                 "invalid back-reference distance", "output too large"
       zlib      "zlib: too short", "zlib: not DEFLATE",
                 "zlib: bad header check", "zlib: truncated",
                 "zlib: trailing bytes", "zlib: Adler-32 mismatch";
                 from zlibWithDict also "zlib: invalid window size" and
                 "zlib: wrong preset dictionary"
       gzip      "gzip: too short", "gzip: bad magic", "gzip: not DEFLATE",
                 "gzip: reserved flag bits set", "gzip: truncated header",
                 "gzip: truncated", "gzip: CRC-32 mismatch",
                 "gzip: trailing bytes" *)
  exception Inflate of string

  (* --- checksums --- *)
  val crc32   : Word8Vector.vector -> Word32.word
  val adler32 : Word8Vector.vector -> Word32.word

  (* --- decompression --- *)

  (* Raw DEFLATE (RFC 1951): no header or trailer. Decoding stops at the end
     of the final block; any bytes after it are ignored. *)
  val inflate : Word8Vector.vector -> Word8Vector.vector

  (* zlib (RFC 1950): 2-byte header + DEFLATE + Adler-32 trailer.
     The trailer checksum is verified; a mismatch raises Inflate, and so do
     bytes after the trailer. A stream that asks for a preset dictionary
     (FDICT) is decoded without one, which fails with "invalid back-reference
     distance" as soon as a match reaches into the dictionary; use
     `zlibWithDict`, or `zlibWith` to be told which dictionary is wanted. *)
  val zlib : Word8Vector.vector -> Word8Vector.vector

  (* gzip (RFC 1952): gzip header + DEFLATE + CRC-32 / ISIZE trailer.
     The trailer checksum is verified; a mismatch raises Inflate. The outputs
     of several members in a row are concatenated. Zero bytes after the last
     member are ignored; any other trailing byte raises Inflate. The optional
     header CRC (FHCRC) and the ISIZE field are not checked here; `gunzipWith`
     checks both. *)
  val gunzip : Word8Vector.vector -> Word8Vector.vector

  (* --- preset dictionaries (RFC 1950 FDICT) --- *)

  (* `inflateWithDict dict data`: raw DEFLATE whose back-references may reach
     into `dict`, as if `dict` had been output just before the first byte.
     Only the last 32768 bytes of `dict` can be reached. With an empty
     dictionary this is `inflate`. *)
  val inflateWithDict : Word8Vector.vector -> Word8Vector.vector -> Word8Vector.vector

  (* `zlibWithDict dict data`: a zlib stream compressed with a preset
     dictionary. The stream names its dictionary by Adler-32 (DICTID); if
     `adler32 dict` differs, raises Inflate "zlib: wrong preset dictionary".
     A stream without FDICT is decoded as usual and `dict` is not used. Makes
     the same extra header check as `zlibWith`. *)
  val zlibWithDict : Word8Vector.vector -> Word8Vector.vector -> Word8Vector.vector

  (* --- typed errors and an output limit --- *)

  datatype error =
      Truncated          (* the input ended early: more input may fix it *)
    | Corrupt of string  (* the input is not a valid stream; the message is
                            one of those listed under `Inflate`, or one of
                            the two extra checks described below *)
    | ChecksumMismatch of { expected : Word32.word, actual : Word32.word }
                         (* `expected` is the value stored in the stream,
                            `actual` the one computed: Adler-32 for zlib,
                            CRC-32 for gzip, or the 16-bit gzip header CRC *)
    | NeedDict of Word32.word
                         (* zlib stream with FDICT: the DICTID it asks for *)
    | OutputLimit        (* the output would exceed `maxOutput`, or the
                            largest vector the compiler supports *)

  (* `Truncated` is decided before the header is examined when the input is
     shorter than the smallest possible container (6 bytes for zlib, 18 for
     gzip), so a very short input that is also malformed is `Truncated`. A
     gzip file cut anywhere inside a later member, even after one byte of
     it, is `Truncated`. *)

  datatype 'a result = Ok of 'a | Error of error

  (* A one-line description, e.g. for logging. For `Corrupt msg` it is `msg`. *)
  val errorMessage : error -> string

  (* Like `inflate`, `zlib` and `gunzip`, but returning `Error` instead of
     raising, and never producing more than `maxOutput` bytes (`NONE` for no
     limit; for gzip the limit is on the total of all members). An output of
     exactly `maxOutput` bytes is allowed. `SOME 0`, or a negative number,
     does not mean "no limit": it allows only an empty output.

     `zlibWith` and `gunzipWith` also make the checks zlib makes and the
     plain functions do not:
       - zlib: a window size field (CINFO) above 7 is
         `Corrupt "zlib: invalid window size"`, and an FDICT stream is
         `NeedDict dictid`;
       - gzip: a wrong header CRC (FHCRC) is `ChecksumMismatch`, and an ISIZE
         that is not the output length modulo 2^32 is
         `Corrupt "gzip: ISIZE mismatch"`. *)
  val inflateWith : { maxOutput : int option } -> Word8Vector.vector -> Word8Vector.vector result
  val zlibWith    : { maxOutput : int option } -> Word8Vector.vector -> Word8Vector.vector result
  val gunzipWith  : { maxOutput : int option } -> Word8Vector.vector -> Word8Vector.vector result
end
