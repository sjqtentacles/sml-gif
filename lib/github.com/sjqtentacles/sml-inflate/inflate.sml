(* inflate.sml

   DEFLATE/zlib/gzip decoder + CRC32/Adler32, RFC 1950/1951/1952.

   Design: a mutable bit reader over the input vector (LSB-first within each
   byte, as DEFLATE specifies), canonical Huffman codes held both as the
   (count,symbol) arrays of puff.c and as a 9-bit lookup table, and a growable
   output byte buffer that also serves as the sliding window (back-references
   index into already-produced output).

   Every failure is raised internally as `E (error, message)`. The typed entry
   points return the `error`; the raising ones re-raise the message as
   `Inflate`. *)

structure Inflate :> INFLATE =
struct
  exception Inflate of string

  datatype error =
      Truncated
    | Corrupt of string
    | ChecksumMismatch of { expected : Word32.word, actual : Word32.word }
    | NeedDict of Word32.word
    | OutputLimit

  datatype 'a result = Ok of 'a | Error of error

  structure W8 = Word8
  structure W8V = Word8Vector
  structure W8A = Word8Array
  structure W8AS = Word8ArraySlice
  structure W8VS = Word8VectorSlice
  structure W32 = Word32

  exception E of error * string

  fun truncated msg = raise E (Truncated, msg)
  fun corrupt msg = raise E (Corrupt msg, msg)
  fun tooLarge () = raise E (OutputLimit, "output too large")
  fun mismatch (msg, expected, actual) =
    raise E (ChecksumMismatch { expected = expected, actual = actual }, msg)

  fun hex8 w =
    String.map Char.toUpper (StringCvt.padLeft #"0" 8 (W32.fmt StringCvt.HEX w))

  fun errorMessage Truncated = "unexpected end of input"
    | errorMessage (Corrupt msg) = msg
    | errorMessage (ChecksumMismatch { expected, actual }) =
        "checksum mismatch: expected " ^ hex8 expected ^ ", got " ^ hex8 actual
    | errorMessage (NeedDict id) = "preset dictionary " ^ hex8 id ^ " required"
    | errorMessage OutputLimit = "output too large"

  fun b2w (b : Word8.word) : Word32.word = W32.fromLargeWord (W8.toLargeWord b)

  (* ---------- CRC-32 (IEEE, reflected, poly 0xEDB88320) ---------- *)
  val crcTable : Word32.word vector =
    Vector.tabulate (256, fn n =>
      let
        fun loop (c, 0) = c
          | loop (c, k) =
              let
                val c' =
                  if W32.andb (c, 0w1) = 0w1
                  then W32.xorb (0wxEDB88320, W32.>> (c, 0w1))
                  else W32.>> (c, 0w1)
              in loop (c', k - 1) end
      in
        loop (W32.fromInt n, 8)
      end)

  (* CRC-32 of the `len` bytes of `v` that start at `start`. *)
  fun crc32Range (v, start, len) =
    let
      val stop = start + len
      fun loop (i, c) =
        if i >= stop then c
        else
          let val idx = W32.toInt (W32.andb (W32.xorb (c, b2w (W8V.sub (v, i))), 0wxFF))
          in loop (i + 1, W32.xorb (Vector.sub (crcTable, idx), W32.>> (c, 0w8))) end
    in
      W32.xorb (loop (start, 0wxFFFFFFFF), 0wxFFFFFFFF)
    end

  fun crc32 v = crc32Range (v, 0, W8V.length v)

  (* ---------- Adler-32 ---------- *)
  (* The two sums are reduced once per chunk rather than once per byte. With
     a, b <= 65520 on entry, after k bytes b <= 65520 * (k + 1) +
     255 * k * (k + 1) / 2, which stays below 2^31 (MLton's default int) for
     k <= 3854. *)
  val adlerChunk = 3854

  fun adler32 v =
    let
      val modAdler = 65521
      val n = W8V.length v
      fun chunk (i, stop, a, b) =
        if i >= stop then (a, b)
        else
          let val a = a + W8.toInt (W8V.sub (v, i))
          in chunk (i + 1, stop, a, b + a) end
      fun loop (i, a, b) =
        if i >= n then (a, b)
        else
          let
            val stop = if n - i > adlerChunk then i + adlerChunk else n
            val (a, b) = chunk (i, stop, a, b)
          in
            loop (stop, a mod modAdler, b mod modAdler)
          end
      val (a, b) = loop (0, 1, 0)
    in
      W32.orb (W32.<< (W32.fromInt b, 0w16), W32.fromInt a)
    end

  (* ---------- bit reader ---------- *)
  (* state: input vector, byte position, current bit buffer, #bits in buffer.
     The buffer never holds more than 23 bits, so it fits a 32-bit word. Bits
     above `bitcnt` are always zero. *)
  type reader = { data : W8V.vector, pos : int ref, bitbuf : word ref, bitcnt : int ref }

  fun newReader (data, start) : reader =
    { data = data, pos = ref start, bitbuf = ref 0w0, bitcnt = ref 0 }

  fun nextByte ({ data, pos, ... } : reader) =
    let val p = !pos
    in if p >= W8V.length data then truncated "unexpected end of input"
       else (pos := p + 1; W8.toInt (W8V.sub (data, p)))
    end

  (* load whole bytes until at least n bits are buffered (n <= 15) *)
  fun fill (r as { bitbuf, bitcnt, ... } : reader, n) =
    if !bitcnt >= n then ()
    else ( bitbuf := Word.orb (!bitbuf,
                               Word.<< (Word.fromInt (nextByte r), Word.fromInt (!bitcnt)))
         ; bitcnt := !bitcnt + 8
         ; fill (r, n) )

  fun dropBits ({ bitbuf, bitcnt, ... } : reader, n) =
    ( bitbuf := Word.>> (!bitbuf, Word.fromInt n); bitcnt := !bitcnt - n )

  (* read n bits, LSB-first *)
  fun getBits (r : reader) n =
    if n = 0 then 0
    else
      let
        val () = fill (r, n)
        val v = Word.toInt (Word.andb (!(#bitbuf r),
                                       Word.<< (0w1, Word.fromInt n) - 0w1))
      in
        dropBits (r, n); v
      end

  (* Look ahead: buffer up to 9 bits, fewer if the input ends first. *)
  fun peek9 ({ data, pos, bitbuf, bitcnt } : reader) =
    let
      val n = W8V.length data
      fun load () =
        if !bitcnt >= 9 orelse !pos >= n then ()
        else ( bitbuf := Word.orb (!bitbuf,
                 Word.<< (Word.fromInt (W8.toInt (W8V.sub (data, !pos))),
                          Word.fromInt (!bitcnt)))
             ; bitcnt := !bitcnt + 8
             ; pos := !pos + 1
             ; load () )
    in
      load (); Word.toInt (Word.andb (!bitbuf, 0wx1FF))
    end

  (* Drop the rest of the current byte and hand back any whole bytes that were
     buffered ahead, so that `pos` is the next unread byte. *)
  fun alignByte ({ pos, bitbuf, bitcnt, ... } : reader) =
    ( pos := !pos - !bitcnt div 8; bitbuf := 0w0; bitcnt := 0 )

  (* ---------- output buffer (also the sliding window) ---------- *)
  (* `base` bytes of preset dictionary come first and are not part of the
     result; `limit` bounds `len` (dictionary included). *)
  type outbuf = { arr : W8A.array ref, len : int ref, base : int, limit : int }

  val windowSize = 32768

  fun newOut (dict : W8V.vector, maxOutput : int option) : outbuf =
    let
      (* only the last 32 KiB of a dictionary can be referenced *)
      val dn = W8V.length dict
      val base = Int.min (dn, windowSize)
      val room = W8A.maxLen - base
      val limit =
        case maxOutput of
            NONE => W8A.maxLen
          | SOME m => if m <= 0 then base
                      else if m > room then W8A.maxLen
                      else base + m
      val arr = W8A.array (base + 1024, 0w0)
      val () = if base = 0 then ()
               else W8AS.copyVec { src = W8VS.slice (dict, dn - base, NONE),
                                   dst = arr, di = 0 }
    in
      { arr = ref arr, len = ref base, base = base, limit = limit }
    end

  fun grow ({ arr, len, ... } : outbuf, need) =
    let
      (* double, but never past maxLen (`c * 2` could overflow int) *)
      fun size c =
        if c >= need then c
        else if c > W8A.maxLen div 2 then W8A.maxLen
        else size (c * 2)
      val a' = W8A.array (size (W8A.length (!arr)), 0w0)
               handle Size => tooLarge ()
    in
      W8AS.copy { src = W8AS.slice (!arr, 0, SOME (!len)), dst = a', di = 0 };
      arr := a'
    end

  (* make room for `extra` more bytes *)
  fun ensureCap (ob as { arr, len, limit, ... } : outbuf) extra =
    if extra > limit - !len then tooLarge ()
    else if !len + extra <= W8A.length (!arr) then ()
    else grow (ob, !len + extra)

  fun pushByte (ob as { arr, len, ... } : outbuf) (b : W8.word) =
    ( ensureCap ob 1
    ; W8A.update (!arr, !len, b)
    ; len := !len + 1 )

  fun copyMatch (ob as { arr, len, ... } : outbuf) (dist, n) =
    let
      val start = !len - dist
    in
      if start < 0 then corrupt "invalid back-reference distance"
      else
        let
          val () = ensureCap ob n
          val a = !arr
          val dst = !len
        in
          if dist >= n andalso n >= 32
          then W8AS.copy { src = W8AS.slice (a, start, SOME n), dst = a, di = dst }
          else
            let
              (* byte by byte: the source may overlap the bytes being written *)
              fun loop k =
                if k >= n then ()
                else ( W8A.update (a, dst + k, W8A.sub (a, start + k)); loop (k + 1) )
            in loop 0 end;
          len := dst + n
        end
    end

  fun outToVector ({ arr, len, base, ... } : outbuf) =
    W8AS.vector (W8AS.slice (!arr, base, SOME (!len - base)))
    handle Size => tooLarge ()

  (* ---------- Huffman tables ---------- *)
  (* A canonical Huffman decoder built from a list of code lengths. We use the
     classic counts/offsets scheme (as in puff.c): `count.(len)` = number of
     codes of that length, `symbols` = symbols sorted by (len, symbol). *)
  type huffman = { counts : int array, symbols : int array }

  val maxBits = 15

  fun buildHuffman (lengths : int vector) : huffman =
    let
      val n = Vector.length lengths
      val counts = Array.array (maxBits + 1, 0)
      val () = Vector.app
        (fn l => if l > 0 then Array.update (counts, l, Array.sub (counts, l) + 1) else ())
        lengths
      (* offsets for each length *)
      val offsets = Array.array (maxBits + 2, 0)
      fun fillOffsets l =
        if l > maxBits then ()
        else ( Array.update (offsets, l + 1, Array.sub (offsets, l) + Array.sub (counts, l))
             ; fillOffsets (l + 1) )
      val () = fillOffsets 1
      val symbols = Array.array (n, 0)
      fun place s =
        if s >= n then ()
        else
          let val l = Vector.sub (lengths, s)
          in (if l > 0 then
                ( Array.update (symbols, Array.sub (offsets, l), s)
                ; Array.update (offsets, l, Array.sub (offsets, l) + 1) )
              else ())
           ; place (s + 1)
          end
      val () = place 0
    in
      { counts = counts, symbols = symbols }
    end

  (* Unused codes left by a set of code lengths (Kraft sum, as in puff.c):
     negative if over-subscribed, 0 if complete, positive if incomplete. An
     empty set counts as complete; decoding any symbol with it fails. *)
  fun codesLeft ({counts, ...} : huffman) =
    let
      fun loop (len, left) =
        if len > maxBits orelse left < 0 then left
        else loop (len + 1, left * 2 - Array.sub (counts, len))
      val total = Array.foldl (op +) 0 counts
    in
      if total = 0 then 0 else loop (1, 1)
    end

  (* An incomplete code is accepted only if it is a single one-bit code, which
     RFC 1951 allows for distances and zlib also for literals/lengths. *)
  fun checkCode (h as {counts, ...} : huffman, what) =
    let
      val left = codesLeft h
      val single = Array.sub (counts, 1) = 1 andalso Array.foldl (op +) 0 counts = 1
    in
      if left < 0 orelse (left > 0 andalso not single)
      then corrupt ("invalid " ^ what ^ " code lengths") else ()
    end

  (* A decoder: the canonical arrays plus a lookup table indexed by the next 9
     input bits. An entry is `symbol * 16 + length` for a code of at most 9
     bits, and 0 where those bits start a longer code or no code at all. Only
     built for codes that are not over-subscribed. *)
  type decoder = { counts : int array, symbols : int array, table : int array }

  val tableBits = 9
  val tableSize = 512

  fun reverseBits (code, len) =
    let
      fun loop (0, _, acc) = acc
        | loop (k, c, acc) = loop (k - 1, c div 2, acc * 2 + c mod 2)
    in
      loop (len, code, 0)
    end

  fun decoder ({ counts, symbols } : huffman) : decoder =
    let
      val table = Array.array (tableSize, 0)
      (* walk the codes in canonical order, exactly as decodeSlow does *)
      fun perLen (len, first, index) =
        if len > tableBits then ()
        else
          let
            val cnt = Array.sub (counts, len)
            val step = Word.toInt (Word.<< (0w1, Word.fromInt len))
            fun spread (j, entry) =
              if j >= tableSize then ()
              else ( Array.update (table, j, entry); spread (j + step, entry) )
            fun perCode k =
              if k >= cnt then ()
              else
                let val code = first + k
                in
                  (if code < step
                   then spread (reverseBits (code, len),
                                Array.sub (symbols, index + k) * 16 + len)
                   else ());
                  perCode (k + 1)
                end
          in
            perCode 0; perLen (len + 1, (first + cnt) * 2, index + cnt)
          end
    in
      perLen (1, 0, 0);
      { counts = counts, symbols = symbols, table = table }
    end

  (* bit-at-a-time canonical decoding: codes longer than 9 bits, invalid
     codes, and the last few bits of the input *)
  fun decodeSlow (r : reader) ({ counts, symbols, ... } : decoder) =
    let
      fun loop (len, code, first, index) =
        if len > maxBits then corrupt "invalid Huffman code"
        else
          let
            val code = code + getBits r 1     (* one more (LSB) bit *)
            val cnt = Array.sub (counts, len)
          in
            if code - first < cnt
            then Array.sub (symbols, index + (code - first))
            else
              loop (len + 1, code * 2, (first + cnt) * 2, index + cnt)
          end
    in
      loop (1, 0, 0, 0)
    end

  (* decode one symbol *)
  fun decodeSym (r : reader) (d : decoder) =
    let
      val entry = Array.sub (#table d, peek9 r)
      val len = entry mod 16
    in
      if entry <> 0 andalso len <= !(#bitcnt r)
      then ( dropBits (r, len); entry div 16 )
      else decodeSlow r d
    end

  (* length / distance base tables (RFC 1951) *)
  val lenBase = Vector.fromList [3,4,5,6,7,8,9,10,11,13,15,17,19,23,27,31,
                  35,43,51,59,67,83,99,115,131,163,195,227,258]
  val lenExtra = Vector.fromList [0,0,0,0,0,0,0,0,1,1,1,1,2,2,2,2,
                   3,3,3,3,4,4,4,4,5,5,5,5,0]
  val distBase = Vector.fromList [1,2,3,4,5,7,9,13,17,25,33,49,65,97,129,193,
                   257,385,513,769,1025,1537,2049,3073,4097,6145,
                   8193,12289,16385,24577]
  val distExtra = Vector.fromList [0,0,0,0,1,1,2,2,3,3,4,4,5,5,6,6,7,7,8,8,
                    9,9,10,10,11,11,12,12,13,13]

  fun inflateBlockData (r : reader) (ob : outbuf) (litDec, distDec) =
    let
      fun loop () =
        let val sym = decodeSym r litDec
        in
          if sym = 256 then ()                 (* end of block *)
          else if sym < 256 then ( pushByte ob (W8.fromInt sym); loop () )
          else
            let
              val li = sym - 257
              val () = if li >= Vector.length lenBase
                       then corrupt "invalid length symbol" else ()
              val len = Vector.sub (lenBase, li) + getBits r (Vector.sub (lenExtra, li))
              val dsym = decodeSym r distDec
              val () = if dsym >= Vector.length distBase
                       then corrupt "invalid distance symbol" else ()
              val dist = Vector.sub (distBase, dsym) + getBits r (Vector.sub (distExtra, dsym))
            in
              copyMatch ob (dist, len); loop ()
            end
        end
    in
      loop ()
    end

  (* fixed Huffman tables (RFC 1951 3.2.6), built once *)
  val fixedLit : decoder =
    decoder (buildHuffman (Vector.tabulate (288, fn s =>
      if s < 144 then 8 else if s < 256 then 9 else if s < 280 then 7 else 8)))
  val fixedDist : decoder =
    decoder (buildHuffman (Vector.tabulate (30, fn _ => 5)))

  fun storedBlock (r : reader) (ob : outbuf) =
    let
      val () = alignByte r
      val len = nextByte r + nextByte r * 256
      val nlen = nextByte r + nextByte r * 256
      val () = if W32.andb (W32.fromInt len, 0wxFFFF)
                  <> W32.andb (W32.notb (W32.fromInt nlen), 0wxFFFF)
               then corrupt "stored block length mismatch" else ()
      val { data, pos, ... } = r
      val p = !pos
      val () = if len > W8V.length data - p
               then truncated "unexpected end of input" else ()
      val () = ensureCap ob len
    in
      W8AS.copyVec { src = W8VS.slice (data, p, SOME len),
                     dst = !(#arr ob), di = !(#len ob) };
      #len ob := !(#len ob) + len;
      pos := p + len
    end

  fun dynamicBlock (r : reader) (ob : outbuf) =
    let
      val hlit = getBits r 5 + 257
      val hdist = getBits r 5 + 1
      val hclen = getBits r 4 + 4
      val () = if hlit > 286 orelse hdist > 30
               then corrupt "too many length or distance codes" else ()
      val clOrder = Vector.fromList [16,17,18,0,8,7,9,6,10,5,11,4,12,3,13,2,14,1,15]
      val clLens = Array.array (19, 0)
      fun readCl i =
        if i >= hclen then ()
        else ( Array.update (clLens, Vector.sub (clOrder, i), getBits r 3)
             ; readCl (i + 1) )
      val () = readCl 0
      val clHuff = buildHuffman (Vector.tabulate (19, fn i => Array.sub (clLens, i)))
      val () = if codesLeft clHuff <> 0
               then corrupt "invalid code-length code lengths" else ()
      val clDec = decoder clHuff
      (* read hlit+hdist code lengths using the code-length Huffman *)
      val total = hlit + hdist
      val lens = Array.array (total, 0)
      fun checkRepeat (i, rep) =
        if rep > total - i then corrupt "code length repeat too long" else ()
      fun readLens i =
        if i >= total then ()
        else
          let val sym = decodeSym r clDec
          in
            if sym < 16 then ( Array.update (lens, i, sym); readLens (i + 1) )
            else if sym = 16 then
              let
                val () = if i = 0 then corrupt "bad repeat at start" else ()
                val prev = Array.sub (lens, i - 1)
                val rep = getBits r 2 + 3
                val () = checkRepeat (i, rep)
                fun put j = if j >= rep then ()
                            else ( Array.update (lens, i + j, prev); put (j + 1) )
                val () = put 0
              in readLens (i + rep) end
            else if sym = 17 then
              let val rep = getBits r 3 + 3
                  val () = checkRepeat (i, rep)
              in readLens (i + rep) end           (* zeros (already 0) *)
            else (* 18 *)
              let val rep = getBits r 7 + 11
                  val () = checkRepeat (i, rep)
              in readLens (i + rep) end
          end
      val () = readLens 0
      val () = if Array.sub (lens, 256) = 0
               then corrupt "missing end-of-block code" else ()
      val litHuff = buildHuffman (Vector.tabulate (hlit, fn i => Array.sub (lens, i)))
      val distHuff = buildHuffman (Vector.tabulate (hdist, fn i => Array.sub (lens, hlit + i)))
      val () = checkCode (litHuff, "literal/length")
      val () = checkCode (distHuff, "distance")
    in
      inflateBlockData r ob (decoder litHuff, decoder distHuff)
    end

  fun inflateInto (r : reader) (ob : outbuf) =
    let
      fun loop () =
        let
          val bfinal = getBits r 1
          val btype = getBits r 2
        in
          (case btype of
               0 => storedBlock r ob
             | 1 => inflateBlockData r ob (fixedLit, fixedDist)
             | 2 => dynamicBlock r ob
             | _ => corrupt "invalid block type");
          if bfinal = 1 then () else loop ()
        end
    in
      loop (); alignByte r
    end

  (* Decode the DEFLATE stream that begins at byte `start`, with `dict` as the
     window contents before the first byte: the output and the offset of the
     first byte after the stream. *)
  fun inflateFrom { dict, maxOutput } (data, start) =
    let
      val r = newReader (data, start)
      val ob = newOut (dict, maxOutput)
    in
      inflateInto r ob; (outToVector ob, !(#pos r))
    end

  val noDict : W8V.vector = W8V.fromList []

  fun inflateCore maxOutput data =
    #1 (inflateFrom { dict = noDict, maxOutput = maxOutput } (data, 0))

  (* ---------- zlib wrapper (RFC 1950) ---------- *)
  (* `strict` adds the checks that the original `zlib` never made and so must
     not start making: the window size, and FDICT streams. `dict` is only
     looked at when strict. *)
  fun zlibCore { strict, dict, maxOutput } data =
    let
      val n = W8V.length data
      val () = if n < 6 then truncated "zlib: too short" else ()
      val cmf = W8.toInt (W8V.sub (data, 0))
      val flg = W8.toInt (W8V.sub (data, 1))
      val () = if Int.mod (cmf, 16) <> 8 then corrupt "zlib: not DEFLATE" else ()
      val () = if Int.mod (cmf * 256 + flg, 31) <> 0
               then corrupt "zlib: bad header check" else ()
      val () = if strict andalso cmf div 16 > 7
               then corrupt "zlib: invalid window size" else ()
      val hasDict = (Int.mod (flg div 32, 2) = 1)
      val dataStart = if hasDict then 6 else 2
      val () = if n - dataStart < 4 then truncated "zlib: truncated" else ()
      fun be32 at =
        let fun b i = b2w (W8V.sub (data, at + i))
        in W32.orb (W32.<< (b 0, 0w24),
            W32.orb (W32.<< (b 1, 0w16),
             W32.orb (W32.<< (b 2, 0w8), b 3)))
        end
      val window =
        if strict andalso hasDict then
          let val id = be32 2
          in
            case dict of
                NONE => raise E (NeedDict id, "zlib: preset dictionary required")
              | SOME d => if adler32 d = id then d
                          else corrupt "zlib: wrong preset dictionary"
          end
        else noDict
      val (out, trailer) =
        inflateFrom { dict = window, maxOutput = maxOutput } (data, dataStart)
      val () = if n - trailer < 4 then truncated "zlib: truncated" else ()
      val () = if n - trailer > 4 then corrupt "zlib: trailing bytes" else ()
      (* trailer: 4-byte big-endian Adler-32 *)
      val want = be32 trailer
      val got = adler32 out
      val () = if got <> want
               then mismatch ("zlib: Adler-32 mismatch", want, got) else ()
    in
      out
    end

  (* ---------- gzip wrapper (RFC 1952) ---------- *)
  (* Decode the member that begins at byte `start`: its output and the offset
     of the first byte after its trailer. `strict` adds the checks of the two
     optional integrity fields, FHCRC and ISIZE. *)
  fun gunzipMember { strict, maxOutput } (data, start) =
    let
      val n = W8V.length data
      val () = if n - start < 18 then truncated "gzip: too short" else ()
      fun hdr i = W8V.sub (data, start + i)
      val () = if hdr 0 <> 0wx1F orelse hdr 1 <> 0wx8B
               then corrupt "gzip: bad magic" else ()
      val () = if hdr 2 <> 0wx08
               then corrupt "gzip: not DEFLATE" else ()
      val flg = W8.toInt (hdr 3)
      val () = if flg >= 32
               then corrupt "gzip: reserved flag bits set" else ()
      val pos = ref (start + 10)
      fun skipZeroTerm () =
        if !pos >= n then truncated "gzip: truncated header"
        else if W8V.sub (data, !pos) = 0w0 then pos := !pos + 1
        else ( pos := !pos + 1; skipZeroTerm () )
      (* FEXTRA *)
      val () = if Int.mod (flg div 4, 2) = 1 then
                 let val xlen = W8.toInt (W8V.sub (data, !pos))
                                + W8.toInt (W8V.sub (data, !pos + 1)) * 256
                 in pos := !pos + 2 + xlen end
               else ()
      val () = if Int.mod (flg div 8, 2) = 1 then skipZeroTerm () else ()   (* FNAME *)
      val () = if Int.mod (flg div 16, 2) = 1 then skipZeroTerm () else ()  (* FCOMMENT *)
      val hasHcrc = Int.mod (flg div 2, 2) = 1
      val hcrcAt = !pos
      val () = if hasHcrc then pos := !pos + 2 else ()                      (* FHCRC *)
      val dataStart = !pos
      val () = if n - dataStart < 8
               then truncated "gzip: truncated header" else ()
      fun le32 at =
        let fun b i = b2w (W8V.sub (data, at + i))
        in W32.orb (b 0,
            W32.orb (W32.<< (b 1, 0w8),
             W32.orb (W32.<< (b 2, 0w16), W32.<< (b 3, 0w24))))
        end
      (* FHCRC: the low 16 bits of the CRC-32 of the header before it *)
      val () =
        if strict andalso hasHcrc then
          let
            val want = W32.orb (b2w (W8V.sub (data, hcrcAt)),
                                W32.<< (b2w (W8V.sub (data, hcrcAt + 1)), 0w8))
            val got = W32.andb (crc32Range (data, start, hcrcAt - start), 0wxFFFF)
          in
            if got <> want then mismatch ("gzip: header CRC mismatch", want, got)
            else ()
          end
        else ()
      val (out, trailer) =
        inflateFrom { dict = noDict, maxOutput = maxOutput } (data, dataStart)
      val () = if n - trailer < 8 then truncated "gzip: truncated" else ()
      (* trailer: 4-byte little-endian CRC-32, then 4-byte ISIZE *)
      val crcWant = le32 trailer
      val crcGot = crc32 out
      val () = if crcGot <> crcWant
               then mismatch ("gzip: CRC-32 mismatch", crcWant, crcGot) else ()
      (* ISIZE: the output length modulo 2^32 *)
      val () = if strict
                  andalso W32.fromLargeInt (Int.toLarge (W8V.length out))
                          <> le32 (trailer + 4)
               then corrupt "gzip: ISIZE mismatch" else ()
    in
      (out, trailer + 8)
    end

  (* A gzip file is one or more members back to back (RFC 1952 2.2); zero
     bytes after the last one are padding, anything else is an error. *)
  fun gunzipCore { strict, maxOutput } data =
    let
      val n = W8V.length data
      fun allZero i = i >= n orelse (W8V.sub (data, i) = 0w0 andalso allZero (i + 1))
      fun startsMember i =
        n - i >= 2 andalso W8V.sub (data, i) = 0wx1F
        andalso W8V.sub (data, i + 1) = 0wx8B
      (* `left` is what remains of the output limit *)
      fun members (start, outs, left) =
        let
          val (out, next) =
            gunzipMember { strict = strict, maxOutput = left } (data, start)
          val outs = out :: outs
          val left = Option.map (fn m => m - W8V.length out) left
        in
          if startsMember next then members (next, outs, left)
          else if allZero next then List.rev outs
          (* a lone first magic byte: the file was cut one byte into the
             next member, so more input may complete it *)
          else if next = n - 1 andalso W8V.sub (data, next) = 0wx1F
          then truncated "gzip: trailing bytes"
          else corrupt "gzip: trailing bytes"
        end
    in
      case members (0, [], maxOutput) of
          [out] => out
        | outs => (W8V.concat outs
                   handle Size => tooLarge ()
                        | Overflow => tooLarge ())
    end

  (* ---------- public entry points ---------- *)
  fun raising f x = f x handle E (_, msg) => raise Inflate msg
  fun typed f x = Ok (f x) handle E (e, _) => Error e

  val inflate = raising (inflateCore NONE)
  val zlib = raising (zlibCore { strict = false, dict = NONE, maxOutput = NONE })
  val gunzip = raising (gunzipCore { strict = false, maxOutput = NONE })

  fun inflateWith { maxOutput } = typed (inflateCore maxOutput)
  fun zlibWith { maxOutput } =
    typed (zlibCore { strict = true, dict = NONE, maxOutput = maxOutput })
  fun gunzipWith { maxOutput } =
    typed (gunzipCore { strict = true, maxOutput = maxOutput })

  fun inflateWithDict dict =
    raising (fn data => #1 (inflateFrom { dict = dict, maxOutput = NONE } (data, 0)))
  fun zlibWithDict dict =
    raising (zlibCore { strict = true, dict = SOME dict, maxOutput = NONE })
end
