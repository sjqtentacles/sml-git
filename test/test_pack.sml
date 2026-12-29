(* test_pack.sml -- packfile decoding, including ofs-delta and ref-delta
   reconstruction, against two real packs of the SAME repo:
     pack-ofs : produced by `git repack` (OBJ_OFS_DELTA)
     pack-ref : produced by `git pack-objects --no-delta-base-offset`
                (OBJ_REF_DELTA)
   Both contain 10 objects with 2 deltas (the first commit deltifies against
   HEAD, and big.txt v1 deltifies against v2). *)

structure PackTests =
struct
  open Support
  structure H = Harness

  fun blobBytes (Git.Blob s) = s
    | blobBytes _ = "<not a blob>"

  fun loadPack dir =
    Git.Pack.parse
      { pack = readFile (fixtures ^ dir ^ "/pack.pack")
      , idx  = readFile (fixtures ^ dir ^ "/pack.idx") }

  fun checkVariant (label, dir) =
    let
      val p = loadPack dir
      val objs = Git.Pack.objects p
    in
      ( H.section ("pack[" ^ label ^ "]: header + inventory")
      ; H.checkInt (label ^ " object count") (10, Git.Pack.count p)
      ; H.checkInt (label ^ " version") (2, Git.Pack.version p)
      ; H.checkInt (label ^ " objects length") (10, List.length objs)

      ; H.section ("pack[" ^ label ^ "]: every object reconstructs to its oid")
      (* For each (oid, obj) pair the idx claims, re-hashing the reconstructed
         object must reproduce that oid -- this exercises the full decode:
         header varint, zlib stream, and delta copy/insert application. *)
      ; List.app
          (fn (oid, obj) =>
             H.checkString (label ^ " reconstruct " ^ oid)
               (oid, Git.hashObject obj))
          objs

      ; H.section ("pack[" ^ label ^ "]: lookup by oid")
      ; List.app
          (fn oid =>
             case Git.Pack.lookup p oid of
                 SOME obj => H.checkString (label ^ " lookup " ^ oid)
                               (oid, Git.hashObject obj)
               | NONE => H.check (label ^ " lookup " ^ oid ^ " present") false)
          allOids
      ; H.checkString (label ^ " lookup missing oid")
          ("NONE", optStr (Git.Pack.lookup p "0000000000000000000000000000000000000000"))

      ; H.section ("pack[" ^ label ^ "]: delta objects reconstruct exactly")
      (* big.txt v1 is delta-encoded; its reconstructed bytes must equal the
         loose object's bytes, and its oid must match. *)
      ; (case Git.Pack.lookup p bigV1Blob of
             SOME obj =>
               ( H.checkString (label ^ " delta blob oid") (bigV1Blob, Git.hashObject obj)
               ; H.checkString (label ^ " delta blob bytes match loose object")
                   (blobBytes (Git.decodeLoose (readLoose bigV1Blob)), blobBytes obj) )
           | NONE => H.check (label ^ " delta blob present") false)
      (* the first commit is also delta-encoded (against HEAD) *)
      ; (case Git.Pack.lookup p firstCommit of
             SOME (Git.Commit c) =>
               ( H.checkString (label ^ " delta commit tree") (firstTree, #tree c)
               ; H.checkStringList (label ^ " delta commit parents") ([], #parents c)
               ; H.checkString (label ^ " delta commit message")
                   ("initial commit\n", #message c) )
           | _ => H.check (label ^ " delta commit reconstructs") false)
      )
    end

  (* ---- hand-built packs, for input git itself never writes ---- *)
  fun zeros n = CharVector.tabulate (n, fn _ => #"\000")
  fun be n =
    String.implode (List.map (fn d => Char.chr (n div d mod 256)) [16777216, 65536, 256, 1])
  fun raw20 oid = Option.valOf (Base16.decode oid)
  fun zlib s = Zlib.deflateZlib {level = 6} s
  fun blobOid s = Git.hashObject (Git.Blob s)

  (* `objs` are (idx oid, encoded object) pairs; the idx lists them by oid.
     CRC-32s and trailers are zero, since Pack.parse does not read them. *)
  fun build (count, objs) =
    let
      fun place (_, []) = []
        | place (off, (oid, b) :: rest) = (oid, off) :: place (off + String.size b, rest)
      fun ins (x, []) = [x]
        | ins (x : string * int, y :: ys) =
            if #1 x <= #1 y then x :: y :: ys else y :: ins (x, ys)
      val es = List.foldl ins [] (place (12, objs))
      fun upTo i =
        List.length (List.filter (fn (oid, _) => Char.ord (String.sub (raw20 oid, 0)) <= i) es)
    in
      { pack = "PACK" ^ be 2 ^ be count ^ String.concat (List.map #2 objs) ^ zeros 20
      , idx = "\255tOc" ^ be 2 ^ String.concat (List.tabulate (256, fn i => be (upTo i)))
              ^ String.concat (List.map (raw20 o #1) es)
              ^ zeros (4 * List.length es)
              ^ String.concat (List.map (be o #2) es) ^ zeros 40 }
    end
  fun rejects objs = raisesGit (fn () => Git.Pack.parse (build (List.length objs, objs)))

  val base = (blobOid "hello", "\053" ^ zlib "hello")     (* blob, size 5 *)
  (* an ofs-delta on `base` when placed right after it *)
  fun ofsDelta (oid, delta) =
    (oid, String.str (Char.chr (96 + String.size delta))
          ^ String.str (Char.chr (String.size (#2 base))) ^ zlib delta)
  val hell = blobOid "hell"

  fun flip (s, i) =
    String.substring (s, 0, i) ^ String.str (Char.chr (255 - Char.ord (String.sub (s, i))))
    ^ String.extract (s, i + 1, NONE)

  fun handBuilt () =
    let
      val good = [base, ofsDelta (hell, "\005\004\144\004")]
      val p = Git.Pack.parse (build (2, good))
      val fixture = { pack = readFile (fixtures ^ "pack-ofs/pack.pack")
                    , idx = readFile (fixtures ^ "pack-ofs/pack.idx") }
      val someOid = "1111111111111111111111111111111111111111"
      val otherOid = "2222222222222222222222222222222222222222"
    in
      ( H.section "pack: hand-built pack decodes"
      ; H.checkStringList "blob and ofs-delta"
          (["hello", "hell"], List.map (blobBytes o #2) (Git.Pack.objects p))
      ; H.checkInt "empty pack" (0, Git.Pack.count (Git.Pack.parse (build (0, []))))

      ; H.section "pack: delta cycles raise Git"
      ; H.check "ofs-delta with distance 0"
          (rejects [(someOid, "\100\000" ^ zlib "\005\005\144\005")])
      ; H.check "ref-delta on itself"
          (rejects [(someOid, "\116" ^ raw20 someOid ^ zlib "\005\005\144\005")])
      ; H.check "two ref-deltas on each other"
          (rejects [ (someOid, "\116" ^ raw20 otherOid ^ zlib "\005\005\144\005")
                   , (otherOid, "\116" ^ raw20 someOid ^ zlib "\005\005\144\005") ])
      ; H.check "ofs-delta base is not an object start"
          (rejects [base, (hell, "\100\001" ^ zlib "\005\004\144\004")])

      ; H.section "pack: truncated and out-of-range input raises Git"
      ; H.check "header only"
          (raisesGit (fn () => Git.Pack.parse
             { pack = "PACK\000\000\000\002\000\000\000\000", idx = "\255tOc\000\000\000\002" }))
      ; H.check "idx without tables"
          (raisesGit (fn () => Git.Pack.parse
             { pack = #pack fixture, idx = String.substring (#idx fixture, 0, 1032) }))
      ; H.check "idx object count 2^31 - 1"
          (raisesGit (fn () => Git.Pack.parse
             { pack = "PACK" ^ be 2 ^ be 2147483647 ^ zeros 20
             , idx = "\255tOc" ^ be 2 ^ zeros 1020 ^ be 2147483647 ^ zeros 40 }))
      ; H.check "delta copies past the end of its base"
          (rejects [base, ofsDelta (hell, "\005\010\144\010")])
      ; H.check "delta insert runs past the delta"
          (rejects [base, ofsDelta (hell, "\005\004\004he")])
      ; H.check "delta size varint too large"
          (rejects [base, ofsDelta (hell, "\005\255\255\255\255\255\001")])
      ; H.check "object size varint too large"
          (rejects [(blobOid "hello", "\181\255\255\255\255\001" ^ zlib "hello")])
      ; H.check "ofs-delta distance too large"
          (rejects [base, (hell, "\100\255\255\255\255\255\001" ^ zlib "\005\004\144\004")])

      ; H.section "pack: contents are checked against the idx"
      ; H.check "altered idx oid"
          (raisesGit (fn () => Git.Pack.parse
             { pack = #pack fixture, idx = flip (#idx fixture, 1032 + 19) }))
      ; H.check "pack count larger than idx count"
          (raisesGit (fn () => Git.Pack.parse (build (7, good))))
      ; H.check "object header size differs from data"
          (rejects [(blobOid "hello", "\054" ^ zlib "hello")])
      ; H.check "delta source size differs from base"
          (rejects [base, ofsDelta (hell, "\006\004\144\004")])
      ; H.check "delta target size differs from result"
          (rejects [base, ofsDelta (hell, "\005\099\144\004")])
      )
    end

  fun run () =
    ( checkVariant ("ofs", "pack-ofs")
    ; checkVariant ("ref", "pack-ref")
    ; H.section "pack: malformed input is rejected"
    ; H.checkRaises "parse non-pack bytes"
        (fn () => Git.Pack.parse { pack = "not a pack", idx = "not an idx" })
    ; handBuilt ()
    )
end
