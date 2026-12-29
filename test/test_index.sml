(* test_index.sml -- dircache (.git/index) v2 parsing against the real index
   git wrote for the fixture repo: 3 staged entries. *)

structure IndexTests =
struct
  open Support
  structure H = Harness

  fun unhex s = Option.valOf (Base16.decode s)
  fun zeros n = CharVector.tabulate (n, fn _ => #"\000")

  (* Written by git 2.51.2 in an empty repository:
       git update-index --add --cacheinfo 100644,<helloBlob>,bb \
         --cacheinfo 100644,<helloBlob>,a --cacheinfo 100755,<noteBlob>,docs/note.txt
       git update-index --skip-worktree a docs/note.txt
     The skip-worktree bit lives in the extended flags, so git writes version 3
     and only entries "a" and "docs/note.txt" carry the extra 16 bits. *)
  val indexV3 = unhex (String.concat
    [ "444952430000000300000003000000000000000000000000000000000000000000000000"
    , "000081a4000000000000000000000000ce013625030ba8dba906f756967f9e9ca394464a"
    , "400140006100000000000000000000000000000000000000000000000000000000000000"
    , "000081a4000000000000000000000000ce013625030ba8dba906f756967f9e9ca394464a"
    , "000262620000000000000000000000000000000000000000000000000000000000000000"
    , "000081ed0000000000000000000000004dadd7266be5a243edf601ed1f94461de3feae89"
    , "400d4000646f63732f6e6f74652e747874000000efce62f829c74870ba3ed303fc05987c"
    , "8abf8c85" ])

  (* a version 2 index holding one entry with the given size and flags fields *)
  fun oneEntry (size, flags, rest) =
    "DIRC\000\000\000\002\000\000\000\001" ^ zeros 24 ^ "\000\000\129\164"
    ^ zeros 8 ^ size ^ zeros 20 ^ flags ^ rest

  fun run () =
    let
      val raw = readFile (fixtures ^ "index")
      val entries = Git.Index.parse raw
    in
      ( H.section "index: header"
      ; H.checkInt "version" (2, Git.Index.version raw)
      ; H.checkInt "entry count" (3, List.length entries)

      ; H.section "index: entries (sorted by path, as git stores them)"
      ; H.checkStringList "paths"
          (["big.txt", "docs/note.txt", "hello.txt"], List.map #path entries)
      ; H.checkStringList "oids"
          ([bigV2Blob, noteBlob, helloBlob], List.map #id entries)
      (* every staged file is a regular non-exec blob: mode 0o100644 = 33188 *)
      ; H.checkIntList "modes" ([33188, 33188, 33188], List.map #mode entries)
      ; H.checkIntList "sizes" ([32499, 11, 6], List.map (IntInf.toInt o #size) entries)

      ; H.section "index: version 3 extended flags"
      ; let val v3 = Git.Index.parse indexV3 handle _ => []
        in
          ( H.checkInt "v3 version" (3, Git.Index.version indexV3)
          ; H.checkStringList "v3 paths" (["a", "bb", "docs/note.txt"], List.map #path v3)
          ; H.checkStringList "v3 oids" ([helloBlob, helloBlob, noteBlob], List.map #id v3)
          ; H.checkIntList "v3 modes" ([33188, 33188, 33261], List.map #mode v3) )
        end

      ; H.section "index: malformed input raises Git"
      ; H.check "truncated before first entry"
          (raisesGit (fn () => Git.Index.parse "DIRC\000\000\000\002\000\000\000\001"))
      ; H.check "truncated inside an entry"
          (raisesGit (fn () => Git.Index.parse (String.substring (raw, 0, 60))))
      ; H.check "truncated inside a name"
          (raisesGit (fn () => Git.Index.parse (String.substring (raw, 0, 76))))
      ; H.check "long name without terminator"
          (raisesGit (fn () => Git.Index.parse (oneEntry ("\000\000\000\001", "\015\255", "abc"))))
      ; H.check "version field >= 2^31"
          (raisesGit (fn () => Git.Index.version "DIRC\255\255\255\255\000\000\000\000"))

      ; H.section "index: sizes use all 32 bits"
      ; List.app
          (fn (bytes, want) =>
             H.checkString ("size " ^ want)
               (want,
                String.concatWith "," (List.map (IntInf.toString o #size)
                  (Git.Index.parse
                     (oneEntry (bytes, "\000\001", "a\000\000\000\000\000\000\000\000\000"))))
                handle Git.Git m => "Git: " ^ m))
          [ ("\127\255\255\255", "2147483647"), ("\128\000\000\000", "2147483648")
          , ("\192\000\000\000", "3221225472"), ("\255\255\255\255", "4294967295") ]
      )
    end
end
