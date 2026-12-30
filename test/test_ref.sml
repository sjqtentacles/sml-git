(* test_ref.sml -- loose ref + packed-refs parsing. *)

structure RefTests =
struct
  open Support
  structure H = Harness

  fun refStr (Git.Ref.Direct oid)   = "direct:" ^ oid
    | refStr (Git.Ref.Symbolic t)   = "sym:" ^ t

  (* a branch of a repository made with git init --object-format=sha256 *)
  val sha256Oid = "797634e8740b19c435dd8a79aa4a10216f6647a9d9cbec72faf6ab2889790aab"

  fun run () =
    ( H.section "ref: loose ref files"
    ; H.checkString "HEAD is a symref to refs/heads/main"
        ("sym:refs/heads/main", refStr (Git.Ref.parse (readFile (fixtures ^ "refs/HEAD"))))
    ; H.checkString "refs/main is a direct oid"
        ("direct:" ^ headCommit, refStr (Git.Ref.parse (readFile (fixtures ^ "refs/main"))))
    ; H.checkString "trailing-whitespace tolerated"
        ("direct:" ^ headCommit, refStr (Git.Ref.parse (headCommit ^ "\n")))
    ; H.checkString "inline symref"
        ("sym:refs/heads/topic", refStr (Git.Ref.parse "ref: refs/heads/topic\n"))

    (* `git rev-parse` 2.51.2 resolves each of these files to the same oid *)
    ; H.section "ref: spellings of an oid that git reads"
    ; List.app
        (fn (name, s, want) =>
           H.checkString name ("direct:" ^ want, refStr (Git.Ref.parse s) handle Git.Git m => m))
        [ ("upper case", String.map Char.toUpper headCommit ^ "\n", headCommit)
        , ("two oids", headCommit ^ " " ^ firstCommit ^ "\n", headCommit)
        , ("FETCH_HEAD", headCommit ^ "\t\tbranch 'x' of .\n"
                         ^ firstCommit ^ "\tnot-for-merge\tbranch 'y' of .\n", headCommit)
        , ("sha256 repository", sha256Oid ^ "\n", sha256Oid) ]
    ; H.checkString "packed-refs of a sha256 repository"
        ("refs/heads/main=" ^ sha256Oid,
         String.concatWith "," (List.map (fn (n, id) => n ^ "=" ^ id)
           (Git.Ref.parsePacked (sha256Oid ^ " refs/heads/main\n")))
         handle Git.Git m => m)
    ; H.section "ref: anything else is rejected"
    ; List.app
        (fn (name, s) => H.check name (raisesGit (fn () => Git.Ref.parse s)))
        [ ("text", "not an oid\n"), ("empty file", ""), ("only whitespace", " \n")
        , ("39 digits", String.substring (headCommit, 0, 39))
        , ("41 digits", headCommit ^ "0"), ("not hex", "g" ^ String.extract (headCommit, 1, NONE))
        , ("empty symref target", "ref: \n") ]
    ; List.app
        (fn (name, s) => H.check ("packed-refs: " ^ name)
                           (raisesGit (fn () => Git.Ref.parsePacked s)))
        [ ("malformed oid", "zz refs/x\n"), ("oid without a name", headCommit ^ "\n")
        , ("second line malformed", headCommit ^ " refs/x\nzz refs/y\n") ]

    ; H.section "ref: packed-refs"
    ; let val pairs = Git.Ref.parsePacked (readFile (fixtures ^ "packed-refs"))
      in
        ( H.checkInt "packed-refs entry count" (2, List.length pairs)
        ; H.checkStringList "packed-refs names"
            (["refs/heads/main", "refs/tags/v1.0"], List.map #1 pairs)
        ; H.checkStringList "packed-refs oids"
            ([headCommit, tagObj], List.map #2 pairs) )
      end
    (* comment lines and the peeled-tag line ("^<oid>") must be ignored *)
    ; H.checkInt "comment + peeled lines ignored"
        (1, List.length (Git.Ref.parsePacked
                           ("# pack-refs with: peeled fully-peeled sorted\n"
                            ^ "1111111111111111111111111111111111111111 refs/tags/x\n"
                            ^ "^2222222222222222222222222222222222222222\n")))
    )
end
