<!--
We have little time to review. From outside, these are the pull requests we can
take (https://medl.dev/contributing.html#ways):

- it links an open issue labelled "open for contribution": write "Closes #123";
- it only adds corpus cases under test/corpus/, and names each surviving mutant
  they kill on a line of its own, starting at the line's first character, as
  bb mutate --edn names it:

    Mutant: {:file "src/medl/parser.cljc", :fn string-end, :desc "2 -> 3", :form "(+ j 2)", :nth 0}

- it is a small fix: at most 40 changed lines of src/, with corpus cases under
  test/corpus/ that fail without it, and no other files (bb check-fix);
- it fixes a typo or the documentation.

For anything else, please open an issue first: we may close a pull request that
does not fit.
-->
