<!--
A pull request from outside stays open when it comes one of the ways in
(https://medl.dev/contributing.html#ways):

- it links an open issue labelled "open for contribution": write "Closes #123";
- it only adds corpus cases under test/corpus/, and names each surviving mutant
  they kill on a line of its own, starting at the line's first character, as
  bb mutate --edn names it:

    Mutant: {:file "src/medl/parser.cljc", :fn string-end, :desc "2 -> 3", :form "(+ j 2)", :nth 0}

Any other closes by itself, with a pointer to the ways in.
-->
