---
name: report
description: Turn a problem with medl met in another project (a parse error, a wrong tree, a rendering or language-server fault, a missing feature) into a minimal, self-contained medl issue - shrunk to a neutral reproducer in conformance-case shape - and file it after the person agrees. Use when the user says /report, "medl bug", "file a medl ticket", or when medl misbehaves while working on a document.
argument-hint: <what went wrong, or the file and command that show it>
---

# /medl:report: from a problem in a document to an issue medl can act on

The report should arrive at medl almost ready to become a conformance case: an input, the output expected, the output observed. medl's issues are public, so nothing from the person's project may leave it: no document text, names, paths or subject matter.

## Steps

1. **Capture** what happened: the command run, the output or error, and which medl is in use (if the project points at a medl checkout, `git -C <checkout> rev-parse --short HEAD`).

2. **Shrink** the input to the smallest `.medl` text that still shows the problem. Then replace every piece of project content with neutral placeholders (`A`, `term`, `Lorem`), keeping only the structure that matters. Run it again and confirm the problem is still there. A report whose reproducer does not reproduce is worse than none.

3. **Classify,** as a first guess for the maintainers:
   - **bug:** medl contradicts its documentation or specification. Cite the requirement or section (`@doc/id`) if you find one.
   - **gap:** the specification does not say what should happen.
   - **feature:** something medl does not do yet.
   - **question:** unsure which of the above.

4. **Write the issue** in conformance shape:
   - title: `<kind>: <one line>`
   - input: the minimal `.medl`, in a fenced block
   - expected: the tree (EDN), output or behaviour that should result
   - observed: what happens, with the exact error text
   - medl version, and the command
   - for a bug, the requirement it breaks

5. **Ask before filing.** Show the person the complete issue text and confirm that nothing in it comes from their project. Once they agree, write the body to a temporary file and file it:

   ```
   gh issue create --repo MateusMolina/medl --title "<title>" --body-file <file>
   ```

   If `gh` is unavailable or has no access, give the person the text to paste.

6. **Stay in this project.** Do not edit medl from here. If the person needs to keep working, suggest a workaround in their document and mention it in the issue.
