# SPDX-License-Identifier: Apache-2.0
# strip-comments.awk -- print the code of F* and Coq sources without comments.
#
# Output: one line per input line, "FILE<TAB>LINE<TAB>CODE", where CODE is the
# line with every comment removed: nested (* ... *) in both languages and, with
# -v fstar=1, // to the end of the line.  String literals are kept (an option
# string such as "--admit_smt_queries true" is code), but comment markers
# inside them are not comment markers.  "(*)" is the F* multiplication
# operator section, not a comment.  The proof gates read this output so that a
# word in a comment is never a finding and a word in code is never missed
# (UVX-SEC-001 finding D6).
FNR == 1 { depth = 0 }
{
    line = $0; code = ""; i = 1; n = length(line); instr = 0
    while (i <= n) {
        c = substr(line, i, 1); c2 = substr(line, i, 2)
        if (instr) {
            code = code c
            if (c == "\\") { code = code substr(line, i + 1, 1); i += 2; continue }
            if (c == "\"") instr = 0
            i++; continue
        }
        if (depth > 0) {
            if (c2 == "(*") { depth++; i += 2; continue }
            if (c2 == "*)") { depth--; i += 2; continue }
            i++; continue
        }
        if (c2 == "(*" && substr(line, i, 3) != "(*)") { depth++; i += 2; continue }
        if (fstar && c2 == "//") break
        if (c == "\"") instr = 1
        code = code c; i++
    }
    print FILENAME "\t" FNR "\t" code
}
