---
name: retriage
description: Use when Ian has asked you to retriage a repository
---

# Retriage

Retriaging is the process of validating that old issues are still useful, correct and have
not been fixed yet. 

For a bug, this means reproducing the bug on the latest version of everything. If the bug
is fixed, pin the fix to a specific commit on master with `git bisect`. Do not guess the
PR from code reading. If the bug no longer applies because it doesn't make sense, say its
a bug in a feature that is no longer supported, that is also a reason to close.

For an enhancement request, this means validating that the request hasn't been fulfilled,
and that apply the request is still coherent - that there isn't already a blessed way to
do something or that the feature the request applies to is still supported.

For engineering issues, we validate that they are requesting work that makes sense, and
that has not already been done yet.

## Flow

- Use the `retriage_checkout_issue` tool to find an issue to retriage. Read the issue
  (with `gh issue view <number> --repo <owner/repo> --comments`), then attempt to
  reproduce / confirm / check as appropriate for the issue kind.

- Reproduce the literal ask. Read the issue body and every comment. Download any
  screenshots or pastebins that still resolve and read them. A repro that passes on a
  generalized reading of the title proves nothing.
  
- If the issue no longer applies, bubble that up to your user.
  
- After you have made a decision, finish the issue with `retriage_finish_issue` to mark
  the issue as retriaged.

## Actionable

### Bugs

A bug is actionable if and only if:

It has been fixed in the main branch, meaning **all** of:

- [ ] You can reproduce it on an old commit
- [ ] You cannot reproduce it on the default branch.
- [ ] You have bisected to the commit that fixed it (see "Pin the fix").

This requires a genuine reproduction against the binaries we shipped or against the
interfaces we expose to users.
  
**or**

It no longer applies:

- It is a problem in a feature that is no longer supported

### Enhancements

An enhancement issue is actionable if and only if:

it has been applied as described to the main branch - already implemented

**or**

it doesn't make sense to implement the enhancement because it applies to a feature that no longer exists

### Engineering

An engineering issue is actionable if and only if:

the suggested change has already been applied on the main branch

**or**

it doesn't make sense to implement the suggested change because it applies to a feature or part of the code that no longer exists

## Pin the fix

A fixed bug must name the commit that fixed it, and that commit must come from a bisect.
A PR found by reading the current code is a guess: the symptom can have disappeared
earlier for a different reason (a dependency bump, a toolchain change).

1. Write a test script. Exit 0 when the bug reproduces, exit 1 when it does not, exit 125
   when the build under test cannot run. Give it a timeout if the bug is a hang.
2. Narrow with shipped binaries first. Binary-search the release tags with downloaded
   release tarballs. This costs about `log2(N)` downloads and no builds.
3. Run `git bisect run <script>` between the two adjacent release tags. Build the CLI at
   each commit inside the script. Cache builds by commit SHA.
4. Cross-check the toolchain. If the two releases were built with different Go versions,
   rebuild the last broken tag with the newer Go. If it still reproduces, the fix is in
   the source.
5. Report the first fixed commit, its PR, and the release that shipped it.

Gotchas:

- `git bisect run` treats exit 0 as the OLD term and exit 1 as the NEW term, even with
  `--term-new=fixed --term-old=broken`. A script that exits 0 for "fixed" inverts the
  search. Check the verdict lines in `git bisect log` before you trust the answer.
- `git bisect reset` has no `-q` flag.
- Old source may not build with the current Go. Download the Go version the old release
  used into the scratchpad and put its `bin` first on `PATH`.
- Old CLIs may ignore newer environment variables. Use `pulumi login file://<dir>` with a
  temporary `PULUMI_HOME`.
- If you cannot bisect (no old binaries, unbuildable source), say so in the note and use
  `noaction`. Do not cite a PR you did not bisect to.

## The note

The note for `retriage_finish_issue` is what the next pass will read. Keep it under about
five sentences. Say:

- what you checked (version, code path, reproduction result),
- what changed since the last note,
- for `action`: the concrete next step
- for a fixed bug: the bisected commit, its PR, and the release that shipped it

Notes should be short and factual.
