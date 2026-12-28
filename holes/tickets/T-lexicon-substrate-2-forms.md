# T-lexicon-substrate-2-forms — the lexicon knows "substrate-2" only with the dash

**Opened:** 2026-12-28 · claude-67, from Joe: "the fact that substrate 2 wasn't
obvious also kind of means that that's a missing detail in the lexicon, or at
least it's missing if it's spelled as substrate two without a dash … substrate
2 is indeed a feature and that feature should be noted into the lexicon."

**Status:** open

What is so (checked 2026-12-28 15:35Z in Joe's Emacs, read-only): the
Sessionista lexicon has 23 surface forms; the entity `substrate-2` has one,
"substrate-2". Dictation writes "substrate 2" (and may write "substrate two"),
which has no form, so the name is not marked in a REPL buffer and an agent
reading the turn gets no pointer. That is what happened: claude-67 did not
recognise "substrate 2" in Joe's turn and had to search for it.

Wanted: the entity `substrate-2` also matches "substrate 2" and "Substrate 2";
whether "substrate two" should match is Joe's call. Check whether other
entities have the same gap between their written and dictated forms (the
current forms are: Arxana, Nipper, GCC, 馬, War Machine, Giraffe, 狗, Agency,
kangaroo, Kangaroo, Mojira, 蜴, 象, 猴, Evidence Flow, substrate-2,
DiagramProver, Diagram prover, 驴, Inbox Zero).

Not known to me: how a form is added (the Emacs side,
`futon4a/lisp/futon4a-sessionista.el`, only reads the rule catalogue) and who
rules on it. Not done: I have not added the form.

Raised while working `futon0/holes/missions/M-mission-apparatus.md` (MAP); it
is a side point to that mission, not part of it.
