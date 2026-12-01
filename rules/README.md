# Testing grammar rules

Run `make check-rules` in the linkgram folder. It builds the parser and
runs every `rules/*.lisp` specification. No Chezweb session is needed.
For one rule:

```sh
sbcl --script scripts/check-rules.lisp rules/rhetorical-that.lisp
```

A specification is data, not executable Lisp:

```lisp
(rule rhetorical-that
  :description "A complete clause in a rhetorical What is ...? question."
  :accept ("What is a symbol that intelligence may use?")
  :requires-rule ("What is intelligence that it may use a symbol?")
  :reject ("What is intelligence that it may uses a symbol?"))
```

Each rule must have at least one `:requires-rule` and one `:reject` example.
`:accept` must be accepted with or without this rule. `:requires-rule`
must be accepted with the rule and rejected without it. `:reject` must
be rejected in both configurations. A timeout or parser error fails the
test; it never counts as the expected rejection. On failure, the runner
shows dictionary guesses, words omitted from the best partial parse,
and its connector links.

To register a dictionary extension, surround each of its branches with
matching lines `% RULE-BEGIN name` and `% RULE-END name`, where `name`
is the lowercase specification name. Keep required punctuation such as
the entry's terminating semicolon outside these regions. The markers
are dictionary comments and have no effect in ordinary parsing.

Each configuration runs in a separate SBCL process in its own dictionary
folder. Disabling removes all named regions from a disposable copy of
`data/en/4.0.dict`; it never edits the working dictionary or your documents.
The existing rhetorical rule has 15 examples, run twice: 30 checks.

# Seeing diagnostics in Chezweb

Build linkgram with `make`, restart Chezweb (or turn Link Grammar off and
on), select a region and press `C-x r`. In the `*grammar*` result buffer:

- A timeout or parser failure is **not checked**, rather than rejected.
- Dictionary guesses and unknown words are listed.
- Omitted words come from the best partial parse.
- Expand **Connector links (chosen reading)** with TAB or RET to inspect
  the raw Link Grammar connectors. These supplement the existing tree
  and grammatical-relation explanation.

The diagnostic record is an additive S-expression after each sentence's
normal RASP-compatible output. Older RASP records remain supported.
