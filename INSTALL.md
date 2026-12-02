# Install LinkGram for Chezweb

1. Download the package for your operating system from
   https://github.com/FemtoEmacs/linkgram/releases/latest.
2. Unpack it into your home folder. This creates `~/linkgram`.
   On Windows, use `C:\Users\your-name\linkgram`.
   Keep the whole folder: the program needs its library and dictionary.
3. In Chezweb, type `M-x toggle-linkgrammar`.

The binary packages do not need SBCL, a compiler or make.
Linux AMD64 packages are built on Ubuntu 22.04; ARM64 packages on Ubuntu 24.04.

`C-x m` selects a sentence. `C-x g` checks the sentence at the cursor.
`C-x r` checks the selected text. `C-x l` records selected sentences you know
are correct, for later grammar improvements. It does not change the grammar.
The examples go in `~/.chezemax/lnkgram-correct.scm`.
In the results, `q` returns to your text and TAB opens a folded heading.
Type `M-x toggle-linkgrammar` again to turn checking off.

The next Chezweb help update adds `M-x linkgram-help` to reopen these
instructions; leave that page with `q`, `C-c q` or `C-g`.

If you already configured `~/.chezemax/linkgram-folder`, Chezweb tries that
folder first. Change that file to contain `~/linkgram` to use this install.

## Build from source

The repository is https://github.com/FemtoEmacs/linkgram.
Install SBCL, a C compiler and make, then run `make` and `make check`.
`make dist` produces the folder to distribute in `build/dist/linkgram`.
The source archive in each release matches its binary packages.

The relocatable executable is adapted from Pedro's work at
https://github.com/hitokey/linkgram.
