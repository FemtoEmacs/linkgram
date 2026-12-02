linkgram @VERSION@: Link Grammar 5.13.2 translated into Common Lisp (SBCL), as Chezweb's grammar checker runs it (`M-x toggle-linkgrammar`). Nothing to build: no SBCL, C compiler or make needed.

Downloads:
- [linkgram @VERSION@ for Linux x86-64](https://github.com/@REPO@/releases/download/@TAG@/linkgram-linux-x86_64.tar.gz) (also in WSL)
- [linkgram @VERSION@ for Windows x86-64](https://github.com/@REPO@/releases/download/@TAG@/linkgram-windows-x86_64.zip)

Each holds one folder, `linkgram`: `build/` (the program, its library and, on Windows, the DLLs they load), `data/en/` (the dictionary) and `COPYING`. Unpack it into `~/.chezemax`, where Chezweb looks for it:

- Linux: `mkdir -p ~/.chezemax && tar -xzf linkgram-linux-x86_64.tar.gz -C ~/.chezemax`
- Windows (PowerShell): `Expand-Archive linkgram-windows-x86_64.zip -DestinationPath "$env:USERPROFILE\.chezemax"`

Check it: `printf 'The cats ran.\n' | ~/.chezemax/linkgram/build/linkgram-rasp` (Windows: `'The cats ran.' | & "$env:USERPROFILE\.chezemax\linkgram\build\linkgram-rasp.exe"`) shows `(|ncsubj| |ran:2_v-d| |cats:1_n| _)`. Chezweb 1.27 or older also needs the line `~/.chezemax/linkgram` in the file `~/.chezemax/linkgram-folder`; a file there naming another folder is tried first.

Sources: @SHA@ (`linkgram-@VERSION@-source.tar.gz`; `make`, `make check`, `make install-chezemax`). LGPL 2.1, like Link Grammar. SHA256SUMS verifies all downloads.
