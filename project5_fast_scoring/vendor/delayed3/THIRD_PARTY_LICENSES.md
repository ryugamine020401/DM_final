The R extensions call the original scoth implementation and adapt the
recursive selection methodology of
Alexis Huet, Jose Manuel Navarro and Dario Rossi, *Changepoint Detection via
Subset Chains*, PAKDD 2025, DOI 10.1007/978-981-96-8183-9_19.

Upstream: https://github.com/ahstat/scoth-segmentation

Reference commit: `0eecacf1ae892b6cf9c2c3b45f965fe50c4fba5c`.

The upstream license is reproduced below. The original checkout under
`upstream/scoth-segmentation` retains its own license and copyright notices.

MIT License

Copyright (c) 2025 Alexis Huet

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.


## Bundled Windows R Environment

The complete reproduction repository includes the unmodified installed Windows R runtime under `.runtime/R-4.6.2` and installed third-party R packages under `.runtime/r-library`. These components retain their own copyright notices and licenses; they are not relicensed by this project.

R's license is supplied at `.runtime/R-4.6.2/COPYING`. R source distributions are available from https://cran.r-project.org/src/base/ . Installed package versions and license declarations are listed in `environment/packages.csv`; individual packages retain their `DESCRIPTION`, `LICENSE`, `LICENCE`, and related files where supplied. Package source archives can be located by package name and version at https://cran.r-project.org/src/contrib/ and https://cran.r-project.org/src/contrib/Archive/ . The original scoth source is included directly under `upstream/scoth-segmentation`, together with its MIT license.
