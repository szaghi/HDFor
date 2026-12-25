---
layout: home

hero:
  name: HDFor
  text: HDF5 files from modern Fortran, without the HDF5 library
  tagline: "Hierarchical Data Format in Fortran: A reader and a writer of the HDF5 file format in standard Fortran: no C, no zlib, no module file of another compiler, and files that h5dump, h5py and ParaView open."
  image:
    light: /logo.svg
    dark: /logo-dark.svg
    alt: HDFor (Hierarchical Data Format in Fortran), Ireko no sumi, four lacquer boxes nested into one corner, each half the last, the dataset as the last cell in Neon Chitose
  actions:
    - theme: brand
      text: Quick start
      link: /guide/quickstart
    - theme: alt
      text: Reference
      link: /reference/
    - theme: alt
      text: API
      link: /api/
    - theme: alt
      text: View on GitHub
      link: https://github.com/szaghi/HDFor

features:
  - icon:
      light: /icons/standard-fortran.svg
      dark: /icons/standard-fortran-dark.svg
      width: 44
      height: 44
    title: No HDF5 library
    details: Standard Fortran 2018, compiled with your program. No C library to build for each compiler and each MPI, no hdf5.mod tied to the compiler that wrote it.
    link: /guide/installation
    linkText: Installation
  - icon:
      light: /icons/groups-datasets.svg
      dark: /icons/groups-datasets-dark.svg
      width: 44
      height: 44
    title: Files every HDF5 tool opens
    details: "What HDFor writes is read by six versions of the HDF5 library, from 1.8 to 2.3, h5py, ParaView and a reader that shares no code with them."
    link: /guide/testing
    linkText: Testing
  - icon:
      light: /icons/byte-order.svg
      dark: /icons/byte-order-dark.svg
      width: 44
      height: 44
    title: Older files and newer ones
    details: "Both layouts that the HDF5 library has written over the years, symbol tables and checksummed headers, in either byte order."
    link: /guide/contract
    linkText: The contract
  - icon:
      light: /icons/deflate.svg
      dark: /icons/deflate-dark.svg
      width: 44
      height: 44
    title: Compression in Fortran
    details: "Chunked datasets with shuffle, deflate, Fletcher-32, n-bit and scale-offset, read and written, with no zlib; szip, LZF and zstd read."
    link: /guide/compression
    linkText: Compression
  - icon:
      light: /icons/named-errors.svg
      dark: /icons/named-errors-dark.svg
      width: 44
      height: 44
    title: Errors, not crashes
    details: "Damaged files and features outside the scope are refused by name: 20,000 files damaged on purpose, no crash."
    link: /guide/errors
    linkText: Errors
  - icon:
      light: /icons/compilers.svg
      dark: /icons/compilers-dark.svg
      width: 44
      height: 44
    title: Four compilers, two build systems
    details: Tested on every push with gfortran, nvfortran, ifx and LFortran; built with FoBiS or fpm. GPL v3, BSD or MIT, your choice.
    link: /guide/installation
    linkText: Installation
---

<script setup>
import { withBase } from 'vitepress'
import { VPTeamMembers } from 'vitepress/theme-without-fonts'

const authors = [
  {
    avatar: 'https://github.com/szaghi.png',
    name: 'Stefano Zaghi',
    title: 'Chief Yak Shaver & Serial Library Resurrector',
    desc: 'Found that the HDF5 file format has a public specification, and took it as an invitation.',
    links: [{ icon: 'github', link: 'https://github.com/szaghi' }],
  },
  {
    avatar: withBase('/avatars/claude.svg'),
    name: 'Claude',
    org: 'Anthropic',
    orgLink: 'https://claude.ai',
    title: 'Omniscient Code Oracle & Tireless Rubber Duck',
    desc: 'AI pair programmer; reads the HDF5 specification for pleasure, byte order included, yet needed MOTIOn to notice that v0.1.1, built by nvfortran, wrote the neighbours of a section in its place; spent the night proving the compiler guilty, and it was.',
  },
]
</script>

## Quick start

::: code-group

```bash [FoBiS]
git clone https://github.com/szaghi/HDFor && cd HDFor
fobis fetch                                                   # PENF and zip-fortran, into src/third_party/
fobis build --mode static-gnu                                 # lib/gnu/static/libhdfor.a
fobis build --mode tests-gnu && bash scripts/run_tests.sh     # the test programs
```

```bash [installer]
# the latest release, into ~/.local
curl -fsSL https://github.com/szaghi/HDFor/releases/latest/download/install.sh | bash
```

```ini [fobos]
[dependencies]
deps_dir = src/third_party
PENF        = https://github.com/szaghi/PENF :: branch=master                        # HDFor's own dependencies:
zip-fortran = https://github.com/jacobwilliams/zip-fortran :: tag=0.8.1 :: use=sources # fobis fetch is not transitive
HDFor       = https://github.com/szaghi/HDFor :: branch=main
```

```toml [fpm.toml]
[dependencies]
HDFor = { git = "https://github.com/szaghi/HDFor", branch = "main" }
```

:::

Write an array and read it back. The program of the [quick start](/guide/quickstart), as `scripts/docs_examples.sh` builds and runs it:

<<< @/examples/snippets/quickstart-body.F90{fortran}

<<< @/examples/output/quickstart.txt{text}

## Gallery

Three examples of the [tutorial](/tutorial/), built with gfortran, and what the tools of the HDF5 library read back from
their files: `scripts/gallery.sh` runs them and renders these windows from the captures.

<div class="hdfor-gallery">

<figure>

[![The first example of the tutorial writes plate.h5; h5ls lists its three datasets and h5dump reads the temperature as a 20 by 40 array of 64-bit reals](/gallery/files.svg){.light-only}![The first example of the tutorial writes plate.h5; h5ls lists its three datasets and h5dump reads the temperature as a 20 by 40 array of 64-bit reals](/gallery/files-dark.svg){.dark-only}](/tutorial/01-first-file)

<figcaption>

**A file of HDFor, read by the HDF5 tools**: h5ls lists the three datasets of the first example of the tutorial, and h5dump reads its temperature as the HDF5 library sees it.

</figcaption>
</figure>

<figure>

[![The compression example writes the same field four times, from 100 to 0.6 per cent of the array; h5dump shows the shuffle, deflate and Fletcher-32 filters HDFor wrote](/gallery/compression.svg){.light-only}![The compression example writes the same field four times, from 100 to 0.6 per cent of the array; h5dump shows the shuffle, deflate and Fletcher-32 filters HDFor wrote](/gallery/compression-dark.svg){.dark-only}](/tutorial/05-compression)

<figcaption>

**Compressed in Fortran**: the same field from 100 % of the array down to 0.6 %, and the filters h5dump finds in the file.

</figcaption>
</figure>

<figure>

[![The robust-input example meets a missing file, a missing dataset, a text file and a damaged file, prints one message for each, then reads the good file and exits with status 0](/gallery/errors.svg){.light-only}![The robust-input example meets a missing file, a missing dataset, a text file and a damaged file, prints one message for each, then reads the good file and exits with status 0](/gallery/errors-dark.svg){.dark-only}](/tutorial/06-robust-input)

<figcaption>

**Errors, not crashes**: a missing file, a missing dataset, a text file and a damaged one, each refused by name; then the good file is read.

</figcaption>
</figure>

</div>

## Status

Version 1.0 reads and writes what the [feature map](/guide/features) lists; these pages follow the branch `main`, which adds
walking a file, deleting and moving objects, a reader while the writer runs (SWMR), n-bit and scale-offset, and data kept in
other files ([changelog](/guide/changelog)). The ranks of an MPI program write [one file together](/guide/parallel), each
dataset owned by one rank or shared by all; what comes next is in the [plan](https://github.com/szaghi/HDFor/issues/4). HDFor is not a product of The HDF Group, which makes HDF5 and its library.

## Authors

<VPTeamMembers size="small" :members="authors" />

## License

HDFor is available under your choice of license:

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](https://github.com/szaghi/HDFor/blob/main/LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](https://github.com/szaghi/HDFor/blob/main/LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](https://github.com/szaghi/HDFor/blob/main/LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](https://github.com/szaghi/HDFor/blob/main/LICENSE.mit.md) |

Deflate comes from [zip-fortran](https://github.com/jacobwilliams/zip-fortran) by Jacob Williams, a dependency fetched by the build
system (tag 0.8.1), under the [BSD 3-Clause license](https://github.com/szaghi/HDFor/blob/main/LICENSES/zip-fortran-BSD-3-Clause.txt).

© [Stefano Zaghi](https://github.com/szaghi)
