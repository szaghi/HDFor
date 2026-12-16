---
layout: home

hero:
  name: HDFor
  text: HDF5 files from modern Fortran, without the HDF5 library
  tagline: "Hierarchical Data Format in Fortran: A reader and a writer of the HDF5 file format in standard Fortran: no C, no zlib, no module file of another compiler, and files that h5dump, h5py and ParaView open. In development: today it recognizes an HDF5 file, the rest is planned."
  actions:
    - theme: brand
      text: Quick start
      link: /guide/quickstart
    - theme: alt
      text: Reference
      link: /guide/features
    - theme: alt
      text: API
      link: /api/
    - theme: alt
      text: View on GitHub
      link: https://github.com/szaghi/HDFor

features:
  - title: No HDF5 library
    details: Standard Fortran 2018, compiled with your program. No C library to build for each compiler and each MPI, no hdf5.mod tied to the compiler that wrote it.
    link: /guide/installation
    linkText: Installation
  - title: Files every HDF5 tool opens
    details: "Planned: what HDFor writes is read by several versions of the HDF5 library, h5py, ParaView and a reader that shares no code with them, in the tests."
    link: /guide/features
    linkText: Feature map
  - title: Older files and newer ones
    details: "Planned: both layouts that the HDF5 library has written over the years, symbol tables and checksummed headers, in either byte order."
    link: /guide/features
    linkText: Feature map
  - title: Compression in Fortran
    details: "Planned: chunked datasets with shuffle, deflate and Fletcher-32, with no zlib."
    link: /guide/features
    linkText: Feature map
  - title: Errors, not crashes
    details: "Every call that can fail returns a status. Planned: damaged files and features outside the scope refused by name."
    link: /guide/features#outside-its-scope
    linkText: Scope
  - title: Four compilers, two build systems
    details: Tested on every push with gfortran, nvfortran, ifx and LFortran; built with FoBiS or fpm. GPL v3, BSD or MIT, your choice.
    link: /guide/installation
    linkText: Installation
---

<script setup>
import { VPTeamMembers } from 'vitepress/theme-without-fonts'

const authors = [
  {
    avatar: 'https://github.com/szaghi.png',
    name: 'Stefano Zaghi',
    title: 'Chief Yak Shaver & Serial Library Resurrector',
    desc: 'Found that the HDF5 file format has a public specification, and took it as an invitation.',
    links: [{ icon: 'github', link: 'https://github.com/szaghi' }],
  },
]
</script>

## Quick start

::: code-group

```bash [FoBiS]
git clone https://github.com/szaghi/HDFor && cd HDFor
fobis fetch                                                   # PENF, into src/third_party/
fobis build --mode static-gnu                                 # lib/gnu/static/libhdfor.a
fobis build --mode tests-gnu && bash scripts/run_tests.sh     # the test programs
```

```bash [installer]
# from the first release on, into ~/.local
curl -fsSL https://github.com/szaghi/HDFor/releases/latest/download/install.sh | bash
```

```ini [fobos]
[dependencies]
deps_dir = src/third_party
PENF     = https://github.com/szaghi/PENF :: branch=master   # HDFor's own dependency: fobis fetch is not transitive
HDFor    = https://github.com/szaghi/HDFor :: branch=main
```

```toml [fpm.toml]
[dependencies]
HDFor = { git = "https://github.com/szaghi/HDFor", branch = "main" }
```

:::

Is it an HDF5 file? The program of the [quick start](/guide/quickstart), as `scripts/docs_examples.sh` builds and runs it:

<<< @/examples/snippets/quickstart-body.F90{fortran}

<<< @/examples/output/quickstart.txt{text}

## Status

HDFor is in development. The [plan of the first version](https://github.com/szaghi/HDFor/issues/1) lists the steps to
the reader and the writer, with the test each must pass, and shows the progress; the [feature map](/guide/features)
tells what works today. HDFor is not a product of The HDF Group, which makes HDF5 and its library.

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

Deflate comes from [zip-fortran](https://github.com/jacobwilliams/zip-fortran) by Jacob Williams, under the
[BSD 3-Clause license](https://github.com/szaghi/HDFor/blob/main/LICENSES/zip-fortran-BSD-3-Clause.txt).

© [Stefano Zaghi](https://github.com/szaghi)
