---
title: Contributing
---

# Contributing

This is a FOSS project — anyone interested in using, developing, or contributing
is welcome. The project follows a KISS (Keep It Simple and Stupid) philosophy.

## Reporting Issues

- Open a ticket on the repository **GitHub Issues** page
- Clearly describe the problem, including steps to reproduce for bugs
- Note the earliest version you know has the issue

## Pull Requests

1. Fork the repository on GitHub
2. Create a topic branch from the default branch (`main` or `master`):
   ```bash
   git checkout -b fix/my_contribution
   ```
3. Run the checks that apply to your change (CI runs them all):
   ```bash
   fobis fetch                                                         # PENF and zip-fortran, once
   fobis build --mode tests-gnu-debug && bash scripts/run_tests.sh     # the tests, all checks on
   bash scripts/docs_examples.sh                                       # the examples of the pages, and their outputs
   cd docs && npm install && npm run docs:build                        # the site
   ```
   A new test program goes in `src/tests/hdfor_test_*.F90` and needs a `[[test]]` entry in `fpm.toml`.
4. Check for unnecessary whitespace: `git diff --check`
5. Submit a pull request with a clear commit message

## Fortran Coding Style

- **Clarity over brevity**: `real :: gas_ideal_air` is better than `real :: gia`
- Single-character variable names only for loop counters
- Name all constants
- `implicit none` in every module and program
- Declare `intent` for all procedure arguments, ordered: pass arg → `inout` → `in` → `out` → optional
- Indent with spaces (not tabs), consistently with the surrounding code
- No trailing whitespace; blank lines must contain no spaces
- Use `>, <, ==` instead of `.gt., .lt., .eq.`
- Avoid Windows-style CRLF line endings

### Recommended git whitespace settings

```ini
[color]
  ui = true
[color "diff"]
  whitespace = red reverse
[core]
  whitespace = fix,-indent-with-non-tab,trailing-space,cr-at-eol
```

## The specification

HDFor is written from the [HDF5 File Format Specification](https://support.hdfgroup.org/documentation/hdf5/latest/_f_m_t3.html),
and the code names the section it implements. No code is copied from the HDF5 library: it serves the tests, as a reader of
the files HDFor writes.

Deflate is the work of [zip-fortran](https://github.com/jacobwilliams/zip-fortran), under the BSD 3-Clause license: a dependency pinned to a
tag (0.8.1, in `fobos` and `fpm.toml`), whose modules are compiled with HDFor's (`use=sources`), the seven that deflate and inflate
need. A new tag changes the bytes of compressed files only if its deflate does: compare the files of the tests (`cmp`) before
moving the pin.

## Documentation

The programs of the quick start, the tutorial, the cookbook and the guide are in `docs/examples/src` (those of the guide
`g_<page>.F90`; of several ranks, in `docs/examples/mpi`, run by the MPI tests), and every output shown is their real
output. The only code written in a page is that of the HDF5 library's Fortran interface in [Replace
hdf5.mod](/cookbook/from-hdf5-mod), which needs the library to compile. After
changing an example, or what the library does in one, run `bash scripts/docs_examples.sh` and commit what it regenerates:
the *Docs examples* workflow runs it again and fails on a difference. Pages include the snippets
(`<<< @/examples/snippets/name.F90`) and the outputs (`<<< @/examples/output/id.txt`); nothing is pasted by hand. The
figures (`docs/public/figures/`) are drawn by `scripts/figures.py`, which `docs_examples.sh` runs last: from the sources, the
API map and the tables of the performance page, never by hand.

## Commit style

Use [Conventional Commits](https://www.conventionalcommits.org/) so that `CHANGELOG.md` is generated automatically from the git log:

| Prefix | Purpose | Changelog section |
|--------|---------|-------------------|
| `feat:` | New feature or capability | New features |
| `fix:` | Bug fix | Bug fixes |
| `perf:` | Performance improvement | Performance |
| `refactor:` | Code restructuring | Refactoring |
| `docs:` | Documentation only | Documentation |
| `test:` | Tests | Testing |
| `build:` | Build system | Build system |
| `ci:` | CI/CD pipeline | CI/CD |
| `chore:` | Maintenance | Miscellaneous |

Append `!` for breaking changes (`feat!:`, `fix!:`). Reference issues with `#123` — they are auto-linked.

```
feat: add a parallel reader for binary files
fix(io): handle empty input files (#42)
feat!: rename the init procedure to initialize
```

---

## Creating a release

Releases are fully automated via `scripts/release.sh` and GitHub Actions. The only steps needed are:

```bash
# Install git-cliff once (or download it from https://github.com/orhun/git-cliff/releases)
cargo install git-cliff

# Then, to release:
scripts/release.sh --patch   # v1.2.3 → v1.2.4
scripts/release.sh --minor   # v1.2.3 → v1.3.0
scripts/release.sh --major   # v1.2.3 → v2.0.0
scripts/release.sh v2.1.0    # explicit version
```

`release.sh` will ask for confirmation, then:

1. Regenerate `CHANGELOG.md` from the git log via [git-cliff](https://git-cliff.org/)
2. Update `VERSION`
3. Commit with `chore(release): vX.Y.Z`
4. Create an annotated git tag
5. Push commit + tag

Pushing the tag triggers the GitHub Actions release workflow, which automatically:
- Packages a versioned tarball
- Publishes a GitHub release with the changelog section as release notes, attaching the tarball and `scripts/install.sh`

Tests, coverage and this documentation site are not part of the release workflow: they run
on every branch push (`ci.yml`, `docs.yml`), so the tagged commit has already been tested
and its documentation deployed.
