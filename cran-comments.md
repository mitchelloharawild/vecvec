## Test environments
* local ubuntu 24.04 install, R 4.6.2
* GitHub Actions: ubuntu-latest (devel, release, oldrel-1 to oldrel-4),
  windows-latest (devel, release), macos-latest (release)
* win-builder (devel)
* R-devel with clang ASan and UBSan (rhub/clang-asan, rhub/clang-ubsan)

## R CMD check results

0 errors | 0 warnings | 0 notes

This release fixes the UBSan error in the M1-SAN additional checks
(misaligned pointer use when copying empty vectors in C).

## Reverse dependencies

All reverse dependencies have been checked and there were no changes to worse.
