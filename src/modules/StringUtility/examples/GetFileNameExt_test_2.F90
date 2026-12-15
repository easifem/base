!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: GetFileNameExt for names that start with a dot

PROGRAM main
USE StringUtility, ONLY: GetFileNameExt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(LEN=20) :: ext

! Test 1: a hidden file has no extension
CALL GetFileNameExt("/home/.bashrc", ext)
CALL OK(ext .EQ. "", "/home/.bashrc")

! Test 2: the current and the parent directory
CALL GetFileNameExt(".", ext)
CALL OK(ext .EQ. "", ".")
CALL GetFileNameExt("dir/..", ext)
CALL OK(ext .EQ. "", "dir/..")

! Test 3: a hidden file with an extension
CALL GetFileNameExt("dir.d/.config.toml", ext)
CALL OK(ext .EQ. ".toml", "dir.d/.config.toml")

! Test 4: a dot at the end is an extension
CALL GetFileNameExt("file.", ext)
CALL OK(ext .EQ. ".", "file.")

END PROGRAM main
