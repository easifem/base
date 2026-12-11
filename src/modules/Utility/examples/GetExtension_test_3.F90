!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: GetExtension for names that start with a dot

PROGRAM main
USE GlobalData, ONLY: I4B
USE StringUtility, ONLY: GetExtension
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: ext

! Test 1: a hidden file has no extension
ext = GetExtension(".bashrc")
CALL OK(LEN(ext) .EQ. 0_I4B, ".bashrc")
ext = GetExtension("/home/.bashrc")
CALL OK(LEN(ext) .EQ. 0_I4B, "/home/.bashrc")

! Test 2: more than one dot at the start
ext = GetExtension("dir/..")
CALL OK(LEN(ext) .EQ. 0_I4B, "dir/..")
ext = GetExtension("..name")
CALL OK(LEN(ext) .EQ. 0_I4B, "..name")

! Test 3: a hidden file with an extension
ext = GetExtension(".config.toml")
CALL OK(ext .EQ. "toml", ".config.toml")

! Test 4: an empty string and a directory
ext = GetExtension("")
CALL OK(LEN(ext) .EQ. 0_I4B, "empty string")
ext = GetExtension("dir.d/")
CALL OK(LEN(ext) .EQ. 0_I4B, "dir.d/")

END PROGRAM main
