!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: GetFileParts for names that start with a dot

PROGRAM main
USE StringUtility, ONLY: GetFileParts
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(LEN=20) :: path, fname, ext

! Test 1: a hidden file has no extension
CALL GetFileParts("/home/.bashrc", path, fname, ext)
CALL OK(path .EQ. "/home/", "path of /home/.bashrc")
CALL OK(fname .EQ. ".bashrc", "name of /home/.bashrc")
CALL OK(ext .EQ. "", "extension of /home/.bashrc")

! Test 2: the parent directory
CALL GetFileParts("dir/..", path, fname, ext)
CALL OK(path .EQ. "dir/", "path of dir/..")
CALL OK(fname .EQ. "..", "name of dir/..")
CALL OK(ext .EQ. "", "extension of dir/..")

! Test 3: a hidden file with an extension
CALL GetFileParts(".config.toml", path, fname, ext)
CALL OK(fname .EQ. ".config", "name of .config.toml")
CALL OK(ext .EQ. ".toml", "extension of .config.toml")

END PROGRAM main
