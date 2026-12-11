!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: GetFileParts with fname too short for the name and extension

PROGRAM main
USE StringUtility, ONLY: GetFileParts
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(LEN=5) :: fname
CHARACTER(LEN=10) :: path, ext

! Test 1: the name fits, the name with its extension does not
CALL GetFileParts("a.tar.gz", path, fname, ext)
CALL OK(fname .EQ. "a.tar", "name a.tar fits in fname")
CALL OK(ext .EQ. ".gz", "extension .gz")

! Test 2: the same with a directory
CALL GetFileParts("dir/a.tar.gz", path, fname, ext)
CALL OK(path .EQ. "dir/", "path dir/")
CALL OK(fname .EQ. "a.tar", "name a.tar with a directory")

! Test 3: the name does not fit, so it is cut
CALL GetFileParts("a.b.cdef.gz", path, fname, ext)
CALL OK(fname .EQ. "a.b.c", "long name is cut")

END PROGRAM main
