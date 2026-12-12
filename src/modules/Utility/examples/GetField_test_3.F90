!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing GetField for strings with slashes and backslashes

PROGRAM main
USE GlobalData, ONLY: CHAR_BSLASH
USE GlobalData, ONLY: I4B
USE StringUtility, ONLY: GetField
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: field
INTEGER(I4B) :: ierr

! Test 1: a backslash field and a slash field
BLOCK
  CHARACTER(:), ALLOCATABLE :: astr, path
  path = "C:"//CHAR_BSLASH//"tmp"
  astr = path//" a/b"
  CALL GetField(1, astr, field, ierr)
  CALL OK(field .EQ. path .AND. ierr .EQ. 0, "backslash is kept")
  CALL GetField(2, astr, field, ierr)
  CALL OK(field .EQ. "a/b" .AND. ierr .EQ. 0, "slash is kept")
END BLOCK

! Test 2: one field with both
BLOCK
  CHARACTER(:), ALLOCATABLE :: path
  path = "a/b"//CHAR_BSLASH//"c"
  CALL GetField(2, "x "//path//" y", field, ierr)
  CALL OK(field .EQ. path .AND. ierr .EQ. 0, "slash and backslash")
END BLOCK

! Test 3: no slash in the string
BLOCK
  CHARACTER(:), ALLOCATABLE :: path
  path = "a"//CHAR_BSLASH//"b"
  CALL GetField(1, path//" c", field, ierr)
  CALL OK(field .EQ. path .AND. ierr .EQ. 0, "only a backslash")
END BLOCK

END PROGRAM main
