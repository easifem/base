!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing GetField for strings with commas

PROGRAM main
USE, INTRINSIC :: ISO_FORTRAN_ENV, ONLY: IOSTAT_END
USE GlobalData, ONLY: I4B
USE StringUtility, ONLY: GetField
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(:), ALLOCATABLE :: field
INTEGER(I4B) :: ierr

! Test 1: a comma without blanks separates the fields
CALL GetField(1, "a,b", field, ierr)
CALL OK(field .EQ. "a" .AND. ierr .EQ. 0, "field 1 of a,b")
CALL GetField(2, "a,b", field, ierr)
CALL OK(field .EQ. "b" .AND. ierr .EQ. 0, "field 2 of a,b")
CALL GetField(3, "a,b c", field, ierr)
CALL OK(field .EQ. "c" .AND. ierr .EQ. 0, "field 3 of a,b c")

! Test 2: a comma between blanks is not a field
CALL GetField(2, "a , b", field, ierr)
CALL OK(field .EQ. "b" .AND. ierr .EQ. 0, "field 2 of a , b")
CALL GetField(3, "a , b", field, ierr)
CALL OK(LEN(field) .EQ. 0, "field 3 of a , b is empty")
CALL OK(ierr .EQ. IOSTAT_END, "field 3 of a , b: IOSTAT_END")

! Test 3: no text between two commas is an empty field
CALL GetField(2, "a,,b", field, ierr)
CALL OK(LEN(field) .EQ. 0 .AND. ierr .EQ. 0, "field 2 of a,,b")
CALL GetField(3, "a,,b", field, ierr)
CALL OK(field .EQ. "b" .AND. ierr .EQ. 0, "field 3 of a,,b")

! Test 4: slashes and commas
CALL GetField(2, "a/b,c/d", field, ierr)
CALL OK(field .EQ. "c/d" .AND. ierr .EQ. 0, "field 2 of a/b,c/d")

! Test 5: blank string
CALL GetField(1, "   ", field, ierr)
CALL OK(LEN(field) .EQ. 0, "blank string: field is empty")
CALL OK(ierr .EQ. IOSTAT_END, "blank string: IOSTAT_END")

END PROGRAM main
