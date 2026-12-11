!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: HEAD of empty vectors and strings (issue 807)

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HeadUtility, ONLY: HEAD
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(LEN=8) :: aline
INTEGER(I4B), ALLOCATABLE :: x(:)
! y is not empty; the section y(3:2) is
INTEGER(I4B) :: y(3)
REAL(DFP), ALLOCATABLE :: r(:)
REAL(DFP) :: s(3)

! Test 1: an empty vector gives zero
ALLOCATE (x(0))
CALL OK(HEAD(x) .EQ. 0_I4B, "head of an empty integer vector")

ALLOCATE (r(0))
CALL OK(HEAD(r) .EQ. 0.0_DFP, "head of an empty real vector")

! Test 2: an empty section does not read the next element
y = [10_I4B, 20_I4B, 30_I4B]
CALL OK(HEAD(y(3:2)) .EQ. 0_I4B, "head of an empty integer section")

s = [1.5_DFP, 2.5_DFP, 3.5_DFP]
CALL OK(HEAD(s(3:2)) .EQ. 0.0_DFP, "head of an empty real section")

! Test 3: an empty string gives a blank
aline = " "
CALL OK(HEAD(TRIM(aline)) .EQ. " ", "head of a trimmed blank string")

aline = "World"
CALL OK(HEAD(aline(3:2)) .EQ. " ", "head of an empty substring")

END PROGRAM main
