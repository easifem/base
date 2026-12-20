!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Check if the columns of a CSR matrix are sorted

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: CSRIsSorted
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ia(3)
LOGICAL(LGT) :: sorted

! Both rows have two elements
ia = [1, 3, 5]

! Test 1: the order matters only inside a row
CALL CSRIsSorted(2, ia, [2, 3, 1, 3], sorted)
CALL OK(sorted, "sorted rows")

! Test 2: row 2 is not sorted
CALL CSRIsSorted(2, ia, [1, 3, 3, 2], sorted)
CALL OK(.NOT. sorted, "row 2 is not sorted")

! Test 3: row 1 contains column 2 twice
CALL CSRIsSorted(2, ia, [2, 2, 1, 3], sorted)
CALL OK(.NOT. sorted, "duplicate column")

END PROGRAM main
