!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Count the elements of the triangular parts

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSCGetTriangleCounts
USE Test_Method, ONLY: OK
IMPLICIT NONE

! | x x 0 |
! | x x x |
! | 0 0 x |
INTEGER(I4B) :: nlower, nupper, ndiag

! Test 1: the matrix in CSC format
CALL CSCGetTriangleCounts(3, [1, 2, 1, 2, 2, 3], [1, 3, 5, 7], nlower, &
  nupper, ndiag)
CALL OK(nlower .EQ. 1, "strict lower part")
CALL OK(nupper .EQ. 2, "strict upper part")
CALL OK(ndiag .EQ. 3, "main diagonal")

! Test 2: the same matrix in CSR format exchanges the two parts
CALL CSCGetTriangleCounts(3, [1, 2, 1, 2, 3, 3], [1, 3, 6, 7], nlower, &
  nupper, ndiag)
CALL OK(nlower .EQ. 2 .AND. nupper .EQ. 1, "CSR: parts are exchanged")

END PROGRAM main
