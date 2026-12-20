!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Write a report about a sparse matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Sparsekit, ONLY: CSCDisplayInfo
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The matrix is
!   | 4 1 0 |
!   | 2 5 3 |
!   | 0 0 6 |
! The test writes the report to a scratch file, and reads it again
REAL(DFP) :: a(6), ao(6)
INTEGER(I4B) :: ja(6), ia(4), jao(7), iao(4), u
CHARACTER(72) :: title
CHARACTER(8) :: key

! The row indices of column 1 are not in order
a = [2.0_DFP, 4.0_DFP, 1.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP]
ja = [2, 1, 1, 2, 2, 3]
ia = [1, 3, 5, 7]
title = " Small matrix"
key = "SMALL"
OPEN (NEWUNIT=u, STATUS="SCRATCH")

! Test 1: the report contains these numbers
CALL CSCDisplayInfo(3, u, a, ja, ia, .TRUE., title, key, "RUA", ao, jao, iao)
CALL OK(ALL(ja .EQ. [1, 2, 1, 2, 2, 3]), &
        "the row indices are now in order")
CALL OK(IsValue("Number of rows", 3.0_DFP), "rows")
CALL OK(IsValue("Number of nonzero elements", 6.0_DFP), "elements")
CALL OK(IsValue("strict lower part", 1.0_DFP), "lower part")
CALL OK(IsValue("strict upper part", 2.0_DFP), "upper part")
CALL OK(IsValue("longest row", 3.0_DFP), "longest row")
CALL OK(IsValue("Matching elements", 5.0_DFP), "matching elements")
CALL OK(IsValue("Largest magnitude", 6.0_DFP), "largest element")
CALL OK(IsValue("norm of the matrix", SQRT(91.0_DFP)), "Frobenius norm")
CALL OK(IsValue("dominant rows", 100.0_DFP), "dominant rows")
CALL OK(IsValue("Lower bandwidth", 1.0_DFP), "lower bandwidth")
CALL OK(IsValue("skyline storage", 6.0_DFP), "skyline storage")
CALL OK(IsValue("Number of diagonals", 3.0_DFP), "diagonals")

! Test 2: only the pattern is given. The report has no norms.
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL CSCDisplayInfo(3, u, a, ja, ia, .FALSE., title, key, "PUA", ao, jao, iao)
CALL OK(IsValue("Number of nonzero elements", 6.0_DFP), "pattern: elements")
CALL OK(.NOT. IsValue("norm of the matrix", SQRT(91.0_DFP)), "pattern: no norm")

CLOSE (u)

CONTAINS

! Find the line with this text, and compare the number after the equal sign.
! The report has few digits, so the comparison is not exact.
LOGICAL(LGT) FUNCTION IsValue(text, val)
  CHARACTER(*), INTENT(IN) :: text
  REAL(DFP), INTENT(IN) :: val
  CHARACTER(120) :: line
  REAL(DFP) :: x
  INTEGER(I4B) :: ios
  IsValue = .FALSE.
  REWIND (u)
  DO
    READ (u, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    IF (INDEX(line, text) .EQ. 0) CYCLE
    READ (line(INDEX(line, "=", BACK=.TRUE.) + 1:), *) x
    IsValue = ABS(x - val) .LT. 1.0E-2_DFP*val
    EXIT
  END DO
END FUNCTION IsValue

END PROGRAM main
