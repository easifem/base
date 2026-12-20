!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Print some rows of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRDisplay
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix is
!   | 4 -1.5 0 |
!   | 2  5   3 |
!   | 0  0   6 |
REAL(DFP) :: a(6), x(3)
INTEGER(I4B) :: ja(6), ia(4), col(3), u
CHARACTER(120) :: line

a = [4.0_DFP, -1.5_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP]
ja = [1, 2, 1, 2, 3, 3]
ia = [1, 3, 6, 7]
OPEN (NEWUNIT=u, STATUS="SCRATCH")

! Test 1: print rows 2 and 3 with the values
CALL CSRDisplay(2, 3, .TRUE., a, ja, ia, u)
CALL OK(CountLines(" row ") .EQ. 2, "two rows")
REWIND (u)
READ (u, "(A)") line
CALL OK(INDEX(line, " 2 ") .GT. 0, "number of the first row")
READ (u, "(5X, 3(I10, 1X))") col
CALL OK(ALL(col .EQ. [1, 2, 3]), &
        "column indices of row 2")
READ (u, "(5X, 3(D9.2, 2X))") x
CALL OK(ALL(ABS(x - [2.0_DFP, 5.0_DFP, 3.0_DFP]) .LT. tol), &
        "values of row 2")

! Test 2: print only the pattern
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL CSRDisplay(1, 3, .FALSE., a, ja, ia, u)
CALL OK(CountLines("col:") .EQ. 3, "pattern: column indices")
CALL OK(CountLines("val:") .EQ. 0, "pattern: no values")

CLOSE (u)

CONTAINS

! Count the lines of the file that contain this text
INTEGER(I4B) FUNCTION CountLines(text)
  CHARACTER(*), INTENT(IN) :: text
  CHARACTER(120) :: line
  INTEGER(I4B) :: ios
  CountLines = 0
  REWIND (u)
  DO
    READ (u, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    IF (INDEX(line, text) .GT. 0) CountLines = CountLines + 1
  END DO
END FUNCTION CountLines

END PROGRAM main
