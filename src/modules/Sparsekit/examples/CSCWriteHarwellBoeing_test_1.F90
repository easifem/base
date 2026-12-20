!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Write a matrix to a Harwell-Boeing file

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSCWriteHarwellBoeing
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix is
!   | 4 1 0 |
!   | 2 5 3 |
!   | 0 0 6 |
REAL(DFP) :: a(6), b(6)
INTEGER(I4B) :: ja(6), ia(4), cards(5), u, ios
CHARACTER(80) :: line
CHARACTER(72) :: title
CHARACTER(8) :: key

a = [4.0_DFP, 2.0_DFP, 1.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP]
ja = [1, 2, 1, 2, 2, 3]
ia = [1, 3, 5, 7]
title = "Small matrix"
key = "SMALL"
OPEN (NEWUNIT=u, STATUS="SCRATCH")

! Test 1: job = 2 writes the matrix. ifmt = 203 gives the format F7.3.
CALL CSCWriteHarwellBoeing(3, 3, a, ja, ia, [0.0_DFP], "  ", title, key, &
  "RUA", 203, 2, u)
REWIND (u)
READ (u, "(A)") line
CALL OK(line .EQ. title//key, "line 1: title and key")
READ (u, *) cards
CALL OK(ALL(cards .EQ. [3, 1, 1, 1, 0]), &
        "line 2: number of lines of each part")
READ (u, "(A)") line
CALL OK(line(1:3) .EQ. "RUA", "line 3: type")
READ (u, "(A)") line
CALL OK(INDEX(line, "(11F7.3)") .GT. 0, "line 4: format of the values")
READ (u, "(A)") line
CALL OK(line .EQ. "1357", "line 5: column pointers")
READ (u, "(A)") line
CALL OK(line .EQ. "121223", "line 6: row indices")
READ (u, "(6F7.3)") b
CALL OK(ALL(ABS(b - &
            [4.0_DFP, 2.0_DFP, 1.0_DFP, 5.0_DFP, 3.0_DFP, &
              6.0_DFP]) .LT. tol), &
        "line 7: values")

! Test 2: job = 1 writes only the pattern
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL CSCWriteHarwellBoeing(3, 3, a, ja, ia, [0.0_DFP], "  ", title, key, &
  "PUA", 203, 1, u)
REWIND (u)
READ (u, *) ! skip the title
READ (u, *) cards
CALL OK(ALL(cards .EQ. [2, 1, 1, 0, 0]), &
        "pattern: number of lines of each part")

! Test 3: a matrix without elements. The file stays empty.
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL CSCWriteHarwellBoeing(3, 3, a, ja, [1, 1, 1, 1], [0.0_DFP], "  ", &
  title, key, "RUA", 203, 2, u)
REWIND (u)
READ (u, *, IOSTAT=ios)
CALL OK(ios .LT. 0, "no elements: empty file")

CLOSE (u)

END PROGRAM main
