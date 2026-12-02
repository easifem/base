!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing CharToNumber and the assignment of a string to a number

PROGRAM main
USE ApproxUtility, ONLY: ASSIGNMENT(=)
USE ApproxUtility, ONLY: CharToNumber
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: CharToNumber with an integer
BLOCK
  INTEGER(I4B) :: aint
  CALL CharToNumber(aint, "12")
  CALL OK(aint .EQ. 12_I4B, "CharToNumber: integer")
  CALL CharToNumber(aint, "-7")
  CALL OK(aint .EQ. -7_I4B, "CharToNumber: negative integer")
  CALL CharToNumber(aint, "  42  ")
  CALL OK(aint .EQ. 42_I4B, "CharToNumber: integer with blanks")
END BLOCK

! Test 2: CharToNumber with a real
BLOCK
  REAL(DFP) :: areal
  CALL CharToNumber(areal, "12.23")
  CALL OK(ABS(areal - 12.23_DFP) .LT. tol, "CharToNumber: real")
  CALL CharToNumber(areal, "-0.5")
  CALL OK(ABS(areal + 0.5_DFP) .LT. tol, "CharToNumber: negative real")
  CALL CharToNumber(areal, "2.5E+02")
  CALL OK(ABS(areal - 250.0_DFP) .LT. tol, "CharToNumber: exponent")
  CALL CharToNumber(areal, "5")
  CALL OK(ABS(areal - 5.0_DFP) .LT. tol, &
          "CharToNumber: real without decimal point")
END BLOCK

! Test 3: CharToNumber with a logical
BLOCK
  LOGICAL(LGT) :: abool
  CALL CharToNumber(abool, "true")
  CALL OK(abool, "CharToNumber: true")
  CALL CharToNumber(abool, "false")
  CALL OK(.NOT. abool, "CharToNumber: false")
END BLOCK

! Test 4: assignment of a string
BLOCK
  INTEGER(I4B) :: aint
  REAL(DFP) :: areal
  LOGICAL(LGT) :: abool
  aint = "128"
  CALL OK(aint .EQ. 128_I4B, "assignment: integer")
  areal = "1.25"
  CALL OK(ABS(areal - 1.25_DFP) .LT. tol, "assignment: real")
  abool = "true"
  CALL OK(abool, "assignment: logical")
END BLOCK

! Test 5: CharToNumber is elemental
BLOCK
  INTEGER(I4B) :: aint(3)
  CALL CharToNumber(aint, ["1 ", "22", " 3"])
  CALL OK(ALL(aint .EQ. [1, 22, 3]), "CharToNumber: elemental")
END BLOCK

END PROGRAM main
