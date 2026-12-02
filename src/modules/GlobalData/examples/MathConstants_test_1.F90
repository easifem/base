!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Pi, Eye2, Eye3 and the character constants of GlobalData

PROGRAM main
USE GlobalData, ONLY: CHAR_BSLASH
USE GlobalData, ONLY: CHAR_CR
USE GlobalData, ONLY: CHAR_LF
USE GlobalData, ONLY: CHAR_LF2
USE GlobalData, ONLY: CHAR_LF3
USE GlobalData, ONLY: CHAR_SPACE
USE GlobalData, ONLY: CHAR_TAB
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Eye2
USE GlobalData, ONLY: Eye3
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Pi agrees with ACOS(-1) to the digits given in GlobalData
BLOCK
  REAL(DFP) :: tol
  tol = MAX(1.0E-11_DFP, 4.0_DFP * EPSILON(1.0_DFP))
  CALL OK(ABS(Pi - ACOS(-1.0_DFP)) .LT. tol, "Pi")
END BLOCK

! Test 2: Eye2 and Eye3 are identity matrices
BLOCK
  REAL(DFP) :: a2(2, 2), a3(3, 3)
  INTEGER(I4B) :: ii

  a2 = 0.0_DFP
  DO ii = 1, 2
    a2(ii, ii) = 1.0_DFP
  END DO

  a3 = 0.0_DFP
  DO ii = 1, 3
    a3(ii, ii) = 1.0_DFP
  END DO

  CALL OK(ALL(Eye2 .EQ. a2), "Eye2")
  CALL OK(ALL(Eye3 .EQ. a3), "Eye3")
END BLOCK

! Test 3: special characters
BLOCK
  CALL OK(IACHAR(CHAR_TAB) .EQ. 9, "CHAR_TAB")
  CALL OK(IACHAR(CHAR_LF) .EQ. 10, "CHAR_LF")
  CALL OK(IACHAR(CHAR_CR) .EQ. 13, "CHAR_CR")
  CALL OK(IACHAR(CHAR_SPACE) .EQ. 32, "CHAR_SPACE")
  CALL OK(IACHAR(CHAR_BSLASH) .EQ. 92, "CHAR_BSLASH")
  CALL OK(CHAR_LF2 .EQ. CHAR_LF//CHAR_LF, "CHAR_LF2")
  CALL OK(CHAR_LF3 .EQ. CHAR_LF//CHAR_LF//CHAR_LF, "CHAR_LF3")
END BLOCK

END PROGRAM main
