!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing the constants of TypeMathOpt

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 10.0_DFP * EPSILON(1.0_DFP)

! Test 1: small numbers
BLOCK
  CALL OK(ABS(math%half + math%minus_half) .LT. tol, "half")
  CALL OK(ABS(math%one + math%minus_one) .LT. tol, "one")
  CALL OK(ABS(math%two + math%minus_two) .LT. tol, "two")
  CALL OK(ABS(math%three + math%minus_three) .LT. tol, "three")
  CALL OK(ABS(math%zero) .LT. tol, "zero")
  CALL OK(math%zero_i .EQ. 0_I4B, "zero_i")
  CALL OK(math%four_i + math%minus_four_i .EQ. 0_I4B, "four_i")
  CALL OK(math%three_i .EQ. math%one_i + math%two_i, "three_i")
END BLOCK

! Test 2: pi and e have the full precision of DFP
BLOCK
  CALL OK(ABS(math%pi - ACOS(-1.0_DFP)) .LT. tol, "pi")
  CALL OK(ABS(math%two_pi - 2.0_DFP * ACOS(-1.0_DFP)) .LT. tol, "two_pi")
  CALL OK(ABS(math%pi_by_two - ACOS(0.0_DFP)) .LT. tol, "pi_by_two")
  CALL OK(ABS(math%pi_by_four - ATAN(1.0_DFP)) .LT. tol, "pi_by_four")
  CALL OK(ABS(math%e - EXP(1.0_DFP)) .LT. tol, "e")
END BLOCK

! Test 3: identity matrices
BLOCK
  REAL(DFP) :: a2(2, 2), a3(3, 3)
  INTEGER(I4B) :: ii
  a2 = 0.0_DFP
  a3 = 0.0_DFP
  DO ii = 1, 2
    a2(ii, ii) = 1.0_DFP
  END DO
  DO ii = 1, 3
    a3(ii, ii) = 1.0_DFP
  END DO
  CALL OK(ALL(ABS(math%eye2 - a2) .LT. tol), "eye2")
  CALL OK(ALL(ABS(math%eye3 - a3) .LT. tol), "eye3")
END BLOCK

! Test 4: imaginary unit
BLOCK
  COMPLEX(DFPC) :: z
  z = math%i * math%j
  CALL OK(ABS(REAL(z, kind=DFP) + 1.0_DFP) .LT. tol, "i*j is -1")
  CALL OK(ABS(AIMAG(z)) .LT. tol, "i*j is real")
END BLOCK

! Test 5: logical constants
BLOCK
  CALL OK(math%yes, "yes")
  CALL OK(.NOT. math%no, "no")
END BLOCK

END PROGRAM main
