!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing that .EQ. for RealVector_ scales with the values
!
! The tolerance of .EQ. is tol * MAX(1, |a|, |b|), with
! tol = 10 * EPSILON(1.0_DFP). Values that differ only by rounding are
! equal at any scale. Larger relative differences are not equal.

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: OPERATOR(.EQ.)
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: eps = EPSILON(1.0_DFP)

! Test 1: large values that differ by a few rounding steps are equal
BLOCK
  TYPE(RealVector_) :: a, b
  a%val = [1.0E+10_DFP, -3.0E+8_DFP]
  b%val = a%val * (1.0_DFP + 4.0_DFP * eps)
  CALL OK(a .EQ. b, ".EQ.: large values, rounding difference")
END BLOCK

! Test 2: values near one that differ by rounding are equal
BLOCK
  TYPE(RealVector_) :: a, b
  a%val = [1.0_DFP, 0.5_DFP]
  b%val = a%val + 2.0_DFP * eps
  CALL OK(a .EQ. b, ".EQ.: values near one, rounding difference")
END BLOCK

! Test 3: large values with a relative difference of 100 eps differ
BLOCK
  TYPE(RealVector_) :: a, b
  a%val = [1.0E+10_DFP]
  b%val = a%val * (1.0_DFP + 100.0_DFP * eps)
  CALL OK(.NOT. (a .EQ. b), ".EQ.: large values, 100 eps apart")
END BLOCK

! Test 4: near zero the tolerance is absolute
BLOCK
  TYPE(RealVector_) :: a, b
  a%val = [0.0_DFP]
  b%val = [1.0E-20_DFP]
  CALL OK(a .EQ. b, ".EQ.: 0 and 1.0E-20")
END BLOCK

END PROGRAM main
