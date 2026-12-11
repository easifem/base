!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Operator - with scalar time and scalar space operands

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: Time => TypeFEVariableTime
USE FEVariable_Method, ONLY: OPERATOR(-)
USE FEVariable_Method, ONLY: QuadratureVariable
USE FEVariable_Method, ONLY: SHAPE
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: scalar time - scalar space gives scalar spaceTime
! The result has shape [nns, nnt]; entry (i, j) is b(j) - a(i).
BLOCK
  TYPE(FEVariable_) :: ans
  REAL(DFP) :: a(3), b(2), ref(3, 2)
  INTEGER(I4B) :: jj

  a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b = [10.0_DFP, 20.0_DFP]
  DO jj = 1, 2
    ref(:, jj) = b(jj) - a
  END DO

  ans = QuadratureVariable(b, Scalar, Time) - &
        QuadratureVariable(a, Scalar, Space)

  CALL OK(ans%varType .EQ. fevaropt%spacetime, "time - space: spaceTime")
  CALL OK(ans%len .EQ. 6, "time - space: len = 6")
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 2]), "time - space: shape [3, 2]")
  CALL OK(ALL(ABS(ans%val(1:6) - RESHAPE(ref, [6])) .LT. tol), &
          "time - space: values")
END BLOCK

END PROGRAM main
