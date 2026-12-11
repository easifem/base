!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Matrix interpolation into a FEVariable with more points than nips
!
! ans stores 2x2 matrices at 4 space points and 2 time points. The calls
! fill the first 3 space points (nips = 3) of time slice 2. This slice
! starts after 16 values.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE FEVariable_Method, ONLY: GetInterpolation_
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! N is not used for a constant or a quadrature variable
REAL(DFP), PARAMETER :: N(2, 3) = 0.0_DFP
REAL(DFP) :: zero(2, 2, 4, 2)
INTEGER(I4B) :: ii

zero = 0.0_DFP

! Test 1: constant matrix
BLOCK
  TYPE(FEVariable_) :: obj, ans
  REAL(DFP) :: val(2, 2), want(12)

  val = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
  want = [val, val, val]
  obj = QuadratureVariable(val, Matrix, Constant)
  ans = QuadratureVariable(zero, Matrix, SpaceTime)

  CALL GetInterpolation_(obj=obj, rank=Matrix, vartype=Constant, N=N, &
                         nns=2, nips=3, scale=1.0_DFP, &
                         addContribution=.FALSE., timeIndx=2, ans=ans)
  CALL OK(ALL(ABS(ans%val(17:28) - want) .LT. tol), &
          "constant: time slice 2")
  CALL OK(ALL(ABS(ans%val(1:16)) .LT. tol), &
          "constant: time slice 1 not changed")
END BLOCK

! Test 2: space matrix
BLOCK
  TYPE(FEVariable_) :: obj, ans
  REAL(DFP) :: val(2, 2, 3)

  val = RESHAPE([(REAL(ii, DFP), ii=1, 12)], [2, 2, 3])
  obj = QuadratureVariable(val, Matrix, Space)
  ans = QuadratureVariable(zero, Matrix, SpaceTime)

  CALL GetInterpolation_(obj=obj, rank=Matrix, vartype=Space, N=N, &
                         nns=2, nips=3, scale=1.0_DFP, &
                         addContribution=.FALSE., timeIndx=2, ans=ans)
  CALL OK(ALL(ABS(ans%val(17:28) - RESHAPE(val, [12])) .LT. tol), &
          "space: time slice 2")
  CALL OK(ALL(ABS(ans%val(1:16)) .LT. tol), &
          "space: time slice 1 not changed")
END BLOCK

END PROGRAM main
