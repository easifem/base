!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Quadrature space-time interpolation, nips less than stored points
!
! The variables store 4 space points and 2 time points. The calls ask for
! the first 3 space points (nips = 3) at time point 2.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: GetInterpolation_
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! N and T are not used for a quadrature variable
REAL(DFP), PARAMETER :: N(2, 3) = 0.0_DFP
REAL(DFP), PARAMETER :: T(2) = 0.0_DFP
INTEGER(I4B) :: ii

! Test 1: vector
BLOCK
  TYPE(FEVariable_) :: obj, ansFE
  REAL(DFP) :: val(2, 4, 2), zero(2, 4, 2), ans2(2, 3)
  INTEGER(I4B) :: nrow, ncol

  val = RESHAPE([(REAL(ii, DFP), ii=1, 16)], [2, 4, 2])
  obj = QuadratureVariable(val, Vector, SpaceTime)

  CALL GetInterpolation_(obj=obj, rank=Vector, vartype=SpaceTime, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., ans=ans2, nrow=nrow, &
                         ncol=ncol, timeIndx=2)
  CALL OK(ALL(ABS(ans2 - val(:, 1:3, 2)) .LT. tol), &
          "vector: all points at time point 2")

  ! ans has 4 points too: its time slice 2 starts after 8 values
  zero = 0.0_DFP
  ansFE = QuadratureVariable(zero, Vector, SpaceTime)
  CALL GetInterpolation_(obj=obj, rank=Vector, vartype=SpaceTime, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., timeIndx=2, ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(9:14) - RESHAPE(val(:, 1:3, 2), [6])) &
              .LT. tol), "vector: FEVariable, time slice 2")
  CALL OK(ALL(ABS(ansFE%val(1:8)) .LT. tol), &
          "vector: FEVariable, time slice 1 not changed")
END BLOCK

! Test 2: matrix
BLOCK
  TYPE(FEVariable_) :: obj, ansFE
  REAL(DFP) :: val(2, 2, 4, 2), zero(2, 2, 4, 2), ans3(2, 2, 3)
  INTEGER(I4B) :: dim1, dim2, dim3

  val = RESHAPE([(REAL(ii, DFP), ii=1, 32)], [2, 2, 4, 2])
  obj = QuadratureVariable(val, Matrix, SpaceTime)

  CALL GetInterpolation_(obj=obj, rank=Matrix, vartype=SpaceTime, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., ans=ans3, dim1=dim1, &
                         dim2=dim2, dim3=dim3, timeIndx=2)
  CALL OK(ALL(ABS(ans3 - val(:, :, 1:3, 2)) .LT. tol), &
          "matrix: all points at time point 2")

  ! ans has 4 points too: its time slice 2 starts after 16 values
  zero = 0.0_DFP
  ansFE = QuadratureVariable(zero, Matrix, SpaceTime)
  CALL GetInterpolation_(obj=obj, rank=Matrix, vartype=SpaceTime, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., timeIndx=2, ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(17:28) - RESHAPE(val(:, :, 1:3, 2), [12])) &
              .LT. tol), "matrix: FEVariable, time slice 2")
  CALL OK(ALL(ABS(ansFE%val(1:16)) .LT. tol), &
          "matrix: FEVariable, time slice 1 not changed")
END BLOCK

END PROGRAM main
