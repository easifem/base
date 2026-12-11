!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Nodal space-time interpolation with nns less than stored nodes
!
! The variables store 3 space nodes and 2 time nodes. The calls use only
! the first 2 space nodes (nns = 2). Each time node must still be read
! from the start of its own time slice.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Space => TypeFEVariableSpace
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: GetInterpolation_
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! N(I, ips): 2 nodes, 2 quadrature points
REAL(DFP), PARAMETER :: N(2, 2) = RESHAPE([1.0_DFP, 0.0_DFP, 0.5_DFP, &
                                           0.5_DFP], [2, 2])
! T(a): 2 time nodes
REAL(DFP), PARAMETER :: T(2) = [0.25_DFP, 0.75_DFP]
INTEGER(I4B) :: ii, jj, ips, aa

! Test 1: vector
BLOCK
  TYPE(FEVariable_) :: obj, ansFE
  REAL(DFP) :: val(2, 3, 2), ref(2, 2), ans2(2, 2), ans1(2)
  INTEGER(I4B) :: nrow, ncol, tsize

  val = RESHAPE([(REAL(ii * ii, DFP), ii=1, 12)], [2, 3, 2])
  obj = NodalVariable(val, Vector, SpaceTime)

  ref = 0.0_DFP
  DO ips = 1, 2
    DO aa = 1, 2
      DO jj = 1, 2
        ref(:, ips) = ref(:, ips) + T(aa) * N(jj, ips) * val(:, jj, aa)
      END DO
    END DO
  END DO

  CALL GetInterpolation_(obj=obj, rank=Vector, vartype=SpaceTime, N=N, &
                         nns=2, nips=2, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., ans=ans2, nrow=nrow, &
                         ncol=ncol, timeIndx=1)
  CALL OK(ALL(ABS(ans2 - ref) .LT. tol), "vector: all points")

  ansFE = QuadratureVariable(nrow=2, ncol=2, rank=Vector, vartype=Space)
  CALL GetInterpolation_(obj=obj, rank=Vector, vartype=SpaceTime, N=N, &
                         nns=2, nips=2, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., timeIndx=1, ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(1:4) - RESHAPE(ref, [4])) .LT. tol), &
          "vector: into a FEVariable")

  CALL GetInterpolation_(obj=obj, rank=Vector, vartype=SpaceTime, N=N, &
                         nns=2, spaceIndx=2, timeIndx=1, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.FALSE., ans=ans1, &
                         tsize=tsize)
  CALL OK(ALL(ABS(ans1 - ref(:, 2)) .LT. tol), "vector: one point")
END BLOCK

! Test 2: matrix
BLOCK
  TYPE(FEVariable_) :: obj, ansFE
  REAL(DFP) :: val(2, 2, 3, 2), ref(2, 2, 2), ans3(2, 2, 2), ans2(2, 2)
  INTEGER(I4B) :: dim1, dim2, dim3, nrow, ncol

  val = RESHAPE([(REAL(ii * ii, DFP), ii=1, 24)], [2, 2, 3, 2])
  obj = NodalVariable(val, Matrix, SpaceTime)

  ref = 0.0_DFP
  DO ips = 1, 2
    DO aa = 1, 2
      DO jj = 1, 2
        ref(:, :, ips) = ref(:, :, ips) &
                         + T(aa) * N(jj, ips) * val(:, :, jj, aa)
      END DO
    END DO
  END DO

  CALL GetInterpolation_(obj=obj, rank=Matrix, vartype=SpaceTime, N=N, &
                         nns=2, nips=2, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., ans=ans3, dim1=dim1, &
                         dim2=dim2, dim3=dim3, timeIndx=1)
  CALL OK(ALL(ABS(ans3 - ref) .LT. tol), "matrix: all points")

  ansFE = QuadratureVariable(dim1=2, dim2=2, dim3=2, rank=Matrix, &
                             vartype=Space)
  CALL GetInterpolation_(obj=obj, rank=Matrix, vartype=SpaceTime, N=N, &
                         nns=2, nips=2, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., timeIndx=1, ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(1:8) - RESHAPE(ref, [8])) .LT. tol), &
          "matrix: into a FEVariable")

  CALL GetInterpolation_(obj=obj, rank=Matrix, vartype=SpaceTime, N=N, &
                         nns=2, spaceIndx=2, timeIndx=1, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.FALSE., ans=ans2, &
                         nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(ans2 - ref(:, :, 2)) .LT. tol), "matrix: one point")
END BLOCK

END PROGRAM main
