!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Interpolation of time variables: scalar, vector and matrix
!
! The variables store 2 time points. A time variable has the same value
! at every space point.

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Matrix => TypeFEVariableMatrix
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: Time => TypeFEVariableTime
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE FEVariable_Method, ONLY: GetInterpolation_
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! N is not used for a time variable
REAL(DFP), PARAMETER :: N(2, 3) = 0.0_DFP
REAL(DFP), PARAMETER :: T(2) = [0.25_DFP, 0.75_DFP]

! Test 1: scalar, obj = [2, 4], nodal value 0.25 * 2 + 0.75 * 4 = 3.5
BLOCK
  TYPE(FEVariable_) :: nodal, quad, ansFE
  REAL(DFP) :: val(2), zero(3, 2), ans0, ans1(3)
  INTEGER(I4B) :: tsize

  val = [2.0_DFP, 4.0_DFP]
  nodal = NodalVariable(val, Scalar, Time)
  quad = QuadratureVariable(val, Scalar, Time)

  ! old values in ans are cleared
  ans1 = 100.0_DFP
  CALL GetInterpolation_(obj=nodal, rank=Scalar, vartype=Time, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=2.0_DFP, &
                         addContribution=.FALSE., ans=ans1, tsize=tsize, &
                         timeIndx=1)
  CALL OK(tsize .EQ. 3, "scalar nodal: tsize")
  CALL OK(ALL(ABS(ans1 - 7.0_DFP) .LT. tol), "scalar nodal: all points")

  CALL GetInterpolation_(obj=quad, rank=Scalar, vartype=Time, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.TRUE., ans=ans1, tsize=tsize, &
                         timeIndx=2)
  CALL OK(ALL(ABS(ans1 - 11.0_DFP) .LT. tol), &
          "scalar quadrature: all points, addContribution")

  zero = 0.0_DFP
  ansFE = QuadratureVariable(zero, Scalar, SpaceTime)
  CALL GetInterpolation_(obj=quad, rank=Scalar, vartype=Time, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., timeIndx=2, ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(4:6) - 4.0_DFP) .LT. tol), &
          "scalar quadrature: FEVariable, time slice 2")
  CALL OK(ALL(ABS(ansFE%val(1:3)) .LT. tol), &
          "scalar quadrature: FEVariable, time slice 1 not changed")

  ! rank and variable type taken from obj
  CALL GetInterpolation_(obj=nodal, N=N, nns=2, nips=3, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.FALSE., &
                         timeIndx=1, ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(1:3) - 3.5_DFP) .LT. tol), &
          "scalar nodal: FEVariable, any rank")

  ! without T, the first time value is used
  CALL GetInterpolation_(obj=nodal, N=N, nns=2, nips=3, scale=1.0_DFP, &
                         addContribution=.FALSE., ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(1:3) - 2.0_DFP) .LT. tol), &
          "scalar nodal: FEVariable, any rank, no T")

  ! variable type taken from obj
  ans0 = 100.0_DFP
  CALL GetInterpolation_(obj=nodal, rank=Scalar, N=N, nns=2, &
                         spaceIndx=1, timeIndx=1, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.FALSE., ans=ans0)
  CALL OK(ABS(ans0 - 3.5_DFP) .LT. tol, "scalar nodal: one point")

  CALL GetInterpolation_(obj=quad, rank=Scalar, N=N, nns=2, &
                         spaceIndx=1, timeIndx=2, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.FALSE., ans=ans0)
  CALL OK(ABS(ans0 - 4.0_DFP) .LT. tol, "scalar quadrature: one point")
END BLOCK

! Test 2: vector, time point 1 is [1, 2], time point 2 is [5, 6]
BLOCK
  TYPE(FEVariable_) :: nodal, quad, ansFE
  REAL(DFP) :: val(2, 2), zero(2, 3, 2), ans1(2), ans2(2, 3), want(2)
  INTEGER(I4B) :: tsize, nrow, ncol, ips

  val = RESHAPE([1.0_DFP, 2.0_DFP, 5.0_DFP, 6.0_DFP], [2, 2])
  want = T(1) * val(:, 1) + T(2) * val(:, 2)
  nodal = NodalVariable(val, Vector, Time)
  quad = QuadratureVariable(val, Vector, Time)

  ans2 = 100.0_DFP
  CALL GetInterpolation_(obj=nodal, rank=Vector, vartype=Time, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=2.0_DFP, &
                         addContribution=.FALSE., ans=ans2, nrow=nrow, &
                         ncol=ncol, timeIndx=1)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 3, "vector nodal: nrow, ncol")
  CALL OK(ALL([(ALL(ABS(ans2(:, ips) - 2.0_DFP * want) .LT. tol), &
                ips=1, 3)]), "vector nodal: all points")

  zero = 0.0_DFP
  ansFE = QuadratureVariable(zero, Vector, SpaceTime)
  CALL GetInterpolation_(obj=quad, rank=Vector, vartype=Time, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., timeIndx=2, ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(7:12) - [val(:, 2), val(:, 2), val(:, 2)]) &
              .LT. tol), "vector quadrature: FEVariable, time slice 2")
  CALL OK(ALL(ABS(ansFE%val(1:6)) .LT. tol), &
          "vector quadrature: FEVariable, time slice 1 not changed")

  CALL GetInterpolation_(obj=nodal, N=N, nns=2, nips=3, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.FALSE., &
                         timeIndx=1, ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(1:6) - [want, want, want]) .LT. tol), &
          "vector nodal: FEVariable, any rank")

  ans1 = 100.0_DFP
  CALL GetInterpolation_(obj=nodal, rank=Vector, N=N, nns=2, &
                         spaceIndx=1, timeIndx=1, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.FALSE., &
                         ans=ans1, tsize=tsize)
  CALL OK(tsize .EQ. 2, "vector nodal: one point, tsize")
  CALL OK(ALL(ABS(ans1 - want) .LT. tol), "vector nodal: one point")

  CALL GetInterpolation_(obj=quad, rank=Vector, N=N, nns=2, &
                         spaceIndx=1, timeIndx=2, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.TRUE., &
                         ans=ans1, tsize=tsize)
  CALL OK(ALL(ABS(ans1 - want - val(:, 2)) .LT. tol), &
          "vector quadrature: one point, addContribution")
END BLOCK

! Test 3: matrix
BLOCK
  TYPE(FEVariable_) :: nodal, quad, ansFE
  REAL(DFP) :: val(2, 2, 2), zero(2, 2, 3, 2), ans2(2, 2), &
               ans3(2, 2, 3), want(2, 2), flat(4)
  INTEGER(I4B) :: nrow, ncol, dim1, dim2, dim3, ips

  val = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, &
                 7.0_DFP, 8.0_DFP], [2, 2, 2])
  want = T(1) * val(:, :, 1) + T(2) * val(:, :, 2)
  nodal = NodalVariable(val, Matrix, Time)
  quad = QuadratureVariable(val, Matrix, Time)

  ans3 = 100.0_DFP
  CALL GetInterpolation_(obj=nodal, rank=Matrix, vartype=Time, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=2.0_DFP, &
                         addContribution=.FALSE., ans=ans3, dim1=dim1, &
                         dim2=dim2, dim3=dim3, timeIndx=1)
  CALL OK(ALL([dim1, dim2, dim3] .EQ. [2, 2, 3]), "matrix nodal: dims")
  CALL OK(ALL([(ALL(ABS(ans3(:, :, ips) - 2.0_DFP * want) .LT. tol), &
                ips=1, 3)]), "matrix nodal: all points")

  zero = 0.0_DFP
  ansFE = QuadratureVariable(zero, Matrix, SpaceTime)
  flat = RESHAPE(val(:, :, 2), [4])
  CALL GetInterpolation_(obj=quad, rank=Matrix, vartype=Time, N=N, &
                         nns=2, nips=3, T=T, nnt=2, scale=1.0_DFP, &
                         addContribution=.FALSE., timeIndx=2, ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(13:24) - [flat, flat, flat]) .LT. tol), &
          "matrix quadrature: FEVariable, time slice 2")
  CALL OK(ALL(ABS(ansFE%val(1:12)) .LT. tol), &
          "matrix quadrature: FEVariable, time slice 1 not changed")

  flat = RESHAPE(want, [4])
  CALL GetInterpolation_(obj=nodal, N=N, nns=2, nips=3, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.FALSE., &
                         timeIndx=1, ans=ansFE)
  CALL OK(ALL(ABS(ansFE%val(1:12) - [flat, flat, flat]) .LT. tol), &
          "matrix nodal: FEVariable, any rank")

  ans2 = 100.0_DFP
  CALL GetInterpolation_(obj=nodal, rank=Matrix, N=N, nns=2, &
                         spaceIndx=1, timeIndx=1, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.FALSE., &
                         ans=ans2, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "matrix nodal: one point, size")
  CALL OK(ALL(ABS(ans2 - want) .LT. tol), "matrix nodal: one point")

  CALL GetInterpolation_(obj=quad, rank=Matrix, N=N, nns=2, &
                         spaceIndx=1, timeIndx=2, T=T, nnt=2, &
                         scale=1.0_DFP, addContribution=.TRUE., &
                         ans=ans2, nrow=nrow, ncol=ncol)
  CALL OK(ALL(ABS(ans2 - want - val(:, :, 2)) .LT. tol), &
          "matrix quadrature: one point, addContribution")
END BLOCK

END PROGRAM main
