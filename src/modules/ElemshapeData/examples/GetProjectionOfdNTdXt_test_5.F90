!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Projection of dNT/dx on a quadrature space-time vector
!
! One shape function, two space points and two time points. All shape
! data, weights and gradients are 1, so the projection is equal to c.
! The values of c are 10, 20 at time point 1 and 30, 40 at time point 2.

PROGRAM main
USE BaseType, ONLY: Constant => TypeFEVariableConstant
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_t
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: DEL_X_ALL
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: Scalar => TypeFEVariableScalar
USE BaseType, ONLY: SpaceTime => TypeFEVariableSpaceTime
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: Vector => TypeFEVariableVector
USE ElemShapeData_Method, ONLY: GetProjectionOfdNTdXt
USE ElemShapeData_Method, ONLY: GetProjectionOfdNTdXt_
USE FEVariable_Method, ONLY: ASSIGNMENT(=)
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: QuadratureVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE STConvectiveMatrix_Method, ONLY: STConvectiveMatrix
USE STDiffusionMatrix_Method, ONLY: STDiffusionMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: cval(1, 2, 2) = &
                        RESHAPE([10.0_DFP, 20.0_DFP, 30.0_DFP, 40.0_DFP], &
                                [1, 2, 2])
! sum of c and sum of c*c over all space-time points
REAL(DFP), PARAMETER :: sumc = 100.0_DFP, sumcc = 3000.0_DFP
! scalar coefficient
REAL(DFP), PARAMETER :: rho = 2.0_DFP
! pairs (term1, term2) of the convective matrix
INTEGER(I4B), PARAMETER :: pairs(2, 8) = &
                           RESHAPE([DEL_NONE, DEL_X, DEL_X, DEL_NONE, &
                                    DEL_t, DEL_X, DEL_X, DEL_t, &
                                    DEL_X, DEL_X, DEL_X_ALL, DEL_X, &
                                    DEL_X, DEL_X_ALL, DEL_X_ALL, &
                                    DEL_X_ALL], [2, 8])
TYPE(STElemShapeData_) :: st(2)
TYPE(FEVariable_) :: c, r
INTEGER(I4B) :: ipt

DO ipt = 1, 2
  CALL MakeST(st(ipt))
END DO
c = QuadratureVariable(cval, Vector, SpaceTime)
r = NodalVariable(rho, Scalar, Constant)

! Test 1: timeIndx selects the time point of c
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)
  REAL(DFP) :: ans2(1, 1, 2)
  INTEGER(I4B) :: dim1, dim2, dim3, jpt

  DO jpt = 1, 2
    CALL GetProjectionOfdNTdXt(obj=st(jpt), c=c, crank=Vector, ans=ans, &
                               timeIndx=jpt)
    CALL OK(ALL(ABS(ans(1, 1, :) - cval(1, :, jpt)) .LT. tol), &
            "timeIndx = ipt")

    ans2 = 0.0_DFP
    CALL GetProjectionOfdNTdXt_(obj=st(jpt), c=c, crank=Vector, &
                                ans=ans2, dim1=dim1, dim2=dim2, &
                                dim3=dim3, timeIndx=jpt)
    CALL OK(ALL(ABS(ans2(1, 1, :) - cval(1, :, jpt)) .LT. tol), &
            "timeIndx = ipt, no allocation")
  END DO
END BLOCK

! Test 2: without timeIndx, c is read at time point 1
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :)

  CALL GetProjectionOfdNTdXt(obj=st(1), c=c, crank=Vector, ans=ans)
  CALL OK(ALL(ABS(ans(1, 1, :) - cval(1, :, 1)) .LT. tol), &
          "default timeIndx = 1")
END BLOCK

! Test 3: STDiffusionMatrix uses c of each time point
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st, k=c, krank=Vector)
  CALL Check(ans, sumcc, "STDiffusionMatrix: vector")

  ans = STDiffusionMatrix(test=st, trial=st, c1=r, c2=c, &
                          c1rank=Scalar, c2rank=Vector)
  CALL Check(ans, rho * sumcc, "STDiffusionMatrix: scalar, vector")

  ans = STDiffusionMatrix(test=st, trial=st, c1=c, c2=c, &
                          c1rank=Vector, c2rank=Vector)
  CALL Check(ans, sumcc, "STDiffusionMatrix: vector, vector")
END BLOCK

! Test 4: STConvectiveMatrix uses c of each time point
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  CHARACTER(5), PARAMETER :: side(2) = ["trial", "test "]
  INTEGER(I4B) :: ii, jj, iopt

  DO ii = 1, SIZE(pairs, 2)
    DO jj = 1, 2
      ans = STConvectiveMatrix(test=st, trial=st, c=c, crank=Vector, &
                               term1=pairs(1, ii), term2=pairs(2, ii), &
                               opt=1_I4B, projecton=side(jj))
      CALL Check(ans, sumc, "STConvectiveMatrix: vector")

      ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                               c1rank=Scalar, c2rank=Vector, &
                               term1=pairs(1, ii), term2=pairs(2, ii), &
                               opt=1_I4B, projecton=side(jj))
      CALL Check(ans, rho * sumc, "STConvectiveMatrix: scalar, vector")
    END DO
  END DO

  DO iopt = 1, 2
    DO jj = 1, 2
      ans = STConvectiveMatrix(test=st, trial=st, c=c, crank=Vector, &
                               term1=DEL_X_ALL, term2=DEL_X_ALL, &
                               opt=iopt, projecton=side(jj))
      CALL Check(ans, sumc, "STConvectiveMatrix: vector, opt")

      ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                               c1rank=Scalar, c2rank=Vector, &
                               term1=DEL_X_ALL, term2=DEL_X_ALL, &
                               opt=iopt, projecton=side(jj))
      CALL Check(ans, rho * sumc, "STConvectiveMatrix: scalar, vector, opt")

      ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=c, &
                               c1rank=Scalar, c2rank=Vector, &
                               term1=DEL_X, term2=DEL_X, opt=[iopt], &
                               projecton=side(jj))
      CALL Check(ans, rho * sumcc, "STConvectiveMatrix: block form")
    END DO
  END DO
END BLOCK

CONTAINS

! Shape data of one time point, all values are 1
SUBROUTINE MakeST(obj)
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj
  !! space-time shape data at one time point

  obj%nsd = 1
  obj%xidim = 1
  obj%nns = 1
  obj%nips = 2
  obj%nnt = 1
  obj%wt = 1.0_DFP
  obj%jt = 1.0_DFP
  obj%T = [1.0_DFP]
  obj%ws = [1.0_DFP, 1.0_DFP]
  obj%js = [1.0_DFP, 1.0_DFP]
  obj%thickness = [1.0_DFP, 1.0_DFP]
  ALLOCATE (obj%N(1, 2), obj%dNTdt(1, 1, 2), obj%dNTdXt(1, 1, 1, 2))
  obj%N = 1.0_DFP
  obj%dNTdt = 1.0_DFP
  obj%dNTdXt = 1.0_DFP
END SUBROUTINE MakeST

! The matrix must have one entry, equal to ref
SUBROUTINE Check(ans, ref, msg)
  REAL(DFP), INTENT(IN) :: ans(:, :, :, :)
  !! space-time matrix
  REAL(DFP), INTENT(IN) :: ref
  !! expected value
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the check

  IF (SIZE(ans) .NE. 1) THEN
    CALL OK(.FALSE., msg//": wrong shape")
    RETURN
  END IF
  CALL OK(ABS(ans(1, 1, 1, 1) - ref) .LT. tol, msg)
END SUBROUTINE Check

END PROGRAM main
