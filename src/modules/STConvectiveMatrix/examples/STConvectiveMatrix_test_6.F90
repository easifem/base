!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: STConvectiveMatrix with a velocity and a rank-1 opt (block form)
!
! These methods take `opt(1)` and return nsd x nsd blocks of
! v_i dN/dx_j. opt(1) = 1 uses v on the row blocks, opt(1) = 2 on the
! column blocks. In 1D there is one block, so both give the same result.
! v = [3] and rho = 2 are constant nodal variables.
! See STConvectiveMatrix_test_1 for the element and Mx, MT, Ct.

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_t
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableVector
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE STConvectiveMatrix_Method, ONLY: STConvectiveMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: h = 3.0_DFP, dt = 0.4_DFP
REAL(DFP), PARAMETER :: rho = 2.0_DFP, vval = 3.0_DFP
TYPE(STElemShapeData_), ALLOCATABLE :: st(:)
TYPE(FEVariable_) :: v, r
REAL(DFP) :: Mx(2, 2), MT(2, 2), Ct(2, 2)

CALL STLine(h, dt, st)
v = NodalVariable([vval], TypeFEVariableVector, TypeFEVariableConstant)
r = NodalVariable(rho, TypeFEVariableScalar, TypeFEVariableConstant)
Mx = RESHAPE([-0.5_DFP, -0.5_DFP, 0.5_DFP, 0.5_DFP], [2, 2])
MT = dt / 6.0_DFP * RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2])
Ct = RESHAPE([-0.5_DFP, 0.5_DFP, -0.5_DFP, 0.5_DFP], [2, 2])

! Test 1: velocity only, opt(1) = 1 and 2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  INTEGER(I4B) :: iopt

  DO iopt = 1, 2
    ans = STConvectiveMatrix(test=st, trial=st, c=v, &
                             crank=TypeFEVariableVector, term1=DEL_NONE, &
                             term2=DEL_X, opt=[iopt])
    CALL OK(ALL(SHAPE(ans) .EQ. [2, 2, 2, 2]), "v: DEL_NONE, DEL_X: shape")
    CALL OK(MAXVAL(ABS(ans - vval * Kron4(Mx, MT))) .LT. tol, &
            "v: DEL_NONE, DEL_X: values")

    ans = STConvectiveMatrix(test=st, trial=st, c=v, &
                             crank=TypeFEVariableVector, term1=DEL_t, &
                             term2=DEL_X, opt=[iopt])
    CALL OK(MAXVAL(ABS(ans - vval * Kron4(Mx, Ct))) .LT. tol, &
            "v: DEL_t, DEL_X: values")

    ans = STConvectiveMatrix(test=st, trial=st, c=v, &
                             crank=TypeFEVariableVector, term1=DEL_X, &
                             term2=DEL_NONE, opt=[iopt])
    CALL OK(MAXVAL(ABS(ans - vval * Kron4(TRANSPOSE(Mx), MT))) .LT. tol, &
            "v: DEL_X, DEL_NONE: values")

    ans = STConvectiveMatrix(test=st, trial=st, c=v, &
                             crank=TypeFEVariableVector, term1=DEL_X, &
                             term2=DEL_t, opt=[iopt])
    CALL OK(MAXVAL(ABS(ans - vval * Kron4(TRANSPOSE(Mx), &
                                          TRANSPOSE(Ct)))) .LT. tol, &
            "v: DEL_X, DEL_t: values")
  END DO
END BLOCK

! Test 2: rho and velocity, opt(1) = 1 and 2
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  INTEGER(I4B) :: iopt
  REAL(DFP) :: rv

  rv = rho * vval
  DO iopt = 1, 2
    ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=v, &
                             c1rank=TypeFEVariableScalar, &
                             c2rank=TypeFEVariableVector, &
                             term1=DEL_NONE, term2=DEL_X, opt=[iopt])
    CALL OK(ALL(SHAPE(ans) .EQ. [2, 2, 2, 2]), &
            "rho v: DEL_NONE, DEL_X: shape")
    CALL OK(MAXVAL(ABS(ans - rv * Kron4(Mx, MT))) .LT. tol, &
            "rho v: DEL_NONE, DEL_X: values")

    ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=v, &
                             c1rank=TypeFEVariableScalar, &
                             c2rank=TypeFEVariableVector, &
                             term1=DEL_t, term2=DEL_X, opt=[iopt])
    CALL OK(MAXVAL(ABS(ans - rv * Kron4(Mx, Ct))) .LT. tol, &
            "rho v: DEL_t, DEL_X: values")

    ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=v, &
                             c1rank=TypeFEVariableScalar, &
                             c2rank=TypeFEVariableVector, &
                             term1=DEL_X, term2=DEL_NONE, opt=[iopt])
    CALL OK(MAXVAL(ABS(ans - rv * Kron4(TRANSPOSE(Mx), MT))) .LT. tol, &
            "rho v: DEL_X, DEL_NONE: values")

    ans = STConvectiveMatrix(test=st, trial=st, c1=r, c2=v, &
                             c1rank=TypeFEVariableScalar, &
                             c2rank=TypeFEVariableVector, &
                             term1=DEL_X, term2=DEL_t, opt=[iopt])
    CALL OK(MAXVAL(ABS(ans - rv * Kron4(TRANSPOSE(Mx), &
                                        TRANSPOSE(Ct)))) .LT. tol, &
            "rho v: DEL_X, DEL_t: values")
  END DO
END BLOCK

CONTAINS

! E(I, J, a, b) = S(I, J) Tm(a, b)
FUNCTION Kron4(S, Tm) RESULT(E)
  REAL(DFP), INTENT(IN) :: S(:, :), Tm(:, :)
  REAL(DFP) :: E(SIZE(S, 1), SIZE(S, 2), SIZE(Tm, 1), SIZE(Tm, 2))
  INTEGER(I4B) :: a, b

  DO b = 1, SIZE(Tm, 2)
    DO a = 1, SIZE(Tm, 1)
      E(:, :, a, b) = S * Tm(a, b)
    END DO
  END DO
END FUNCTION Kron4

! Linear space-time element [0, hx] x [0, ht], 2 Gauss points in space
! and in time. obj(ipt) holds the data at time point ipt.
SUBROUTINE STLine(hx, ht, obj)
  REAL(DFP), INTENT(IN) :: hx, ht
  TYPE(STElemShapeData_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
  REAL(DFP) :: gp(2), tau, xi
  INTEGER(I4B) :: ipt, ips, ia

  gp = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  ALLOCATE (obj(2))
  DO ipt = 1, 2
    tau = gp(ipt)
    obj(ipt)%nsd = 1
    obj(ipt)%xidim = 1
    obj(ipt)%nns = 2
    obj(ipt)%nips = 2
    obj(ipt)%nnt = 2
    obj(ipt)%wt = 1.0_DFP
    obj(ipt)%jt = ht / 2.0_DFP
    obj(ipt)%T = [0.5_DFP * (1.0_DFP - tau), 0.5_DFP * (1.0_DFP + tau)]
    obj(ipt)%dTdTheta = [-0.5_DFP, 0.5_DFP]
    ALLOCATE (obj(ipt)%N(2, 2), obj(ipt)%dNdXt(2, 1, 2), &
              obj(ipt)%ws(2), obj(ipt)%js(2), obj(ipt)%thickness(2), &
              obj(ipt)%dNTdt(2, 2, 2), obj(ipt)%dNTdXt(2, 2, 1, 2))
    obj(ipt)%ws = 1.0_DFP
    obj(ipt)%js = hx / 2.0_DFP
    obj(ipt)%thickness = 1.0_DFP
    DO ips = 1, 2
      xi = gp(ips)
      obj(ipt)%N(:, ips) = [0.5_DFP * (1.0_DFP - xi), &
                            0.5_DFP * (1.0_DFP + xi)]
      obj(ipt)%dNdXt(:, 1, ips) = [-1.0_DFP, 1.0_DFP] / hx
      DO ia = 1, 2
        obj(ipt)%dNTdt(:, ia, ips) = obj(ipt)%N(:, ips) &
                                     * obj(ipt)%dTdTheta(ia) * 2.0_DFP / ht
        obj(ipt)%dNTdXt(:, ia, 1, ips) = obj(ipt)%dNdXt(:, 1, ips) &
                                         * obj(ipt)%T(ia)
      END DO
    END DO
  END DO
END SUBROUTINE STLine

END PROGRAM main
