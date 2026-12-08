!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time diffusion matrix without a coefficient
!
! The element has nsd = 2, two space nodes, two space points and two
! time points (see MakeST). Its spatial gradients are
! dNTdXt(I, a, d, ips) = G(I, d, ips) T(a). The result is
! ans(I, J, a, b) = S(I, J) Tm(a, b), where S = sum_ips G G^T and
! Tm is the time mass matrix [[2, 1], [1, 2]] / 6.
! With opt = ncopy the result is a block diagonal matrix of ncopy
! copies of this matrix.

PROGRAM main
USE BaseType, ONLY: STElemShapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STDiffusionMatrix_Method, ONLY: STDiffusionMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: eye(2, 2) = RESHAPE([1.0_DFP, 0.0_DFP, &
                                             0.0_DFP, 1.0_DFP], [2, 2])
TYPE(STElemShapeData_) :: st(2)

CALL MakeST(st)

! Test 1: no coefficient, compare with the reference matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st)
  CALL CheckAns(ans, RefMat(eye), "no coefficient")
END BLOCK

! Test 2: one entry computed by hand, S(1, 2) = 9.5, Tm(1, 2) = 1/6
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)

  ans = STDiffusionMatrix(test=st, trial=st)
  CALL OK(ABS(ans(1, 2, 1, 2) - 9.5_DFP / 6.0_DFP) .LT. tol, &
          "no coefficient: ans(1, 2, 1, 2)")
END BLOCK

! Test 3: opt = 2 gives two diagonal copies of the matrix
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
  REAL(DFP) :: ref(2, 2, 2, 2)
  LOGICAL(LGT) :: isok

  ref = RefMat(eye)
  ans = STDiffusionMatrix(test=st, trial=st, opt=2)
  isok = ALL(SHAPE(ans) .EQ. [4, 4, 2, 2])
  CALL OK(isok, "opt = 2: shape")
  IF (isok) THEN
    CALL OK(ALL(ABS(ans(1:2, 1:2, :, :) - ref) .LT. tol), &
            "opt = 2: first diagonal block")
    CALL OK(ALL(ABS(ans(3:4, 3:4, :, :) - ref) .LT. tol), &
            "opt = 2: second diagonal block")
    CALL OK(ALL(ABS(ans(1:2, 3:4, :, :)) .LT. tol) .AND. &
            ALL(ABS(ans(3:4, 1:2, :, :)) .LT. tol), &
            "opt = 2: off-diagonal blocks are zero")
  END IF
END BLOCK

CONTAINS

!> Space-time shape data with nsd = 2, nns = 2, nips = 2, nnt = 2.
! obj(ipt) is the shape data at time point ipt.
SUBROUTINE MakeST(obj)
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj(:)
  !! space-time shape data, two time points
  REAL(DFP) :: xi(2), nmat(2, 2)
  INTEGER(I4B) :: ipt, ips, a

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  nmat(1, :) = 0.5_DFP * (1.0_DFP - xi)
  nmat(2, :) = 0.5_DFP * (1.0_DFP + xi)
  DO ipt = 1, 2
    obj(ipt)%nsd = 2
    obj(ipt)%xidim = 2
    obj(ipt)%nns = 2
    obj(ipt)%nips = 2
    obj(ipt)%nnt = 2
    obj(ipt)%N = nmat
    obj(ipt)%ws = [1.0_DFP, 1.0_DFP]
    obj(ipt)%js = [1.0_DFP, 1.0_DFP]
    obj(ipt)%thickness = [1.0_DFP, 1.0_DFP]
    obj(ipt)%T = nmat(:, ipt)
    obj(ipt)%wt = 1.0_DFP
    obj(ipt)%jt = 0.5_DFP
    ALLOCATE (obj(ipt)%dNTdXt(2, 2, 2, 2))
    DO ips = 1, 2
      DO a = 1, 2
        obj(ipt)%dNTdXt(:, a, :, ips) = GradN(ips) * obj(ipt)%T(a)
      END DO
    END DO
  END DO
END SUBROUTINE MakeST

!> Spatial gradients G(I, d) of the space shape functions at point ips
PURE FUNCTION GradN(ips) RESULT(g)
  INTEGER(I4B), INTENT(IN) :: ips
  !! space integration point, 1 or 2
  REAL(DFP) :: g(2, 2)
  g(:, 1) = [-0.5_DFP, 0.5_DFP]
  g(:, 2) = [1.0_DFP, 2.0_DFP] * REAL(ips, DFP)
END FUNCTION GradN

!> Time mass matrix Tm(a, b) = sum over time points of wt jt T_a T_b
PURE FUNCTION TimeMat() RESULT(tm)
  REAL(DFP) :: tm(2, 2)
  tm = RESHAPE([2.0_DFP, 1.0_DFP, 1.0_DFP, 2.0_DFP], [2, 2]) / 6.0_DFP
END FUNCTION TimeMat

!> Reference ans(I, J, a, b) = S(I, J) Tm(a, b), S = sum_ips G K G^T
PURE FUNCTION RefMat(kmat) RESULT(ref)
  REAL(DFP), INTENT(IN) :: kmat(2, 2)
  !! diffusion tensor K
  REAL(DFP) :: ref(2, 2, 2, 2)
  REAL(DFP) :: s(2, 2), tm(2, 2), g(2, 2)
  INTEGER(I4B) :: ips, a, b

  s = 0.0_DFP
  DO ips = 1, 2
    g = GradN(ips)
    s = s + MATMUL(MATMUL(g, kmat), TRANSPOSE(g))
  END DO
  tm = TimeMat()
  DO b = 1, 2
    DO a = 1, 2
      ref(:, :, a, b) = s * tm(a, b)
    END DO
  END DO
END FUNCTION RefMat

!> Checks the shape and the values of ans against ref
SUBROUTINE CheckAns(ans, ref, label)
  REAL(DFP), INTENT(IN) :: ans(:, :, :, :)
  !! result of STDiffusionMatrix
  REAL(DFP), INTENT(IN) :: ref(:, :, :, :)
  !! reference result
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL(LGT) :: isok

  isok = ALL(SHAPE(ans) .EQ. SHAPE(ref))
  CALL OK(isok, label//": shape")
  IF (.NOT. isok) RETURN
  CALL OK(ALL(ABS(ans - ref) .LT. tol), label//": values")
END SUBROUTINE CheckAns

END PROGRAM main
