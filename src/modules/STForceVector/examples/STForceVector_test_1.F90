!> author: Vikas Sharma, Ph. D.
! date: 2026-12-03
! summary: Space-time force vector without a coefficient
!
! The element is linear in space on [-1, 1] and linear in time on
! [0, 1]. Two Gauss points are used in space and in time, so every
! integral below is exact. The time Jacobian is jt = 1/2, the space
! Jacobian is 1.
!
! The result is ans(I, a) = s(I) * t(a), where s and t depend on term1:
!
! - DEL_NONE: s = [1, 1],  t = [1/2, 1/2]
! - DEL_t:    s = [1, 1],  t = [-1, 1]
! - DEL_X:    s = [-1, 1], t = [1/2, 1/2]

PROGRAM main
USE BaseType, ONLY: DEL_NONE
USE BaseType, ONLY: DEL_t
USE BaseType, ONLY: DEL_X
USE BaseType, ONLY: STElemShapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE STForceVector_Method, ONLY: STForceVector
USE STForceVector_Method, ONLY: STForceVector_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: terms(3) = [DEL_NONE, DEL_t, DEL_X]
CHARACTER(4), PARAMETER :: names(3) = [CHARACTER(4) :: "none", "t", "x"]
TYPE(STElemShapeData_) :: st(2)

CALL MakeST(st)

! Test 1: STForceVector(test) gives int N^I T_a
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  ans = STForceVector(test=st)
  CALL CheckMat(ans, RefF(DEL_NONE), "STForceVector(test)")
END BLOCK

! Test 2: STForceVector_ writes only ans(1:nrow, 1:ncol)
BLOCK
  REAL(DFP) :: ans(3, 3)
  INTEGER(I4B) :: nrow, ncol
  ans = -1.0_DFP
  CALL STForceVector_(test=st, ans=ans, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 2, "STForceVector_: nrow, ncol")
  CALL CheckMat(ans(1:nrow, 1:ncol), RefF(DEL_NONE), "STForceVector_")
  CALL OK(ALL(ans(3, :) .EQ. -1.0_DFP) .AND. &
          ALL(ans(:, 3) .EQ. -1.0_DFP), &
          "STForceVector_: rest of ans is not changed")
END BLOCK

! Test 3: scale multiplies the result
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  CALL STForceVector_(test=st, ans=ans, nrow=nrow, ncol=ncol, &
                      scale=2.0_DFP)
  CALL CheckMat(ans, 2.0_DFP * RefF(DEL_NONE), "STForceVector_: scale")
END BLOCK

! Test 4: addContribution adds to the values in ans
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol
  ans = 1.0_DFP
  CALL STForceVector_(test=st, ans=ans, nrow=nrow, ncol=ncol, &
                      addContribution=.TRUE.)
  CALL CheckMat(ans, 1.0_DFP + RefF(DEL_NONE), &
                "STForceVector_: addContribution")
END BLOCK

! Test 5: STForceVector(test, term1) for term1 = none, t, x
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  INTEGER(I4B) :: ii
  DO ii = 1, SIZE(terms)
    ans = STForceVector(test=st, term1=terms(ii))
    CALL CheckMat(ans, RefF(terms(ii)), &
                  "STForceVector(test, term1="//TRIM(names(ii))//")")
  END DO
END BLOCK

! Test 6: STForceVector_(test, term1) with scale and addContribution
BLOCK
  REAL(DFP) :: ans(2, 2)
  INTEGER(I4B) :: nrow, ncol, ii
  DO ii = 1, SIZE(terms)
    ans = 1.0_DFP
    CALL STForceVector_(test=st, term1=terms(ii), ans=ans, nrow=nrow, &
                        ncol=ncol, scale=3.0_DFP, addContribution=.TRUE.)
    CALL CheckMat(ans, 1.0_DFP + 3.0_DFP * RefF(terms(ii)), &
                  "STForceVector_(test, term1="//TRIM(names(ii))//")")
  END DO
END BLOCK

CONTAINS

!> Linear space-time element on [-1, 1] x [0, 1] with 2 x 2 Gauss
! points. obj(ipt) is the shape data at time point ipt.
SUBROUTINE MakeST(obj)
  TYPE(STElemShapeData_), INTENT(INOUT) :: obj(:)
  !! space-time shape data, two time points
  REAL(DFP) :: xi(2), nmat(2, 2), dndx(2)
  INTEGER(I4B) :: ipt, ips, a

  xi = [-1.0_DFP, 1.0_DFP] / SQRT(3.0_DFP)
  nmat(1, :) = 0.5_DFP * (1.0_DFP - xi)
  nmat(2, :) = 0.5_DFP * (1.0_DFP + xi)
  dndx = [-0.5_DFP, 0.5_DFP]
  DO ipt = 1, 2
    obj(ipt)%nsd = 1
    obj(ipt)%xidim = 1
    obj(ipt)%nns = 2
    obj(ipt)%nips = 2
    obj(ipt)%nnt = 2
    obj(ipt)%N = nmat
    obj(ipt)%ws = [1.0_DFP, 1.0_DFP]
    obj(ipt)%js = [1.0_DFP, 1.0_DFP]
    obj(ipt)%thickness = [1.0_DFP, 1.0_DFP]
    obj(ipt)%T = nmat(:, ipt)
    obj(ipt)%dTdTheta = [-0.5_DFP, 0.5_DFP]
    obj(ipt)%wt = 1.0_DFP
    obj(ipt)%jt = 0.5_DFP
    ALLOCATE (obj(ipt)%dNTdt(2, 2, 2), obj(ipt)%dNTdXt(2, 2, 1, 2))
    DO ips = 1, 2
      DO a = 1, 2
        obj(ipt)%dNTdt(:, a, ips) = nmat(:, ips) &
                                    * obj(ipt)%dTdTheta(a) / obj(ipt)%jt
        obj(ipt)%dNTdXt(:, a, 1, ips) = dndx * obj(ipt)%T(a)
      END DO
    END DO
  END DO
END SUBROUTINE MakeST

!> Exact force vector ans(I, a) = s(I) * t(a) for the element of MakeST
FUNCTION RefF(term1) RESULT(f)
  INTEGER(I4B), INTENT(IN) :: term1
  !! DEL_NONE, DEL_t or DEL_X
  REAL(DFP) :: f(2, 2)
  REAL(DFP) :: s(2), t(2)

  s = [1.0_DFP, 1.0_DFP]
  t = [0.5_DFP, 0.5_DFP]
  IF (term1 .EQ. DEL_t) t = [-1.0_DFP, 1.0_DFP]
  IF (term1 .EQ. DEL_X) s = [-1.0_DFP, 1.0_DFP]
  f = SPREAD(s, 2, 2) * SPREAD(t, 1, 2)
END FUNCTION RefF

!> Checks shape and values of a 2D result
SUBROUTINE CheckMat(ans, ref, label)
  REAL(DFP), INTENT(IN) :: ans(:, :)
  !! computed result
  REAL(DFP), INTENT(IN) :: ref(:, :)
  !! expected result
  CHARACTER(*), INTENT(IN) :: label
  !! label of the check
  LOGICAL(LGT) :: isok

  isok = ALL(SHAPE(ans) .EQ. SHAPE(ref))
  IF (isok) isok = ALL(ABS(ans - ref) .LT. tol)
  CALL OK(isok, label)
END SUBROUTINE CheckMat

END PROGRAM main
