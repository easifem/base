!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing that HeirarchicalBasis_Quadrangle_ without signs equals
! the form with all signs +1, for cell orders pb /= qb

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleInterpolationUtility, ONLY: HeirarchicalBasis_Quadrangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: p = 2, q = 4, np = 2, nb = (p + 1) * (q + 1)
INTEGER(I4B), PARAMETER :: faceOrient(3) = [1, 1, 1]
REAL(DFP) :: xij(2, np), v0(np, nb), v(np, nb)
INTEGER(I4B) :: nrow, ncol

xij(:, 1) = [0.2_DFP, -0.4_DFP]
xij(:, 2) = [-0.3_DFP, 0.5_DFP]

CALL HeirarchicalBasis_Quadrangle_( &
  pb=p, qb=q, pe3=p, pe4=p, qe1=q, qe2=q, xij=xij, pe3Orient=1_I4B, &
  pe4Orient=1_I4B, qe1Orient=1_I4B, qe2Orient=1_I4B, &
  faceOrient=faceOrient, ans=v0, nrow=nrow, ncol=ncol)

! Test 1: cell and edge orders
BLOCK
  v = -100.0_DFP
  CALL HeirarchicalBasis_Quadrangle_( &
    pb=p, qb=q, pe3=p, pe4=p, qe1=q, qe2=q, xij=xij, ans=v, nrow=nrow, &
    ncol=ncol)
  CALL OK(nrow .EQ. np .AND. ncol .EQ. nb, "entity orders: sizes")
  CALL OK(MAXVAL(ABS(v - v0)) .LT. tol, &
          "entity orders: equal to the form with signs +1")
END BLOCK

! Test 2: orders p and q
BLOCK
  v = -100.0_DFP
  CALL HeirarchicalBasis_Quadrangle_(p=p, q=q, xij=xij, ans=v, nrow=nrow, &
                                     ncol=ncol)
  CALL OK(nrow .EQ. np .AND. ncol .EQ. nb, "orders p, q: sizes")
  CALL OK(MAXVAL(ABS(v - v0)) .LT. tol, &
          "orders p, q: equal to the form with signs +1")
END BLOCK

END PROGRAM main
