!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: HeirarchicalBasisGradient_Line_ with orient = -1.
!
! The values of mode k are multiplied by orient**k, so the gradient of
! mode k is multiplied by orient**k too.
! On the biunit line L2' = 3x/SQRT(6) and L3' = 2.5 (3x**2 - 1)/SQRT(10).
! With orient = -1, L2' keeps its sign and L3' changes sign.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LineInterpolationUtility, ONLY: HeirarchicalBasisGradient_Line_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xb(1, 3), dl2(3), dl3(3)

xb(1, :) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
dl2 = 3.0_DFP * xb(1, :) / SQRT(6.0_DFP)
dl3 = 2.5_DFP * (3.0_DFP * xb(1, :)**2 - 1.0_DFP) / SQRT(10.0_DFP)

! Test 1: biunit line, orient = -1
BLOCK
  REAL(DFP) :: g(3, 4, 1)
  INTEGER(I4B) :: dim1, dim2, dim3
  CALL HeirarchicalBasisGradient_Line_(order=3_I4B, xij=xb, &
                                       refLine="BIUNIT", orient=-1_I4B, &
                                       ans=g, dim1=dim1, dim2=dim2, &
                                       dim3=dim3)
  CALL OK(MAXVAL(ABS(g(:, 3, 1) - dl2)) < tol, "orient -1: L2' unchanged")
  CALL OK(MAXVAL(ABS(g(:, 4, 1) + dl3)) < tol, "orient -1: L3' negated")
END BLOCK

! Test 2: unit line, orient = -1, chain rule gives a factor 2
BLOCK
  REAL(DFP) :: xu(1, 3), g(3, 4, 1)
  INTEGER(I4B) :: dim1, dim2, dim3
  xu(1, :) = [0.25_DFP, 0.5_DFP, 0.75_DFP]
  CALL HeirarchicalBasisGradient_Line_(order=3_I4B, xij=xu, &
                                       refLine="UNIT", orient=-1_I4B, &
                                       ans=g, dim1=dim1, dim2=dim2, &
                                       dim3=dim3)
  CALL OK(MAXVAL(ABS(g(:, 3, 1) - 2.0_DFP * dl2)) < tol, &
          "UNIT, orient -1: 2 L2'")
  CALL OK(MAXVAL(ABS(g(:, 4, 1) + 2.0_DFP * dl3)) < tol, &
          "UNIT, orient -1: -2 L3'")
END BLOCK

END PROGRAM main
