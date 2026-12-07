!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: HeirarchicalBasisLaplacian_Line_ values, orientation and low
! orders.
!
! On the biunit line L_k'' = SQRT((2k - 1)/2) P_{k-1}'(x), so
! L2'' = 3/SQRT(6), L3'' = 15x/SQRT(10) and
! L4'' = SQRT(3.5) (15x**2 - 3)/2.
! On the unit line the chain rule gives a factor 4.
! Reversing the orientation multiplies mode k by (-1)**k.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LineInterpolationUtility, ONLY: HeirarchicalBasisLaplacian_Line_
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xb(1, 3), d2l2(3), d2l3(3), d2l4(3)

xb(1, :) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
d2l2 = 3.0_DFP / SQRT(6.0_DFP)
d2l3 = 15.0_DFP * xb(1, :) / SQRT(10.0_DFP)
d2l4 = SQRT(3.5_DFP) * (15.0_DFP * xb(1, :)**2 - 3.0_DFP) / 2.0_DFP

! Test 1: biunit line, default orientation, order 4
BLOCK
  REAL(DFP) :: y(3, 5)
  INTEGER(I4B) :: nrow, ncol
  y = 99.0_DFP
  CALL HeirarchicalBasisLaplacian_Line_(order=4_I4B, xij=xb, &
                                        refLine="BIUNIT", ans=y, &
                                        nrow=nrow, ncol=ncol)
  CALL OK(nrow == 3 .AND. ncol == 5, "BIUNIT: nrow is 3 and ncol is 5")
  CALL OK(MAXVAL(ABS(y(:, 1:2))) < tol, "BIUNIT: vertex modes are zero")
  CALL OK(MAXVAL(ABS(y(:, 3) - d2l2)) < tol, "BIUNIT: L2''")
  CALL OK(MAXVAL(ABS(y(:, 4) - d2l3)) < tol, "BIUNIT: L3''")
  CALL OK(MAXVAL(ABS(y(:, 5) - d2l4)) < tol, "BIUNIT: L4''")
END BLOCK

! Test 2: unit line, orient = -1
BLOCK
  REAL(DFP) :: xu(1, 3), y(3, 4)
  INTEGER(I4B) :: nrow, ncol
  xu(1, :) = [0.25_DFP, 0.5_DFP, 0.75_DFP]
  CALL HeirarchicalBasisLaplacian_Line_(order=3_I4B, xij=xu, &
                                        refLine="UNIT", orient=-1_I4B, &
                                        ans=y, nrow=nrow, ncol=ncol)
  CALL OK(nrow == 3 .AND. ncol == 4, "UNIT: nrow is 3 and ncol is 4")
  CALL OK(MAXVAL(ABS(y(:, 3) - 4.0_DFP * d2l2)) < tol, &
          "UNIT, orient -1: 4 L2''")
  CALL OK(MAXVAL(ABS(y(:, 4) + 4.0_DFP * d2l3)) < tol, &
          "UNIT, orient -1: -4 L3''")
END BLOCK

! Test 3: order 1 has only the vertex modes, both zero
BLOCK
  REAL(DFP) :: y(3, 2)
  INTEGER(I4B) :: nrow, ncol
  y = 99.0_DFP
  CALL HeirarchicalBasisLaplacian_Line_(order=1_I4B, xij=xb, &
                                        refLine="BIUNIT", orient=1_I4B, &
                                        ans=y, nrow=nrow, ncol=ncol)
  CALL OK(nrow == 3 .AND. ncol == 2, "Order 1: nrow is 3 and ncol is 2")
  CALL OK(MAXVAL(ABS(y)) < tol, "Order 1: all zero")
END BLOCK

END PROGRAM main
