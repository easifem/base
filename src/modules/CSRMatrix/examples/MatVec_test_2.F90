!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: MatVec with RealVector_ vectors and a rectangular matrix
!
! Description:
!   The 2x3 matrix
!
!     B = | 1 2 0 |
!         | 0 3 4 |
!
!   gives B x = (5, 18) for x = (1, 2, 3) and B^T z = (1, 8, 8) for
!   z = (1, 2). For y = B x, y has 2 entries and x has 3. For
!   y = B^T z, y has 3 entries and z has 2 (csrMat_MatVec3).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: RealVector_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: bx(2) = [5.0_DFP, 18.0_DFP]
!! exact value of B x
REAL(DFP), PARAMETER :: btz(3) = [1.0_DFP, 8.0_DFP, 8.0_DFP]
!! exact value of B^T z
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
              IA=[1, 3, 5], JA=[1, 2, 2, 3], ncol=3)

! Test 1: y = B x, SIZE(x) = 3, SIZE(y) = 2
BLOCK
  TYPE(RealVector_) :: xv, yv
  xv%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  ALLOCATE (yv%val(2))
  yv%val = 100.0_DFP
  CALL MatVec(obj=mat, x=xv, y=yv)
  CALL OK(MAXVAL(ABS(yv%val - bx)) .LT. tol, &
          "csrMat_MatVec3: rectangular, y = B x")
END BLOCK

! Test 2: y = y + s B^T z, SIZE(z) = 2, SIZE(y) = 3
BLOCK
  TYPE(RealVector_) :: zv, yv
  REAL(DFP), PARAMETER :: y0(3) = [1.0_DFP, -1.0_DFP, 2.0_DFP]
  zv%val = [1.0_DFP, 2.0_DFP]
  yv%val = y0
  CALL MatVec(obj=mat, x=zv, y=yv, isTranspose=.TRUE._LGT, &
              addContribution=.TRUE._LGT, scale=2.0_DFP)
  CALL OK(MAXVAL(ABS(yv%val - (y0 + 2.0_DFP * btz))) .LT. tol, &
          "csrMat_MatVec3: rectangular, y = y + s B^T z")
END BLOCK

! Test 3: y = B^T z, the product overwrites y
BLOCK
  TYPE(RealVector_) :: zv, yv
  zv%val = [1.0_DFP, 2.0_DFP]
  ALLOCATE (yv%val(3))
  yv%val = 100.0_DFP
  CALL MatVec(obj=mat, x=zv, y=yv, isTranspose=.TRUE._LGT)
  CALL OK(MAXVAL(ABS(yv%val - btz)) .LT. tol, &
          "csrMat_MatVec3: rectangular, y = B^T z")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main
