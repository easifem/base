!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: AtMatvec computes y = s A^T x or y = y + s A^T x
!
! Description:
!   The square matrix
!
!     A = | 1 2 0 |
!         | 0 3 4 |
!         | 5 0 6 |
!
!   gives A^T (1, 2, 3) = (16, 8, 26). The 2 x 3 matrix
!
!     B = | 1 0 2 |
!         | 0 3 1 |
!
!   gives B^T (1, 2) = (1, 6, 4). For B, x has one entry per row and
!   y has one entry per column.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: AtMatvec
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: atx(3) = [16.0_DFP, 8.0_DFP, 26.0_DFP]
!! exact value of A^T x
REAL(DFP), PARAMETER :: xr(2) = [1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: btx(3) = [1.0_DFP, 6.0_DFP, 4.0_DFP]
!! exact value of B^T xr
REAL(DFP), PARAMETER :: y0(3) = [1.0_DFP, -1.0_DFP, 2.0_DFP]
!! value of y before the call when the product is added
TYPE(CSRMatrix_) :: mat, rect

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              IA=[1, 3, 5, 7], JA=[1, 2, 2, 3, 1, 3])
CALL Initiate(obj=rect, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 1.0_DFP], &
              IA=[1, 3, 5], JA=[1, 3, 2, 3], ncol=3)

! Test 1: square, y = A^T x, old values of y are overwritten
BLOCK
  REAL(DFP) :: y(3)
  y = 100.0_DFP
  CALL AtMatvec(obj=mat, x=x, y=y)
  CALL OK(MAXVAL(ABS(y - atx)) .LT. tol, "square: y = A^T x")
END BLOCK

! Test 2: square, y = s A^T x
BLOCK
  REAL(DFP) :: y(3)
  y = 100.0_DFP
  CALL AtMatvec(obj=mat, x=x, y=y, scale=2.0_DFP)
  CALL OK(MAXVAL(ABS(y - 2.0_DFP * atx)) .LT. tol, "square: y = s A^T x")
END BLOCK

! Test 3: square, y = y + s A^T x
BLOCK
  REAL(DFP) :: y(3)
  y = y0
  CALL AtMatvec(obj=mat, x=x, y=y, addContribution=.TRUE._LGT, &
                scale=-1.0_DFP)
  CALL OK(MAXVAL(ABS(y - (y0 - atx))) .LT. tol, &
          "square: y = y + s A^T x")
END BLOCK

! Test 4: rectangular, y = s B^T x
BLOCK
  REAL(DFP) :: y(3)
  y = 100.0_DFP
  CALL AtMatvec(obj=rect, x=xr, y=y, scale=0.5_DFP)
  CALL OK(MAXVAL(ABS(y - 0.5_DFP * btx)) .LT. tol, &
          "rectangular: y = s B^T x")
END BLOCK

! Test 5: rectangular, y = y + s B^T x
BLOCK
  REAL(DFP) :: y(3)
  y = y0
  CALL AtMatvec(obj=rect, x=xr, y=y, addContribution=.TRUE._LGT, &
                scale=2.0_DFP)
  CALL OK(MAXVAL(ABS(y - (y0 + 2.0_DFP * btx))) .LT. tol, &
          "rectangular: y = y + s B^T x")
END BLOCK

CALL DEALLOCATE(mat)
CALL DEALLOCATE(rect)

END PROGRAM main
