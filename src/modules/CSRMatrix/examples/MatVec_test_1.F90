!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: MatVec computes y = s op(A) x or y = y + s op(A) x
!
! Description:
!   The matrix
!
!     A = | 1 2 0 |
!         | 0 3 4 |
!         | 5 0 6 |
!
!   gives A x = (5, 18, 23) and A^T x = (16, 8, 26) for x = (1, 2, 3).
!   MatVec is called with a CSRMatrix_ and plain arrays
!   (csrMat_MatVec1), with MSR arrays (csrMat_MatVec2), and with
!   RealVector_ vectors (csrMat_MatVec3). isTranspose selects A^T.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: RealVector_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: MatVec
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: x(n) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: ax(n) = [5.0_DFP, 18.0_DFP, 23.0_DFP]
!! exact value of A x
REAL(DFP), PARAMETER :: atx(n) = [16.0_DFP, 8.0_DFP, 26.0_DFP]
!! exact value of A^T x
REAL(DFP), PARAMETER :: y0(n) = [1.0_DFP, -1.0_DFP, 2.0_DFP]
!! value of y before the call when the product is added
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              IA=[1, 3, 5, 7], JA=[1, 2, 2, 3, 1, 3])

! Test 1: y = A x (csrMat_MatVec1, default options)
BLOCK
  REAL(DFP) :: y(n)
  y = 100.0_DFP
  CALL MatVec(obj=mat, x=x, y=y)
  CALL OK(MAXVAL(ABS(y - ax)) .LT. tol, "csrMat_MatVec1: y = A x")
END BLOCK

! Test 2: y = s A^T x (csrMat_MatVec1, isTranspose)
BLOCK
  REAL(DFP) :: y(n)
  y = 100.0_DFP
  CALL MatVec(obj=mat, x=x, y=y, isTranspose=.TRUE._LGT, scale=2.0_DFP)
  CALL OK(MAXVAL(ABS(y - 2.0_DFP * atx)) .LT. tol, &
          "csrMat_MatVec1: y = s A^T x")
END BLOCK

! Test 3: y = y + s A x (csrMat_MatVec1, addContribution)
BLOCK
  REAL(DFP) :: y(n)
  y = y0
  CALL MatVec(obj=mat, x=x, y=y, isTranspose=.FALSE._LGT, &
              addContribution=.TRUE._LGT, scale=-1.0_DFP)
  CALL OK(MAXVAL(ABS(y - (y0 - ax))) .LT. tol, &
          "csrMat_MatVec1: y = y + s A x")
END BLOCK

! Test 4: MSR format, y = y + s A x (csrMat_MatVec2)
BLOCK
  REAL(DFP), PARAMETER :: a(7) = [1.0_DFP, 3.0_DFP, 6.0_DFP, 0.0_DFP, &
                                  2.0_DFP, 4.0_DFP, 5.0_DFP]
  INTEGER(I4B), PARAMETER :: ja(7) = [5, 6, 7, 8, 2, 3, 1]
  REAL(DFP) :: y(n)
  y = 100.0_DFP
  CALL MatVec(A=a, JA=ja, x=x, y=y)
  CALL OK(MAXVAL(ABS(y - ax)) .LT. tol, "csrMat_MatVec2: y = A x")
  y = y0
  CALL MatVec(A=a, JA=ja, x=x, y=y, addContribution=.TRUE._LGT, &
              scale=2.0_DFP)
  CALL OK(MAXVAL(ABS(y - (y0 + 2.0_DFP * ax))) .LT. tol, &
          "csrMat_MatVec2: y = y + s A x")
END BLOCK

! Test 5: RealVector_ vectors (csrMat_MatVec3)
BLOCK
  TYPE(RealVector_) :: xv, yv
  xv%val = x
  ALLOCATE (yv%val(n))
  yv%val = 100.0_DFP
  CALL MatVec(obj=mat, x=xv, y=yv)
  CALL OK(MAXVAL(ABS(yv%val - ax)) .LT. tol, "csrMat_MatVec3: y = A x")
  yv%val = y0
  CALL MatVec(obj=mat, x=xv, y=yv, isTranspose=.TRUE._LGT, &
              addContribution=.TRUE._LGT, scale=0.5_DFP)
  CALL OK(MAXVAL(ABS(yv%val - (y0 + 0.5_DFP * atx))) .LT. tol, &
          "csrMat_MatVec3: y = y + s A^T x")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main
