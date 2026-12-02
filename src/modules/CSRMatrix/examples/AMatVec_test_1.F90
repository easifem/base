!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: AMatVec computes y = s A x or y = y + s A x
!
! Description:
!   The matrix
!
!     A = | 1 2 0 |
!         | 0 3 4 |
!         | 5 0 6 |
!
!   is stored in a CSRMatrix_ (csrMat_AMatVec1) and in MSR arrays
!   (csrMat_AMatVec2). With x = (1, 2, 3) the product is
!   A x = (5, 18, 23). The 2 x 3 matrix
!
!     B = | 1 0 2 |
!         | 0 3 1 |
!
!   checks the rectangular case, B (1, 2, 3) = (7, 9).
!
!   MSR arrays: a(1:n) holds the diagonal, a(n+1) is not used, and
!   the off-diagonal values of row i are a(ja(i):ja(i+1)-1), with
!   their column numbers in ja(ja(i):ja(i+1)-1).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: AMatVec
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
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
REAL(DFP), PARAMETER :: y0(n) = [1.0_DFP, -1.0_DFP, 2.0_DFP]
!! value of y before the call when the product is added
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, &
              A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP], &
              IA=[1, 3, 5, 7], JA=[1, 2, 2, 3, 1, 3])

! Test 1: y = A x, old values of y are overwritten
BLOCK
  REAL(DFP) :: y(n)
  y = 100.0_DFP
  CALL AMatVec(obj=mat, x=x, y=y)
  CALL OK(MAXVAL(ABS(y - ax)) .LT. tol, "csrMat_AMatVec1: y = A x")
END BLOCK

! Test 2: y = s A x
BLOCK
  REAL(DFP) :: y(n)
  y = 100.0_DFP
  CALL AMatVec(obj=mat, x=x, y=y, scale=2.0_DFP)
  CALL OK(MAXVAL(ABS(y - 2.0_DFP * ax)) .LT. tol, &
          "csrMat_AMatVec1: y = s A x")
END BLOCK

! Test 3: y = y + s A x
BLOCK
  REAL(DFP) :: y(n)
  y = y0
  CALL AMatVec(obj=mat, x=x, y=y, addContribution=.TRUE._LGT, &
               scale=-0.5_DFP)
  CALL OK(MAXVAL(ABS(y - (y0 - 0.5_DFP * ax))) .LT. tol, &
          "csrMat_AMatVec1: y = y + s A x")
END BLOCK

! Test 4: rectangular matrix, y = B x
BLOCK
  TYPE(CSRMatrix_) :: rect
  REAL(DFP) :: y(2)
  CALL Initiate(obj=rect, A=[1.0_DFP, 2.0_DFP, 3.0_DFP, 1.0_DFP], &
                IA=[1, 3, 5], JA=[1, 3, 2, 3], ncol=3)
  y = 100.0_DFP
  CALL AMatVec(obj=rect, x=x, y=y)
  CALL OK(MAXVAL(ABS(y - [7.0_DFP, 9.0_DFP])) .LT. tol, &
          "csrMat_AMatVec1: rectangular, y = B x")
  CALL DEALLOCATE(rect)
END BLOCK

! Test 5: MSR format, y = A x and y = s A x
BLOCK
  REAL(DFP), PARAMETER :: a(7) = [1.0_DFP, 3.0_DFP, 6.0_DFP, 0.0_DFP, &
                                  2.0_DFP, 4.0_DFP, 5.0_DFP]
  INTEGER(I4B), PARAMETER :: ja(7) = [5, 6, 7, 8, 2, 3, 1]
  REAL(DFP) :: y(n)
  y = 100.0_DFP
  CALL AMatVec(A=a, JA=ja, x=x, y=y)
  CALL OK(MAXVAL(ABS(y - ax)) .LT. tol, "csrMat_AMatVec2: y = A x")
  y = 100.0_DFP
  CALL AMatVec(A=a, JA=ja, x=x, y=y, scale=-1.0_DFP)
  CALL OK(MAXVAL(ABS(y + ax)) .LT. tol, "csrMat_AMatVec2: y = s A x")
END BLOCK

! Test 6: MSR format, y = y + s A x
BLOCK
  REAL(DFP), PARAMETER :: a(7) = [1.0_DFP, 3.0_DFP, 6.0_DFP, 0.0_DFP, &
                                  2.0_DFP, 4.0_DFP, 5.0_DFP]
  INTEGER(I4B), PARAMETER :: ja(7) = [5, 6, 7, 8, 2, 3, 1]
  REAL(DFP) :: y(n)
  y = y0
  CALL AMatVec(A=a, JA=ja, x=x, y=y, addContribution=.TRUE._LGT, &
               scale=3.0_DFP)
  CALL OK(MAXVAL(ABS(y - (y0 + 3.0_DFP * ax))) .LT. tol, &
          "csrMat_AMatVec2: y = y + s A x")
END BLOCK

CALL DEALLOCATE(mat)

END PROGRAM main
