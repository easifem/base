!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: CSRMatrixAPLSBSorted accepts exactly nzmax entries in C
!
! Description:
!   Regression test for issue #683. With
!     A = | 1 0 2 0 |   B = | 0 0 0 1 |   s = 1
!         | 0 3 0 0 |       | 0 1 0 1 |
!   the sum is
!     C = | 1 0 2 1 |
!         | 0 4 0 1 |
!   C has 5 entries. The last entry of C is in the last row, so it
!   fills slot nzmax = 5. The routine must accept it (ierr = 0). With
!   nzmax = 4 the space runs out in row 2 (ierr = 2).

PROGRAM main
USE CSRMatrix_Method, ONLY: CSRMatrixAPLSBSorted
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nrow = 2, ncol = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: a(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
INTEGER(I4B), PARAMETER :: ja(3) = [1, 3, 2]
INTEGER(I4B), PARAMETER :: ia(3) = [1, 3, 4]
REAL(DFP), PARAMETER :: b(3) = [1.0_DFP, 1.0_DFP, 1.0_DFP]
INTEGER(I4B), PARAMETER :: jb(3) = [4, 2, 4]
INTEGER(I4B), PARAMETER :: ib(3) = [1, 2, 4]

! Test 1: nzmax is the exact number of entries of C
BLOCK
  REAL(DFP) :: c(5)
  INTEGER(I4B) :: jc(5), ic(nrow + 1), ierr

  ic = 0
  CALL CSRMatrixAPLSBSorted(nrow=nrow, ncol=ncol, a=a, ja=ja, ia=ia, &
                            s=1.0_DFP, b=b, jb=jb, ib=ib, c=c, jc=jc, &
                            ic=ic, nzmax=5, ierr=ierr)

  CALL OK(ierr .EQ. 0, "CSRMatrixAPLSBSorted: ierr = 0 at nzmax")
  CALL OK(ALL(ic .EQ. [1, 4, 6]), "CSRMatrixAPLSBSorted: ic set")
  CALL OK(ALL(jc .EQ. [1, 3, 4, 2, 4]), "CSRMatrixAPLSBSorted: jc")
  CALL OK(MAXVAL(ABS(c - [1.0_DFP, 2.0_DFP, 1.0_DFP, 4.0_DFP, &
                          1.0_DFP])) .LT. tol, &
          "CSRMatrixAPLSBSorted: c")
END BLOCK

! Test 2: one slot short, the error is in row 2
BLOCK
  REAL(DFP) :: c(4)
  INTEGER(I4B) :: jc(4), ic(nrow + 1), ierr

  CALL CSRMatrixAPLSBSorted(nrow=nrow, ncol=ncol, a=a, ja=ja, ia=ia, &
                            s=1.0_DFP, b=b, jb=jb, ib=ib, c=c, jc=jc, &
                            ic=ic, nzmax=4, ierr=ierr)

  CALL OK(ierr .EQ. 2, "CSRMatrixAPLSBSorted: ierr = 2 if no space")
END BLOCK

END PROGRAM main
