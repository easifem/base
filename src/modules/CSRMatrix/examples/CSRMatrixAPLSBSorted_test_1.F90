!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: C = A + s * B on sorted CSR arrays (CSRMatrixAPLSBSorted)
!
! Description:
!   The column indices of each row of A and B are in order. The result
!   C keeps them in order. With
!     A = | 1 0 2 |   B = | 0 1 0 |   s = 2
!         | 0 3 0 |       | 0 2 0 |
!         | 4 0 5 |       | 1 0 0 |
!   the sum is
!     C = | 1 2 2 |
!         | 0 7 0 |
!         | 6 0 5 |
!   C has 6 entries, so nzmax = 6 is enough (ierr = 0). With
!   nzmax = 4 the space runs out and ierr is not 0.

PROGRAM main
USE CSRMatrix_Method, ONLY: CSRMatrixAPLSBSorted
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nrow = 3, ncol = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: a(5) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, &
                                5.0_DFP]
INTEGER(I4B), PARAMETER :: ja(5) = [1, 3, 2, 1, 3]
INTEGER(I4B), PARAMETER :: ia(4) = [1, 3, 4, 6]
REAL(DFP), PARAMETER :: b(3) = [1.0_DFP, 2.0_DFP, 1.0_DFP]
INTEGER(I4B), PARAMETER :: jb(3) = [2, 2, 1]
INTEGER(I4B), PARAMETER :: ib(4) = [1, 2, 3, 4]

! Test 1: nzmax is the exact number of entries of C
BLOCK
  REAL(DFP) :: c(6)
  INTEGER(I4B) :: jc(6), ic(nrow + 1), ierr

  ic = 0
  CALL CSRMatrixAPLSBSorted(nrow=nrow, ncol=ncol, a=a, ja=ja, ia=ia, &
                            s=2.0_DFP, b=b, jb=jb, ib=ib, c=c, jc=jc, &
                            ic=ic, nzmax=6, ierr=ierr)

  CALL OK(ierr .EQ. 0, "CSRMatrixAPLSBSorted: ierr = 0")
  CALL OK(ALL(ic .EQ. [1, 4, 5, 7]), "CSRMatrixAPLSBSorted: ic")
  CALL OK(ALL(jc .EQ. [1, 2, 3, 2, 1, 3]), &
          "CSRMatrixAPLSBSorted: jc in order")
  CALL OK(MAXVAL(ABS(c - [1.0_DFP, 2.0_DFP, 2.0_DFP, 7.0_DFP, &
                          6.0_DFP, 5.0_DFP])) .LT. tol, &
          "CSRMatrixAPLSBSorted: c")
END BLOCK

! Test 2: not enough space, nzmax = 4
BLOCK
  REAL(DFP) :: c(4)
  INTEGER(I4B) :: jc(4), ic(nrow + 1), ierr

  CALL CSRMatrixAPLSBSorted(nrow=nrow, ncol=ncol, a=a, ja=ja, ia=ia, &
                            s=2.0_DFP, b=b, jb=jb, ib=ib, c=c, jc=jc, &
                            ic=ic, nzmax=4, ierr=ierr)

  CALL OK(ierr .NE. 0, "CSRMatrixAPLSBSorted: ierr /= 0 if no space")
END BLOCK

END PROGRAM main
