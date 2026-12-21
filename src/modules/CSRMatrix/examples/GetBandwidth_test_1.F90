!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: GetBandwidth of square, rectangular and empty matrices
!
! Each matrix has unit values. Only its pattern matters.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetBandwidth
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSRMatrix_) :: mat

! Test 1: row 2 empty, entries (1,1), (1,2), (3,1), (3,3), (3,5), (4,3)
CALL Check(IA=[1, 3, 3, 6, 7], JA=[1, 2, 3, 1, 5, 3], ncol=5, ml=2, &
           mu=2, msg="rectangular")

! Test 2: tridiagonal
CALL Check(IA=[1, 3, 6, 8], JA=[1, 2, 1, 2, 3, 2, 3], ncol=3, ml=1, &
           mu=1, msg="tridiagonal")

! Test 3: diagonal
CALL Check(IA=[1, 2, 3, 4], JA=[1, 2, 3], ncol=3, ml=0, mu=0, &
           msg="diagonal")

! Test 4: strict upper part, entries (1,2), (1,3), (2,3)
CALL Check(IA=[1, 3, 4, 4], JA=[2, 3, 3], ncol=3, ml=-1, mu=2, &
           msg="strict upper")

! Test 5: strict lower part, entries (2,1), (3,1), (3,2)
CALL Check(IA=[1, 1, 2, 4], JA=[1, 1, 2], ncol=3, ml=2, mu=-1, &
           msg="strict lower")

! Test 6: one entry far from the diagonal of a wide matrix, (1,9)
CALL Check(IA=[1, 2, 2], JA=[9], ncol=9, ml=-8, mu=8, msg="wide")

! Test 7: one entry far from the diagonal of a tall matrix, (6,1)
CALL Check(IA=[1, 1, 1, 1, 1, 1, 2], JA=[1], ncol=2, ml=5, mu=-5, &
           msg="tall")

! Test 8: an unsorted row, the extreme columns are not at its ends
CALL Initiate(obj=mat, A=[1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP], &
              IA=[1, 1, 5], JA=[1, 2, 3, 6], ncol=6)
mat%csr%JA = [3, 1, 6, 2]
CALL CheckBand(ml=1, mu=4, msg="unsorted row")
CALL DEALLOCATE (mat)

! Test 9: no entries
CALL Initiate(obj=mat, ncol=3, nrow=3, nnz=0)
mat%csr%IA = 1
CALL CheckBand(ml=0, mu=0, msg="no entries")
CALL DEALLOCATE (mat)

CONTAINS

SUBROUTINE Check(IA, JA, ncol, ml, mu, msg)
  INTEGER(I4B), INTENT(IN) :: IA(:), JA(:), ncol, ml, mu
  CHARACTER(*), INTENT(IN) :: msg

  REAL(DFP) :: A(SIZE(JA))

  A = 1.0_DFP
  CALL Initiate(obj=mat, A=A, IA=IA, JA=JA, ncol=ncol)
  CALL CheckBand(ml=ml, mu=mu, msg=msg)
  CALL DEALLOCATE (mat)
END SUBROUTINE Check

SUBROUTINE CheckBand(ml, mu, msg)
  INTEGER(I4B), INTENT(IN) :: ml, mu
  CHARACTER(*), INTENT(IN) :: msg

  INTEGER(I4B) :: ml0, mu0

  CALL GetBandwidth(obj=mat, ml=ml0, mu=mu0)
  CALL OK(ml0 .EQ. ml, msg//": ml")
  CALL OK(mu0 .EQ. mu, msg//": mu")
END SUBROUTINE CheckBand

END PROGRAM main
