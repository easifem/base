!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: getILUT in CSRMatrix_ format keeps a large pivot
!
! Description:
!   The matrix is diagonal with entries 1.0E+12. ILUT stores the
!   inverse pivots 1.0E-12. csrMat_getILUT2 inverts them back, so the
!   diagonal of Pmat is the diagonal of A (easifem/base#594).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: getILUT
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: big = 1.0E+12_DFP
TYPE(CSRMatrix_) :: mat, Pmat
REAL(DFP), ALLOCATABLE :: Pd(:, :)
INTEGER(I4B) :: ii

CALL Initiate(obj=mat, A=[(big, ii=1, n)], IA=[(ii, ii=1, n + 1)], &
              JA=[(ii, ii=1, n)])

CALL getILUT(obj=mat, Pmat=Pmat, lfil=0_I4B, droptol=0.0_DFP)
Pd = Pmat
CALL OK(ALL([(ABS(Pd(ii, ii) - big) .LT. 1.0E-6_DFP * big, ii=1, n)]), &
        "getILUT, CSRMatrix_: large pivots keep their value")

CALL DEALLOCATE(Pmat)
CALL DEALLOCATE(mat)

END PROGRAM main
