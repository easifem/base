!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Add a CSR matrix whose pattern is part of the other pattern
!
! Description:
!   obj is a 4x4 tridiagonal CSR matrix. value is diagonal, so its
!   pattern is part of the pattern of obj. The matrices are added
!   without isSameStructure (obj_Add15), first with isSorted = .FALSE.
!   and then with isSorted = .TRUE. The result keeps the pattern of
!   obj, and the diagonal of obj gets scale * value.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Add
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nnz = 10
INTEGER(I4B), PARAMETER :: IA(5) = [1, 3, 6, 9, 11]
INTEGER(I4B), PARAMETER :: JA(nnz) = [1, 2, 1, 2, 3, 2, 3, 4, 3, 4]
INTEGER(I4B), PARAMETER :: diagLoc(4) = [1, 4, 7, 10]
!! location of the diagonal entries in JA
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(nnz), expected(nnz)
REAL(DFP), PARAMETER :: d(4) = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
INTEGER(I4B) :: ii

DO ii = 1, nnz
  a(ii) = REAL(10 * ii, DFP)
END DO
expected = a
expected(diagLoc) = expected(diagLoc) + 2.0_DFP * d

! Test 1: unsorted algorithm (obj_Add15)
BLOCK
  TYPE(CSRMatrix_) :: mat, val
  CALL Initiate(obj=mat, A=a, IA=IA, JA=JA)
  CALL Initiate(obj=val, A=d, IA=[1, 2, 3, 4, 5], JA=[1, 2, 3, 4])
  CALL Add(obj=mat, VALUE=val, scale=2.0_DFP, isSorted=.FALSE._LGT)
  CALL OK(MAXVAL(ABS(mat%A - expected)) .LT. tol, &
          "obj_Add15: diagonal into tridiagonal, isSorted = F")
  CALL OK(ALL(mat%csr%IA .EQ. IA) .AND. ALL(mat%csr%JA .EQ. JA), &
          "obj_Add15: isSorted = F, the pattern of obj is kept")
  CALL DEALLOCATE(mat)
  CALL DEALLOCATE(val)
END BLOCK

! Test 2: sorted algorithm (obj_Add15)
BLOCK
  TYPE(CSRMatrix_) :: mat, val
  CALL Initiate(obj=mat, A=a, IA=IA, JA=JA)
  CALL Initiate(obj=val, A=d, IA=[1, 2, 3, 4, 5], JA=[1, 2, 3, 4])
  CALL Add(obj=mat, VALUE=val, scale=2.0_DFP, isSorted=.TRUE._LGT)
  CALL OK(MAXVAL(ABS(mat%A - expected)) .LT. tol, &
          "obj_Add15: diagonal into tridiagonal, isSorted = T")
  CALL OK(ALL(mat%csr%IA .EQ. IA) .AND. ALL(mat%csr%JA .EQ. JA), &
          "obj_Add15: isSorted = T, the pattern of obj is kept")
  CALL DEALLOCATE(mat)
  CALL DEALLOCATE(val)
END BLOCK

END PROGRAM main
