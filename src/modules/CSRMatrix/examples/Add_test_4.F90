!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Add a CSR matrix with the same pattern to another one
!
! Description:
!   Two 4x4 tridiagonal CSR matrices with the same sparsity pattern are
!   added with isSameStructure = .TRUE. (obj_Add15), so only the
!   values are added: obj = obj + scale * value. The same call through
!   the generic Add_ is checked too.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Add
USE CSRMatrix_Method, ONLY: Add_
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
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(nnz), b(nnz)
INTEGER(I4B) :: ii

DO ii = 1, nnz
  a(ii) = REAL(ii, DFP)
  b(ii) = REAL(100 + ii, DFP)
END DO

! Test 1: same pattern, obj = obj + scale * value (obj_Add15)
BLOCK
  TYPE(CSRMatrix_) :: mat, val
  CALL Initiate(obj=mat, A=a, IA=IA, JA=JA)
  CALL Initiate(obj=val, A=b, IA=IA, JA=JA)
  CALL Add(obj=mat, VALUE=val, scale=2.0_DFP, &
           isSameStructure=.TRUE._LGT)
  CALL OK(MAXVAL(ABS(mat%A - (a + 2.0_DFP * b))) .LT. tol, &
          "obj_Add15: same pattern, values")
  CALL OK(ALL(mat%csr%IA .EQ. IA) .AND. ALL(mat%csr%JA .EQ. JA), &
          "obj_Add15: same pattern, IA and JA are not changed")
  CALL DEALLOCATE(mat)
  CALL DEALLOCATE(val)
END BLOCK

! Test 2: the same call through Add_ (obj_Add15)
BLOCK
  TYPE(CSRMatrix_) :: mat, val
  CALL Initiate(obj=mat, A=a, IA=IA, JA=JA)
  CALL Initiate(obj=val, A=b, IA=IA, JA=JA)
  CALL Add_(obj=mat, VALUE=val, scale=-1.0_DFP, &
            isSameStructure=.TRUE._LGT)
  CALL OK(MAXVAL(ABS(mat%A - (a - b))) .LT. tol, &
          "Add_ (obj_Add15): same pattern, scale = -1")
  CALL DEALLOCATE(mat)
  CALL DEALLOCATE(val)
END BLOCK

END PROGRAM main
