!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Add a CSR matrix that has entries outside the other pattern
!
! Description:
!   obj is a 2x2 diagonal CSR matrix. value has only the entry (1,2),
!   which is not in the pattern of obj. The matrices are added without
!   isSameStructure (obj_Add15), first with isSorted = .FALSE. and then
!   with isSorted = .TRUE. The result has the union pattern:
!   row 1 holds columns 1 and 2, row 2 holds column 2.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Add
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetNNZ
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: expIA(3) = [1, 3, 4]
INTEGER(I4B), PARAMETER :: expJA(3) = [1, 2, 2]
REAL(DFP), PARAMETER :: expA(3) = [1.0_DFP, 10.0_DFP, 2.0_DFP]

! Test 1: unsorted algorithm (obj_Add15)
BLOCK
  TYPE(CSRMatrix_) :: mat, val
  CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP], IA=[1, 2, 3], JA=[1, 2])
  CALL Initiate(obj=val, A=[5.0_DFP], IA=[1, 2, 2], JA=[2], ncol=2)
  CALL Add(obj=mat, VALUE=val, scale=2.0_DFP, isSorted=.FALSE._LGT)
  CALL OK(GetNNZ(mat) .EQ. 3 .AND. SIZE(mat%A) .EQ. 3, &
          "obj_Add15: isSorted = F, nnz of the union pattern")
  CALL OK(ALL(mat%csr%IA .EQ. expIA) .AND. ALL(mat%csr%JA .EQ. expJA), &
          "obj_Add15: isSorted = F, union pattern")
  CALL OK(MAXVAL(ABS(mat%A - expA)) .LT. tol, &
          "obj_Add15: isSorted = F, values")
  CALL DEALLOCATE(mat)
  CALL DEALLOCATE(val)
END BLOCK

! Test 2: sorted algorithm (obj_Add15)
BLOCK
  TYPE(CSRMatrix_) :: mat, val
  CALL Initiate(obj=mat, A=[1.0_DFP, 2.0_DFP], IA=[1, 2, 3], JA=[1, 2])
  CALL Initiate(obj=val, A=[5.0_DFP], IA=[1, 2, 2], JA=[2], ncol=2)
  CALL Add(obj=mat, VALUE=val, scale=2.0_DFP, isSorted=.TRUE._LGT)
  CALL OK(GetNNZ(mat) .EQ. 3 .AND. SIZE(mat%A) .EQ. 3, &
          "obj_Add15: isSorted = T, nnz of the union pattern")
  CALL OK(ALL(mat%csr%IA .EQ. expIA) .AND. ALL(mat%csr%JA .EQ. expJA), &
          "obj_Add15: isSorted = T, union pattern")
  CALL OK(MAXVAL(ABS(mat%A - expA)) .LT. tol, &
          "obj_Add15: isSorted = T, values")
  CALL DEALLOCATE(mat)
  CALL DEALLOCATE(val)
END BLOCK

END PROGRAM main
