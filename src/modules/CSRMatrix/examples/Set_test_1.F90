!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Set on a matrix with one degree of freedom per node
!
! Description:
!   A 4 x 4 tridiagonal matrix is made from IA, JA and A. It has one
!   degree of freedom per node, so node numbers are row and column
!   numbers. The test checks Set with a scalar for all entries
!   (obj_Set2 and `obj = value`), one entry by row and column
!   (obj_Set3), one entry by node and dof (obj_Set4), a block of
!   entries (obj_Set0), a block set to one scalar (obj_Set5), and the
!   copy of the values of another matrix (obj_Set15).

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: ASSIGNMENT(=)
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Set
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: IA(n + 1) = [1, 3, 6, 9, 11]
INTEGER(I4B), PARAMETER :: JA(10) = [1, 2, 1, 2, 3, 2, 3, 4, 3, 4]
!! tridiagonal pattern
TYPE(CSRMatrix_) :: mat

CALL Initiate(obj=mat, A=SPREAD(0.0_DFP, 1, 10), IA=IA, JA=JA)

! Test 1: all entries are set to one scalar (obj_Set2)
BLOCK
  CALL Set(obj=mat, VALUE=2.0_DFP)
  CALL OK(ALL(ABS(mat%A - 2.0_DFP) .LT. tol), "Set(obj, value)")
END BLOCK

! Test 2: the assignment `obj = value` (obj_Set2)
BLOCK
  mat = 3.0_DFP
  CALL OK(ALL(ABS(mat%A - 3.0_DFP) .LT. tol), "obj = value")
END BLOCK

! Test 3: one entry by row and column (obj_Set3)
BLOCK
  mat%A = 0.0_DFP
  CALL Set(obj=mat, irow=2, icolumn=3, VALUE=5.0_DFP)
  CALL OK(ABS(Entry(mat, 2, 3) - 5.0_DFP) .LT. tol, &
          "Set(obj, irow, icolumn, value)")
  CALL OK(ABS(SUM(mat%A) - 5.0_DFP) .LT. tol, &
          "Set(obj, irow, icolumn, value): other entries")
END BLOCK

! Test 4: an entry outside the pattern is ignored (obj_Set3)
BLOCK
  mat%A = 1.0_DFP
  CALL Set(obj=mat, irow=1, icolumn=4, VALUE=5.0_DFP)
  CALL OK(ALL(ABS(mat%A - 1.0_DFP) .LT. tol), &
          "Set(obj, irow, icolumn, value): outside the pattern")
END BLOCK

! Test 5: one entry by node number and dof (obj_Set4)
BLOCK
  mat%A = 0.0_DFP
  CALL Set(obj=mat, iNodeNum=3, jNodeNum=2, iDOF=1, jDOF=1, &
           VALUE=7.0_DFP)
  CALL OK(ABS(Entry(mat, 3, 2) - 7.0_DFP) .LT. tol, &
          "Set(obj, iNodeNum, jNodeNum, iDOF, jDOF, value)")
  CALL OK(ABS(SUM(mat%A) - 7.0_DFP) .LT. tol, &
          "Set(obj, iNodeNum, jNodeNum, iDOF, jDOF, value): others")
END BLOCK

! Test 6: a block of entries, obj(nodenum, nodenum) = value (obj_Set0)
BLOCK
  REAL(DFP) :: VALUE(2, 2)
  LOGICAL(LGT) :: isok

  mat%A = 0.0_DFP
  VALUE = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
  CALL Set(obj=mat, nodenum=[2, 3], VALUE=VALUE)
  isok = ABS(Entry(mat, 2, 2) - 1.0_DFP) .LT. tol &
         .AND. ABS(Entry(mat, 3, 2) - 2.0_DFP) .LT. tol &
         .AND. ABS(Entry(mat, 2, 3) - 3.0_DFP) .LT. tol &
         .AND. ABS(Entry(mat, 3, 3) - 4.0_DFP) .LT. tol
  CALL OK(isok, "Set(obj, nodenum, value(:,:))")
  CALL OK(ABS(SUM(mat%A) - 10.0_DFP) .LT. tol, &
          "Set(obj, nodenum, value(:,:)): other entries")
END BLOCK

! Test 7: a block set to one scalar, obj(nodenum, nodenum) = value
! (obj_Set5)
BLOCK
  LOGICAL(LGT) :: isok

  mat%A = 0.0_DFP
  CALL Set(obj=mat, nodenum=[1, 2], VALUE=9.0_DFP)
  isok = ABS(Entry(mat, 1, 1) - 9.0_DFP) .LT. tol &
         .AND. ABS(Entry(mat, 1, 2) - 9.0_DFP) .LT. tol &
         .AND. ABS(Entry(mat, 2, 1) - 9.0_DFP) .LT. tol &
         .AND. ABS(Entry(mat, 2, 2) - 9.0_DFP) .LT. tol
  CALL OK(isok, "Set(obj, nodenum, value)")
  CALL OK(ABS(SUM(mat%A) - 36.0_DFP) .LT. tol, &
          "Set(obj, nodenum, value): other entries")
END BLOCK

! Test 8: values of another matrix with the same pattern (obj_Set15)
BLOCK
  TYPE(CSRMatrix_) :: mat2
  INTEGER(I4B) :: jj

  mat%A = [(REAL(jj, DFP), jj=1, 10)]
  CALL Initiate(obj=mat2, A=SPREAD(0.0_DFP, 1, 10), IA=IA, JA=JA)

  CALL Set(obj=mat2, VALUE=mat)
  CALL OK(ALL(ABS(mat2%A - mat%A) .LT. tol), "Set(obj, value=csr)")

  CALL Set(obj=mat2, VALUE=mat, scale=2.0_DFP)
  CALL OK(ALL(ABS(mat2%A - 2.0_DFP * mat%A) .LT. tol), &
          "Set(obj, value=csr, scale)")

  CALL DEALLOCATE(mat2)
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Value of entry (i, j); zero if (i, j) is not in the pattern
FUNCTION Entry(obj, i, j) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: i
  INTEGER(I4B), INTENT(IN) :: j
  REAL(DFP) :: ans

  INTEGER(I4B) :: kk

  ans = 0.0_DFP
  DO kk = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
    IF (obj%csr%JA(kk) .EQ. j) ans = obj%A(kk)
  END DO
END FUNCTION Entry

END PROGRAM main
