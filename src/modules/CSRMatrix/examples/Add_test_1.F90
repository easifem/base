!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Add to a CSR matrix with one degree of freedom per node
!
! Description:
!   A 4x4 tridiagonal CSR matrix is made with Initiate(A, IA, JA).
!   It has one degree of freedom per node, so a node number is also a
!   row or column number. The test adds a scalar to all entries
!   (obj_Add2), one entry by row and column (obj_Add3), one entry by
!   node and dof (obj_Add4), an element matrix (obj_Add0) and a scalar
!   to an element block (obj_Add5). Entries outside the sparsity
!   pattern are skipped. Each result is compared with a dense matrix.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: Add
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: expected(n, n)
LOGICAL :: inPattern(n, n)

! tridiagonal pattern, 10 entries
CALL Initiate(obj=mat, A=SPREAD(0.0_DFP, 1, 10), &
              IA=[1, 3, 6, 9, 11], &
              JA=[1, 2, 1, 2, 3, 2, 3, 4, 3, 4])
inPattern = .FALSE.
CALL Pattern(mat, inPattern)

! Test 1: add a scalar to all entries (obj_Add2)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, VALUE=1.0_DFP, scale=2.0_DFP)
  expected = MERGE(2.0_DFP, 0.0_DFP, inPattern)
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add2: obj = obj + scale * value")
END BLOCK

! Test 2: add to one entry by row and column (obj_Add3)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, irow=2, icolumn=3, VALUE=1.5_DFP, scale=2.0_DFP)
  expected = 0.0_DFP
  expected(2, 3) = 3.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add3: entry (2,3)")
END BLOCK

! Test 3: an entry outside the pattern is skipped (obj_Add3)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, irow=1, icolumn=4, VALUE=1.0_DFP, scale=1.0_DFP)
  CALL OK(ALL(mat%A .EQ. 0.0_DFP), &
          "obj_Add3: entry (1,4) is not in the pattern")
END BLOCK

! Test 4: add to one entry by node and dof (obj_Add4)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, iNodeNum=3, jNodeNum=2, idof=1, jdof=1, &
           VALUE=4.0_DFP, scale=0.5_DFP)
  expected = 0.0_DFP
  expected(3, 2) = 2.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add4: node 3, node 2")
END BLOCK

! Test 5: add an element matrix (obj_Add0)
BLOCK
  REAL(DFP) :: ke(2, 2)
  mat%A = 0.0_DFP
  ke = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
  CALL Add(obj=mat, nodenum=[2, 3], VALUE=ke, scale=2.0_DFP)
  CALL Add(obj=mat, nodenum=[2, 3], VALUE=ke, scale=1.0_DFP)
  expected = 0.0_DFP
  expected(2:3, 2:3) = 3.0_DFP * ke
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add0: element matrix, nodes [2, 3], added twice")
END BLOCK

! Test 6: element entries outside the pattern are skipped (obj_Add0)
BLOCK
  REAL(DFP) :: ke(2, 2)
  mat%A = 0.0_DFP
  ke = RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], [2, 2])
  CALL Add(obj=mat, nodenum=[1, 4], VALUE=ke, scale=1.0_DFP)
  expected = 0.0_DFP
  expected(1, 1) = 1.0_DFP
  expected(4, 4) = 4.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add0: nodes [1, 4], (1,4) and (4,1) are skipped")
END BLOCK

! Test 7: add a scalar to an element block (obj_Add5)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, nodenum=[1, 2], VALUE=3.0_DFP, scale=-1.0_DFP)
  expected = 0.0_DFP
  expected(1:2, 1:2) = -3.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add5: scalar on nodes [1, 2]")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Dense copy of a CSR matrix
FUNCTION ToDense(amat) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: amat
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: ii, kk

  ans = 0.0_DFP
  DO ii = 1, n
    DO kk = amat%csr%IA(ii), amat%csr%IA(ii + 1) - 1
      ans(ii, amat%csr%JA(kk)) = amat%A(kk)
    END DO
  END DO
END FUNCTION ToDense

! True where the sparsity pattern has an entry
SUBROUTINE Pattern(amat, ans)
  TYPE(CSRMatrix_), INTENT(IN) :: amat
  LOGICAL, INTENT(INOUT) :: ans(:, :)

  INTEGER(I4B) :: ii, kk

  DO ii = 1, n
    DO kk = amat%csr%IA(ii), amat%csr%IA(ii + 1) - 1
      ans(ii, amat%csr%JA(kk)) = .TRUE.
    END DO
  END DO
END SUBROUTINE Pattern

END PROGRAM main
