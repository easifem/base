!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: SetColumn with a node number and a degree of freedom
!
! Description:
!   The column is found from the column DOF of the matrix
!   (`obj%csr%jdof`) with `GetNodeLoc`. The tests cover
!   csrMat_setColumn2 and csrMat_setColumn4 (node number and global
!   degree of freedom), and csrMat_setColumn5 and csrMat_setColumn6
!   (node number, physical variable and its local degree of freedom).
!   The column DOF has one variable with 3 nodes and 2 space
!   components, so the matrix is 6 by 6. Both storage formats of the
!   DOF are used.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: SetColumn
USE DOF_Method, ONLY: GetNodeLoc
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 6
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

TYPE(CSRMatrix_) :: mat
REAL(DFP) :: Ad(n, n), expected(n, n), val(n)
INTEGER(I4B) :: col, ii, jj

DO jj = 1, n
  DO ii = 1, n
    Ad(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO
val = [-1.0_DFP, -2.0_DFP, -3.0_DFP, -4.0_DFP, -5.0_DFP, -6.0_DFP]

! Test 1: node number, global dof, vector value (csrMat_setColumn2)
BLOCK
  CALL InitiateMatrix(mat, Ad, FMT_NODES)
  col = GetNodeLoc(obj=mat%csr%jdof, nodenum=2, idof=2)
  ! FMT_NODES: col = (nodenum - 1) * tdof + idof = 4

  CALL SetColumn(obj=mat, nodenum=2, idof=2, VALUE=val)

  expected = Ad
  expected(:, col) = val
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(nodenum, idof, value(:)), FMT_NODES")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 2: the same call with a DOF in FMT_DOF (csrMat_setColumn2)
BLOCK
  CALL InitiateMatrix(mat, Ad, FMT_DOF)
  col = GetNodeLoc(obj=mat%csr%jdof, nodenum=2, idof=2)
  ! FMT_DOF: col = (idof - 1) * tNodes + nodenum = 5

  CALL SetColumn(obj=mat, nodenum=2, idof=2, VALUE=val)

  expected = Ad
  expected(:, col) = val
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(nodenum, idof, value(:)), FMT_DOF")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 3: node number, global dof, scalar value (csrMat_setColumn4)
BLOCK
  CALL InitiateMatrix(mat, Ad, FMT_NODES)
  col = GetNodeLoc(obj=mat%csr%jdof, nodenum=3, idof=1)

  CALL SetColumn(obj=mat, nodenum=3, idof=1, VALUE=7.0_DFP)

  expected = Ad
  expected(:, col) = 7.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(nodenum, idof, value)")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 4: node, variable, local dof, scalar value (csrMat_setColumn5)
BLOCK
  CALL InitiateMatrix(mat, Ad, FMT_NODES)
  col = GetNodeLoc(obj=mat%csr%jdof, nodenum=1, ivar=1, idof=2)

  CALL SetColumn(obj=mat, nodenum=1, ivar=1, idof=2, VALUE=3.0_DFP)

  expected = Ad
  expected(:, col) = 3.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(nodenum, ivar, idof, value)")
  CALL DEALLOCATE(mat)
END BLOCK

! Test 5: node, variable, local dof, vector value (csrMat_setColumn6)
BLOCK
  CALL InitiateMatrix(mat, Ad, FMT_DOF)
  col = GetNodeLoc(obj=mat%csr%jdof, nodenum=3, ivar=1, idof=2)

  CALL SetColumn(obj=mat, nodenum=3, ivar=1, idof=2, VALUE=val)

  expected = Ad
  expected(:, col) = val
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "SetColumn(nodenum, ivar, idof, value(:))")
  CALL DEALLOCATE(mat)
END BLOCK

CONTAINS

! CSR matrix with all entries of a dense matrix; the column DOF has
! one variable with 3 nodes and 2 space components
SUBROUTINE InitiateMatrix(obj, dense, storageFMT)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: dense(:, :)
  INTEGER(I4B), INTENT(IN) :: storageFMT

  REAL(DFP) :: A(SIZE(dense))
  INTEGER(I4B) :: IA(SIZE(dense, 1) + 1), JA(SIZE(dense)), i, j, nnz

  nnz = 0
  IA(1) = 1
  DO i = 1, SIZE(dense, 1)
    DO j = 1, SIZE(dense, 2)
      nnz = nnz + 1
      A(nnz) = dense(i, j)
      JA(nnz) = j
    END DO
    IA(i + 1) = nnz + 1
  END DO
  CALL Initiate(obj=obj, A=A, IA=IA, JA=JA, ncol=SIZE(dense, 2))
  CALL Initiate(obj=obj%csr%jdof, tNodes=[3], names=["U"], &
                spacecompo=[2], timecompo=[1], storageFMT=storageFMT)
END SUBROUTINE InitiateMatrix

! Dense copy of a CSR matrix
FUNCTION ToDense(obj) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  REAL(DFP) :: ans(obj%csr%nrow, obj%csr%ncol)

  INTEGER(I4B) :: i, k

  ans = 0.0_DFP
  DO i = 1, obj%csr%nrow
    DO k = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
      ans(i, obj%csr%JA(k)) = obj%A(k)
    END DO
  END DO
END FUNCTION ToDense

END PROGRAM main
