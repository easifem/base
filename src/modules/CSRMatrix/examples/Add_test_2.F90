!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Add to a CSR matrix with two physical variables
!
! Description:
!   The matrix has two nodes and two physical variables: U with two
!   space components and P with one. The storage format is FMT_NODES,
!   so the dofs of a node are next to each other: row 3*(node-1)+k
!   holds the global dof k of the node (U1, U2, P). The sparsity
!   pattern is full (6x6).
!
!   The test adds an element matrix (obj_Add0, obj_Add1 in both
!   storage formats), a block of one variable pair (obj_Add6,
!   obj_Add10), single entries (obj_Add4, obj_Add7) and entries of one
!   dof per variable (obj_Add8, obj_Add11), and a scalar on the dofs
!   of a node (obj_Add5). Each result is compared with a dense matrix.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: Add
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: Initiate
USE DOF_Method, ONLY: DEALLOCATE
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tdof = 3, nns = 2, n = tdof * nns
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
TYPE(DOF_) :: dofobj
REAL(DFP) :: expected(n, n), ke(n, n)
INTEGER(I4B) :: ii, jj

CALL Initiate(obj=dofobj, tNodes=[nns, nns], names=['U', 'P'], &
              spacecompo=[2, 1], timecompo=[1, 1], storageFMT=FMT_NODES)
CALL InitiateFull(mat, dofobj)

! element matrix for nodes [2, 1], node by node
DO jj = 1, n
  DO ii = 1, n
    ke(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO

! Test 1: element matrix, nodes [2, 1] (obj_Add0)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, nodenum=[2, 1], VALUE=ke, scale=2.0_DFP)
  expected = 2.0_DFP * Scatter(ke, [2, 1])
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add0: element matrix, nodes [2, 1]")
END BLOCK

! Test 2: element matrix given in FMT_NODES (obj_Add1)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, nodenum=[2, 1], VALUE=ke, scale=1.0_DFP, &
           storageFMT=FMT_NODES)
  expected = Scatter(ke, [2, 1])
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add1: element matrix in FMT_NODES")
END BLOCK

! Test 3: element matrix given in FMT_DOF is converted (obj_Add1)
BLOCK
  REAL(DFP) :: kd(n, n)
  mat%A = 0.0_DFP
  kd = NodesToDofMatrix(ke)
  CALL Add(obj=mat, nodenum=[2, 1], VALUE=kd, scale=1.0_DFP, &
           storageFMT=FMT_DOF)
  expected = Scatter(ke, [2, 1])
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add1: element matrix in FMT_DOF")
END BLOCK

! Test 4: block of variable U (rows) and P (columns) (obj_Add6)
BLOCK
  REAL(DFP) :: kup(4, 2)
  mat%A = 0.0_DFP
  kup = RESHAPE([(REAL(ii, DFP), ii=1, 8)], [4, 2])
  CALL Add(obj=mat, iNodeNum=[1, 2], jNodeNum=[1, 2], ivar=1, jvar=2, &
           VALUE=kup, scale=1.0_DFP)
  ! rows: U of node 1 (1, 2), U of node 2 (4, 5); cols: P (3, 6)
  expected = 0.0_DFP
  expected([1, 2, 4, 5], [3, 6]) = kup
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add6: block U-P")
END BLOCK

! Test 5: scalar on the block U-P (obj_Add10)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, iNodeNum=[1, 2], jNodeNum=[1, 2], ivar=1, jvar=2, &
           VALUE=2.0_DFP, scale=1.5_DFP)
  expected = 0.0_DFP
  expected([1, 2, 4, 5], [3, 6]) = 3.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add10: scalar on block U-P")
END BLOCK

! Test 6: one entry by node, variable and local dof (obj_Add7)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, iNodeNum=2, jNodeNum=1, ivar=1, jvar=2, iDOF=2, &
           jDOF=1, VALUE=4.0_DFP, scale=1.0_DFP)
  ! row: U2 of node 2 = 5; col: P of node 1 = 3
  expected = 0.0_DFP
  expected(5, 3) = 4.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add7: entry (U2 of node 2, P of node 1)")
END BLOCK

! Test 7: one dof per variable, element matrix (obj_Add8)
BLOCK
  REAL(DFP) :: kv(2, 1)
  mat%A = 0.0_DFP
  kv(:, 1) = [7.0_DFP, 8.0_DFP]
  CALL Add(obj=mat, iNodeNum=[1, 2], jNodeNum=[2], ivar=1, jvar=1, &
           iDOF=2, jDOF=1, VALUE=kv, scale=1.0_DFP)
  ! rows: U2 of nodes 1, 2 = 2, 5; col: U1 of node 2 = 4
  expected = 0.0_DFP
  expected([2, 5], [4]) = kv
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add8: rows U2, column U1")
END BLOCK

! Test 8: one dof per variable, scalar (obj_Add11)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, iNodeNum=[1, 2], jNodeNum=[2], ivar=1, jvar=1, &
           iDOF=2, jDOF=1, VALUE=1.0_DFP, scale=-2.0_DFP)
  expected = 0.0_DFP
  expected([2, 5], [4]) = -2.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add11: scalar, rows U2, column U1")
END BLOCK

! Test 9: one entry by node and global dof (obj_Add4)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, iNodeNum=2, jNodeNum=2, idof=3, jdof=1, &
           VALUE=5.0_DFP, scale=1.0_DFP)
  ! row: P of node 2 = 6; col: U1 of node 2 = 4
  expected = 0.0_DFP
  expected(6, 4) = 5.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add4: entry (P of node 2, U1 of node 2)")
END BLOCK

! Test 10: scalar on all dofs of one node (obj_Add5)
BLOCK
  mat%A = 0.0_DFP
  CALL Add(obj=mat, nodenum=[2], VALUE=1.0_DFP, scale=3.0_DFP)
  expected = 0.0_DFP
  expected(4:6, 4:6) = 3.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add5: scalar on node 2")
END BLOCK

CALL DEALLOCATE(mat)
CALL DEALLOCATE(dofobj)

CONTAINS

! CSR matrix with a full pattern and zero values
SUBROUTINE InitiateFull(amat, adof)
  TYPE(CSRMatrix_), INTENT(INOUT) :: amat
  TYPE(DOF_), INTENT(IN) :: adof

  INTEGER(I4B) :: irow, icol

  CALL Initiate(obj=amat, ncol=n, nrow=n, idof=adof, jdof=adof, &
                nnz=n * n)
  DO irow = 1, n + 1
    amat%csr%IA(irow) = (irow - 1) * n + 1
  END DO
  DO irow = 1, n
    DO icol = 1, n
      amat%csr%JA((irow - 1) * n + icol) = icol
    END DO
  END DO
  amat%A = 0.0_DFP
END SUBROUTINE InitiateFull

! Dense copy of a CSR matrix
FUNCTION ToDense(amat) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: amat
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: irow, kk

  ans = 0.0_DFP
  DO irow = 1, n
    DO kk = amat%csr%IA(irow), amat%csr%IA(irow + 1) - 1
      ans(irow, amat%csr%JA(kk)) = amat%A(kk)
    END DO
  END DO
END FUNCTION ToDense

! Global matrix of an element matrix stored node by node
FUNCTION Scatter(elem, nodes) RESULT(ans)
  REAL(DFP), INTENT(IN) :: elem(n, n)
  INTEGER(I4B), INTENT(IN) :: nodes(nns)
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: glob(n), k, d

  DO k = 1, nns
    DO d = 1, tdof
      glob((k - 1) * tdof + d) = (nodes(k) - 1) * tdof + d
    END DO
  END DO
  ans = 0.0_DFP
  ans(glob, glob) = elem
END FUNCTION Scatter

! Element matrix stored dof by dof (FMT_DOF) from node by node
FUNCTION NodesToDofMatrix(elem) RESULT(ans)
  REAL(DFP), INTENT(IN) :: elem(n, n)
  REAL(DFP) :: ans(n, n)

  INTEGER(I4B) :: perm(n), k, d

  ! perm(dof-wise index) = node-wise index
  DO d = 1, tdof
    DO k = 1, nns
      perm((d - 1) * nns + k) = (k - 1) * tdof + d
    END DO
  END DO
  ans = elem(perm, perm)
END FUNCTION NodesToDofMatrix

END PROGRAM main
