!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: Add_ with work arrays on a matrix with two variables
!
! Description:
!   Add_ does the same as Add but takes the work arrays row and col
!   (and m2 for a format change) from the caller, so it does not
!   allocate. It returns the number of rows and columns written in
!   nrow and ncol.
!
!   The matrix has two nodes and two physical variables: U with two
!   space components and P with one, stored in FMT_NODES, so row
!   3*(node-1)+k holds the global dof k of the node (U1, U2, P). The
!   pattern is full (6x6). The test checks obj_Add_0, obj_Add_1,
!   obj_Add_5, obj_Add_6, obj_Add_8, obj_Add_10 and obj_Add_11.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: Add_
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
INTEGER(I4B) :: row(n), col(n), nrow, ncol, ii, jj

CALL Initiate(obj=dofobj, tNodes=[nns, nns], names=['U', 'P'], &
              spacecompo=[2, 1], timecompo=[1, 1], storageFMT=FMT_NODES)
CALL InitiateFull(mat, dofobj)

! element matrix for nodes [2, 1], node by node
DO jj = 1, n
  DO ii = 1, n
    ke(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO

! Test 1: element matrix, nodes [2, 1] (obj_Add_0)
BLOCK
  mat%A = 0.0_DFP
  CALL Add_(obj=mat, nodenum=[2, 1], VALUE=ke, scale=2.0_DFP, &
            row=row, col=col, nrow=nrow, ncol=ncol)
  expected = 2.0_DFP * Scatter(ke, [2, 1])
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add_0: element matrix, nodes [2, 1]")
  CALL OK(nrow .EQ. n .AND. ncol .EQ. n, "obj_Add_0: nrow, ncol")
  CALL OK(ALL(row(1:nrow) .EQ. [4, 5, 6, 1, 2, 3]), &
          "obj_Add_0: row indices")
END BLOCK

! Test 2: element matrix in FMT_NODES, no conversion (obj_Add_1)
BLOCK
  REAL(DFP) :: m2(n, n)
  INTEGER(I4B) :: m2_nrow, m2_ncol
  mat%A = 0.0_DFP
  CALL Add_(obj=mat, nodenum=[2, 1], VALUE=ke, scale=1.0_DFP, &
            storageFMT=FMT_NODES, m2=m2, m2_nrow=m2_nrow, &
            m2_ncol=m2_ncol, row=row, col=col, nrow=nrow, ncol=ncol)
  expected = Scatter(ke, [2, 1])
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add_1: element matrix in FMT_NODES")
  CALL OK(m2_nrow .EQ. 0 .AND. m2_ncol .EQ. 0, &
          "obj_Add_1: FMT_NODES, m2 is not used")
END BLOCK

! Test 3: element matrix in FMT_DOF is converted (obj_Add_1)
BLOCK
  REAL(DFP) :: m2(n, n)
  INTEGER(I4B) :: m2_nrow, m2_ncol
  mat%A = 0.0_DFP
  CALL Add_(obj=mat, nodenum=[2, 1], VALUE=NodesToDofMatrix(ke), &
            scale=1.0_DFP, storageFMT=FMT_DOF, m2=m2, m2_nrow=m2_nrow, &
            m2_ncol=m2_ncol, row=row, col=col, nrow=nrow, ncol=ncol)
  expected = Scatter(ke, [2, 1])
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add_1: element matrix in FMT_DOF")
  CALL OK(m2_nrow .EQ. n .AND. m2_ncol .EQ. n, &
          "obj_Add_1: FMT_DOF, size of m2")
END BLOCK

! Test 4: scalar on all dofs of node 2 (obj_Add_5)
BLOCK
  mat%A = 0.0_DFP
  CALL Add_(obj=mat, nodenum=[2], VALUE=1.0_DFP, scale=3.0_DFP, &
            row=row, col=col, nrow=nrow, ncol=ncol)
  expected = 0.0_DFP
  expected(4:6, 4:6) = 3.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add_5: scalar on node 2")
  CALL OK(nrow .EQ. tdof .AND. ncol .EQ. tdof, "obj_Add_5: nrow, ncol")
END BLOCK

! Test 5: block of variable U (rows) and P (columns) (obj_Add_6)
BLOCK
  REAL(DFP) :: kup(4, 2)
  mat%A = 0.0_DFP
  kup = RESHAPE([(REAL(ii, DFP), ii=1, 8)], [4, 2])
  CALL Add_(obj=mat, iNodeNum=[1, 2], jNodeNum=[1, 2], ivar=1, jvar=2, &
            VALUE=kup, scale=1.0_DFP, row=row, col=col, nrow=nrow, &
            ncol=ncol)
  expected = 0.0_DFP
  expected([1, 2, 4, 5], [3, 6]) = kup
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add_6: block U-P")
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 2, "obj_Add_6: nrow, ncol")
END BLOCK

! Test 6: scalar on the block U-P (obj_Add_10)
BLOCK
  mat%A = 0.0_DFP
  CALL Add_(obj=mat, iNodeNum=[1, 2], jNodeNum=[1, 2], ivar=1, jvar=2, &
            VALUE=2.0_DFP, scale=1.5_DFP, row=row, col=col, nrow=nrow, &
            ncol=ncol)
  expected = 0.0_DFP
  expected([1, 2, 4, 5], [3, 6]) = 3.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add_10: scalar on block U-P")
END BLOCK

! Test 7: one dof per variable, element matrix (obj_Add_8)
BLOCK
  REAL(DFP) :: kv(2, 1)
  mat%A = 0.0_DFP
  kv(:, 1) = [7.0_DFP, 8.0_DFP]
  CALL Add_(obj=mat, iNodeNum=[1, 2], jNodeNum=[2], ivar=1, jvar=1, &
            iDOF=2, jDOF=1, VALUE=kv, scale=1.0_DFP, row=row, col=col, &
            nrow=nrow, ncol=ncol)
  expected = 0.0_DFP
  expected([2, 5], [4]) = kv
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add_8: rows U2, column U1")
  CALL OK(nrow .EQ. 2 .AND. ncol .EQ. 1, "obj_Add_8: nrow, ncol")
END BLOCK

! Test 8: one dof per variable, scalar (obj_Add_11)
BLOCK
  mat%A = 0.0_DFP
  CALL Add_(obj=mat, iNodeNum=[1, 2], jNodeNum=[2], ivar=1, jvar=1, &
            iDOF=2, jDOF=1, VALUE=1.0_DFP, scale=-2.0_DFP, row=row, &
            col=col, nrow=nrow, ncol=ncol)
  expected = 0.0_DFP
  expected([2, 5], [4]) = -2.0_DFP
  CALL OK(MAXVAL(ABS(ToDense(mat) - expected)) .LT. tol, &
          "obj_Add_11: scalar, rows U2, column U1")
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
