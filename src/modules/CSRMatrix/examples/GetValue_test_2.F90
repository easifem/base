!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetValue by node number and degree of freedom, and the
! element matrix of a list of nodes in FMT_NODES and FMT_DOF
!
! Description:
!   One physical variable "U" with two space components lives on 3
!   nodes. The DOF object stores the values in FMT_NODES, so the
!   global index of (node, idof) is (node - 1) * 2 + idof. The matrix
!   is 6 by 6 with all entries in the pattern. Entry (i, j) is 10 i + j.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: DOF_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetValue
USE CSRMatrix_Method, ONLY: Initiate
USE CSRMatrix_Method, ONLY: Set
USE CSRMatrix_Method, ONLY: SetSparsity
USE DOF_Method, ONLY: DOFInitiate => Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tnodes = 3, tdof = 2, n = tnodes * tdof
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(CSRMatrix_) :: mat
TYPE(DOF_) :: dof
INTEGER(I4B) :: ii, jj

CALL DOFInitiate(obj=dof, tNodes=[tnodes], names=["U"], &
                 spacecompo=[tdof], timecompo=[1_I4B], &
                 storagefmt=FMT_NODES)
CALL Initiate(obj=mat, nrow=n, ncol=n, idof=dof, jdof=dof)
DO ii = 1, tnodes
  CALL SetSparsity(obj=mat, row=ii, col=[1_I4B, 2_I4B, 3_I4B])
END DO
CALL SetSparsity(obj=mat)

DO jj = 1, n
  DO ii = 1, n
    CALL Set(obj=mat, irow=ii, icolumn=jj, VALUE=Entry(ii, jj))
  END DO
END DO

! Test 1: one entry by (iNodeNum, iDOF) and (jNodeNum, jDOF)
BLOCK
  REAL(DFP) :: VALUE

  ! row (node 2, idof 1) = 3, column (node 3, jdof 2) = 6
  VALUE = 0.0_DFP
  CALL GetValue(obj=mat, iNodeNum=2_I4B, jNodeNum=3_I4B, iDOF=1_I4B, &
                jDOF=2_I4B, VALUE=VALUE)
  CALL OK(ABS(VALUE - Entry(3, 6)) .LT. tol, &
          "GetValue: node 2 dof 1, node 3 dof 2")
END BLOCK

! Test 2: element matrix of nodes [1, 3] in the format of the matrix
! (FMT_NODES); the global indices are [1, 2, 5, 6]
BLOCK
  REAL(DFP) :: VALUE(4, 4)
  INTEGER(I4B) :: nrow, ncol

  CALL GetValue(obj=mat, nodenum=[1_I4B, 3_I4B], VALUE=VALUE, &
                nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "element matrix: nrow, ncol")
  CALL OK(ALL(ABS(VALUE - Expected([1, 2, 5, 6])) .LT. tol), &
          "element matrix: nodes [1, 3]")
END BLOCK

! Test 3: element matrix with storageFMT equal to that of the matrix
BLOCK
  REAL(DFP) :: VALUE(4, 4)
  INTEGER(I4B) :: nrow, ncol

  CALL GetValue(obj=mat, nodenum=[1_I4B, 3_I4B], storageFMT=FMT_NODES, &
                VALUE=VALUE, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "FMT_NODES: nrow, ncol")
  CALL OK(ALL(ABS(VALUE - Expected([1, 2, 5, 6])) .LT. tol), &
          "FMT_NODES: nodes [1, 3]")
END BLOCK

! Test 4: element matrix in FMT_DOF; rows and columns are ordered
! (dof 1: node 1, node 3), (dof 2: node 1, node 3), that is global
! indices [1, 5, 2, 6]
BLOCK
  REAL(DFP) :: VALUE(4, 4)
  INTEGER(I4B) :: nrow, ncol

  CALL GetValue(obj=mat, nodenum=[1_I4B, 3_I4B], storageFMT=FMT_DOF, &
                VALUE=VALUE, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 4 .AND. ncol .EQ. 4, "FMT_DOF: nrow, ncol")
  CALL OK(ALL(ABS(VALUE - Expected([1, 5, 2, 6])) .LT. tol), &
          "FMT_DOF: nodes [1, 3]")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Value stored at global row i and column j
PURE FUNCTION Entry(i, j) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i
  INTEGER(I4B), INTENT(IN) :: j
  REAL(DFP) :: ans

  ans = REAL(10 * i + j, DFP)
END FUNCTION Entry

! Dense block of the matrix for the global indices indx
PURE FUNCTION Expected(indx) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: indx(:)
  REAL(DFP) :: ans(SIZE(indx), SIZE(indx))

  INTEGER(I4B) :: i, j

  DO j = 1, SIZE(indx)
    DO i = 1, SIZE(indx)
      ans(i, j) = Entry(indx(i), indx(j))
    END DO
  END DO
END FUNCTION Expected

END PROGRAM main
