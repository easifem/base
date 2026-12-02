!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetRow from a node, a physical variable and its space and
!          time components (obj_GetRow4 to obj_GetRow8)
!
! Description:
!   The rows of the matrix follow a DOF_ object with 3 nodes and two
!   physical variables: U has 2 space and 2 time components (4 degrees
!   of freedom), P has 1 (1 degree of freedom). So there are 5 degrees
!   of freedom and 15 rows. The matrix is dense with entry
!   A(i, j) = 100 i + j, so each row is easy to recognise.
!
!   The degree of freedom of U is idof = s + (t - 1) * 2 for the space
!   component s and the time component t. For the node a, the row is
!   - (a - 1) * 5 + idof for NODES_FMT
!   - (idof - 1) * 3 + a for DOF_FMT
!
!   GetRow4 gives one row. GetRow5 to GetRow8 take vectors of nodes or
!   components, so they give several rows. Use them with
!   addContribution: then scale times the sum of these rows is added to
!   value.

PROGRAM main
USE BaseType, ONLY: CSRMatrix_
USE CSRMatrix_Method, ONLY: DEALLOCATE
USE CSRMatrix_Method, ONLY: GetRow
USE CSRMatrix_Method, ONLY: Initiate
USE DOF_Method, ONLY: Initiate
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DOF_FMT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: NODES_FMT
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: tnodes = 3, tdof = 5, n = tnodes * tdof
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSRMatrix_) :: mat
REAL(DFP) :: VALUE(n)

CALL InitiateMatrix(mat, NODES_FMT)

! Test 1: GetRow4, one space and one time component
BLOCK
  CALL GetRow(obj=mat, nodenum=2, ivar=1, spacecompo=2, timecompo=2, &
              VALUE=VALUE)
  CALL OK(Same(VALUE, RowOf([9])), "GetRow4: U, s = 2, t = 2, node 2")
  CALL GetRow(obj=mat, nodenum=3, ivar=2, spacecompo=1, timecompo=1, &
              VALUE=VALUE)
  CALL OK(Same(VALUE, RowOf([15])), "GetRow4: P at node 3")
END BLOCK

! Test 2: GetRow4 with addContribution and scale
BLOCK
  REAL(DFP) :: expected(n)
  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, nodenum=1, ivar=1, spacecompo=1, timecompo=2, &
              VALUE=VALUE, scale=3.0_DFP, addContribution=.TRUE._LGT)
  expected = RowOf([3])
  expected = 1.0_DFP + 3.0_DFP * expected
  CALL OK(Same(VALUE, expected), "GetRow4: addContribution with scale")
END BLOCK

! Test 3: GetRow5, time components [1, 2] at node 1, rows 1 and 3
BLOCK
  VALUE = 0.0_DFP
  CALL GetRow(obj=mat, nodenum=1, ivar=1, spacecompo=1, &
              timecompo=[1, 2], VALUE=VALUE, addContribution=.TRUE._LGT)
  CALL OK(Same(VALUE, RowOf([1, 3])), "GetRow5: timecompo = [1, 2]")
END BLOCK

! Test 4: GetRow6, space components [1, 2] at node 3, rows 13 and 14
BLOCK
  VALUE = 0.0_DFP
  CALL GetRow(obj=mat, nodenum=3, ivar=1, spacecompo=[1, 2], &
              timecompo=2, VALUE=VALUE, addContribution=.TRUE._LGT)
  CALL OK(Same(VALUE, RowOf([13, 14])), "GetRow6: spacecompo = [1, 2]")
END BLOCK

! Test 5: GetRow7, nodes [1, 2] and time components [1, 2]
BLOCK
  VALUE = 0.0_DFP
  CALL GetRow(obj=mat, nodenum=[1, 2], ivar=1, spacecompo=2, &
              timecompo=[1, 2], VALUE=VALUE, addContribution=.TRUE._LGT)
  CALL OK(Same(VALUE, RowOf([2, 4, 7, 9])), &
          "GetRow7: nodenum = [1, 2], timecompo = [1, 2]")
END BLOCK

! Test 6: GetRow8, nodes [2, 3] and space components [1, 2]
BLOCK
  VALUE = 0.0_DFP
  CALL GetRow(obj=mat, nodenum=[2, 3], ivar=1, spacecompo=[1, 2], &
              timecompo=1, VALUE=VALUE, addContribution=.TRUE._LGT)
  CALL OK(Same(VALUE, RowOf([6, 7, 11, 12])), &
          "GetRow8: nodenum = [2, 3], spacecompo = [1, 2]")
END BLOCK

! Test 7: GetRow5 with scale, value = value + scale * sum of rows
BLOCK
  REAL(DFP) :: expected(n)
  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, nodenum=2, ivar=1, spacecompo=2, &
              timecompo=[1, 2], VALUE=VALUE, scale=-2.0_DFP, &
              addContribution=.TRUE._LGT)
  expected = RowOf([7, 9])
  expected = 1.0_DFP - 2.0_DFP * expected
  CALL OK(Same(VALUE, expected), "GetRow5: addContribution with scale")
END BLOCK

! Test 8: GetRow4 and GetRow7 with DOF_FMT
BLOCK
  CALL InitiateMatrix(mat, DOF_FMT)
  CALL GetRow(obj=mat, nodenum=2, ivar=1, spacecompo=2, timecompo=2, &
              VALUE=VALUE)
  CALL OK(Same(VALUE, RowOf([11])), "GetRow4: DOF_FMT")

  VALUE = 0.0_DFP
  CALL GetRow(obj=mat, nodenum=[1, 2], ivar=1, spacecompo=2, &
              timecompo=[1, 2], VALUE=VALUE, addContribution=.TRUE._LGT)
  CALL OK(Same(VALUE, RowOf([4, 5, 10, 11])), "GetRow7: DOF_FMT")
END BLOCK

CALL DEALLOCATE(mat)

CONTAINS

! Dense n x n matrix, A(i, j) = 100 i + j, rows follow a DOF_ object
SUBROUTINE InitiateMatrix(obj, storageFMT)
  TYPE(CSRMatrix_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: storageFMT

  REAL(DFP) :: A(n * n)
  INTEGER(I4B) :: IA(n + 1), JA(n * n), ii, jj, kk

  kk = 0
  IA(1) = 1
  DO ii = 1, n
    DO jj = 1, n
      kk = kk + 1
      A(kk) = REAL(100 * ii + jj, DFP)
      JA(kk) = jj
    END DO
    IA(ii + 1) = kk + 1
  END DO

  CALL DEALLOCATE(obj)
  CALL Initiate(obj=obj, A=A, IA=IA, JA=JA)
  CALL Initiate(obj=obj%csr%idof, tNodes=[tnodes, tnodes], &
                names=['U', 'P'], spacecompo=[2, 1], timecompo=[2, 1], &
                storageFMT=storageFMT)
END SUBROUTINE InitiateMatrix

! Sum of the given rows of the matrix A(i, j) = 100 i + j
FUNCTION RowOf(rows) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: rows(:)
  REAL(DFP) :: ans(n)

  INTEGER(I4B) :: jj

  DO jj = 1, n
    ans(jj) = REAL(100 * SUM(rows) + jj * SIZE(rows), DFP)
  END DO
END FUNCTION RowOf

! True if a and b agree entry by entry
FUNCTION Same(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:)
  REAL(DFP), INTENT(IN) :: b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = MAXVAL(ABS(a - b)) .LT. tol
END FUNCTION Same

END PROGRAM main
