!> author: Vikas Sharma, Ph. D.
! date: 2026-12-02
! summary: GetRow from a node number and a degree of freedom
!          (obj_GetRow2, obj_GetRow3)
!
! Description:
!   The rows of the matrix follow a DOF_ object with 3 nodes and two
!   physical variables: U has 2 space and 2 time components (4 degrees
!   of freedom), P has 1 (1 degree of freedom). So there are 5 degrees
!   of freedom and 15 rows. The matrix is dense with entry
!   A(i, j) = 100 i + j, so each row is easy to recognise.
!
!   For the global degree of freedom g and the node a, the row is
!   - (a - 1) * 5 + g for NODES_FMT
!   - (g - 1) * 3 + a for DOF_FMT
!
!   GetRow2 takes the global degree of freedom idof. GetRow3 takes the
!   physical variable ivar and the degree of freedom idof inside it.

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

! Test 1: GetRow2 with NODES_FMT
BLOCK
  CALL InitiateMatrix(mat, NODES_FMT)
  CALL GetRow(obj=mat, nodenum=3, idof=2, VALUE=VALUE)
  CALL OK(Same(VALUE, RowOf([12])), "GetRow2: NODES_FMT, node 3, idof 2")
  CALL GetRow(obj=mat, nodenum=3, idof=5, VALUE=VALUE)
  CALL OK(Same(VALUE, RowOf([15])), "GetRow2: NODES_FMT, last row")
END BLOCK

! Test 2: GetRow3 with NODES_FMT, idof is local to ivar
BLOCK
  CALL GetRow(obj=mat, nodenum=1, ivar=2, idof=1, VALUE=VALUE)
  CALL OK(Same(VALUE, RowOf([5])), "GetRow3: NODES_FMT, P at node 1")
  CALL GetRow(obj=mat, nodenum=2, ivar=1, idof=4, VALUE=VALUE)
  CALL OK(Same(VALUE, RowOf([9])), "GetRow3: NODES_FMT, U at node 2")
END BLOCK

! Test 3: GetRow2 and GetRow3 with addContribution and scale
BLOCK
  REAL(DFP) :: expected(n)

  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, nodenum=3, idof=2, VALUE=VALUE, &
              scale=2.0_DFP, addContribution=.TRUE._LGT)
  expected = RowOf([12])
  expected = 1.0_DFP + 2.0_DFP * expected
  CALL OK(Same(VALUE, expected), "GetRow2: addContribution with scale")

  VALUE = 1.0_DFP
  CALL GetRow(obj=mat, nodenum=1, ivar=2, idof=1, VALUE=VALUE, &
              scale=-1.0_DFP, addContribution=.TRUE._LGT)
  expected = RowOf([5])
  expected = 1.0_DFP - expected
  CALL OK(Same(VALUE, expected), "GetRow3: addContribution with scale")
END BLOCK

! Test 4: GetRow2 and GetRow3 with DOF_FMT
BLOCK
  CALL InitiateMatrix(mat, DOF_FMT)
  CALL GetRow(obj=mat, nodenum=3, idof=2, VALUE=VALUE)
  CALL OK(Same(VALUE, RowOf([6])), "GetRow2: DOF_FMT, node 3, idof 2")
  CALL GetRow(obj=mat, nodenum=1, ivar=2, idof=1, VALUE=VALUE)
  CALL OK(Same(VALUE, RowOf([13])), "GetRow3: DOF_FMT, P at node 1")
  CALL GetRow(obj=mat, nodenum=2, ivar=1, idof=4, VALUE=VALUE)
  CALL OK(Same(VALUE, RowOf([11])), "GetRow3: DOF_FMT, U at node 2")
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
