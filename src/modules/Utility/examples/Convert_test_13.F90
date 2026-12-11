!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Convert_ accepts a from that is larger than the matrix

PROGRAM main
USE ConvertUtility, ONLY: Convert_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DofToNodes
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NodesToDOF
USE GlobalData, ONLY: NONE
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nns = 3, tdof = 2, m = nns * tdof, n = m + 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: pad = -1.0_DFP

! Entry ii of the result comes from entry map(ii) of from
INTEGER(I4B), PARAMETER :: nodesToDofMap(m) = [1, 3, 5, 2, 4, 6]
INTEGER(I4B), PARAMETER :: dofToNodesMap(m) = [1, 4, 2, 5, 3, 6]

REAL(DFP) :: from(n, n), to(n, n), expected(n, n)
INTEGER(I4B) :: ii, jj, nrow, ncol

! The matrix is from(1:m, 1:m), the rest is padding
from = 1000.0_DFP
DO jj = 1, m
  DO ii = 1, m
    from(ii, jj) = REAL(10 * ii + jj, DFP)
  END DO
END DO

! Test 1: NodesToDOF
BLOCK
  to = pad
  expected = pad
  expected(1:m, 1:m) = from(nodesToDofMap, nodesToDofMap)
  CALL Convert_(from=from, to=to, conversion=NodesToDOF, nns=nns, &
                tdof=tdof, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. m .AND. ncol .EQ. m, "NodesToDOF: nrow, ncol")
  CALL OK(MAXVAL(ABS(to - expected)) .LT. tol, "NodesToDOF: values")
END BLOCK

! Test 2: DofToNodes
BLOCK
  to = pad
  expected = pad
  expected(1:m, 1:m) = from(dofToNodesMap, dofToNodesMap)
  CALL Convert_(from=from, to=to, conversion=DofToNodes, nns=nns, &
                tdof=tdof, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. m .AND. ncol .EQ. m, "DofToNodes: nrow, ncol")
  CALL OK(MAXVAL(ABS(to - expected)) .LT. tol, "DofToNodes: values")
END BLOCK

! Test 3: an unknown conversion gives a copy
BLOCK
  to = pad
  expected = pad
  expected(1:m, 1:m) = from(1:m, 1:m)
  CALL Convert_(from=from, to=to, conversion=NONE, nns=nns, tdof=tdof, &
                nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. m .AND. ncol .EQ. m, "copy: nrow, ncol")
  CALL OK(MAXVAL(ABS(to - expected)) .LT. tol, "copy: values")
END BLOCK

END PROGRAM main
