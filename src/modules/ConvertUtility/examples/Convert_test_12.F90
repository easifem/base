!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: ConvertSafe, Convert and Convert_ do not spread Inf or NaN

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_IS_FINITE
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_POSITIVE_INF
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE
USE ConvertUtility, ONLY: Convert
USE ConvertUtility, ONLY: Convert_
USE ConvertUtility, ONLY: ConvertSafe
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DofToNodes
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NodesToDOF
USE GlobalData, ONLY: NONE
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nns = 3, tdof = 2, m = nns * tdof
REAL(DFP) :: from(m, m), to(m, m), big(m + 1, m + 1)
REAL(DFP), ALLOCATABLE :: toAlloc(:, :)
INTEGER(I4B) :: nrow, ncol

from = 1.0_DFP
from(2, 3) = IEEE_VALUE(1.0_DFP, IEEE_POSITIVE_INF)

! Test 1: NodesToDOF moves node 1, dof 2 to row 4 and node 2, dof 1 to
! column 2
BLOCK
  CALL ConvertSafe(from=from, to=to, conversion=NodesToDOF, nns=nns, &
                   tdof=tdof)
  CALL OK(COUNT(.NOT. IEEE_IS_FINITE(to)) .EQ. 1, "NodesToDOF: one Inf")
  CALL OK(.NOT. IEEE_IS_FINITE(to(4, 2)), "NodesToDOF: position of Inf")
END BLOCK

! Test 2: DofToNodes moves node 2, dof 1 to row 3 and node 3, dof 1 to
! column 5
BLOCK
  CALL Convert(from=from, to=toAlloc, conversion=DofToNodes, nns=nns, &
               tdof=tdof)
  CALL OK(COUNT(.NOT. IEEE_IS_FINITE(toAlloc)) .EQ. 1, &
          "DofToNodes: one Inf")
  CALL OK(.NOT. IEEE_IS_FINITE(toAlloc(3, 5)), &
          "DofToNodes: position of Inf")
END BLOCK

! Test 3: an unknown conversion gives a copy
BLOCK
  big = 0.0_DFP
  CALL Convert_(from=from, to=big, conversion=NONE, nns=nns, tdof=tdof, &
                nrow=nrow, ncol=ncol)
  CALL OK(COUNT(.NOT. IEEE_IS_FINITE(big)) .EQ. 1, "copy: one Inf")
  CALL OK(.NOT. IEEE_IS_FINITE(big(2, 3)), "copy: position of Inf")
END BLOCK

END PROGRAM main
