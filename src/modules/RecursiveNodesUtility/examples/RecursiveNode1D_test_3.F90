!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: RecursiveNode1D works for order 100 and above

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE RecursiveNodesUtility, ONLY: RecursiveNode1D
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: order = 120_I4B

! Test 1: equidistant nodes of order 120 on (0, 1)
BLOCK
  REAL(DFP), ALLOCATABLE :: ans(:, :)
  LOGICAL(LGT) :: found(0:order)
  INTEGER(I4B) :: ii, k

  ans = RecursiveNode1D(order=order, ipType=Equidistance, domain="UNIT")
  CALL OK(ALL(SHAPE(ans) .EQ. [1, order + 1]), "order 120: shape")

  ! Each node is k / 120, and every k from 0 to 120 appears.
  CALL OK(ALL(ABS(ans * order - ANINT(ans * order)) .LT. tol), &
          "order 120: nodes are on the lattice")
  found = .FALSE.
  DO ii = 1, order + 1
    k = NINT(ans(1, ii) * order)
    IF (k .GE. 0 .AND. k .LE. order) found(k) = .TRUE.
  END DO
  CALL OK(ALL(found), "order 120: all lattice points appear")
END BLOCK

END PROGRAM main
