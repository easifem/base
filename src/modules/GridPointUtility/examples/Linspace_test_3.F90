!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: The last point of Linspace is exactly b

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GridPointUtility, ONLY: Linspace
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: a = 0.1_DFP, b = 0.7_DFP
REAL(DFP), ALLOCATABLE :: x(:)
INTEGER(I4B) :: n
LOGICAL(LGT) :: isFirst, isLast, isSize

isFirst = .TRUE.
isLast = .TRUE.
isSize = .TRUE.

DO n = 2, 500
  x = Linspace(a, b, n)
  isSize = isSize .AND. SIZE(x) .EQ. n
  isFirst = isFirst .AND. x(1) .EQ. a
  isLast = isLast .AND. x(n) .EQ. b
END DO

CALL OK(isSize, "number of points")
CALL OK(isFirst, "first point is a")
CALL OK(isLast, "last point is b")

END PROGRAM main
