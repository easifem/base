!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Convert of RealMatrix_ between DOF and nodes format

PROGRAM main
USE BaseType, ONLY: RealMatrix_
USE ConvertUtility, ONLY: UtilConvert => Convert
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DofToNodes
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: NodesToDOF
USE RealMatrix_Method, ONLY: Convert
USE RealMatrix_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: nns = 2, tdof = 2
TYPE(RealMatrix_) :: from
REAL(DFP) :: val(4, 4)
INTEGER(I4B) :: ii, jj

DO jj = 1, 4
  DO ii = 1, 4
    val(ii, jj) = REAL(ii + 10 * jj, DFP)
  END DO
END DO
CALL Initiate(from, val)

! Test 1: Convert gives the same result as ConvertUtility
BLOCK
  TYPE(RealMatrix_) :: to
  REAL(DFP), ALLOCATABLE :: expected(:, :)
  CALL Convert(from, to, NodesToDOF, nns, tdof)
  CALL UtilConvert(val, expected, NodesToDOF, nns, tdof)
  CALL OK(ALL(to%val .EQ. expected), "Convert: same as ConvertUtility")
END BLOCK

! Test 2: NodesToDOF followed by DofToNodes gives the input back
BLOCK
  TYPE(RealMatrix_) :: tmp, back
  CALL Convert(from, tmp, NodesToDOF, nns, tdof)
  CALL Convert(tmp, back, DofToNodes, nns, tdof)
  CALL OK(ALL(back%val .EQ. val), "Convert: round trip")
END BLOCK

! Test 3: Convert to a 2D array copies the values
BLOCK
  REAL(DFP), ALLOCATABLE :: arr(:, :)
  CALL Convert(from, arr)
  CALL OK(ALL(arr .EQ. val), "Convert: to 2D array")
END BLOCK

END PROGRAM main
