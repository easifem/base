!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: SetValue replaces the value of a KeyValue_ and keeps its key

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE KeyValue_Method, ONLY: Initiate
USE KeyValue_Method, ONLY: OPERATOR(.EQ.)
USE KeyValue_Method, ONLY: SetValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: rvec(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
INTEGER(I4B), PARAMETER :: ivec(2) = [5_I4B, 6_I4B]

TYPE(KeyValue_) :: obj

CALL Initiate(obj, Key="a long key", VALUE=1.0_DFP)

! Test 1: real values
BLOCK
  CALL SetValue(obj, 2.0_DFP)
  CALL CheckObj(0_I4B, [1_I4B, 1_I4B], 2.0_DFP, "real scalar")
  CALL SetValue(obj, rvec)
  CALL CheckObj(1_I4B, [3_I4B, 1_I4B], 6.0_DFP, "real vector")
  CALL SetValue(obj, RESHAPE(rvec, [1, 3]))
  CALL CheckObj(2_I4B, [1_I4B, 3_I4B], 6.0_DFP, "real matrix")
END BLOCK

! Test 2: integer values
BLOCK
  CALL SetValue(obj, 4_I4B)
  CALL CheckObj(3_I4B, [1_I4B, 1_I4B], 4.0_DFP, "int scalar")
  CALL SetValue(obj, ivec)
  CALL CheckObj(4_I4B, [2_I4B, 1_I4B], 11.0_DFP, "int vector")
  CALL SetValue(obj, RESHAPE(ivec, [1, 2]))
  CALL CheckObj(5_I4B, [1_I4B, 2_I4B], 11.0_DFP, "int matrix")
END BLOCK

! Test 3: an object without a key stays without a key
BLOCK
  TYPE(KeyValue_) :: noKey

  CALL SetValue(noKey, 2.0_DFP)
  CALL OK(.NOT. ALLOCATED(noKey%Key%raw), "no key: key stays unset")
  CALL OK(ALLOCATED(noKey%VALUE), "no key: value is set")
END BLOCK

CONTAINS

! Checks the key, DataType, and the shape and sum of the value of obj
SUBROUTINE CheckObj(dataType, valShape, valSum, msg)
  INTEGER(I4B), INTENT(IN) :: dataType
  INTEGER(I4B), INTENT(IN) :: valShape(2)
  REAL(DFP), INTENT(IN) :: valSum
  CHARACTER(*), INTENT(IN) :: msg

  CALL OK(obj .EQ. "a long key", msg//": key is kept")
  CALL OK(obj%DataType .EQ. dataType, msg//": DataType")
  CALL OK(ALL(SHAPE(obj%VALUE) .EQ. valShape), msg//": shape")
  CALL OK(ABS(SUM(obj%VALUE) - valSum) .LT. 1.0E-10_DFP, msg//": value")
END SUBROUTINE CheckObj

END PROGRAM main
