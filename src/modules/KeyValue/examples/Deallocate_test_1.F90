!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Deallocate empties a KeyValue_

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE BaseType, ONLY: TypeKeyValue
USE GlobalData, ONLY: I4B
USE KeyValue_Method, ONLY: DEALLOCATE
USE KeyValue_Method, ONLY: IndexOf
USE KeyValue_Method, ONLY: Initiate
USE KeyValue_Method, ONLY: OPERATOR(.EQ.)
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(KeyValue_) :: dict(1)

CALL Initiate(dict(1), "E", 10_I4B)
CALL DEALLOCATE(dict(1))

! Test 1: the object is empty, like TypeKeyValue
CALL OK(dict(1)%DataType .EQ. TypeKeyValue%DataType, "DataType is reset")
CALL OK(.NOT. ALLOCATED(dict(1)%Key%raw), "key is freed")
CALL OK(.NOT. ALLOCATED(dict(1)%VALUE), "value is freed")

! Test 2: the old key is not found
CALL OK(.NOT. (dict(1) .EQ. "E"), "old key does not match")
CALL OK(IndexOf(dict, "E") .EQ. 0, "old key is not in the array")

! Test 3: an empty object can be emptied again
BLOCK
  TYPE(KeyValue_) :: obj
  CALL DEALLOCATE(obj)
  CALL OK(.NOT. ALLOCATED(obj%VALUE), "Deallocate an empty object")
END BLOCK

END PROGRAM main
