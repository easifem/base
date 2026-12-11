!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Append entries to an array of KeyValue_ with zero size

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: I4B
USE KeyValue_Method, ONLY: Append
USE KeyValue_Method, ONLY: GetValue
USE KeyValue_Method, ONLY: IndexOf
USE KeyValue_Method, ONLY: KeyValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(KeyValue_), ALLOCATABLE :: dict(:)
TYPE(KeyValue_) :: kv
INTEGER(I4B) :: val

ALLOCATE (dict(0))

! Test 1: the first entry makes the size one
BLOCK
  kv =KeyValue("E", 10_I4B)
  CALL Append(dict, kv)
  CALL OK(SIZE(dict) .EQ. 1, "size is 1 after first Append")
  CALL OK(IndexOf(dict, "E") .EQ. 1, "E is the first entry")
END BLOCK

! Test 2: a new key grows the array and keeps the old entries
BLOCK
  kv =KeyValue("nu", 3_I4B)
  CALL Append(dict, kv)
  CALL OK(SIZE(dict) .EQ. 2, "size is 2 after a new key")
  CALL GetValue(val, dict(1))
  CALL OK(val .EQ. 10, "the value of E is kept")
  CALL GetValue(val, dict(2))
  CALL OK(val .EQ. 3, "the value of nu is stored")
END BLOCK

! Test 3: an old key is replaced
BLOCK
  kv =KeyValue("E", 20_I4B)
  CALL Append(dict, kv)
  CALL OK(SIZE(dict) .EQ. 2, "size is 2 after an old key")
  CALL GetValue(val, dict(1))
  CALL OK(val .EQ. 20, "the value of E is replaced")
END BLOCK

DEALLOCATE (dict)

END PROGRAM main
