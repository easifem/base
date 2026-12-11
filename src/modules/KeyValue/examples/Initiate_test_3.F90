!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Copy a KeyValue_ that has no value or no key

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE KeyValue_Method, ONLY: Initiate
USE KeyValue_Method, ONLY: OPERATOR(.EQ.)
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the source has a key but no value
BLOCK
  TYPE(KeyValue_) :: obj, obj2

  CALL Initiate(obj, Key="old", VALUE=[1.0_DFP, 2.0_DFP])
  obj2%Key = "new"
  CALL Initiate(obj, obj2)
  CALL OK(obj .EQ. "new", "no value: key is copied")
  CALL OK(obj%DataType .EQ. obj2%DataType, "no value: DataType")
  CALL OK(.NOT. ALLOCATED(obj%VALUE), "no value: old value is removed")
END BLOCK

! Test 2: the source has no key and no value
BLOCK
  TYPE(KeyValue_) :: obj, obj2

  CALL Initiate(obj, Key="old", VALUE=1.0_DFP)
  CALL Initiate(obj, obj2)
  CALL OK(.NOT. ALLOCATED(obj%Key%raw), "no key: old key is removed")
  CALL OK(.NOT. ALLOCATED(obj%VALUE), "no key: old value is removed")
END BLOCK

! Test 3: copy into an object that has no key and no value
BLOCK
  TYPE(KeyValue_) :: obj, obj2

  CALL Initiate(obj, obj2)
  CALL OK(.NOT. ALLOCATED(obj%Key%raw), "both empty: no key")
  CALL OK(.NOT. ALLOCATED(obj%VALUE), "both empty: no value")
END BLOCK

END PROGRAM main
