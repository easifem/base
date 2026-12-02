!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Append a KeyValue_ to an array, and Deallocate a KeyValue_

PROGRAM main
USE BaseType, ONLY: KeyValue_
USE GlobalData, ONLY: DFP
USE KeyValue_Method, ONLY: Append
USE KeyValue_Method, ONLY: DEALLOCATE
USE KeyValue_Method, ONLY: IndexOf
USE KeyValue_Method, ONLY: KeyValue
USE KeyValue_Method, ONLY: OPERATOR(.EQ.)
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: Append to an unallocated array allocates it with one entry
BLOCK
  TYPE(KeyValue_), ALLOCATABLE :: dict(:)

  CALL Append(dict, KeyValue("E", 1.0_DFP))
  CALL OK(ALLOCATED(dict), "unallocated: allocated")
  CALL OK(SIZE(dict) .EQ. 1, "unallocated: size is 1")
  CALL OK(dict(1) .EQ. "E", "unallocated: key")
END BLOCK

! Test 2: Append a new key adds it at the end
BLOCK
  TYPE(KeyValue_), ALLOCATABLE :: dict(:)

  CALL Append(dict, KeyValue("E", 1.0_DFP))
  CALL Append(dict, KeyValue("nu", 0.3_DFP))
  CALL Append(dict, KeyValue("rho", [1.0_DFP, 2.0_DFP]))
  CALL OK(SIZE(dict) .EQ. 3, "new key: size is 3")
  CALL OK(dict(1) .EQ. "E", "new key: entry 1 kept")
  CALL OK(dict(3) .EQ. "rho", "new key: added at the end")
  CALL OK(ALL(SHAPE(dict(3)%VALUE) .EQ. [2, 1]), &
          "new key: value of the new entry")
END BLOCK

! Test 3: Append a key that is already there replaces that entry
BLOCK
  TYPE(KeyValue_), ALLOCATABLE :: dict(:)

  CALL Append(dict, KeyValue("E", 1.0_DFP))
  CALL Append(dict, KeyValue("nu", 0.3_DFP))
  CALL Append(dict, KeyValue("E", 2.0_DFP))
  CALL OK(SIZE(dict) .EQ. 2, "same key: size unchanged")
  CALL OK(IndexOf(dict, "E") .EQ. 1, "same key: position unchanged")
  CALL OK(ABS(dict(1)%VALUE(1, 1) - 2.0_DFP) .LT. tol, &
          "same key: value replaced")
END BLOCK

! Test 4: Deallocate frees the value
BLOCK
  TYPE(KeyValue_) :: obj

  obj = KeyValue("E", 1.0_DFP)
  CALL DEALLOCATE(obj)
  CALL OK(.NOT. ALLOCATED(obj%VALUE), "Deallocate: value freed")
END BLOCK

END PROGRAM main
