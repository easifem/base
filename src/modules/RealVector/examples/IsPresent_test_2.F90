!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Testing IsPresent and GetIndex with an unallocated val

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE RealVector_Method, ONLY: GetIndex
USE RealVector_Method, ONLY: IsPresent
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: empty
LOGICAL(LGT), ALLOCATABLE :: found(:)
INTEGER(I4B), ALLOCATABLE :: indx(:)

! Test 1: one value
CALL OK(.NOT. IsPresent(empty, 1.0_DFP), &
        "IsPresent: unallocated val, one value")

! Test 2: several values
found = IsPresent(empty, [1.0_DFP, 2.0_DFP])
CALL OK(SIZE(found) .EQ. 2, "IsPresent: unallocated val, size")
CALL OK(.NOT. ANY(found), "IsPresent: unallocated val, values")

! Test 3: GetIndex of several values
indx = GetIndex(empty, [1.0_DFP, 2.0_DFP])
CALL OK(SIZE(indx) .EQ. 2, "GetIndex: unallocated val, size")
CALL OK(ALL(indx .EQ. 0), "GetIndex: unallocated val, values")

! Test 4: GetIndex of one value
CALL OK(GetIndex(empty, 1.0_DFP) .EQ. 0, &
        "GetIndex: unallocated val, one value")

END PROGRAM main
