!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing obj .EQ. obj2 for two RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE RealVector_Method, ONLY: OPERATOR(.EQ.)
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj, obj2, empty

! Test 1: same size and same entries
BLOCK
  obj%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  obj2%val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL OK(obj .EQ. obj2, ".EQ.: equal entries")
  CALL OK(obj2 .EQ. obj, ".EQ.: equal entries, swapped")
END BLOCK

! Test 2: a vector is equal to itself
BLOCK
  CALL OK(obj .EQ. obj, ".EQ.: obj equal to itself")
END BLOCK

! Test 3: one entry differs
BLOCK
  obj2%val = [1.0_DFP, 2.0_DFP, 4.0_DFP]
  CALL OK(.NOT. (obj .EQ. obj2), ".EQ.: one entry differs")
END BLOCK

! Test 4: different sizes, common entries equal
BLOCK
  obj2%val = [1.0_DFP, 2.0_DFP]
  CALL OK(.NOT. (obj .EQ. obj2), ".EQ.: different sizes")
  CALL OK(.NOT. (obj2 .EQ. obj), ".EQ.: different sizes, swapped")
END BLOCK

! Test 5: one vector is not allocated
BLOCK
  CALL OK(.NOT. (empty .EQ. obj), ".EQ.: obj not allocated")
  CALL OK(.NOT. (obj .EQ. empty), ".EQ.: obj2 not allocated")
END BLOCK

! Test 6: both vectors not allocated give .FALSE.
BLOCK
  TYPE(RealVector_) :: empty2
  CALL OK(.NOT. (empty .EQ. empty2), ".EQ.: both not allocated")
END BLOCK

! Test 7: both vectors allocated with size zero give .TRUE.
BLOCK
  TYPE(RealVector_) :: zero1, zero2
  ALLOCATE (zero1%val(0), zero2%val(0))
  CALL OK(zero1 .EQ. zero2, ".EQ.: both of size zero")
  DEALLOCATE (zero1%val, zero2%val)
END BLOCK

! Test 8: difference below the absolute tolerance counts as equal
BLOCK
  obj%val = [0.0_DFP, 1.0_DFP]
  obj2%val = [1.0E-20_DFP, 1.0_DFP]
  CALL OK(obj .EQ. obj2, ".EQ.: difference 1.0E-20 is equal")
END BLOCK

! Test 9: the tolerance is absolute, not relative to the entries
BLOCK
  obj%val = [1.0E+6_DFP]
  obj2%val = [1.0E+6_DFP + 1.0E-6_DFP]
  CALL OK(.NOT. (obj .EQ. obj2), ".EQ.: 1.0E+6 and 1.0E+6 + 1.0E-6")
END BLOCK

DEALLOCATE (obj%val, obj2%val)

END PROGRAM main
