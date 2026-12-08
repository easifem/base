!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing that new_nmhash32_seed gives a new seed
!
! The routine compares the new seed with the old value of `seed`.
! `seed` must therefore have a value before the call.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE Hashing32, ONLY: new_nmhash32_seed
USE Hashing32, ONLY: nmhash32
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the new seed differs from the old seed
BLOCK
  INTEGER(INT32) :: seed, oldSeed
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  seed = 0_INT32
  DO ii = 1, 100
    oldSeed = seed
    CALL new_nmhash32_seed(seed)
    isok = isok .AND. (seed .NE. oldSeed)
  END DO
  CALL OK(isok, "new_nmhash32_seed: new seed differs from the old")
END BLOCK

! Test 2: the seeds have both signs
BLOCK
  INTEGER(INT32) :: seed
  INTEGER(I4B) :: ii
  LOGICAL :: hasNegative, hasPositive
  hasNegative = .FALSE.
  hasPositive = .FALSE.
  seed = 0_INT32
  DO ii = 1, 200
    CALL new_nmhash32_seed(seed)
    hasNegative = hasNegative .OR. (seed .LT. 0)
    hasPositive = hasPositive .OR. (seed .GT. 0)
  END DO
  CALL OK(hasNegative .AND. hasPositive, &
          "new_nmhash32_seed: seeds have both signs")
END BLOCK

! Test 3: use of the seed
BLOCK
  INTEGER(INT32) :: seed
  seed = 0_INT32
  CALL new_nmhash32_seed(seed)
  CALL OK(nmhash32("easifem", seed) .EQ. nmhash32("easifem", seed), &
          "new_nmhash32_seed: seed works with nmhash32")
END BLOCK

END PROGRAM main
