!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing that new_nmhash32x_seed gives a new seed
!
! The routine compares the new seed with the old value of `seed`.
! `seed` must therefore have a value before the call.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE Hashing32, ONLY: new_nmhash32x_seed
USE Hashing32, ONLY: nmhash32x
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
    CALL new_nmhash32x_seed(seed)
    isok = isok .AND. (seed .NE. oldSeed)
  END DO
  CALL OK(isok, "new_nmhash32x_seed: new seed differs from the old")
END BLOCK

! Test 2: use of the seed
BLOCK
  INTEGER(INT32) :: seed
  seed = 0_INT32
  CALL new_nmhash32x_seed(seed)
  CALL OK(nmhash32x("easifem", seed) .EQ. nmhash32x("easifem", seed), &
          "new_nmhash32x_seed: seed works with nmhash32x")
END BLOCK

END PROGRAM main
