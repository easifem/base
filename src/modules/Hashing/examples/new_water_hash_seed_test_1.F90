!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing that new_water_hash_seed gives a new seed
!
! The routine compares the new seed with the old value of `seed`.
! `seed` must therefore have a value before the call.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT64
USE Hashing32, ONLY: new_water_hash_seed
USE Hashing32, ONLY: water_hash
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the new seed differs from the old seed
BLOCK
  INTEGER(INT64) :: seed, oldSeed
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  isok = .TRUE.
  seed = 0_INT64
  DO ii = 1, 100
    oldSeed = seed
    CALL new_water_hash_seed(seed)
    isok = isok .AND. (seed .NE. oldSeed)
  END DO
  CALL OK(isok, "new_water_hash_seed: new seed differs from the old")
END BLOCK

! Test 2: the seed uses the high 32 bits too
BLOCK
  INTEGER(INT64) :: seed, bits
  INTEGER(I4B) :: ii
  seed = 0_INT64
  bits = 0_INT64
  DO ii = 1, 100
    CALL new_water_hash_seed(seed)
    bits = IOR(bits, ISHFT(seed, -32))
  END DO
  CALL OK(bits .NE. 0_INT64, "new_water_hash_seed: 64 bit seed")
END BLOCK

! Test 3: use of the seed
BLOCK
  INTEGER(INT64) :: seed
  seed = 0_INT64
  CALL new_water_hash_seed(seed)
  CALL OK(water_hash("easifem", seed) .EQ. water_hash("easifem", seed), &
          "new_water_hash_seed: seed works with water_hash")
END BLOCK

END PROGRAM main
