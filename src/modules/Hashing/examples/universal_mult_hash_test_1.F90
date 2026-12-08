!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing universal_mult_hash with exact values
!
! The hash is the top `nbits` bits of `key * seed`, modulo 2**32.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE Hashing32, ONLY: fibonacci_hash
USE Hashing32, ONLY: odd_random_integer
USE Hashing32, ONLY: universal_mult_hash
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a seed of 1 gives the top bits of the key
BLOCK
  CALL OK(universal_mult_hash(2_INT32**30, 1_INT32, 2) .EQ. 1, &
          "universal_mult_hash: seed 1, 2 bits")
  CALL OK(universal_mult_hash(3_INT32 * 2_INT32**24, 1_INT32, 8) .EQ. 3, &
          "universal_mult_hash: seed 1, 8 bits")
  CALL OK(universal_mult_hash(-1_INT32, 1_INT32, 8) .EQ. 255, &
          "universal_mult_hash: key -1, 8 bits")
END BLOCK

! Test 2: zero key and zero bits
BLOCK
  CALL OK(universal_mult_hash(0_INT32, 12345_INT32, 8) .EQ. 0, &
          "universal_mult_hash: key 0")
  CALL OK(universal_mult_hash(7_INT32, 12345_INT32, 0) .EQ. 0, &
          "universal_mult_hash: 0 bits")
END BLOCK

! Test 3: the Fibonacci multiplier as the seed gives fibonacci_hash
BLOCK
  INTEGER(INT32) :: seed, keys(101)
  INTEGER(I4B) :: ii
  seed = INT(INT(z'9E3779B9', INT64) - 2_INT64**32, INT32)
  keys = [(INT(ii * 7919, INT32), ii=-50, 50)]
  CALL OK(ALL(universal_mult_hash(keys, seed, 12) .EQ. &
              fibonacci_hash(keys, 12)), &
          "universal_mult_hash: equal to fibonacci_hash")
END BLOCK

! Test 4: the hash with a random odd seed is in the valid range
BLOCK
  INTEGER(INT32) :: seed, keys(101), hashes(101)
  INTEGER(I4B) :: ii
  CALL odd_random_integer(seed)
  keys = [(INT(ii, INT32), ii=1, 101)]
  hashes = universal_mult_hash(keys, seed, 10)
  CALL OK(ALL(hashes .GE. 0 .AND. hashes .LE. 1023), &
          "universal_mult_hash: 10 bits, range of the hash")
END BLOCK

END PROGRAM main
