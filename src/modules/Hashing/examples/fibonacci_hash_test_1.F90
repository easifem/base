!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing fibonacci_hash with exact values
!
! The hash is the top `nbits` bits of `key * z'9E3779B9'`, modulo 2**32.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE Hashing32, ONLY: fibonacci_hash
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: key 1 gives the top bits of the multiplier
BLOCK
  CALL OK(fibonacci_hash(1_INT32, 8) .EQ. 158, &
          "fibonacci_hash: key 1, 8 bits")
  CALL OK(fibonacci_hash(1_INT32, 4) .EQ. 9, &
          "fibonacci_hash: key 1, 4 bits")
  CALL OK(fibonacci_hash(1_INT32, 16) .EQ. 40503, &
          "fibonacci_hash: key 1, 16 bits")
END BLOCK

! Test 2: 2 * z'9E3779B9' is z'3C6EF372', and -z'9E3779B9' is z'61C88647'
BLOCK
  CALL OK(fibonacci_hash(2_INT32, 8) .EQ. 60, &
          "fibonacci_hash: key 2, 8 bits")
  CALL OK(fibonacci_hash(-1_INT32, 8) .EQ. 97, &
          "fibonacci_hash: key -1, 8 bits")
END BLOCK

! Test 3: zero key and zero bits
BLOCK
  CALL OK(fibonacci_hash(0_INT32, 8) .EQ. 0, "fibonacci_hash: key 0")
  CALL OK(fibonacci_hash(1_INT32, 0) .EQ. 0, "fibonacci_hash: 0 bits")
END BLOCK

! Test 4: the hash is between 0 and 2**nbits - 1
BLOCK
  INTEGER(INT32) :: keys(201), hashes(201)
  INTEGER(I4B) :: ii
  keys = [(INT(ii * 7919, INT32), ii=-100, 100)]
  hashes = fibonacci_hash(keys, 10)
  CALL OK(ALL(hashes .GE. 0 .AND. hashes .LE. 1023), &
          "fibonacci_hash: 10 bits, range of the hash")
END BLOCK

! Test 5: elemental use
BLOCK
  CALL OK(ALL(fibonacci_hash([0_INT32, 1_INT32, 2_INT32], 8) &
              .EQ. [0, 158, 60]), "fibonacci_hash: elemental")
END BLOCK

END PROGRAM main
