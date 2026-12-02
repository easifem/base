!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing optval_c_int with and without the option

PROGRAM main
USE CInterface, ONLY: optval_c_int
USE ISO_C_BINDING, ONLY: C_INT
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: without option the default is returned
CALL OK(optval_c_int(3_C_INT) .EQ. 3_C_INT, "optval_c_int: default")

! Test 2: a present option is returned
CALL OK(optval_c_int(3_C_INT, -4_C_INT) .EQ. -4_C_INT, &
        "optval_c_int: option")

! Test 3: the option can be an absent optional argument
CALL OK(Forward() .EQ. 3_C_INT, "optval_c_int: absent argument")
CALL OK(Forward(5_C_INT) .EQ. 5_C_INT, "optval_c_int: present argument")

CONTAINS

! Forwards an optional argument
FUNCTION Forward(option) RESULT(ans)
  INTEGER(C_INT), OPTIONAL, INTENT(IN) :: option
  !! optional value
  INTEGER(C_INT) :: ans
  !! option if present, otherwise 3
  ans = optval_c_int(3_C_INT, option)
END FUNCTION Forward

END PROGRAM main
