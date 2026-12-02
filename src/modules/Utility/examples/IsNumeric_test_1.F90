!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing isNumeric

PROGRAM main
USE ApproxUtility, ONLY: isNumeric
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: strings of digits are numeric
BLOCK
  CALL OK(isNumeric("7"), "isNumeric: one digit")
  CALL OK(isNumeric("0123456789"), "isNumeric: all digits")
END BLOCK

! Test 2: strings with letters are not numeric
BLOCK
  CALL OK(.NOT. isNumeric("abc"), "isNumeric: letters")
  CALL OK(.NOT. isNumeric("a12"), "isNumeric: letter at the start")
  CALL OK(.NOT. isNumeric("1a2"), "isNumeric: letter in the middle")
  CALL OK(.NOT. isNumeric("12a"), "isNumeric: letter at the end")
END BLOCK

! Test 3: an empty string is not numeric
BLOCK
  CALL OK(.NOT. isNumeric(""), "isNumeric: empty string")
END BLOCK

! Test 4: the characters next to the digits in ASCII are not numeric
BLOCK
  CALL OK(.NOT. isNumeric("/"), "isNumeric: character before 0")
  CALL OK(.NOT. isNumeric(":"), "isNumeric: character after 9")
END BLOCK

END PROGRAM main
