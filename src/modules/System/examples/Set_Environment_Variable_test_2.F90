!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: Set_Environment_Variable keeps trailing blanks of the value
!
! Regression test for issue #1048: Str2_Carr stopped at LEN_TRIM, so
! the value "x  " was stored as "x".

PROGRAM main
USE SystemEnvironment_Method, ONLY: Set_Environment_Variable
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER :: ierr, length, stat

! Test 1: the value keeps its two trailing blanks
CALL Set_Environment_Variable("EASIFEM_TEST_BLANKS", "x  ", ierr)
CALL GET_ENVIRONMENT_VARIABLE("EASIFEM_TEST_BLANKS", length=length, &
                              status=stat)
CALL OK(ierr .EQ. 0 .AND. stat .EQ. 0 .AND. length .EQ. 3, &
        "Set_Environment_Variable: trailing blanks are kept")

! Test 2: TRIM drops the blanks
CALL Set_Environment_Variable("EASIFEM_TEST_BLANKS", TRIM("x  "), ierr)
CALL GET_ENVIRONMENT_VARIABLE("EASIFEM_TEST_BLANKS", length=length, &
                              status=stat)
CALL OK(ierr .EQ. 0 .AND. stat .EQ. 0 .AND. length .EQ. 1, &
        "Set_Environment_Variable: TRIM drops the blanks")
END PROGRAM main
