! Body of the integer versions of the generic `is`.
! Test_Is.F90 includes this file once for each kind, and defines
!
! - IS_KIND: kind of the integers
! - IS_NAME: name of the procedure

SUBROUTINE IS_NAME(got, expected, msg)
  INTEGER(kind=IS_KIND), INTENT(in) :: got, expected
  !! `got` is the value produced by the code under test.
  !! `expected` is the value the test expects.
  CHARACTER(len=*), INTENT(in), OPTIONAL :: msg
  !! test name; default is no name
  CHARACTER(len=:), ALLOCATABLE :: testmsg, idmsg
  CHARACTER(len=120) gotmsg, expectedmsg
  LOGICAL good

  IF (PRESENT(msg)) THEN
    ALLOCATE (CHARACTER(len=LEN_TRIM(msg) + 20) :: testmsg, idmsg)
    WRITE (unit=idmsg, fmt='(A,A,A)') 'Failed test: "', TRIM(msg), '"'
    testmsg = TRIM(msg)
  ELSE
    ALLOCATE (CHARACTER(len=30) :: testmsg, idmsg)
    WRITE (unit=idmsg, fmt='(A,I0)') 'Failed test no. ', tests + 1
    testmsg = ""
  END IF
  WRITE (unit=gotmsg, fmt='(A,I0)') '     got: ', got
  WRITE (unit=expectedmsg, fmt='(A,I0)') 'expected: ', expected

  good = got == expected
  CALL testline(good, testmsg, idmsg, gotmsg, expectedmsg)
END SUBROUTINE IS_NAME
