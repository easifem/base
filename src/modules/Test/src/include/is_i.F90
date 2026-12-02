! Template parameter: wp (working precision)
! Template free identifiers: testline, tests

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Tests that two integers are equal
!
! Compares `got` with `expected` and writes one test line.
! The test passes if the two integers are equal.
! If it fails, it also writes the test name, `got` and `expected`
! as diagnostic lines.
!
! The generic accepts integers of 8, 16, 32 and 64 bits.
!
! Examples
!
! - [test 1](|base|Test/examples/is_test_1.F90)
!
! See also: [[isabs]], [[isnear]]

SUBROUTINE is(got, expected, msg)
  INTEGER(kind=wp), INTENT(in) :: got, expected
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
END
