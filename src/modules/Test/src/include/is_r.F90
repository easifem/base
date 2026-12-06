! Template parameter: wp (working precision)
! Template free identifiers: testline, tests

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Tests two reals with an absolute tolerance
!
! Compares `got` with `expected` and writes one test line.
! The test passes if `ABS(got - expected) <= eps`.
! Equal values always pass, also if `eps` is zero.
! If it fails, it also writes the test name, `got` and `expected`
! as diagnostic lines.
!
! The generic accepts reals of 32 and 64 bits. It also accepts reals of
! 128 bits if the library has `USE_Real128`.
!
! Examples
!
! - [test 1](|base|Test/examples/isabs_test_1.F90)
! - [test 2](|base|Test/examples/isabs_test_2.F90)
!
! See also: [[isrel]], [[isnear]], [[is]]

SUBROUTINE isabs(got, expected, eps, msg)
  REAL(kind=wp), INTENT(in) :: got, expected
  !! `got` is the value produced by the code under test.
  !! `expected` is the value the test expects.
  CHARACTER(len=*), INTENT(in), OPTIONAL :: msg
  !! test name; default is no name
  REAL(kind=wp), INTENT(in), OPTIONAL :: eps
  !! absolute tolerance; default is `EPSILON(got)`
  CHARACTER(len=:), ALLOCATABLE :: testmsg, idmsg
  CHARACTER(len=120) gotmsg, expectedmsg
  REAL(kind=wp) tolerance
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
  WRITE (unit=gotmsg, fmt='(A,G0)') '     got: ', got
  WRITE (unit=expectedmsg, fmt='(A,G0)') 'expected: ', expected

  IF (PRESENT(eps)) THEN
    tolerance = eps
  ELSE
    tolerance = EPSILON(got)
  END IF
  ! Use <= so that equal values pass even if the tolerance is zero
  good = ABS(got - expected) <= tolerance
  CALL testline(good, testmsg, idmsg, gotmsg, expectedmsg)
END

!----------------------------------------------------------------------------
!                                                                      IsRel
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Tests two reals with a relative tolerance
!
! Compares `got` with `expected` and writes one test line.
! The test passes if
! `ABS(got - expected) <= eps * (ABS(got) + ABS(expected))`.
! Equal values always pass, also if both are zero.
! If it fails, it also writes the test name, `got` and `expected`
! as diagnostic lines.
!
! Examples
!
! - [test 1](|base|Test/examples/isrel_test_1.F90)
! - [test 2](|base|Test/examples/isrel_test_2.F90)
!
! See also: [[isabs]], [[isnear]]

SUBROUTINE isrel(got, expected, eps, msg)
  REAL(kind=wp), INTENT(in) :: got, expected
  !! `got` is the value produced by the code under test.
  !! `expected` is the value the test expects.
  CHARACTER(len=*), INTENT(in), OPTIONAL :: msg
  !! test name; default is no name
  REAL(kind=wp), INTENT(in), OPTIONAL :: eps
  !! relative tolerance; default is `EPSILON(got)`
  REAL(kind=wp) tolerance

  ! eps = (abs(a) + abs(b)) * 0.5e-10_wp
  ! Relative accuracy within the 10 most significant digits
  tolerance = (ABS(got) + ABS(expected))
  IF (PRESENT(eps)) THEN
    tolerance = tolerance * eps
  ELSE
    tolerance = tolerance * EPSILON(got)
  END IF
  CALL isabs(got, expected, tolerance, msg)
END

!----------------------------------------------------------------------------
!                                                                     IsNear
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Tests that the ratio of two reals is close to one
!
! Compares `got` with `expected` and writes one test line.
! The test passes if `ABS(got - expected) <= eps * ABS(expected)`.
! For a nonzero `expected` this is `ABS(got / expected - 1) <= eps`.
! If `expected` is zero, the test passes only if `got` is zero.
! If it fails, it also writes the test name, `got` and `expected`
! as diagnostic lines.
!
! Examples
!
! - [test 1](|base|Test/examples/isnear_test_1.F90)
! - [test 2](|base|Test/examples/isnear_test_2.F90)
!
! See also: [[isabs]], [[isrel]]

SUBROUTINE isnear(got, expected, eps, msg)
  REAL(kind=wp), INTENT(in) :: got, expected
  !! `got` is the value produced by the code under test.
  !! `expected` is the value the test expects.
  CHARACTER(len=*), INTENT(in), OPTIONAL :: msg
  !! test name; default is no name
  REAL(kind=wp), INTENT(in), OPTIONAL :: eps
  !! tolerance of the ratio; default is `EPSILON(got)`
  CHARACTER(len=:), ALLOCATABLE :: testmsg, idmsg
  CHARACTER(len=120) gotmsg, expectedmsg
  REAL(kind=wp) tolerance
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
  WRITE (unit=gotmsg, fmt='(A,G0)') '     got: ', got
  WRITE (unit=expectedmsg, fmt='(A,G0)') 'expected: ', expected

  IF (PRESENT(eps)) THEN
    tolerance = eps
  ELSE
    tolerance = EPSILON(got) ! minimun eps for which 1 + eps /= 1
  END IF
  ! Same as ABS(got / expected - 1) <= tolerance, without the division,
  ! so expected = 0 does not divide by zero
  good = ABS(got - expected) <= tolerance * ABS(expected)
  CALL testline(good, testmsg, idmsg, gotmsg, expectedmsg)
END
