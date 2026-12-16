! Bodies of the generics `isabs`, `isrel` and `isnear`.
! Test_Is.F90 includes this file once for each kind, and defines
!
! - IS_KIND: kind of the reals
! - ISABS_NAME, ISREL_NAME, ISNEAR_NAME: names of the procedures

SUBROUTINE ISABS_NAME(got, expected, eps, msg)
  REAL(kind=IS_KIND), INTENT(in) :: got, expected
  !! `got` is the value produced by the code under test.
  !! `expected` is the value the test expects.
  CHARACTER(len=*), INTENT(in), OPTIONAL :: msg
  !! test name; default is no name
  REAL(kind=IS_KIND), INTENT(in), OPTIONAL :: eps
  !! absolute tolerance; default is `EPSILON(got)`
  CHARACTER(len=:), ALLOCATABLE :: testmsg, idmsg
  CHARACTER(len=120) gotmsg, expectedmsg
  REAL(kind=IS_KIND) tolerance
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
END SUBROUTINE ISABS_NAME

!----------------------------------------------------------------------------
!                                                                      IsRel
!----------------------------------------------------------------------------

SUBROUTINE ISREL_NAME(got, expected, eps, msg)
  REAL(kind=IS_KIND), INTENT(in) :: got, expected
  !! `got` is the value produced by the code under test.
  !! `expected` is the value the test expects.
  CHARACTER(len=*), INTENT(in), OPTIONAL :: msg
  !! test name; default is no name
  REAL(kind=IS_KIND), INTENT(in), OPTIONAL :: eps
  !! relative tolerance; default is `EPSILON(got)`
  REAL(kind=IS_KIND) tolerance

  ! eps = (abs(a) + abs(b)) * 0.5e-10_wp
  ! Relative accuracy within the 10 most significant digits
  tolerance = (ABS(got) + ABS(expected))
  IF (PRESENT(eps)) THEN
    tolerance = tolerance * eps
  ELSE
    tolerance = tolerance * EPSILON(got)
  END IF
  CALL isabs(got, expected, tolerance, msg)
END SUBROUTINE ISREL_NAME

!----------------------------------------------------------------------------
!                                                                     IsNear
!----------------------------------------------------------------------------

SUBROUTINE ISNEAR_NAME(got, expected, eps, msg)
  REAL(kind=IS_KIND), INTENT(in) :: got, expected
  !! `got` is the value produced by the code under test.
  !! `expected` is the value the test expects.
  CHARACTER(len=*), INTENT(in), OPTIONAL :: msg
  !! test name; default is no name
  REAL(kind=IS_KIND), INTENT(in), OPTIONAL :: eps
  !! tolerance of the ratio; default is `EPSILON(got)`
  CHARACTER(len=:), ALLOCATABLE :: testmsg, idmsg
  CHARACTER(len=120) gotmsg, expectedmsg
  REAL(kind=IS_KIND) tolerance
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
END SUBROUTINE ISNEAR_NAME
