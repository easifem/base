! Bodies of the generics `isabs`, `isrel` and `isnear`.
! Test_Is.F90 includes this file once for each kind, and defines
!
! - IS_KIND: kind of the reals
! - ISABS_NAME, ISREL_NAME, ISNEAR_NAME: names of the procedures

! allow(C001, C092)
SUBROUTINE ISABS_NAME(got, expected, eps, msg)
  REAL(IS_KIND), INTENT(IN) :: got
  !! value produced by the code under test
  REAL(IS_KIND), INTENT(IN) :: expected
  !! value the test expects
  REAL(IS_KIND), OPTIONAL, INTENT(IN) :: eps
  !! absolute tolerance; default is `EPSILON(got)`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! test name; default is no name

  CHARACTER(120) :: gotText, expectedText
  REAL(IS_KIND) :: tolerance
  LOGICAL(LGT) :: good

  tolerance = EPSILON(got)
  IF (PRESENT(eps)) THEN
    tolerance = eps
  END IF

  ! .LE. lets equal values pass when the tolerance is zero
  good = ABS(got - expected) .LE. tolerance

  WRITE (gotText, '(G0)') got
  WRITE (expectedText, '(G0)') expected

  CALL WriteComparison(good=good, got=TRIM(gotText), &
                       expected=TRIM(expectedText), msg=msg)
END SUBROUTINE ISABS_NAME

!----------------------------------------------------------------------------
!                                                                      isrel
!----------------------------------------------------------------------------

! allow(C001, C092)
SUBROUTINE ISREL_NAME(got, expected, eps, msg)
  REAL(IS_KIND), INTENT(IN) :: got
  !! value produced by the code under test
  REAL(IS_KIND), INTENT(IN) :: expected
  !! value the test expects
  REAL(IS_KIND), OPTIONAL, INTENT(IN) :: eps
  !! relative tolerance; default is `EPSILON(got)`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! test name; default is no name

  REAL(IS_KIND) :: tolerance

  tolerance = EPSILON(got)
  IF (PRESENT(eps)) THEN
    tolerance = eps
  END IF

  ! The sum comes first, as the order can change the last digit
  tolerance = (ABS(got) + ABS(expected)) * tolerance

  CALL isabs(got=got, expected=expected, eps=tolerance, msg=msg)
END SUBROUTINE ISREL_NAME

!----------------------------------------------------------------------------
!                                                                     isnear
!----------------------------------------------------------------------------

! allow(C001, C092)
SUBROUTINE ISNEAR_NAME(got, expected, eps, msg)
  REAL(IS_KIND), INTENT(IN) :: got
  !! value produced by the code under test
  REAL(IS_KIND), INTENT(IN) :: expected
  !! value the test expects
  REAL(IS_KIND), OPTIONAL, INTENT(IN) :: eps
  !! tolerance of the ratio; default is `EPSILON(got)`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! test name; default is no name

  CHARACTER(120) :: gotText, expectedText
  REAL(IS_KIND) :: tolerance
  LOGICAL(LGT) :: good

  tolerance = EPSILON(got)
  IF (PRESENT(eps)) THEN
    tolerance = eps
  END IF

  ! Same as ABS(got / expected - 1) .LE. tolerance, but it does not divide
  ! by zero if expected is zero
  good = ABS(got - expected) .LE. (tolerance * ABS(expected))

  WRITE (gotText, '(G0)') got
  WRITE (expectedText, '(G0)') expected

  CALL WriteComparison(good=good, got=TRIM(gotText), &
                       expected=TRIM(expectedText), msg=msg)
END SUBROUTINE ISNEAR_NAME
