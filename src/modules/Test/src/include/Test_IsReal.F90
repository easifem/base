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
  REAL(IS_KIND) :: tolerance, diff
  LOGICAL(LGT) :: good

  tolerance = EPSILON(got)
  IF (PRESENT(eps)) THEN
    tolerance = eps
  END IF

  ! Equal values come first: the difference of two infinities is NaN
  good = got .EQ. expected
  IF (.NOT. good) THEN
    ! An infinite difference fails, also if the tolerance is infinite
    diff = ABS(got - expected)
    good = (diff .LE. tolerance) .AND. (diff .LE. HUGE(diff))
  END IF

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

  CHARACTER(120) :: gotText, expectedText
  REAL(IS_KIND) :: tolerance, diff, scale
  LOGICAL(LGT) :: good

  tolerance = EPSILON(got)
  IF (PRESENT(eps)) THEN
    tolerance = eps
  END IF

  ! Equal values come first: the difference of two infinities is NaN
  good = got .EQ. expected
  IF (.NOT. good) THEN
    ! Half of both values gives the same result, but the sum does not
    ! overflow. Small values stay as they are: half of a very small value
    ! is not exact.
    scale = REAL(1.0, IS_KIND)
    IF (MAX(ABS(got), ABS(expected)) .GT. REAL(1.0, IS_KIND)) THEN
      scale = REAL(0.5, IS_KIND)
    END IF

    tolerance = (ABS(scale * got) + ABS(scale * expected)) * tolerance

    ! An infinite difference fails, also if the tolerance is infinite
    diff = ABS(scale * got - scale * expected)
    good = (diff .LE. tolerance) .AND. (diff .LE. HUGE(diff))
  END IF

  WRITE (gotText, '(G0)') got
  WRITE (expectedText, '(G0)') expected

  CALL WriteComparison(good=good, got=TRIM(gotText), &
                       expected=TRIM(expectedText), msg=msg)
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
  REAL(IS_KIND) :: tolerance, diff, scale
  LOGICAL(LGT) :: good

  tolerance = EPSILON(got)
  IF (PRESENT(eps)) THEN
    tolerance = eps
  END IF

  ! Equal values come first: the difference of two infinities is NaN
  good = got .EQ. expected
  IF (.NOT. good) THEN
    ! Half of both values gives the same result, but the difference does
    ! not overflow. Small values stay as they are: half of a very small
    ! value is not exact.
    scale = REAL(1.0, IS_KIND)
    IF (MAX(ABS(got), ABS(expected)) .GT. REAL(1.0, IS_KIND)) THEN
      scale = REAL(0.5, IS_KIND)
    END IF

    ! Same as ABS(got / expected - 1) .LE. tolerance, but it does not
    ! divide by zero if expected is zero
    tolerance = tolerance * ABS(scale * expected)

    ! An infinite difference fails, also if the tolerance is infinite
    diff = ABS(scale * got - scale * expected)
    good = (diff .LE. tolerance) .AND. (diff .LE. HUGE(diff))
  END IF

  WRITE (gotText, '(G0)') got
  WRITE (expectedText, '(G0)') expected

  CALL WriteComparison(good=good, got=TRIM(gotText), &
                       expected=TRIM(expectedText), msg=msg)
END SUBROUTINE ISNEAR_NAME
