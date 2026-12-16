! Body of the integer versions of the generic `is`.
! Test_Is.F90 includes this file once for each kind, and defines
!
! - IS_KIND: kind of the integers
! - IS_NAME: name of the procedure

! allow(C001, C092)
SUBROUTINE IS_NAME(got, expected, msg)
  INTEGER(IS_KIND), INTENT(IN) :: got
  !! value produced by the code under test
  INTEGER(IS_KIND), INTENT(IN) :: expected
  !! value the test expects
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! test name; default is no name

  CHARACTER(40) :: gotText, expectedText

  WRITE (gotText, '(I0)') got
  WRITE (expectedText, '(I0)') expected

  CALL WriteComparison(good=got .EQ. expected, got=TRIM(gotText), &
                       expected=TRIM(expectedText), msg=msg)
END SUBROUTINE IS_NAME
