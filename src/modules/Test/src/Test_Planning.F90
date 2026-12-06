! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

MODULE Test_Planning
USE test_base, ONLY: test_unit, tests
IMPLICIT NONE

PRIVATE

PUBLIC :: bail_out
PUBLIC :: plan
PUBLIC :: done_testing
PUBLIC :: skip_all

INTEGER, PRIVATE :: planned = 0

CONTAINS

!----------------------------------------------------------------------------
!                                                                   bail_out
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Writes `Bail out!` and stops the program
!
! Writes the line `Bail out!` to `test_unit` and stops the program.
! If `msg` is present, the line continues with a space and `msg`.
! A TAP reader treats this line as an abort of the whole test run.
! The program stops with `ERROR STOP 1`, so the exit status is not zero.
!
! Examples
!
! - [test 1](|base|Test/examples/bail_out_test_1.F90)
! - [test 2](|base|Test/examples/bail_out_test_2.F90)
!
! See also: [[plan]], [[skip_all]]

SUBROUTINE bail_out(msg)
  CHARACTER(*), INTENT(in), OPTIONAL :: msg
  !! reason for stopping; default is no reason

  IF (PRESENT(msg)) THEN
    WRITE (test_unit, '("Bail out! ",A)') msg
  ELSE
    WRITE (test_unit, '("Bail out!")')
  END IF
  ! A non-zero exit status tells scripts that the run failed
  ERROR STOP 1
END SUBROUTINE bail_out

!----------------------------------------------------------------------------
!                                                                       plan
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Writes the test plan line `1..tests`
!
! Declares how many tests the program will run.
! The behaviour depends on `tests`.
!
! - If `tests` is positive, it writes the line `1..tests`.
! - If `tests` is zero, it writes `1..0` and stops the program.
! - If `tests` is negative, it calls [[bail_out]].
!
! @note
! A program can have only one plan. A second call with a positive
! `tests` calls [[bail_out]].
! @endnote
!
! Examples
!
! - [test 1](|base|Test/examples/plan_test_1.F90)
! - [test 2](|base|Test/examples/plan_test_2.F90)
!   zero, negative and second plan
!
! See also: [[done_testing]], [[bail_out]], [[skip_all]]

SUBROUTINE plan(tests)
  INTEGER, INTENT(IN) :: tests
  !! number of planned tests

  SELECT CASE (tests)
  CASE (:-1)
    CALL bail_out("A plan with a negative number of tests")

  CASE (0)
    WRITE (test_unit, '("1..0")')
    STOP ! The same as skip_all without a given reason

  CASE (1:)
    IF (planned > 0) &
      CALL bail_out("More than one plan in test output")

    planned = tests
    WRITE (test_unit, '("1..",I0)') planned
  END SELECT
END SUBROUTINE plan

!----------------------------------------------------------------------------
!                                                               done_testing
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Writes the test plan line at the end of the output
!
! Writes the plan line after the tests have run.
!
! - If `howmany` is present, it calls [[plan]] with `howmany`.
! - Otherwise, if no plan exists yet, it plans the number of tests run
!   so far. If no test ran, it calls [[bail_out]] with
!   `No tests run`, so the exit status is not zero.
! - Otherwise, it does nothing.
!
! @note
! If a plan was already written, `done_testing(howmany)` is a second
! plan and calls [[bail_out]].
! @endnote
!
! @note
! To skip all tests on purpose, call [[skip_all]] or `plan(0)`.
! @endnote
!
! Examples
!
! - [test 1](|base|Test/examples/done_testing_test_1.F90)
! - [test 2](|base|Test/examples/done_testing_test_2.F90)
!   with `howmany`
! - [test 3](|base|Test/examples/done_testing_test_3.F90)
!   no tests run
!
! See also: [[plan]]

SUBROUTINE done_testing(howmany)
  INTEGER, INTENT(in), OPTIONAL :: howmany
  !! planned number of tests; default is the number of tests run

  ! Put plan at the end of test output
  IF (PRESENT(howmany)) THEN
    CALL plan(howmany)
  ELSE IF (planned == 0) THEN
    ! A run without tests is an error, not a skipped run
    IF (tests == 0) CALL bail_out("No tests run")
    CALL plan(tests)
  END IF
  ! If planned > 0 and howmany is absent, we already have a plan
END SUBROUTINE done_testing

!----------------------------------------------------------------------------
!                                                                   skip_all
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Skips the whole test program
!
! Writes the line `1..0 # Skipped: msg` and stops the program.
! If `msg` is absent, the line is `1..0 # Skipped all`.
!
! Examples
!
! - [test 1](|base|Test/examples/bail_out_test_1.F90)
!
! See also: [[plan]], [[bail_out]]

SUBROUTINE skip_all(msg)
  CHARACTER(*), INTENT(in), OPTIONAL :: msg
  !! reason for skipping; default is no reason
  IF (PRESENT(msg)) THEN
    WRITE (test_unit, '("1..0 # Skipped: ",A)') msg
  ELSE
    WRITE (test_unit, '("1..0 # Skipped all")')
  END IF
  STOP
END SUBROUTINE skip_all

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Test_Planning
