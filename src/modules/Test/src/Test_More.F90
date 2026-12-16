! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! https://www.easifem.com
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
! along with this program.  If not, see <https://www.gnu.org/licenses/>

!> author: Dennis Decker Jensen
! date: 2026-12-16
! summary: Skipped tests, and `is` for strings and logical values
!
! This module adds [[skip]], and extends the generic [[is]] of `Test_Is`.
! Programs should use [[Test_Method]], not this module.
!
! The module comes from fortran-testanything by Dennis Decker Jensen.
! Its licence is in `LICENSE.txt`, next to this file.
! See https://github.com/dennisdjensen/fortran-testanything

MODULE Test_More
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Base, ONLY: GetPrettySkip
USE Test_Base, ONLY: IsPretty
USE Test_Base, ONLY: WriteComparison
USE Test_Base, ONLY: WriteLine
USE Test_Base, ONLY: test_unit
USE Test_Base, ONLY: tests
USE Test_Is, ONLY: is
USE Test_Planning, ONLY: bail_out
IMPLICIT NONE

PRIVATE

PUBLIC :: is
PUBLIC :: skip

!----------------------------------------------------------------------------
!                                                                       skip
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
! date: 2026-11-25
! summary: Writes skipped tests as passed
!
! Writes one or more test lines that count as passed and carry the
! directive `# SKIP`.
! Use it for tests that cannot run on the current system.
!
! The generic has four forms.
!
! - `skip()` skips one test.
! - `skip(msg)` skips one test and gives the reason `msg`.
! - `skip(howmany)` skips `howmany` tests.
! - `skip(msg, howmany)` skips `howmany` tests with reason `msg`.
!
! Each skipped test adds one to the test counter `tests`.
! The line is `ok N # SKIP: msg`, or `ok N # SKIP` if `msg` is empty.
! The reason can have any length; it is written in full.
! On a terminal the line is grey and starts with a dash.
!
! @note
! If `howmany` is zero or negative, it calls [[bail_out]].
! @endnote
!
! Changes:
!   - 2026-12-16: grey line on a terminal
!
! Examples
!
! - [test 1](|base|Test/examples/skip_test_1.F90)
! - [test 2](|base|Test/examples/skip_test_2.F90)
!   a long reason
! - [test 3](|base|Test/examples/skip_test_3.F90)
!   lines on a terminal
!
! See also: [[skip_all]]

INTERFACE skip
  MODULE PROCEDURE obj_Skip1, obj_Skip2, obj_Skip3, obj_Skip4
END INTERFACE skip

!----------------------------------------------------------------------------
!                                                                         is
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
! date: 2026-11-25
! summary: Tests that two values are equal
!
! Compares `got` with `expected` and writes one test line.
! The test passes if the two values are equal.
! The generic accepts character strings, logical values and integers
! of kind 8, 16, 32 and 64 bits.
!
! If the test fails, it also writes the test name, `got` and `expected`
! as diagnostic lines.
! For strings, the comparison ignores trailing blanks.
! Strings of any length are accepted.
!
! Examples
!
! - [test 1](|base|Test/examples/is_test_1.F90)
! - [test 2](|base|Test/examples/is_test_2.F90)
!
! See also: [[isabs]], [[isrel]], [[isnear]]

INTERFACE is
  MODULE PROCEDURE obj_Is5, obj_Is6
END INTERFACE is

CONTAINS

!----------------------------------------------------------------------------
!                                                                  obj_Skip1
!----------------------------------------------------------------------------

SUBROUTINE obj_Skip1()
  CALL obj_Skip4(msg="", howmany=1_I4B)
END SUBROUTINE obj_Skip1

!----------------------------------------------------------------------------
!                                                                  obj_Skip2
!----------------------------------------------------------------------------

SUBROUTINE obj_Skip2(msg)
  CHARACTER(*), INTENT(IN) :: msg
  !! reason for skipping

  CALL obj_Skip4(msg=msg, howmany=1_I4B)
END SUBROUTINE obj_Skip2

!----------------------------------------------------------------------------
!                                                                  obj_Skip3
!----------------------------------------------------------------------------

SUBROUTINE obj_Skip3(howmany)
  INTEGER(I4B), INTENT(IN) :: howmany
  !! number of tests to skip; must be positive

  CALL obj_Skip4(msg="", howmany=howmany)
END SUBROUTINE obj_Skip3

!----------------------------------------------------------------------------
!                                                                  obj_Skip4
!----------------------------------------------------------------------------

SUBROUTINE obj_Skip4(msg, howmany)
  CHARACTER(*), INTENT(IN) :: msg
  !! reason for skipping; can be empty
  INTEGER(I4B), INTENT(IN) :: howmany
  !! number of tests to skip; must be positive

  CHARACTER(:), ALLOCATABLE :: skipmsg
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isColored

  IF (howmany .LE. 0) THEN
    CALL bail_out("Skipped non-positive number of tests")
  END IF

  IF (msg .EQ. "") THEN
    skipmsg = "# SKIP"
  ELSE
    skipmsg = "# SKIP: "//TRIM(msg)
  END IF

  isColored = IsPretty(test_unit)

  DO ii = 1, howmany
    tests = tests + 1

    IF (isColored) THEN
      CALL WriteLine(test_unit, GetPrettySkip(number=tests, reason=msg))
    ELSE
      CALL WriteLine(test_unit, "ok "//ToString(tests, "I0")//" "//skipmsg)
    END IF
  END DO
END SUBROUTINE obj_Skip4

!----------------------------------------------------------------------------
!                                                                    obj_Is5
!----------------------------------------------------------------------------

SUBROUTINE obj_Is5(got, expected, msg)
  CHARACTER(*), INTENT(IN) :: got
  !! value produced by the code under test
  CHARACTER(*), INTENT(IN) :: expected
  !! value the test expects
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! test name; default is no name

  ! Quotes show the blanks at the end of a string
  CALL WriteComparison(good=got .EQ. expected, got='"'//got//'"', &
                       expected='"'//expected//'"', msg=msg)
END SUBROUTINE obj_Is5

!----------------------------------------------------------------------------
!                                                                    obj_Is6
!----------------------------------------------------------------------------

SUBROUTINE obj_Is6(got, expected, msg)
  LOGICAL(LGT), INTENT(IN) :: got
  !! value produced by the code under test
  LOGICAL(LGT), INTENT(IN) :: expected
  !! value the test expects
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! test name; default is no name

  CHARACTER(1) :: gotText, expectedText

  WRITE (gotText, '(L1)') got
  WRITE (expectedText, '(L1)') expected

  CALL WriteComparison(good=got .EQV. expected, got=gotText, &
                       expected=expectedText, msg=msg)
END SUBROUTINE obj_Is6

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Test_More
