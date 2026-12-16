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
! Reference: https://github.com/dennisdjensen/fortran-testanything

MODULE Test_Base
USE GlobalData, ONLY: OUTPUT_UNIT => stdout
USE GlobalData, ONLY: ERROR_UNIT => stderr
IMPLICIT NONE

PRIVATE

PUBLIC :: test_unit, diago_unit
PUBLIC :: tests
PUBLIC :: todo
PUBLIC :: todomsg
PUBLIC :: diago
PUBLIC :: note
PUBLIC :: testline
PUBLIC :: ok
PUBLIC :: PASS
PUBLIC :: fail

! Kept as variables instead of aliases,
! so that test output or diagonostic output can be redirected
INTEGER :: test_unit = OUTPUT_UNIT, diago_unit = ERROR_UNIT
INTEGER :: tests = 0, todos = 0
CHARACTER(:), ALLOCATABLE :: todomsg
! reason of the active todo mark; not allocated before the first
! call to todo or testline

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Marks the next tests as TODO
!
! Marks the next tests as expected to fail.
! A marked test line ends with `# TODO`, followed by the reason if given.
!
! The generic has four forms.
!
! - `todo()` marks the next test.
! - `todo(msg)` marks the next test and sets the reason `msg`.
! - `todo(howmany)` marks the next `howmany` tests.
! - `todo(msg, howmany)` marks the next `howmany` tests with reason `msg`.
!
! The last marked test clears the reason.
! The reason can have any length; it is written in full.
!
! @note
! A new call replaces the previous count and reason.
! @endnote
!
! Examples
!
! - [test 1](|base|Test/examples/todo_test_1.F90)
! - [test 2](|base|Test/examples/todo_test_2.F90)
!   a long reason
!
! See also: [[ok]], [[testline]]

INTERFACE todo
  MODULE PROCEDURE obj_Todo1, obj_Todo2, obj_Todo3, obj_Todo4
END INTERFACE todo

CONTAINS

!----------------------------------------------------------------------------
!                                                                      Diago
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Writes a diagnostic line to `diago_unit`
!
! Writes `# ` followed by `msg` to the diagnostic unit `diago_unit`.
! It removes the trailing spaces of `msg`.
!
! @note
! The default unit is `stderr` of `GlobalData`, the standard error.
! Set `diago_unit` to send the line somewhere else.
! @endnote
!
! Examples
!
! - [test 1](|base|Test/examples/note_test_1.F90)
!
! See also: [[note]]

SUBROUTINE diago(msg)
  CHARACTER(*), INTENT(in) :: msg
  !! diagnostic text
  WRITE (diago_unit, '("# ",A)') TRIM(msg) ! only trailing spaces
END SUBROUTINE diago

!----------------------------------------------------------------------------
!                                                                       Note
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Writes a comment line to `test_unit`
!
! Writes `# ` followed by `msg` to the test unit `test_unit`.
! The unit is standard output by default.
!
! Examples
!
! - [test 1](|base|Test/examples/note_test_1.F90)
!
! See also: [[diago]]

SUBROUTINE note(msg)
  CHARACTER(*), INTENT(in) :: msg
  !! comment text
  WRITE (test_unit, '("# ",A)') TRIM(msg)
END SUBROUTINE note

!----------------------------------------------------------------------------
!                                                                   testline
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Writes one numbered test result line
!
! Adds one to the test counter `tests` and writes a result line.
! The line is `ok N` if `ok` is true, and `not ok N` otherwise.
! `N` is the test number.
! If `msg` is not empty, the line continues with `- msg`.
!
! If a [[todo]] mark is active, the line ends with `# TODO` and the
! reason.
! The mark then counts down by one.
!
! If the test failed, it writes each non-empty `idmsg`, `gotmsg` and
! `expectedmsg` as a diagnostic line.
!
! Examples
!
! - [test 1](|base|Test/examples/testline_test_1.F90)
!
! See also: [[ok]], [[PASS]], [[fail]]

SUBROUTINE testline(ok, msg, idmsg, gotmsg, expectedmsg)
  LOGICAL, INTENT(IN) :: ok
  !! test result, true means the test passed
  CHARACTER(*), INTENT(IN) :: msg, idmsg, gotmsg, expectedmsg
  !! `msg` is the test name. `idmsg`, `gotmsg` and `expectedmsg` are the
  !! diagnostic lines of a failed test. Each one can be empty.

  tests = tests + 1
  IF (.NOT. ok) CALL WriteText("not ")
  WRITE (test_unit, '("ok ",I0)', advance="NO") tests

  IF (msg /= "" .OR. todos > 0) CALL WriteText(" - ")

  IF (msg /= "") CALL WriteText(TRIM(msg))

  IF (todos > 0) THEN
    todos = todos - 1
    IF (msg /= "") CALL WriteText(" ")
    CALL WriteText("# TODO")
    IF (ALLOCATED(todomsg)) THEN
      IF (todomsg .NE. "") THEN
        CALL WriteText(": ")
        CALL WriteText(TRIM(todomsg))
      END IF
    END IF
  END IF
  IF (todos == 0) todomsg = ""

  WRITE (test_unit, *) ""

  IF (.NOT. ok) THEN
    ! 3 spaces prepended = 4 spaces indentation after # on diago
    IF (idmsg /= "") CALL diago("   "//idmsg)
    IF (gotmsg /= "") CALL diago("   "//gotmsg)
    IF (expectedmsg /= "") CALL diago("   "//expectedmsg)
  END IF
CONTAINS
  SUBROUTINE WriteText(str)
    CHARACTER(*), INTENT(in) :: str
    WRITE (test_unit, '(A)', advance="NO") str
  END SUBROUTINE WriteText
END SUBROUTINE testline

!----------------------------------------------------------------------------
!                                                                         ok
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Writes a test result line for a condition
!
! Writes an `ok` result line if `condition` is true.
! Otherwise it writes a `not ok` line.
! The optional `msg` names the test.
!
! Examples
!
! - [test 1](|base|Test/examples/OK_test_1.F90)
!
! See also: [[testline]], [[PASS]], [[fail]]

SUBROUTINE ok(condition, msg)
  LOGICAL, INTENT(in) :: condition
  !! test result, true means the test passed
  CHARACTER(*), INTENT(in), OPTIONAL :: msg
  !! test name, default is empty
  IF (PRESENT(msg)) THEN
    CALL testline(condition, msg, "", "", "")
  ELSE
    CALL testline(condition, "", "", "", "")
  END IF
END SUBROUTINE ok

!----------------------------------------------------------------------------
!                                                                       PASS
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Writes a passing test result line
!
! Writes an `ok` result line.
! The optional `msg` names the test.
!
! Examples
!
! - [test 1](|base|Test/examples/PASS_test_1.F90)
!
! See also: [[ok]], [[fail]]

SUBROUTINE PASS(msg)
  CHARACTER(*), INTENT(in), OPTIONAL :: msg
  !! test name, default is empty
  CALL ok(.TRUE., msg)
END SUBROUTINE PASS

!----------------------------------------------------------------------------
!                                                                       fail
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Writes a failing test result line
!
! Writes a `not ok` result line.
! The optional `msg` names the test.
!
! Examples
!
! - [test 1](|base|Test/examples/PASS_test_1.F90)
!
! See also: [[ok]], [[PASS]]

SUBROUTINE fail(msg)
  CHARACTER(*), INTENT(in), OPTIONAL :: msg
  !! test name, default is empty
  CALL ok(.FALSE., msg)
END SUBROUTINE fail

!----------------------------------------------------------------------------
!                                                                  obj_Todo4
!----------------------------------------------------------------------------

SUBROUTINE obj_Todo4(msg, howmany)
  CHARACTER(*), INTENT(in) :: msg
  !! reason shown after `# TODO`
  INTEGER, INTENT(in) :: howmany
  !! number of tests to mark
  todomsg = msg
  todos = howmany
END SUBROUTINE obj_Todo4

!----------------------------------------------------------------------------
!                                                                  obj_Todo1
!----------------------------------------------------------------------------

SUBROUTINE obj_Todo1()
  CALL obj_Todo4("", 1)
END SUBROUTINE obj_Todo1

!----------------------------------------------------------------------------
!                                                                  obj_Todo2
!----------------------------------------------------------------------------

SUBROUTINE obj_Todo2(msg)
  CHARACTER(*), INTENT(in) :: msg
  !! reason shown after `# TODO`
  CALL obj_Todo4(msg, 1)
END SUBROUTINE obj_Todo2

!----------------------------------------------------------------------------
!                                                                  obj_Todo3
!----------------------------------------------------------------------------

SUBROUTINE obj_Todo3(howmany)
  INTEGER, INTENT(in) :: howmany
  !! number of tests to mark
  CALL obj_Todo4("", howmany)
END SUBROUTINE obj_Todo3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Test_Base
