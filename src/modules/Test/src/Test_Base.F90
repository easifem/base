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
! summary: State and result lines of the test module
!
! This module keeps the test counter and the output units, and writes the
! result lines. Programs should use [[Test_Method]], not this module.
!
! The module comes from fortran-testanything by Dennis Decker Jensen.
! Its licence is in `LICENSE.txt`, next to this file.
! See https://github.com/dennisdjensen/fortran-testanything

MODULE Test_Base
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: stdout
IMPLICIT NONE

PRIVATE

PUBLIC :: test_unit
PUBLIC :: diago_unit
PUBLIC :: tests
PUBLIC :: todo
PUBLIC :: todomsg
PUBLIC :: diago
PUBLIC :: note
PUBLIC :: testline
PUBLIC :: WriteComparison
PUBLIC :: ok
PUBLIC :: PASS
PUBLIC :: fail

! The units are variables, so a program can send the output elsewhere
INTEGER(I4B) :: test_unit = stdout
!! unit of the test lines
INTEGER(I4B) :: diago_unit = stderr
!! unit of the diagnostic lines
INTEGER(I4B) :: tests = 0
!! number of test lines written so far
INTEGER(I4B) :: todos = 0
!! number of next tests that are marked as TODO
CHARACTER(:), ALLOCATABLE :: todomsg
!! reason of the active TODO mark; not allocated before the first call to
!! `todo` or `testline`

!----------------------------------------------------------------------------
!                                                                       todo
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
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
!                                                                      diago
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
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
  CHARACTER(*), INTENT(IN) :: msg
  !! diagnostic text

  WRITE (diago_unit, '("# ",A)') TRIM(msg)
END SUBROUTINE diago

!----------------------------------------------------------------------------
!                                                                       note
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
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
  CHARACTER(*), INTENT(IN) :: msg
  !! comment text

  WRITE (test_unit, '("# ",A)') TRIM(msg)
END SUBROUTINE note

!----------------------------------------------------------------------------
!                                                                   testline
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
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
! - [test 2](|base|Test/examples/testline_test_2.F90)
!   no blanks at the end of the line
!
! See also: [[ok]], [[PASS]], [[fail]]

SUBROUTINE testline(ok, msg, idmsg, gotmsg, expectedmsg)
  LOGICAL(LGT), INTENT(IN) :: ok
  !! test result, true means the test passed
  CHARACTER(*), INTENT(IN) :: msg
  !! test name; can be empty
  CHARACTER(*), INTENT(IN) :: idmsg
  !! diagnostic line that names the failed test; can be empty
  CHARACTER(*), INTENT(IN) :: gotmsg
  !! diagnostic line with the value of the code; can be empty
  CHARACTER(*), INTENT(IN) :: expectedmsg
  !! diagnostic line with the expected value; can be empty

  LOGICAL(LGT) :: isMsg, isTodo

  isMsg = msg .NE. ""
  isTodo = todos .GT. 0

  tests = tests + 1
  IF (.NOT. ok) THEN
    CALL WriteText("not ")
  END IF
  WRITE (test_unit, '("ok ",I0)', ADVANCE="NO") tests

  IF (isMsg .OR. isTodo) THEN
    CALL WriteText(" - ")
  END IF

  IF (isMsg) THEN
    CALL WriteText(TRIM(msg))
  END IF

  IF (isTodo) THEN
    todos = todos - 1

    IF (isMsg) THEN
      CALL WriteText(" ")
    END IF
    CALL WriteText("# TODO")

    IF (ALLOCATED(todomsg)) THEN
      IF (todomsg .NE. "") THEN
        CALL WriteText(": ")
        CALL WriteText(TRIM(todomsg))
      END IF
    END IF
  END IF

  IF (todos .EQ. 0) THEN
    todomsg = ""
  END IF

  ! Ends the line
  WRITE (test_unit, '()')

  IF (.NOT. ok) THEN
    ! diago writes "# ", so 3 blanks give an indentation of 4
    IF (idmsg .NE. "") THEN
      CALL diago("   "//idmsg)
    END IF

    IF (gotmsg .NE. "") THEN
      CALL diago("   "//gotmsg)
    END IF

    IF (expectedmsg .NE. "") THEN
      CALL diago("   "//expectedmsg)
    END IF
  END IF

CONTAINS

  ! Writes str to test_unit and stays on the same line
  SUBROUTINE WriteText(str)
    CHARACTER(*), INTENT(IN) :: str
    !! text to write

    WRITE (test_unit, '(A)', ADVANCE="NO") str
  END SUBROUTINE WriteText

END SUBROUTINE testline

!----------------------------------------------------------------------------
!                                                            WriteComparison
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Writes the result line of a comparison
!
! Writes the test line of `is`, `isabs` and `isnear`.
! If `good` is false, it also writes three diagnostic lines.
! They give the name or number of the test, `got`, and `expected`.
!
! @note
! `Test_Method` does not export this routine.
! It is only for the modules of the test library.
! @endnote
!
! Examples
!
! - [test 1](|base|Test/examples/is_test_1.F90)
!   through `is`
!
! See also: [[testline]], [[is]], [[isabs]], [[isnear]]

SUBROUTINE WriteComparison(good, got, expected, msg)
  LOGICAL(LGT), INTENT(IN) :: good
  !! result of the comparison, true means the test passed
  CHARACTER(*), INTENT(IN) :: got
  !! value produced by the code under test, as text
  CHARACTER(*), INTENT(IN) :: expected
  !! value the test expects, as text
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! test name; default is no name

  CHARACTER(:), ALLOCATABLE :: testmsg, idmsg
  CHARACTER(20) :: testNumber

  IF (PRESENT(msg)) THEN
    testmsg = TRIM(msg)
    idmsg = 'Failed test: "'//testmsg//'"'
  ELSE
    testmsg = ""
    ! testline adds one to tests, so this test has the next number
    WRITE (testNumber, '(I0)') tests + 1
    idmsg = "Failed test no. "//TRIM(testNumber)
  END IF

  CALL testline(ok=good, msg=testmsg, idmsg=idmsg, &
                gotmsg="     got: "//got, &
                expectedmsg="expected: "//expected)
END SUBROUTINE WriteComparison

!----------------------------------------------------------------------------
!                                                                         ok
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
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
  LOGICAL(LGT), INTENT(IN) :: condition
  !! test result, true means the test passed
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! test name; default is empty

  IF (PRESENT(msg)) THEN
    CALL testline(condition, msg, "", "", "")
  ELSE
    CALL testline(condition, "", "", "", "")
  END IF
END SUBROUTINE ok

!----------------------------------------------------------------------------
!                                                                       PASS
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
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
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! test name; default is empty

  CALL ok(.TRUE., msg)
END SUBROUTINE PASS

!----------------------------------------------------------------------------
!                                                                       fail
!----------------------------------------------------------------------------

!> author: Dennis Decker Jensen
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
  CHARACTER(*), OPTIONAL, INTENT(IN) :: msg
  !! test name; default is empty

  CALL ok(.FALSE., msg)
END SUBROUTINE fail

!----------------------------------------------------------------------------
!                                                                  obj_Todo1
!----------------------------------------------------------------------------

SUBROUTINE obj_Todo1()
  CALL obj_Todo4(msg="", howmany=1_I4B)
END SUBROUTINE obj_Todo1

!----------------------------------------------------------------------------
!                                                                  obj_Todo2
!----------------------------------------------------------------------------

SUBROUTINE obj_Todo2(msg)
  CHARACTER(*), INTENT(IN) :: msg
  !! reason shown after `# TODO`

  CALL obj_Todo4(msg=msg, howmany=1_I4B)
END SUBROUTINE obj_Todo2

!----------------------------------------------------------------------------
!                                                                  obj_Todo3
!----------------------------------------------------------------------------

SUBROUTINE obj_Todo3(howmany)
  INTEGER(I4B), INTENT(IN) :: howmany
  !! number of tests to mark

  CALL obj_Todo4(msg="", howmany=howmany)
END SUBROUTINE obj_Todo3

!----------------------------------------------------------------------------
!                                                                  obj_Todo4
!----------------------------------------------------------------------------

SUBROUTINE obj_Todo4(msg, howmany)
  CHARACTER(*), INTENT(IN) :: msg
  !! reason shown after `# TODO`
  INTEGER(I4B), INTENT(IN) :: howmany
  !! number of tests to mark

  todomsg = msg
  todos = howmany
END SUBROUTINE obj_Todo4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Test_Base
