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
! On a terminal the lines have colors. In a file or a pipe they are plain
! text of the Test Anything Protocol (TAP), which scripts can read.
!
! The module comes from fortran-testanything by Dennis Decker Jensen.
! Its licence is in `LICENSE.txt`, next to this file.
! See https://github.com/dennisdjensen/fortran-testanything

MODULE Test_Base
USE Display_Method, ONLY: DisplayValue
USE Display_Method, ONLY: ToString
USE DisplayColorUtility, ONLY: ApplyColorStyle
USE DisplayColorUtility, ONLY: DisplayColorStyle_
USE DisplayColorUtility, ONLY: IsColorEnabled
USE DisplayValue_Method, ONLY: DisplaySettings_
USE DisplayValue_Method, ONLY: GetDisplaySettings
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
PUBLIC :: GetPrettyLine
PUBLIC :: GetPrettyValue
PUBLIC :: GetPrettySkip
PUBLIC :: GetPrettyText
PUBLIC :: IsPretty
PUBLIC :: WriteLine
PUBLIC :: WriteText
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

CHARACTER(*), PARAMETER :: SYMBOL_PASS = &
                           ACHAR(226)//ACHAR(156)//ACHAR(148)
!! check mark, U+2714
CHARACTER(*), PARAMETER :: SYMBOL_FAIL = &
                           ACHAR(226)//ACHAR(156)//ACHAR(152)
!! cross, U+2718
CHARACTER(*), PARAMETER :: SYMBOL_TODO = &
                           ACHAR(226)//ACHAR(151)//ACHAR(139)
!! circle, U+25CB
CHARACTER(*), PARAMETER :: SYMBOL_SKIP = &
                           ACHAR(226)//ACHAR(128)//ACHAR(147)
!! dash, U+2013
CHARACTER(*), PARAMETER :: COLOR_PASS = "114"
!! green
CHARACTER(*), PARAMETER :: COLOR_FAIL = "204"
!! red
CHARACTER(*), PARAMETER :: COLOR_TODO = "179"
!! yellow
CHARACTER(*), PARAMETER :: COLOR_GREY = "244"
!! grey of the test numbers, labels and comments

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

  CALL WriteComment(diago_unit, msg)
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

  CALL WriteComment(test_unit, msg)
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
! On a terminal the line starts with a colored symbol.
!
! - A green check mark: the test passed.
! - A red cross: the test failed.
! - A yellow circle: the test failed, but a TODO mark is active.
!
! @note
! `color="NEVER"` or the environment variable `NO_COLOR` gives plain
! lines.
! @endnote
!
! Changes:
!   - 2026-12-16: colored lines on a terminal
!
! Examples
!
! - [test 1](|base|Test/examples/testline_test_1.F90)
! - [test 2](|base|Test/examples/testline_test_2.F90)
!   no blanks at the end of the line
! - [test 3](|base|Test/examples/testline_test_3.F90)
!   lines on a terminal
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

  CHARACTER(:), ALLOCATABLE :: reason, aline
  LOGICAL(LGT) :: isTodo

  isTodo = todos .GT. 0
  reason = ""
  IF (isTodo .AND. ALLOCATED(todomsg)) THEN
    reason = TRIM(todomsg)
  END IF

  tests = tests + 1

  IF (IsPretty(test_unit)) THEN
    aline = GetPrettyLine(ok=ok, number=tests, msg=TRIM(msg), &
                          isTodo=isTodo, reason=reason)
  ELSE
    aline = GetPlainLine(ok=ok, number=tests, msg=TRIM(msg), &
                         isTodo=isTodo, reason=reason)
  END IF

  CALL WriteLine(test_unit, aline)

  IF (isTodo) THEN
    todos = todos - 1
  END IF

  IF (todos .EQ. 0) THEN
    todomsg = ""
  END IF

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
! On a terminal it writes only `got` and `expected`, with colors.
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

  testmsg = ""
  IF (PRESENT(msg)) THEN
    testmsg = TRIM(msg)
  END IF

  IF (IsPretty(test_unit) .AND. IsPretty(diago_unit)) THEN
    CALL testline(ok=good, msg=testmsg, idmsg="", gotmsg="", expectedmsg="")

    IF (.NOT. good) THEN
      CALL WriteLine(diago_unit, GetPrettyValue(label="got", val=got, &
                                                good=.FALSE._LGT))
      CALL WriteLine(diago_unit, GetPrettyValue(label="expected", &
                                                val=expected, &
                                                good=.TRUE._LGT))
    END IF
    RETURN
  END IF

  IF (PRESENT(msg)) THEN
    idmsg = 'Failed test: "'//testmsg//'"'
  ELSE
    ! testline adds one to tests, so this test has the next number
    idmsg = "Failed test no. "//ToString(tests + 1, "I0")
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
!                                                               GetPlainLine
!----------------------------------------------------------------------------

! Returns the result line as TAP text, for example `not ok 2 - name`.
! A TODO mark adds `# TODO: reason`.

FUNCTION GetPlainLine(ok, number, msg, isTodo, reason) RESULT(ans)
  LOGICAL(LGT), INTENT(IN) :: ok
  !! test result, true means the test passed
  INTEGER(I4B), INTENT(IN) :: number
  !! test number
  CHARACTER(*), INTENT(IN) :: msg
  !! test name; can be empty
  LOGICAL(LGT), INTENT(IN) :: isTodo
  !! true if the test is marked as TODO
  CHARACTER(*), INTENT(IN) :: reason
  !! reason of the TODO mark; can be empty
  CHARACTER(:), ALLOCATABLE :: ans
  !! the line

  ans = "ok "//ToString(number, "I0")
  IF (.NOT. ok) THEN
    ans = "not "//ans
  END IF

  IF ((msg .NE. "") .OR. isTodo) THEN
    ans = ans//" - "//msg
  END IF

  IF (isTodo) THEN
    IF (msg .NE. "") THEN
      ans = ans//" "
    END IF
    ans = ans//"# TODO"

    IF (reason .NE. "") THEN
      ans = ans//": "//reason
    END IF
  END IF
END FUNCTION GetPlainLine

!----------------------------------------------------------------------------
!                                                              GetPrettyLine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Returns a result line for a terminal
!
! The line has a colored symbol, the test number and the test name.
! The name of a failed test is red.
! If the test has a TODO mark, the line ends with `TODO: reason`.
!
! @note
! `Test_Method` does not export this routine.
! @endnote
!
! Examples
!
! - [test 3](|base|Test/examples/testline_test_3.F90)
!
! See also: [[testline]], [[GetPrettyValue]]

FUNCTION GetPrettyLine(ok, number, msg, isTodo, reason) RESULT(ans)
  LOGICAL(LGT), INTENT(IN) :: ok
  !! test result, true means the test passed
  INTEGER(I4B), INTENT(IN) :: number
  !! test number
  CHARACTER(*), INTENT(IN) :: msg
  !! test name; can be empty
  LOGICAL(LGT), INTENT(IN) :: isTodo
  !! true if the test is marked as TODO
  CHARACTER(*), INTENT(IN) :: reason
  !! reason of the TODO mark; can be empty
  CHARACTER(:), ALLOCATABLE :: ans
  !! the line, with escape codes

  CHARACTER(:), ALLOCATABLE :: num, symbol
  CHARACTER(3) :: color
  LOGICAL(LGT) :: isBad

  isBad = .NOT. (ok .OR. isTodo)

  symbol = SYMBOL_PASS
  color = COLOR_PASS
  IF (isBad) THEN
    symbol = SYMBOL_FAIL
    color = COLOR_FAIL
  ELSE IF (.NOT. ok) THEN
    symbol = SYMBOL_TODO
    color = COLOR_TODO
  END IF

  num = GetPaddedNumber(number)

  ans = " "//ApplyColorStyle(symbol, DisplayColorStyle_(fg=color, &
                                                        style="BOLD_ON"))// &
        "  "//ApplyColorStyle(num, DisplayColorStyle_(fg=COLOR_GREY))

  IF (msg .NE. "") THEN
    IF (isBad) THEN
      ans = ans//"  "//ApplyColorStyle(msg, DisplayColorStyle_(fg=color, &
                                                        style="BOLD_ON"))
    ELSE
      ans = ans//"  "//msg
    END IF
  END IF

  IF (isTodo) THEN
    ans = ans//"  "
    IF (reason .EQ. "") THEN
      ans = ans//ApplyColorStyle("TODO", DisplayColorStyle_(fg=COLOR_TODO))
    ELSE
      ans = ans//ApplyColorStyle("TODO: "//reason, &
                                 DisplayColorStyle_(fg=COLOR_TODO))
    END IF
  END IF
END FUNCTION GetPrettyLine

!----------------------------------------------------------------------------
!                                                              GetPrettySkip
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Returns the line of a skipped test for a terminal
!
! The line has a dash, the test number and `SKIP: reason`, all in grey.
! If `reason` is empty, it ends with `SKIP`.
!
! @note
! `Test_Method` does not export this routine.
! @endnote
!
! Examples
!
! - [test 3](|base|Test/examples/skip_test_3.F90)
!
! See also: [[skip]], [[GetPrettyLine]]

FUNCTION GetPrettySkip(number, reason) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: number
  !! test number
  CHARACTER(*), INTENT(IN) :: reason
  !! reason for skipping; can be empty
  CHARACTER(:), ALLOCATABLE :: ans
  !! the line, with escape codes

  ans = GetPaddedNumber(number)//"  SKIP"
  IF (reason .NE. "") THEN
    ans = ans//": "//TRIM(reason)
  END IF

  ans = " "//ApplyColorStyle(SYMBOL_SKIP//"  "//ans, &
                             DisplayColorStyle_(fg=COLOR_GREY))
END FUNCTION GetPrettySkip

!----------------------------------------------------------------------------
!                                                            GetPaddedNumber
!----------------------------------------------------------------------------

! Returns the test number with at least 3 columns, so that the names of
! the tests are aligned.

FUNCTION GetPaddedNumber(number) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: number
  !! test number
  CHARACTER(:), ALLOCATABLE :: ans
  !! the number, with blanks on the left

  ans = ToString(number, "I0")
  ans = REPEAT(" ", MAX(0, 3 - LEN(ans)))//ans
END FUNCTION GetPaddedNumber

!----------------------------------------------------------------------------
!                                                             GetPrettyValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Returns a line with a value of a failed test for a terminal
!
! The label starts below the test name, and the value follows it.
!
! @note
! `Test_Method` does not export this routine.
! @endnote
!
! Examples
!
! - [test 3](|base|Test/examples/testline_test_3.F90)
!
! See also: [[WriteComparison]], [[GetPrettyLine]]

FUNCTION GetPrettyValue(label, val, good) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: label
  !! `got` or `expected`
  CHARACTER(*), INTENT(IN) :: val
  !! the value as text
  LOGICAL(LGT), INTENT(IN) :: good
  !! true for a green value, false for a red value
  CHARACTER(:), ALLOCATABLE :: ans
  !! the line, with escape codes

  CHARACTER(8) :: paddedLabel
  CHARACTER(3) :: color

  paddedLabel = label
  color = COLOR_FAIL
  IF (good) THEN
    color = COLOR_PASS
  END IF

  ans = REPEAT(" ", 9)// &
        ApplyColorStyle(paddedLabel, DisplayColorStyle_(fg=COLOR_GREY))// &
        "  "//ApplyColorStyle(val, DisplayColorStyle_(fg=color))
END FUNCTION GetPrettyValue

!----------------------------------------------------------------------------
!                                                              GetPrettyText
!----------------------------------------------------------------------------

! Returns the text in bold red if `isBad` is true, and in grey otherwise.

FUNCTION GetPrettyText(aline, isBad) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: aline
  !! text of the line
  LOGICAL(LGT), INTENT(IN) :: isBad
  !! true for an error
  CHARACTER(:), ALLOCATABLE :: ans
  !! the line, with escape codes

  IF (isBad) THEN
    ans = ApplyColorStyle(aline, DisplayColorStyle_(fg=COLOR_FAIL, &
                                                    style="BOLD_ON"))
  ELSE
    ans = ApplyColorStyle(aline, DisplayColorStyle_(fg=COLOR_GREY))
  END IF
END FUNCTION GetPrettyText

!----------------------------------------------------------------------------
!                                                                  WriteText
!----------------------------------------------------------------------------

! Writes a line whose text is the same on a terminal and in a file.
! Only a terminal gets the colors of `GetPrettyText`.

SUBROUTINE WriteText(unitNo, aline, isBad)
  INTEGER(I4B), INTENT(IN) :: unitNo
  !! unit of the output
  CHARACTER(*), INTENT(IN) :: aline
  !! text of the line
  LOGICAL(LGT), INTENT(IN) :: isBad
  !! true for an error

  IF (IsPretty(unitNo)) THEN
    CALL WriteLine(unitNo, GetPrettyText(aline=aline, isBad=isBad))
  ELSE
    CALL WriteLine(unitNo, aline)
  END IF
END SUBROUTINE WriteText

!----------------------------------------------------------------------------
!                                                               WriteComment
!----------------------------------------------------------------------------

! Writes `# ` followed by `msg` to `unitNo`, in grey on a terminal.

SUBROUTINE WriteComment(unitNo, msg)
  INTEGER(I4B), INTENT(IN) :: unitNo
  !! unit of the output
  CHARACTER(*), INTENT(IN) :: msg
  !! comment text

  CALL WriteText(unitNo=unitNo, aline="# "//TRIM(msg), isBad=.FALSE._LGT)
END SUBROUTINE WriteComment

!----------------------------------------------------------------------------
!                                                                  WriteLine
!----------------------------------------------------------------------------

! Writes one line to `unitNo`.
! It calls `DisplayValue`, not `Display`: the first call of `Display` loads
! a display profile, and a test result must not change the settings of the
! program that it tests.

SUBROUTINE WriteLine(unitNo, aline)
  INTEGER(I4B), INTENT(IN) :: unitNo
  !! unit of the output
  CHARACTER(*), INTENT(IN) :: aline
  !! text of the line, can have escape codes

  CALL DisplayValue(title="", x=aline, fmt="A", advance="YES", &
                    style="LEFT", unit=unitNo)
END SUBROUTINE WriteLine

!----------------------------------------------------------------------------
!                                                                   IsPretty
!----------------------------------------------------------------------------

! Returns true if the lines on `unitNo` have colors.
! That is the case on a terminal, unless the program loaded a display
! profile with the color setting `NEVER`.
! `ALWAYS` does not color files and pipes, so that scripts can read the
! results of programs that test the colors of `Display`.

FUNCTION IsPretty(unitNo) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  !! unit of the output
  LOGICAL(LGT) :: ans
  !! true for colored lines

  TYPE(DisplaySettings_) :: settings
  LOGICAL(LGT) :: isProfile

  ans = IsColorEnabled("AUTO", unitNo)
  IF (.NOT. ans) THEN
    RETURN
  END IF

  ! Before a profile is loaded, the color is NEVER too, but trim is AUTO
  settings = GetDisplaySettings()
  isProfile = settings%trim .EQ. "NO"
  ans = .NOT. (isProfile .AND. (settings%color .EQ. "NEVER"))
END FUNCTION IsPretty

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Test_Base
