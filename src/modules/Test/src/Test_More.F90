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

MODULE Test_More
USE Test_Base, ONLY: testline, tests, test_unit
USE Test_Planning, ONLY: bail_out ! for negative skips
USE Test_Is, ONLY: is
IMPLICIT NONE

PRIVATE
PUBLIC :: is, skip

!> author: Vikas Sharma, Ph. D.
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
!
! @note
! If `howmany` is zero or negative, it calls [[bail_out]].
! @endnote
!
! Examples
!
! - [test 1](|base|Test/examples/skip_test_1.F90)
! - [test 2](|base|Test/examples/skip_test_2.F90)
!   a long reason
!
! See also: [[skip_all]]

INTERFACE skip
  MODULE PROCEDURE obj_Skip1, obj_Skip2, obj_Skip3, obj_Skip4
END INTERFACE skip

!> author: Vikas Sharma, Ph. D.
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
!                                                                  obj_Skip4
!----------------------------------------------------------------------------

SUBROUTINE obj_Skip4(msg, howmany)
  CHARACTER(*), INTENT(in) :: msg
  !! reason for skipping, can be empty
  INTEGER, INTENT(in) :: howmany
  !! number of tests to skip, must be positive
  CHARACTER(:), ALLOCATABLE :: skipmsg
  INTEGER :: i

  IF (howmany <= 0) THEN
    CALL bail_out("Skipped non-positive number of tests")
  END IF

  IF (msg == "") THEN
    skipmsg = "# SKIP"
  ELSE
    skipmsg = "# SKIP: "//TRIM(msg)
  END IF

  DO i = 1, howmany
    tests = tests + 1
    WRITE (test_unit, '("ok ",I0," ",A)') tests, TRIM(skipmsg)
  END DO
END SUBROUTINE obj_Skip4

!----------------------------------------------------------------------------
!                                                                  obj_Skip1
!----------------------------------------------------------------------------

SUBROUTINE obj_Skip1()
  CALL obj_Skip4("", 1)
END SUBROUTINE obj_Skip1

!----------------------------------------------------------------------------
!                                                                  obj_Skip2
!----------------------------------------------------------------------------

SUBROUTINE obj_Skip2(msg)
  CHARACTER(*), INTENT(in) :: msg
  !! reason for skipping
  CALL obj_Skip4(msg, 1)
END SUBROUTINE obj_Skip2

!----------------------------------------------------------------------------
!                                                                  obj_Skip3
!----------------------------------------------------------------------------

SUBROUTINE obj_Skip3(howmany)
  INTEGER, INTENT(in) :: howmany
  !! number of tests to skip, must be positive
  CALL obj_Skip4("", howmany)
END SUBROUTINE obj_Skip3

!----------------------------------------------------------------------------
!                                                                    obj_Is5
!----------------------------------------------------------------------------

! Duplicates of the routines in include/Test_IsInteger.F90 and
! include/Test_IsReal.F90
! They are not factored any further, because it is easier
! to see all the output together rather than in separate routines

SUBROUTINE obj_Is5(got, expected, msg)
  CHARACTER(*), INTENT(in) :: got
  !! value produced by the code under test
  CHARACTER(*), INTENT(in) :: expected
  !! value the test expects
  CHARACTER(*), INTENT(in), OPTIONAL :: msg
  !! test name; default is no name
  CHARACTER(:), ALLOCATABLE :: testmsg, idmsg
  CHARACTER(:), ALLOCATABLE :: gotmsg, expectedmsg
  LOGICAL good

  IF (PRESENT(msg)) THEN
    ALLOCATE (CHARACTER(LEN_TRIM(msg) + 20) :: testmsg, idmsg)
    WRITE (unit=idmsg, fmt='(A,A,A)') 'Failed test: "', TRIM(msg), '"'
    testmsg = TRIM(msg)
  ELSE
    ALLOCATE (CHARACTER(30) :: testmsg, idmsg)
    WRITE (unit=idmsg, fmt='(A,I0)') 'Failed test no. ', tests + 1
    testmsg = ""
  END IF
  ! Assignment sizes the messages, so long strings fit
  gotmsg = '     got: "'//got//'"'
  expectedmsg = 'expected: "'//expected//'"'

  good = got == expected
  CALL testline(good, testmsg, idmsg, gotmsg, expectedmsg)
END SUBROUTINE obj_Is5

!----------------------------------------------------------------------------
!                                                                    obj_Is6
!----------------------------------------------------------------------------

SUBROUTINE obj_Is6(got, expected, msg)
  LOGICAL, INTENT(in) :: got, expected
  !! `got` is the value produced by the code under test.
  !! `expected` is the value the test expects.
  CHARACTER(*), INTENT(in), OPTIONAL :: msg
  !! test name; default is no name
  CHARACTER(:), ALLOCATABLE :: testmsg, idmsg
  CHARACTER(120) gotmsg, expectedmsg
  LOGICAL good

  IF (PRESENT(msg)) THEN
    ALLOCATE (CHARACTER(LEN_TRIM(msg) + 20) :: testmsg, idmsg)
    WRITE (unit=idmsg, fmt='(A,A,A)') 'Failed test: "', TRIM(msg), '"'
    testmsg = TRIM(msg)
  ELSE
    ALLOCATE (CHARACTER(30) :: testmsg, idmsg)
    WRITE (unit=idmsg, fmt='(A,I0)') 'Failed test no. ', tests + 1
    testmsg = ""
  END IF
  WRITE (unit=gotmsg, fmt='(A,L1)') '     got: ', got
  WRITE (unit=expectedmsg, fmt='(A,L1)') 'expected: ', expected

  good = got .EQV. expected
  CALL testline(good, testmsg, idmsg, gotmsg, expectedmsg)
END SUBROUTINE obj_Is6

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE Test_More
