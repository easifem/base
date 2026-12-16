! Copyright 2015 Dennis Decker Jensen
! See <http://testanything.org> and <https://metacpan.org/pod/Test::More>
!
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
! summary: Writes test results in the Test Anything Protocol
!
! Use this module in test programs. The output can be read by any tool
! that knows the Test Anything Protocol (TAP).
!
! - Result of a condition: [[ok]], [[PASS]], [[fail]].
! - Comparison of two values: [[is]], [[isabs]], [[isrel]], [[isnear]].
! - Number of tests: [[plan]], [[done_testing]].
! - Tests that cannot run or are not ready: [[skip]], [[skip_all]],
!   [[todo]].
! - Comments and early stop: [[note]], [[diago]], [[bail_out]].
!
! Set `test_unit` and `diago_unit` to send the output to a file.
!
! The module comes from fortran-testanything by Dennis Decker Jensen.
! Its licence is in `LICENSE.txt`, next to this file.
! See https://github.com/dennisdjensen/fortran-testanything
!
! Examples
!
! - [test 1](|base|Test/examples/OK_test_1.F90)
! - [test 2](|base|Test/examples/is_test_1.F90)

MODULE Test_Method
USE Test_Base, ONLY: PASS
USE Test_Base, ONLY: diago
USE Test_Base, ONLY: diago_unit
USE Test_Base, ONLY: fail
USE Test_Base, ONLY: note
USE Test_Base, ONLY: ok
USE Test_Base, ONLY: test_unit
USE Test_Base, ONLY: testline
USE Test_Base, ONLY: tests
USE Test_Base, ONLY: todo
USE Test_Base, ONLY: todomsg
USE Test_Is, ONLY: is
USE Test_Is, ONLY: isabs
USE Test_Is, ONLY: isnear
USE Test_Is, ONLY: isrel
USE Test_More, ONLY: is
USE Test_More, ONLY: skip
USE Test_Planning, ONLY: bail_out
USE Test_Planning, ONLY: done_testing
USE Test_Planning, ONLY: plan
USE Test_Planning, ONLY: skip_all
IMPLICIT NONE

PRIVATE

PUBLIC :: ok
PUBLIC :: PASS
PUBLIC :: fail
PUBLIC :: is
PUBLIC :: isabs
PUBLIC :: isrel
PUBLIC :: isnear
PUBLIC :: plan
PUBLIC :: done_testing
PUBLIC :: skip
PUBLIC :: skip_all
PUBLIC :: todo
PUBLIC :: todomsg
PUBLIC :: note
PUBLIC :: diago
PUBLIC :: bail_out
PUBLIC :: testline
PUBLIC :: tests
PUBLIC :: test_unit
PUBLIC :: diago_unit

END MODULE Test_Method
