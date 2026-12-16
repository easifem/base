! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! https://www.easifem.com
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

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Output hooks and the default unit of the display modules
!
! This module holds `DEFAULT_UNIT`, the unit that the display modules use
! when the user gives no unit.
!
! It also holds [[WriteString]] and [[WriteNewLine]]. `DisplayBoxUtility`
! calls them instead of `WRITE` when the unit is `-2`.
! The versions here do nothing, so output on the unit `-2` is lost.
! They exist because `DisplayBoxUtility` needs them to compile and link.
!
! Some programs cannot show text with `WRITE`, for example a MATLAB mex
! file. For such a program, replace this module with one that has working
! versions of both subroutines. Keep the names and the arguments.
! To make the unit `-2` the default, also set `DEFAULT_UNIT` to `-2`.
!
! The module started as a copy of the dummy version of `PUTSTRMODULE` by
! Kristjan Jonasson. The original is part of DISPMODULE 1.03, which is
! Algorithm 892 in ACM TOMS.
! EASIFEM renamed the module and its subroutines.

MODULE DisplayOutputUtility
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE

PUBLIC :: DEFAULT_UNIT
PUBLIC :: WriteString
PUBLIC :: WriteNewLine

INTEGER(I4B), PARAMETER :: DEFAULT_UNIT = -3
!! default unit; `-3` is the asterisk unit, usually the screen

CONTAINS

!----------------------------------------------------------------------------
!                                                                WriteString
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Writes a text on the unit `-2`, without ending the line
!
! This dummy version does nothing.
! A working version writes `s` and stays on the same line.
! [[WriteNewLine]] ends the line.
!
! See also: [[WriteNewLine]]

SUBROUTINE WriteString(s)
  CHARACTER(*), INTENT(IN) :: s
  !! text to write

  INTEGER(I4B) :: ldummy, ldummy1

  ! These statements avoid warnings about unused variables.
  ldummy = LEN(s)
  ldummy1 = ldummy
  ldummy = ldummy1
END SUBROUTINE WriteString

!----------------------------------------------------------------------------
!                                                               WriteNewLine
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Ends the current line on the unit `-2`
!
! This dummy version does nothing.
! A working version ends the line that [[WriteString]] started.
!
! See also: [[WriteString]]

SUBROUTINE WriteNewLine()
END SUBROUTINE WriteNewLine

END MODULE DisplayOutputUtility
