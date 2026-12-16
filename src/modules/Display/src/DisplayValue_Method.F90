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
! summary: Displays scalars, vectors and matrices of all types
!
! This module collects `DisplayValue` and `ToString` from the modules for each
! type, such as `DisplayInt32_Method` and `DisplayReal64_Method`. It also has
! the routines that change their settings.
!
! Most programs use `Display` from `Display_Method` instead.
!
!### Styles
!
! The argument `style` of `DisplayValue` sets the place of the title:
!
! - `LEFT`: on the left of the first row.
! - `ABOVE`: centered above the item.
! - `PAD`: above the item, padded with hyphens, as in `---title---`.
! - `UNDERLINE`: above the item, with a line of hyphens below it.
! - `NUMBER`: adds the row and column numbers.
!
! A character before `PAD` or `UNDERLINE` replaces the hyphen, as in `*PAD`.
! Join `NUMBER` and another style with `&`, as in `ABOVE & NUMBER`. Upper and
! lower case are the same.
!
!### Settings
!
! `SetDisplaySettings` changes the default values of the arguments of
! `DisplayValue`. `SetToStringSettings` does it for `ToString`.
!
! In an OpenMP parallel region, each thread has its own settings.
!
!### Origin
!
! The module started as a copy of DISPMODULE by Kristjan Jonasson.
! DISPMODULE 1.03 is Algorithm 892 in ACM TOMS.
! EASIFEM renamed the module and its procedures, and added colors and cards.
!
! Copyright (c) 2008, Kristjan Jonasson, Dept. of Computer Science,
! University of Iceland (jonasson@hi.is). This software is free.

MODULE DisplayValue_Method
USE DisplayBoxUtility, ONLY: CheckDisplaySettings
USE DisplayBoxUtility, ONLY: CheckToStringSettings
USE DisplayBoxUtility, ONLY: defset
USE DisplayBoxUtility, ONLY: DisplaySettings_
USE DisplayBoxUtility, ONLY: factory_settings
USE DisplayBoxUtility, ONLY: IsItemWaiting
USE DisplayBoxUtility, ONLY: SetNextCard
USE DisplayBoxUtility, ONLY: SetNextCut
USE DisplayBoxUtility, ONLY: SetNextStyle
USE DisplayBoxUtility, ONLY: tosfac
USE DisplayBoxUtility, ONLY: tosset0
USE DisplayBoxUtility, ONLY: UpperString
USE DisplayColorUtility, ONLY: DISPCOLOR_ELLIPSIS
USE DisplayColorUtility, ONLY: DISPCOLOR_RULE
USE DisplayColorUtility, ONLY: DISPCOLOR_TITLE
USE DisplayColorUtility, ONLY: DisplayColorStyle_
USE DisplayInt16_Method, ONLY: DisplayValue
USE DisplayInt16_Method, ONLY: ToString
USE DisplayInt32_Method, ONLY: DisplayValue
USE DisplayInt32_Method, ONLY: ToString
USE DisplayInt64_Method, ONLY: DisplayValue
USE DisplayInt64_Method, ONLY: ToString
USE DisplayInt8_Method, ONLY: DisplayValue
USE DisplayInt8_Method, ONLY: ToString
USE DisplayLogical_Method, ONLY: DisplayValue
USE DisplayLogical_Method, ONLY: ToString
#ifdef USE_Real128
USE DisplayReal128_Method, ONLY: DisplayValue
USE DisplayReal128_Method, ONLY: ToString
#endif
USE DisplayReal32_Method, ONLY: DisplayValue
USE DisplayReal32_Method, ONLY: ToString
USE DisplayReal64_Method, ONLY: DisplayValue
USE DisplayReal64_Method, ONLY: ToString
USE DisplayString_Method, ONLY: DisplayValue
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE

PUBLIC :: DisplayValue
!! displays a scalar, a vector or a matrix
PUBLIC :: SetDisplaySettings
!! changes the settings of `DisplayValue`
PUBLIC :: GetDisplaySettings
!! returns the settings of `DisplayValue`
PUBLIC :: ResetDisplaySettings
!! restores the factory settings of `DisplayValue`
PUBLIC :: ToString
!! converts numbers and logical values to a string
PUBLIC :: SetToStringSettings
!! changes the settings of `ToString`
PUBLIC :: ResetToStringSettings
!! restores the factory settings of `ToString`
PUBLIC :: SetNextCut
!! cuts the next matrix with a row and a column of dots
PUBLIC :: SetNextStyle
!! writes the next item in a color style
PUBLIC :: SetNextCard
!! writes the next item as a card
PUBLIC :: IsItemWaiting
!! true if an item waits on a unit for the next item
PUBLIC :: DisplayColorStyle_
!! type with a color style
PUBLIC :: DISPCOLOR_TITLE
!! color style of titles
PUBLIC :: DISPCOLOR_RULE
!! color style of the lines of titles
PUBLIC :: DISPCOLOR_ELLIPSIS
!! color style of the dots that replace hidden entries
PUBLIC :: DisplaySettings_
!! type with the settings of `DisplayValue`
PUBLIC :: ASTERISK_UNIT
PUBLIC :: PUTSTR_UNIT
PUBLIC :: NULL_UNIT

INTEGER(I4B), PARAMETER :: ASTERISK_UNIT = -3
!! the asterisk unit, normally the screen
INTEGER(I4B), PARAMETER :: PUTSTR_UNIT = -2
!! writes with `WriteString` and `WriteNewLine` of `DisplayOutputUtility`
INTEGER(I4B), PARAMETER :: NULL_UNIT = -1
!! discards the output

INTERFACE SetNextCut
  MODULE PROCEDURE SetNextCut
END INTERFACE SetNextCut

INTERFACE SetNextCard
  MODULE PROCEDURE SetNextCard
END INTERFACE SetNextCard

INTERFACE IsItemWaiting
  MODULE PROCEDURE IsItemWaiting
END INTERFACE IsItemWaiting

INTERFACE SetNextStyle
  MODULE PROCEDURE SetNextStyle
END INTERFACE SetNextStyle

!----------------------------------------------------------------------------
!                                                         SetDisplaySettings
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Changes the settings of `DisplayValue`
!
! Takes the new values as arguments, or all settings at once as a
! `DisplaySettings_`.
!
! Examples
!
! - [test 3](|base|Display/examples/setDisplayProfile_test_3.F90)
!   legal and illegal settings
!
! See also: [[GetDisplaySettings]], [[ResetDisplaySettings]]

INTERFACE SetDisplaySettings
  MODULE PROCEDURE obj_SetDisplaySettings1, obj_SetDisplaySettings2
END INTERFACE SetDisplaySettings

CONTAINS

!----------------------------------------------------------------------------
!                                                    obj_SetDisplaySettings1
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Changes the given settings of `DisplayValue`
!
! An absent argument keeps its setting. An illegal value is reported and
! replaced by a default.
!
! @note
! The setting `trim` has no argument here. Use [[obj_SetDisplaySettings2]] to
! change it.
! @endnote
!
! See also: [[obj_SetDisplaySettings2]], [[ResetDisplaySettings]]

SUBROUTINE obj_SetDisplaySettings1(advance, digmax, matsep, orient, sep, &
                                   style, unit, zeroas, color, layout, shape)
  CHARACTER(*), OPTIONAL, INTENT(IN) :: advance
  !! `YES`, `NO` or `DOUBLE`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: digmax
  !! number of significant digits, from 1 to 89
  CHARACTER(*), OPTIONAL, INTENT(IN) :: matsep
  !! separator between items side by side, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: orient
  !! `ROW` or `COL`, the orientation of vectors
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the columns, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: style
  !! style of the title, for example `PAD` or `UNDERLINE & NUMBER`
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: unit
  !! unit number of the output
  CHARACTER(*), OPTIONAL, INTENT(IN) :: zeroas
  !! string that replaces zeros, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: color
  !! `AUTO`, `ALWAYS` or `NEVER`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: layout
  !! `CARD` or `PLAIN`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: shape
  !! ends of the parts of a card: `AUTO`, `ROUND` or `SQUARE`

  IF (PRESENT(advance)) defset%advance = UpperString(advance)

  IF (PRESENT(sep)) THEN
    defset%sep = sep
    defset%seplen = MIN(9, LEN(sep))
  END IF

  IF (PRESENT(zeroas)) THEN
    defset%zeroas = zeroas
    defset%zaslen = MIN(9, LEN(zeroas))
  END IF

  IF (PRESENT(matsep)) THEN
    defset%matsep = matsep
    defset%matseplen = MIN(9, LEN(matsep))
  END IF

  IF (PRESENT(orient)) defset%orient = UpperString(orient)
  IF (PRESENT(style)) defset%style = style
  IF (PRESENT(digmax)) defset%digmax = digmax
  IF (PRESENT(unit)) defset%unit = unit
  IF (PRESENT(color)) defset%color = UpperString(color)
  IF (PRESENT(layout)) defset%layout = UpperString(layout)
  IF (PRESENT(shape)) defset%shape = UpperString(shape)

  CALL CheckDisplaySettings
END SUBROUTINE obj_SetDisplaySettings1

!----------------------------------------------------------------------------
!                                                       ResetDisplaySettings
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Restores the factory settings of `DisplayValue`
!
! See also: [[obj_SetDisplaySettings1]], [[GetDisplaySettings]]

SUBROUTINE ResetDisplaySettings()
  defset = factory_settings
END SUBROUTINE ResetDisplaySettings

!----------------------------------------------------------------------------
!                                                        SetToStringSettings
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Changes the given settings of `ToString`
!
! An absent argument keeps its setting. An illegal value is reported and
! replaced by the factory value.
!
! Examples
!
! - [test 4](|base|Display/examples/ToString_test_4.F90)
!   the case of the separator
!
! See also: [[ResetToStringSettings]]

SUBROUTINE SetToStringSettings(sep, rfmt, ifmt, trimb, trimz)
  CHARACTER(*), OPTIONAL, INTENT(IN) :: sep
  !! separator between the entries of a vector, at most 9 characters
  CHARACTER(*), OPTIONAL, INTENT(IN) :: rfmt
  !! format of reals, for example `F8.2`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: ifmt
  !! format of integers, for example `I5`
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trimb
  !! `YES` to remove blanks on the left, `NO` to keep them
  CHARACTER(*), OPTIONAL, INTENT(IN) :: trimz
  !! zeros to trim: `NONE`, `ALL`, or `G` for `G` editing

  IF (PRESENT(sep)) THEN
    tosset0%sep = sep
    tosset0%seplen = MIN(9, LEN(sep))
  END IF

  IF (PRESENT(rfmt)) tosset0%rfmt = UpperString(rfmt)
  IF (PRESENT(ifmt)) tosset0%ifmt = UpperString(ifmt)
  IF (PRESENT(trimb)) tosset0%trimb = UpperString(trimb)
  IF (PRESENT(trimz)) tosset0%trimz = UpperString(trimz)

  CALL CheckToStringSettings
END SUBROUTINE SetToStringSettings

!----------------------------------------------------------------------------
!                                                      ResetToStringSettings
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Restores the factory settings of `ToString`
!
! Examples
!
! - [test 4](|base|Display/examples/ToString_test_4.F90)
!   reset after a change of the separator
!
! See also: [[SetToStringSettings]]

SUBROUTINE ResetToStringSettings()
  tosset0 = tosfac
END SUBROUTINE ResetToStringSettings

!----------------------------------------------------------------------------
!                                                    obj_SetDisplaySettings2
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Replaces all settings of `DisplayValue`
!
! Use it to restore the settings that [[GetDisplaySettings]] returned.
! An illegal value is reported and replaced by a default.
!
! See also: [[obj_SetDisplaySettings1]], [[GetDisplaySettings]]

SUBROUTINE obj_SetDisplaySettings2(settings)
  TYPE(DisplaySettings_), INTENT(IN) :: settings
  !! the new settings

  defset = settings
  CALL CheckDisplaySettings
END SUBROUTINE obj_SetDisplaySettings2

!----------------------------------------------------------------------------
!                                                         GetDisplaySettings
!----------------------------------------------------------------------------

!> author: Kristjan Jonasson
! date: 2009-02-16
! summary: Returns the settings of `DisplayValue`
!
! Returns:
!   defs : TYPE(DisplaySettings_) - the current settings
!
! Examples
!
! - [test 3](|base|Display/examples/setDisplayProfile_test_3.F90)
!   settings of the display profiles
!
! See also: [[obj_SetDisplaySettings2]], [[ResetDisplaySettings]]

FUNCTION GetDisplaySettings() RESULT(defs)
  TYPE(DisplaySettings_) :: defs
  !! the current settings

  defs = defset
END FUNCTION GetDisplaySettings

END MODULE DisplayValue_Method
