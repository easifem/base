! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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

MODULE DOF_GetMethods
USE BaseType, ONLY: DOF_
USE GlobalData, ONLY: DFP, I4B, LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: OPERATOR(.DOFStartIndex.)
PUBLIC :: OPERATOR(.DOFEndIndex.)
PUBLIC :: OPERATOR(.tNodes.)
PUBLIC :: OPERATOR(.tNames.)
PUBLIC :: OPERATOR(.tDOF.)
PUBLIC :: OPERATOR(.tspacecomponents.)
PUBLIC :: OPERATOR(.spacecomponents.)
PUBLIC :: OPERATOR(.timecomponents.)
PUBLIC :: OPERATOR(.ttimecomponents.)
PUBLIC :: OPERATOR(.EQ.)
PUBLIC :: OPERATOR(.NE.)
PUBLIC :: OPERATOR(.Names.)
PUBLIC :: GetIDOF
PUBLIC :: SIZE
PUBLIC :: GetNodeLoc
PUBLIC :: GetNodeLoc_
PUBLIC :: GetIndex
PUBLIC :: GetIndex_
PUBLIC :: NameToIndex

!----------------------------------------------------------------------------
!                                                  DOFStartIndex@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-16
! summary: Returns the index of the first degree of freedom of a variable
!
! This function returns the position where the degrees of freedom of
! the physical variable `ivar` start.
! It is available as the operator `.DOFStartIndex.`.
!
! Examples
!
! - [test 1](|base|DOF/examples/DOFStartIndex_test_1.F90)
!
! See also: [[obj_DOFEndIndex]]

INTERFACE
  MODULE PURE FUNCTION obj_DOFStartIndex(obj, ivar) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar
    !! index of the physical variable, from 1 to the number of names
    INTEGER(I4B) :: ans
    !! index of the first degree of freedom of `ivar`
  END FUNCTION obj_DOFStartIndex
END INTERFACE

INTERFACE OPERATOR(.DOFStartIndex.)
  MODULE PROCEDURE obj_DOFStartIndex
END INTERFACE OPERATOR(.DOFStartIndex.)

!----------------------------------------------------------------------------
!                                                  DOFEndIndex@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-16
! summary: Returns the index of the last degree of freedom of a variable
!
! This function returns the position where the degrees of freedom of
! the physical variable `ivar` end.
! It is available as the operator `.DOFEndIndex.`.
!
! Examples
!
! - [test 1](|base|DOF/examples/DOFStartIndex_test_1.F90)
!
! See also: [[obj_DOFStartIndex]]

INTERFACE OPERATOR(.DOFEndIndex.)
  MODULE PURE FUNCTION obj_DOFEndIndex(obj, ivar) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar
    !! index of the physical variable, from 1 to the number of names
    INTEGER(I4B) :: ans
    !! index of the last degree of freedom of `ivar`
  END FUNCTION obj_DOFEndIndex
END INTERFACE

!----------------------------------------------------------------------------
!                                                           tNodes@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the total length of the vector
!
! This function returns the length of the vector that stores all the
! degrees of freedom of `obj`.
! It returns 0 if `obj` is empty.
! It is available as `SIZE(obj)` and as the operator `.tNodes.`.
!
! Examples
!
! - [test 1](|base|DOF/examples/tNodes_test_1.F90)
!
! See also: [[obj_tNodes2]], [[obj_tNodes3]], [[obj_tNodes4]]

INTERFACE Size
  MODULE PURE FUNCTION obj_tNodes1(obj) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B) :: ans
    !! total length of the vector
  END FUNCTION obj_tNodes1
END INTERFACE Size

INTERFACE OPERATOR(.tNodes.)
  MODULE PROCEDURE obj_tNodes1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           tNodes@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the number of nodes of one degree of freedom
!
! This function returns the number of nodes that carry the degree of
! freedom `idof`.
! It returns 0 if `obj` is empty.
! It is available as `SIZE(obj, idof)` and as the operator `.tNodes.`.
!
! @note
! `idof` must not exceed the total number of degrees of freedom.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/tNodes_test_1.F90)
!
! See also: [[obj_tNodes1]]

INTERFACE Size
  MODULE PURE FUNCTION obj_tNodes2(obj, idof) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: idof
    !! index of the degree of freedom
    INTEGER(I4B) :: ans
    !! number of nodes of `idof`
  END FUNCTION obj_tNodes2
END INTERFACE Size

INTERFACE OPERATOR(.tNodes.)
  MODULE PROCEDURE obj_tNodes2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           tNodes@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the number of nodes of a physical variable
!
! This function returns the number of nodes of the physical variable
! named `varname`.
! It is available as `SIZE(obj, varname)` and as the operator
! `.tNodes.`.
! If `obj` has no variable named `varname`, the function returns 0.
!
! Examples
!
! - [test 1](|base|DOF/examples/tNodes_test_1.F90)
! - [test 2](|base|DOF/examples/tNodes_test_2.F90)
!
! See also: [[obj_tNodes2]]

INTERFACE Size
  MODULE PURE FUNCTION obj_tNodes3(obj, varname) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    CHARACTER(*), INTENT(IN) :: varname
    !! name of the physical variable
    INTEGER(I4B) :: ans
    !! number of nodes of the variable
  END FUNCTION obj_tNodes3
END INTERFACE Size

INTERFACE OPERATOR(.tNodes.)
  MODULE PROCEDURE obj_tNodes3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           tNodes@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the total number of nodes of several degrees of freedom
!
! This function adds up the number of nodes of each degree of freedom
! listed in `idof`.
! It is available as `SIZE(obj, idof)` and as the operator `.tNodes.`.
!
! Examples
!
! - [test 1](|base|DOF/examples/tNodes_test_1.F90)
!
! See also: [[obj_tNodes2]]

INTERFACE Size
  MODULE PURE FUNCTION obj_tNodes4(obj, idof) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! indices of the degrees of freedom
    INTEGER(I4B) :: ans
    !! sum of the numbers of nodes of all `idof`
  END FUNCTION obj_tNodes4
END INTERFACE Size

INTERFACE OPERATOR(.tNodes.)
  MODULE PROCEDURE obj_tNodes4
END INTERFACE

!----------------------------------------------------------------------------
!                                                             tDOF@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the total number of degrees of freedom
!
! This function returns the number of degrees of freedom of all
! physical variables in `obj`.
! It is available as the operator `.tDOF.`.
!
! @note
! Call `Initiate` on `obj` first. Without `DEBUG_VER`, the function does
! not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/tDOF_test_1.F90)
!
! See also: [[obj_tdof2]], [[obj_tdof3]], [[obj_tdof4]]

INTERFACE OPERATOR(.tDOF.)
  MODULE PURE FUNCTION obj_tdof1(obj) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B) :: ans
    !! total number of degrees of freedom
  END FUNCTION obj_tdof1
END INTERFACE

!----------------------------------------------------------------------------
!                                                           tDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the number of degrees of freedom of a variable by name
!
! This function returns the number of degrees of freedom of the
! physical variable called `Name`.
! It returns 0 if `obj` is empty or has no variable with this name.
! It is available as the operator `.tDOF.`.
!
! Examples
!
! - [test 1](|base|DOF/examples/tDOF_test_1.F90)
!
! See also: [[obj_tdof1]], [[obj_tdof3]]

INTERFACE OPERATOR(.tDOF.)
  MODULE PURE FUNCTION obj_tdof2(obj, Name) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    CHARACTER(1), INTENT(IN) :: Name
    !! one-character name of the physical variable
    INTEGER(I4B) :: ans
    !! number of degrees of freedom of the variable
  END FUNCTION obj_tdof2
END INTERFACE

!----------------------------------------------------------------------------
!                                                           tDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the number of degrees of freedom of a variable by index
!
! This function returns the number of degrees of freedom of the
! physical variable `ivar`.
! It is available as the operator `.tDOF.`.
!
! @note
! Call `Initiate` first. `ivar` must be between 1 and the number of
! names. With `DEBUG_VER`, the function stops with `ERROR STOP` when
! `map` is not allocated or `ivar` is out of range. Without
! `DEBUG_VER`, it does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/tDOF_test_1.F90)
!
! See also: [[obj_tdof2]], [[obj_tdof4]]

INTERFACE OPERATOR(.tDOF.)
  MODULE PURE FUNCTION obj_tdof3(obj, ivar) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar
    !! index of the physical variable
    INTEGER(I4B) :: ans
    !! number of degrees of freedom of the variable
  END FUNCTION obj_tdof3
END INTERFACE

!----------------------------------------------------------------------------
!                                                           tDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns the total number of degrees of freedom of several variables
!
! This function adds up the number of degrees of freedom of the
! physical variables listed in `ivar`.
! It is available as the operator `.tDOF.`.
!
! @note
! Each entry of `ivar` must be between 1 and the number of names.
! Without `DEBUG_VER`, the function does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/tDOF_test_1.F90)
! - [test 2](|base|DOF/examples/tDOF_test_2.F90)
!
! See also: [[obj_tdof3]]

INTERFACE OPERATOR(.tDOF.)
  MODULE PURE FUNCTION obj_tdof4(obj, ivar) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar(:)
    !! indices of the physical variables
    INTEGER(I4B) :: ans
    !! sum of the numbers of degrees of freedom
  END FUNCTION obj_tdof4
END INTERFACE

!----------------------------------------------------------------------------
!                                                           tNames@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the number of physical variables of a DOF object
!
! This function returns the number of physical variables in `obj`.
! It returns 0 if `obj` is empty.
! It is available as the operator `.tNames.`.
!
! Examples
!
! - [test 1](|base|DOF/examples/Names_test_1.F90)
!
! See also: [[obj_names1]], [[obj_names2]]

INTERFACE OPERATOR(.tNames.)
  MODULE PURE FUNCTION obj_tNames(obj) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B) :: ans
    !! number of physical variables
  END FUNCTION obj_tNames
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Names@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the names of all physical variables
!
! This function returns the one-character names of all physical
! variables in `obj`.
! It allocates `ans` with one entry per variable.
! It is available as the operator `.Names.`.
!
! @note
! `obj` must hold data. The function does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/Names_test_1.F90)
!
! See also: [[obj_names2]], [[obj_tNames]]

INTERFACE OPERATOR(.Names.)
  MODULE PURE FUNCTION obj_names1(obj) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    CHARACTER(1), ALLOCATABLE :: ans(:)
    !! names of the physical variables, size is `.tNames. obj`
  END FUNCTION obj_names1
END INTERFACE OPERATOR(.Names.)

!----------------------------------------------------------------------------
!                                                           Names@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the name of one physical variable
!
! This function returns the one-character name of the `ii`-th
! physical variable.
! It is available as the operator `.Names.`.
!
! @note
! `ii` must be between 1 and `.tNames. obj`. The function does not
! check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/Names_test_1.F90)
!
! See also: [[obj_names1]], [[obj_NameToIndex]]

INTERFACE OPERATOR(.Names.)
  MODULE PURE FUNCTION obj_names2(obj, ii) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ii
    !! index of the physical variable
    CHARACTER(1) :: ans
    !! name of the physical variable
  END FUNCTION obj_names2
END INTERFACE OPERATOR(.Names.)

!----------------------------------------------------------------------------
!                                                     NameToIndex@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the index of a physical variable from its name
!
! This function returns the index of the physical variable called
! `Name`.
! It returns 0 if no variable has this name, or if `obj` is not
! initiated.
!
! Examples
!
! - [test 1](|base|DOF/examples/NameToIndex_test_1.F90)
!
! See also: [[obj_names2]]

INTERFACE NameToIndex
  MODULE PURE FUNCTION obj_NameToIndex(obj, Name) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    CHARACTER(1), INTENT(IN) :: Name
    !! one-character name of the physical variable
    INTEGER(I4B) :: ans
    !! index of the variable, or 0 if not found
  END FUNCTION obj_NameToIndex
END INTERFACE NameToIndex

!----------------------------------------------------------------------------
!                                                tspacecomponents@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-16
! summary: Returns the number of variables that have space components
!
! This function counts the physical variables that have space
! components.
! A variable has space components when its number of space components
! is greater than 0.
! It is available as the operator `.tspacecomponents.`.
!
! Examples
!
! - [test 1](|base|DOF/examples/spacecomponents_test_1.F90)
!
! See also: [[obj_spacecomponents1]], [[obj_spacecomponents2]]

INTERFACE OPERATOR(.tspacecomponents.)
  MODULE PURE FUNCTION obj_tspacecomponents(obj) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B) :: ans
    !! number of variables with space components
  END FUNCTION obj_tspacecomponents
END INTERFACE OPERATOR(.tspacecomponents.)

!----------------------------------------------------------------------------
!                                                spacecomponents@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-16
! summary: Returns the number of space components of every variable
!
! This function returns the number of space components of every
! physical variable.
! It allocates `ans` with one entry per variable.
! It is available as the operator `.spacecomponents.`.
!
! Examples
!
! - [test 1](|base|DOF/examples/spacecomponents_test_1.F90)
!
! See also: [[obj_spacecomponents2]], [[obj_tspacecomponents]]

INTERFACE OPERATOR(.spacecomponents.)
  MODULE PURE FUNCTION obj_spacecomponents1(obj) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! space components, size is `.tNames. obj`
  END FUNCTION obj_spacecomponents1
END INTERFACE OPERATOR(.spacecomponents.)

!----------------------------------------------------------------------------
!                                                spacecomponents@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-16
! summary: Returns the number of space components of one variable
!
! This function returns the number of space components of the
! physical variable `ivar`.
! It is available as the operator `.spacecomponents.`.
!
! @note
! `ivar` must be between 1 and `.tNames. obj`. The function does not
! check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/spacecomponents_test_1.F90)
!
! See also: [[obj_spacecomponents1]]

INTERFACE OPERATOR(.spacecomponents.)
  MODULE PURE FUNCTION obj_spacecomponents2(obj, ivar) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar
    !! index of the physical variable
    INTEGER(I4B) :: ans
    !! number of space components of the variable
  END FUNCTION obj_spacecomponents2
END INTERFACE OPERATOR(.spacecomponents.)

!----------------------------------------------------------------------------
!                                                ttimecomponents@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-16
! summary: Returns the number of variables that have time components
!
! This function counts the physical variables that have time
! components.
! A variable has time components when its number of time components
! is greater than 1.
! It is available as the operator `.ttimecomponents.`.
!
! Examples
!
! - [test 1](|base|DOF/examples/timecomponents_test_1.F90)
!
! See also: [[obj_timecomponents1]], [[obj_timecomponents2]]

INTERFACE OPERATOR(.ttimecomponents.)
  MODULE PURE FUNCTION obj_ttimecomponents(obj) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B) :: ans
    !! number of variables with time components
  END FUNCTION obj_ttimecomponents
END INTERFACE OPERATOR(.ttimecomponents.)

!----------------------------------------------------------------------------
!                                                timecomponents@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-16
! summary: Returns the number of time components of every variable
!
! This function returns the number of time components of every
! physical variable.
! It allocates `ans` with one entry per variable.
! It is available as the operator `.timecomponents.`.
!
! Examples
!
! - [test 1](|base|DOF/examples/timecomponents_test_1.F90)
!
! See also: [[obj_timecomponents2]], [[obj_ttimecomponents]]

INTERFACE OPERATOR(.timecomponents.)
  MODULE PURE FUNCTION obj_timecomponents1(obj) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! time components, size is `.tNames. obj`
  END FUNCTION obj_timecomponents1
END INTERFACE OPERATOR(.timecomponents.)

!----------------------------------------------------------------------------
!                                                timecomponents@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-16
! summary: Returns the number of time components of one variable
!
! This function returns the number of time components of the
! physical variable `ivar`.
! It is available as the operator `.timecomponents.`.
!
! @note
! `ivar` must be between 1 and `.tNames. obj`. The function does not
! check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/timecomponents_test_1.F90)
!
! See also: [[obj_timecomponents1]]

INTERFACE OPERATOR(.timecomponents.)
  MODULE PURE FUNCTION obj_timecomponents2(obj, ivar) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar
    !! index of the physical variable
    INTEGER(I4B) :: ans
    !! number of time components of the variable
  END FUNCTION obj_timecomponents2
END INTERFACE OPERATOR(.timecomponents.)

!----------------------------------------------------------------------------
!                                                               EQ@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns true if two DOF objects are equal
!
! This function is the operator `.EQ.` for `DOF_`.
! It returns `.TRUE.` when both objects have the same storage format,
! the same `map` and the same `valmap`.
! The first column of `map`, which holds the names, is not compared.
!
! It returns `.FALSE.` when `map` or `valmap` is allocated in one object
! only, or when their shapes differ.
! Two objects that are not initiated are equal.
!
! Examples
!
! - [test 1](|base|DOF/examples/EQ_test_1.F90)
! - [test 2](|base|DOF/examples/EQ_test_2.F90)
!
! See also: [[obj_isNE]]

INTERFACE OPERATOR(.EQ.)
  MODULE PURE FUNCTION obj_isEqual(obj1, obj2) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj1
    !! first degree of freedom object
    TYPE(DOF_), INTENT(IN) :: obj2
    !! second degree of freedom object
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the objects are equal
  END FUNCTION obj_isEqual
END INTERFACE OPERATOR(.EQ.)

!----------------------------------------------------------------------------
!                                                               NE@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns true if two DOF objects are not equal
!
! This function is the operator `.NE.` for `DOF_`.
! It returns the opposite of `obj1 .EQ. obj2`.
!
! Examples
!
! - [test 1](|base|DOF/examples/EQ_test_1.F90)
! - [test 2](|base|DOF/examples/EQ_test_2.F90)
!
! See also: [[obj_isEqual]]

INTERFACE OPERATOR(.NE.)
  MODULE PURE FUNCTION obj_isNE(obj1, obj2) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj1
    !! first degree of freedom object
    TYPE(DOF_), INTENT(IN) :: obj2
    !! second degree of freedom object
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the objects differ
  END FUNCTION obj_isNE
END INTERFACE OPERATOR(.NE.)

!----------------------------------------------------------------------------
!                                                        GetIDOF@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns the idof of a space and time component
!
! This function returns the idof of one space component and one time
! component. It does not use a DOF object.
! The idof is `spacecompo + (timecompo - 1) * tspacecompo`.
!
! @note
! This is an expert level routine. It returns the idof within one
! variable, not the global idof of `obj`.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIDOF_test_1.F90)
!
! See also: [[obj_GetIDOF5]], [[obj_GetIDOF6]], [[obj_GetIDOF2]]

INTERFACE GetIDOF
  MODULE PURE FUNCTION obj_GetIDOF1(spacecompo, timecompo, tspacecompo) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
    INTEGER(I4B), INTENT(IN) :: tspacecompo
    !! total number of space components
    INTEGER(I4B) :: ans
    !! idof
  END FUNCTION obj_GetIDOF1
END INTERFACE GetIDOF

!----------------------------------------------------------------------------
!                                                        GetIDOF@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns the global idof of a space and time component
!
! This function returns the global idof of one space component and one
! time component of the physical variable `ivar`.
!
! @note
! `ivar` must be between 1 and `.tNames. obj`. The components must lie
! in the range of `ivar`. The function does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIDOF_test_1.F90)
!
! See also: [[obj_GetIDOF3]], [[obj_GetIDOF4]], [[obj_GetIDOF7]]

INTERFACE GetIDOF
  MODULE PURE FUNCTION obj_GetIDOF2(obj, ivar, spacecompo, timecompo) &
    RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar
    !! index of the physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the variable
    INTEGER(I4B) :: ans
    !! global idof
  END FUNCTION obj_GetIDOF2
END INTERFACE GetIDOF

!----------------------------------------------------------------------------
!                                                        GetIDOF@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns the global idofs of several time components
!
! This function returns the global idof of each time component in
! `timecompo` of the physical variable `ivar`, for one space component.
!
! @note
! `ivar` must be between 1 and `.tNames. obj`. The components must lie
! in the range of `ivar`. The function does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIDOF_test_1.F90)
!
! See also: [[obj_GetIDOF2]], [[obj_GetIDOF4]], [[obj_GetIDOF5]]

INTERFACE GetIDOF
  MODULE PURE FUNCTION obj_GetIDOF3(obj, ivar, spacecompo, timecompo) &
    RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar
    !! index of the physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the variable
    INTEGER(I4B) :: ans(SIZE(timecompo))
    !! idof of each time component
  END FUNCTION obj_GetIDOF3
END INTERFACE GetIDOF

!----------------------------------------------------------------------------
!                                                        GetIDOF@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns the global idofs of several space components
!
! This function returns the global idof of each space component in
! `spacecompo` of the physical variable `ivar`, for one time component.
!
! @note
! `ivar` must be between 1 and `.tNames. obj`. The components must lie
! in the range of `ivar`. The function does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIDOF_test_1.F90)
!
! See also: [[obj_GetIDOF2]], [[obj_GetIDOF3]], [[obj_GetIDOF6]]

INTERFACE GetIDOF
  MODULE PURE FUNCTION obj_GetIDOF4(obj, ivar, spacecompo, timecompo) &
    RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar
    !! index of the physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the variable
    INTEGER(I4B) :: ans(SIZE(spacecompo))
    !! idof of each space component
  END FUNCTION obj_GetIDOF4
END INTERFACE GetIDOF

!----------------------------------------------------------------------------
!                                                        GetIDOF@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns the idofs of several time components
!
! This function returns the idof of one space component, for each time
! component in `timecompo`.
! It does not use a DOF object.
! The idof is `spacecompo + (timecompo - 1) * tspacecompo`.
!
! @note
! This is an expert level routine. It returns the idof within one
! variable, not the global idof of `obj`.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIDOF_test_1.F90)
!
! See also: [[obj_GetIDOF1]], [[obj_GetIDOF6]], [[obj_GetIDOF3]]

INTERFACE GetIDOF
  MODULE PURE FUNCTION obj_GetIDOF5(spacecompo, timecompo, tspacecompo) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components
    INTEGER(I4B), INTENT(IN) :: tspacecompo
    !! total number of space components
    INTEGER(I4B) :: ans(SIZE(timecompo))
    !! idof of each time component
  END FUNCTION obj_GetIDOF5
END INTERFACE GetIDOF

!----------------------------------------------------------------------------
!                                                        GetIDOF@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns the idofs of several space components
!
! This function returns the idof of each space component in
! `spacecompo`, for one time component.
! It does not use a DOF object.
! The idof is `spacecompo + (timecompo - 1) * tspacecompo`.
!
! @note
! This is an expert level routine. It returns the idof within one
! variable, not the global idof of `obj`.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIDOF_test_1.F90)
!
! See also: [[obj_GetIDOF1]], [[obj_GetIDOF5]], [[obj_GetIDOF4]]

INTERFACE GetIDOF
  MODULE PURE FUNCTION obj_GetIDOF6(spacecompo, timecompo, tspacecompo) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
    INTEGER(I4B), INTENT(IN) :: tspacecompo
    !! total number of space components
    INTEGER(I4B) :: ans(SIZE(spacecompo))
    !! idof of each space component
  END FUNCTION obj_GetIDOF6
END INTERFACE GetIDOF

!----------------------------------------------------------------------------
!                                                        GetIDOF@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns the global idof from the local idof of a variable
!
! This function converts a local idof of the physical variable `ivar`
! into a global idof of `obj`.
! The local idof counts the degrees of freedom of `ivar` from 1.
! The global idof counts the degrees of freedom of all variables.
!
! For example, take a velocity with 2 space components and 1 time
! component. Its two local idofs are 1 and 2. Suppose it is the second
! variable and the first variable has 3 degrees of freedom. Then the
! global idofs are 4 and 5.
!
! @note
! `ivar` must be between 1 and `.tNames. obj`. The function does not
! check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIDOF_test_1.F90)
!
! See also: [[obj_GetIDOF8]], [[obj_GetIDOF2]]

INTERFACE GetIDOF
  MODULE PURE FUNCTION obj_GetIDOF7(obj, ivar, idof) &
    RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar
    !! index of the physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! local idof of the variable, from 1 to `obj.tDOF.ivar`
    INTEGER(I4B) :: ans
    !! global idof
  END FUNCTION obj_GetIDOF7
END INTERFACE GetIDOF

!----------------------------------------------------------------------------
!                                                        GetIDOF@GetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns all global idofs of a physical variable
!
! This function returns the global idof of every degree of freedom of
! the physical variable `ivar`.
! The idofs are consecutive, starting at the first idof of `ivar`.
!
! @note
! `ivar` must be between 1 and `.tNames. obj`. The function does not
! check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIDOF_test_1.F90)
!
! See also: [[obj_GetIDOF7]]

INTERFACE GetIDOF
  MODULE PURE FUNCTION obj_GetIDOF8(obj, ivar) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
    INTEGER(I4B), INTENT(IN) :: ivar
    !! index of the physical variable
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! global idofs of the variable, size is `obj.tDOF.ivar`
  END FUNCTION obj_GetIDOF8
END INTERFACE GetIDOF

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the location of a global idof at one node
!
! This function returns the location in the vector of the global degree
! of freedom `idof` at the node `nodenum`.
! It is like `GetIndex`, but it returns a single location.
!
! @note
! The idofs count continuously over all variables. The idofs of the
! second variable do not start from 1.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetNodeLoc_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetNodeLoc2]], [[obj_GetNodeLoc3]], [[obj_GetNodeLoc5]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc1(obj, nodenum, idof) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
    INTEGER(I4B) :: ans
    !! location of the degree of freedom in the vector
  END FUNCTION obj_GetNodeLoc1
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the locations of one global idof at several nodes
!
! This function returns the locations in the vector of the global
! degree of freedom `idof` at each node of `nodenum`.
!
! @note
! The idofs count continuously over all variables. The idofs of the
! second variable do not start from 1.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetNodeLoc_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetNodeLoc_2]], [[obj_GetNodeLoc1]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc2(obj, nodenum, idof) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
    INTEGER(I4B) :: ans(SIZE(nodenum))
    !! locations of `nodenum`
  END FUNCTION obj_GetNodeLoc2
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                               GetNodeLoc_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns node locations of one idof without allocation
!
! This subroutine returns the locations of one global degree of freedom
! at several nodes.
! It writes the locations into `ans(1:tsize)`.
!
! @note
! `ans` must have at least `SIZE(nodenum)` entries.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc__test_1.F90)
!
! See also: [[obj_GetNodeLoc2]]

INTERFACE GetNodeLoc_
  MODULE PURE SUBROUTINE obj_GetNodeLoc_2(obj, nodenum, idof, ans, tsize)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations of `nodenum`, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, equal to `SIZE(nodenum)`
  END SUBROUTINE obj_GetNodeLoc_2
END INTERFACE GetNodeLoc_

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the locations of several global idofs at one node
!
! This function returns the locations in the vector of several global
! degrees of freedom at the node `nodenum`.
!
! @note
! The idofs count continuously over all variables. The idofs of the
! second variable do not start from 1.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetNodeLoc_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetNodeLoc_3]], [[obj_GetNodeLoc1]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc3(obj, nodenum, idof) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! global degree of freedom numbers
    INTEGER(I4B) :: ans(SIZE(idof))
    !! locations of `idof`
  END FUNCTION obj_GetNodeLoc3
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                               GetNodeLoc_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns node locations of several idofs without allocation
!
! This subroutine returns the locations of several global degrees of
! freedom at the node `nodenum`.
! It writes the locations into `ans(1:tsize)`.
!
! @note
! `ans` must have at least `SIZE(idof)` entries.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc__test_1.F90)
!
! See also: [[obj_GetNodeLoc3]]

INTERFACE GetNodeLoc_
  MODULE PURE SUBROUTINE obj_GetNodeLoc_3(obj, nodenum, idof, ans, tsize)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! global degree of freedom numbers
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations of `idof`, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, equal to `SIZE(idof)`
  END SUBROUTINE obj_GetNodeLoc_3
END INTERFACE GetNodeLoc_

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the start, end and stride of a global idof
!
! This function returns where the global degree of freedom `idof`
! lives in the vector.
! It takes no node number.
! The result holds the start, the end and the stride.
! The values of `idof` are then found in `vec(istart:iend:stride)`.
!
! With `FMT_NODES` storage, the start is `idof`. The end is the length
! of the whole vector. The stride is the total number of idofs.
! With `FMT_DOF` storage, the stride is 1.
!
! @note
! The idofs count continuously over all variables. The idofs of the
! second variable do not start from 1.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetNodeLoc_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetNodeLoc1]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc4(obj, idof) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
    INTEGER(I4B) :: ans(3)
    !! `ans(1)` is the start, `ans(2)` the end, `ans(3)` the stride
  END FUNCTION obj_GetNodeLoc4
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the location of a local idof at one node
!
! This function returns the location of one degree of freedom at the
! node `nodenum`.
! The degree of freedom `idof` is local to the variable `ivar`.
! It counts the idofs of `ivar` from 1.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetNodeLoc_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetNodeLoc6]], [[obj_GetNodeLoc1]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc5(obj, nodenum, ivar, idof) &
    RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number of the variable
    INTEGER(I4B) :: ans
    !! location of the degree of freedom in the vector
  END FUNCTION obj_GetNodeLoc5
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the locations of a local idof at several nodes
!
! This function returns the locations of one degree of freedom at
! several nodes.
! The degree of freedom `idof` is local to the variable `ivar`.
! It counts the idofs of `ivar` from 1.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetNodeLoc_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetNodeLoc_6]], [[obj_GetNodeLoc5]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc6(obj, nodenum, ivar, idof) &
    RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number of the variable
    INTEGER(I4B) :: ans(SIZE(nodenum))
    !! locations of `nodenum`
  END FUNCTION obj_GetNodeLoc6
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                       GetNodeLoc_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns node locations of a local idof without allocation
!
! This subroutine returns the locations of one degree of freedom at
! several nodes.
! The degree of freedom `idof` is local to the variable `ivar`.
! It writes the locations into `ans(1:tsize)`.
!
! @note
! `ans` must have at least `SIZE(nodenum)` entries.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc__test_1.F90)
!
! See also: [[obj_GetNodeLoc6]]

INTERFACE GetNodeLoc_
  MODULE PURE SUBROUTINE obj_GetNodeLoc_6(obj, nodenum, ivar, idof, &
                                          ans, tsize)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number of the variable
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations of `nodenum`, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, equal to `SIZE(nodenum)`
  END SUBROUTINE obj_GetNodeLoc_6
END INTERFACE GetNodeLoc_

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the location of a node from space and time components
!
! This function returns the location of one degree of freedom at the
! node `nodenum`.
! The variable `ivar`, a space component and a time component select
! the degree of freedom.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetNodeLoc_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetNodeLoc5]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc7(obj, nodenum, ivar, spacecompo, &
                                       timecompo) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the variable
    INTEGER(I4B) :: ans
    !! location of the degree of freedom in the vector
  END FUNCTION obj_GetNodeLoc7
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the locations of a space and time component at nodes
!
! This function returns the locations in the vector of one degree of
! freedom at each node of `nodenum`.
! The variable `ivar`, a space component and a time component select
! the degree of freedom.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_GetNodeLoc_8]], [[obj_GetNodeLoc7]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc8(obj, nodenum, ivar, spacecompo, &
                                       timecompo) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the variable
    INTEGER(I4B) :: ans(SIZE(nodenum))
    !! locations of `nodenum`
  END FUNCTION obj_GetNodeLoc8
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                              GetNodeLoc_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns node locations of a space and time component
!   without allocation
!
! This subroutine returns the locations of one degree of freedom at
! several nodes.
! The variable `ivar`, a space component and a time component select
! the degree of freedom.
! It writes the locations into `ans(1:tsize)`.
!
! @note
! `ans` must have at least `SIZE(nodenum)` entries.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc__test_1.F90)
!
! See also: [[obj_GetNodeLoc8]]

INTERFACE GetNodeLoc_
  MODULE PURE SUBROUTINE obj_GetNodeLoc_8(obj, nodenum, ivar, spacecompo, &
                                          timecompo, ans, tsize)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the variable
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations of `nodenum`, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, equal to `SIZE(nodenum)`
  END SUBROUTINE obj_GetNodeLoc_8
END INTERFACE GetNodeLoc_

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the locations of several local idofs at one node
!
! This function returns the locations of several degrees of freedom at
! the node `nodenum`.
! Each degree of freedom in `idof` is local to the variable `ivar`.
! It counts the idofs of `ivar` from 1.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetNodeLoc_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetNodeLoc_9]], [[obj_GetNodeLoc5]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc9(obj, nodenum, ivar, idof) &
    RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! local degree of freedom numbers of the variable
    INTEGER(I4B) :: ans(SIZE(idof))
    !! locations of `idof`
  END FUNCTION obj_GetNodeLoc9
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                               GetNodeLoc_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns node locations of several local idofs without
!   allocation
!
! This subroutine returns the locations of several degrees of freedom at
! the node `nodenum`.
! Each degree of freedom in `idof` is local to the variable `ivar`.
! It writes the locations into `ans(1:tsize)`.
!
! @note
! `ans` must have at least `SIZE(idof)` entries.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc__test_1.F90)
!
! See also: [[obj_GetNodeLoc9]]

INTERFACE GetNodeLoc_
  MODULE PURE SUBROUTINE obj_GetNodeLoc_9(obj, nodenum, ivar, idof, &
                                          ans, tsize)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! local degree of freedom numbers of the variable
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations of `idof`, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, equal to `SIZE(idof)`
  END SUBROUTINE obj_GetNodeLoc_9
END INTERFACE GetNodeLoc_

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the locations of several time components at one node
!
! This function returns the locations of several time components of one
! space component at the node `nodenum`.
! The variable `ivar` and `spacecompo` select the space component.
! The result follows the order of `timecompo`.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_GetNodeLoc_10]], [[obj_GetNodeLoc7]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc10(obj, nodenum, ivar, spacecompo, &
                                        timecompo) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the variable
    INTEGER(I4B) :: ans(SIZE(timecompo))
    !! locations of `timecompo`
  END FUNCTION obj_GetNodeLoc10
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns node locations of several time components without
!   allocation
!
! This subroutine returns the locations of several time components of
! one space component at the node `nodenum`.
! The variable `ivar` and `spacecompo` select the space component.
! It writes the locations into `ans(1:tsize)`.
!
! @note
! `ans` must have at least `SIZE(timecompo)` entries.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc__test_1.F90)
!
! See also: [[obj_GetNodeLoc10]]

INTERFACE GetNodeLoc_
  MODULE PURE SUBROUTINE obj_GetNodeLoc_10(obj, nodenum, ivar, spacecompo, &
                                           timecompo, ans, tsize)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the variable
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations of `timecompo`, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, equal to `SIZE(timecompo)`
  END SUBROUTINE obj_GetNodeLoc_10
END INTERFACE GetNodeLoc_

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the locations of several space components at one node
!
! This function returns the locations of several space components of
! one time component at the node `nodenum`.
! The variable `ivar` and `timecompo` select the time component.
! The result follows the order of `spacecompo`.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_GetNodeLoc_11]], [[obj_GetNodeLoc7]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc11(obj, nodenum, ivar, spacecompo, &
                                        timecompo) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the variable
    INTEGER(I4B) :: ans(SIZE(spacecompo))
    !! locations of `spacecompo`
  END FUNCTION obj_GetNodeLoc11
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                                GetNodeLoc_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns node locations of several space components without
!   allocation
!
! This subroutine returns the locations of several space components of
! one time component at the node `nodenum`.
! The variable `ivar` and `timecompo` select the time component.
! It writes the locations into `ans(1:tsize)`.
!
! @note
! `ans` must have at least `SIZE(spacecompo)` entries.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc__test_1.F90)
!
! See also: [[obj_GetNodeLoc11]]

INTERFACE GetNodeLoc_
  MODULE PURE SUBROUTINE obj_GetNodeLoc_11(obj, nodenum, ivar, spacecompo, &
                                           timecompo, ans, tsize)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the variable
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations of `spacecompo`, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, equal to `SIZE(spacecompo)`
  END SUBROUTINE obj_GetNodeLoc_11
END INTERFACE GetNodeLoc_

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the locations of several time components at nodes
!
! This function returns the locations of several time components of
! one space component at each node of `nodenum`.
! The result lists all time components of the first node.
! Then it lists those of the second node, and so on.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
!
! See also: [[obj_GetNodeLoc_12]], [[obj_GetNodeLoc10]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc12(obj, nodenum, ivar, spacecompo, &
                                        timecompo) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the variable
    INTEGER(I4B) :: ans(SIZE(timecompo) * SIZE(nodenum))
    !! locations, grouped by node
  END FUNCTION obj_GetNodeLoc12
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                                GetNodeLoc_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns node locations of several time components at nodes
!   without allocation
!
! This subroutine returns the locations of several time components of
! one space component at each node of `nodenum`.
! It writes the locations into `ans(1:tsize)`.
! It lists all time components of the first node.
! Then it lists those of the second node, and so on.
!
! @note
! `ans` must have at least `SIZE(timecompo) * SIZE(nodenum)` entries.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc__test_1.F90)
!
! See also: [[obj_GetNodeLoc12]]

INTERFACE GetNodeLoc_
  MODULE PURE SUBROUTINE obj_GetNodeLoc_12(obj, nodenum, ivar, spacecompo, &
                                           timecompo, ans, tsize)
    TYPE(DOF_), INTENT(IN) :: obj
    !! DOF object
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the variable
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the variable
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations, grouped by node, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`
  END SUBROUTINE obj_GetNodeLoc_12
END INTERFACE GetNodeLoc_

!----------------------------------------------------------------------------
!                                                       GetNodeLoc
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Returns the locations of several space components at several
!   nodes
!
! This function returns the locations of the space components
! `spacecompo` of the variable `ivar` at the time component `timecompo`.
! It does this for every node in `nodenum`.
!
! The size of `ans` is `SIZE(spacecompo) * SIZE(nodenum)`.
! The locations go node by node.
! Within a node, they follow the order of `spacecompo`.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetNodeLoc_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetNodeLoc_13]]

INTERFACE GetNodeLoc
  MODULE PURE FUNCTION obj_GetNodeLoc13(obj, nodenum, ivar, spacecompo, &
                                        timecompo) RESULT(ans)
    TYPE(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! several space components of a physical variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! a time component of a physical variable
    INTEGER(I4B) :: ans(SIZE(spacecompo) * SIZE(nodenum))
    !! locations of the components at `nodenum`
  END FUNCTION obj_GetNodeLoc13
END INTERFACE GetNodeLoc

!----------------------------------------------------------------------------
!                                                              GetNodeLoc_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Gets the locations of several space components at several
!   nodes, no allocation
!
! This routine works like [[obj_GetNodeLoc13]].
! It writes the result into `ans` and does not allocate memory.
! The caller must size `ans` to hold at least
! `SIZE(spacecompo) * SIZE(nodenum)` values.
!
! The locations go node by node.
! Within a node, they follow the order of `spacecompo`.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc__test_1.F90)
!
! See also: [[obj_GetNodeLoc13]]

INTERFACE GetNodeLoc_
  MODULE PURE SUBROUTINE obj_GetNodeLoc_13(obj, nodenum, ivar, spacecompo, &
                                           timecompo, ans, tsize)
    TYPE(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! several space components of a physical variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! a time component of a physical variable
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`
  END SUBROUTINE obj_GetNodeLoc_13
END INTERFACE GetNodeLoc_

!----------------------------------------------------------------------------
!                                                              GetNodeLoc_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-01
! summary: Gets the locations of several DOFs at several nodes in a matrix
!
! This routine writes the locations of the DOFs `idof` at the nodes
! `nodenum` into the matrix `ans`.
! It does not allocate memory.
!
! The argument `storageFMT` sets the layout of `ans`.
! With `NODES_FMT`, each column holds one node and each row one DOF.
! With `DOF_FMT`, each column holds one DOF and each row one node.
!
! @note
! `storageFMT` only sets the layout of `ans`.
! It does not need to match the storage format of `obj`.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetNodeLoc__test_1.F90)

INTERFACE GetNodeLoc_
  MODULE PURE SUBROUTINE obj_GetNodeLoc_14(obj, nodenum, idof, ans, nrow, &
                                           ncol, storageFMT)
    TYPE(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! DOF numbers
    INTEGER(I4B), INTENT(INOUT) :: ans(:, :)
    !! locations, the routine sets only `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `ans`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in `ans`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! `NODES_FMT` gives `nrow = SIZE(idof)` and `ncol = SIZE(nodenum)`.
    !! `DOF_FMT` gives `nrow = SIZE(nodenum)` and `ncol = SIZE(idof)`.
  END SUBROUTINE obj_GetNodeLoc_14
END INTERFACE GetNodeLoc_

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the indices of all DOFs at a node
!
! This function returns the locations of all degrees of freedom at the
! node `nodenum`.
! The size of `ans` is the total number of DOFs in `obj`.
! The value `ans(ii)` is the location of the `ii`-th DOF at `nodenum`.
!
! Use the indices to read values from a [[RealVector_]] or from a plain
! vector of real numbers.
!
! @note
! `nodenum` must not exceed the number of nodes of any physical variable.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIndex_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetIndex_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetIndex_1]]

INTERFACE GetIndex
  MODULE PURE FUNCTION obj_GetIndex1(obj, nodenum) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! locations of all DOFs at `nodenum`
  END FUNCTION obj_GetIndex1
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                                  GetIndex_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Gets the indices of all DOFs at a node, no allocation
!
! This routine works like [[obj_GetIndex1]].
! It writes the result into `ans` and does not allocate memory.
! The caller must size `ans` to hold at least the total number of DOFs.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIndex__test_1.F90)
!
! See also: [[obj_GetIndex1]]

INTERFACE GetIndex_
  MODULE PURE SUBROUTINE obj_GetIndex_1(obj, nodenum, ans, tsize)
    CLASS(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`
  END SUBROUTINE obj_GetIndex_1
END INTERFACE GetIndex_

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the indices of all DOFs of a variable at a node
!
! This function returns the locations of all degrees of freedom of the
! physical variable `ivar` at the node `nodenum`.
! The size of `ans` is the number of DOFs of `ivar`.
!
! @note
! `nodenum` must not exceed the number of nodes of the variable `ivar`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIndex_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetIndex_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetIndex_2]], [[obj_GetIndex3]]

INTERFACE GetIndex
  MODULE PURE FUNCTION obj_GetIndex2(obj, nodenum, ivar) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! locations of the DOFs of `ivar` at `nodenum`
  END FUNCTION obj_GetIndex2
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                                  GetIndex_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Gets the indices of all DOFs of a variable at a node, no
!   allocation
!
! This routine works like [[obj_GetIndex2]].
! It writes the result into `ans` and does not allocate memory.
! The caller must size `ans` to hold all DOFs of the variable `ivar`.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIndex__test_1.F90)
!
! See also: [[obj_GetIndex2]]

INTERFACE GetIndex_
  MODULE PURE SUBROUTINE obj_GetIndex_2(obj, nodenum, ivar, ans, tsize)
    CLASS(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`
  END SUBROUTINE obj_GetIndex_2
END INTERFACE GetIndex_

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the indices of all DOFs of a named variable at a node
!
! This function works like [[obj_GetIndex2]].
! It selects the physical variable by its name `varname`.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIndex_test_1.F90)
!
! See also: [[obj_GetIndex2]]

INTERFACE GetIndex
  MODULE PURE FUNCTION obj_GetIndex3(obj, nodenum, varname) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    CHARACTER(1), INTENT(IN) :: varname
    !! name of the physical variable
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! locations of the DOFs of the variable at `nodenum`
  END FUNCTION obj_GetIndex3
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the indices of all DOFs at several nodes
!
! This function returns the locations of all degrees of freedom at the
! nodes in `nodenum`.
! The size of `ans` is the total number of DOFs times `SIZE(nodenum)`.
!
! @note
! The indices follow the storage format of `obj`.
! With `FMT_NODES`, they go node by node.
! With `FMT_DOF`, they go DOF by DOF.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIndex_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetIndex_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetIndex_4]]

INTERFACE GetIndex
  MODULE PURE FUNCTION obj_GetIndex4(obj, nodenum) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! locations of all DOFs at `nodenum`
  END FUNCTION obj_GetIndex4
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                                 GetIndex_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Gets the indices of all DOFs at several nodes, no allocation
!
! This routine writes the locations of all degrees of freedom at the
! nodes in `nodenum` into `ans`.
! It does not allocate memory.
! The caller must size `ans` to hold at least the total number of DOFs
! times `SIZE(nodenum)`.
!
! The order of the indices follows the storage format of `obj`.
! With `FMT_NODES`, the indices go node by node.
! With `FMT_DOF`, the indices go DOF by DOF.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIndex__test_1.F90)
!
! See also: [[obj_GetIndex4]]

INTERFACE GetIndex_
  MODULE PURE SUBROUTINE obj_GetIndex_4(obj, nodenum, ans, tsize)
    CLASS(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`
  END SUBROUTINE obj_GetIndex_4
END INTERFACE GetIndex_

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the indices of all DOFs of a variable at several nodes
!
! This function returns the locations of all degrees of freedom of the
! physical variable `ivar` at the nodes in `nodenum`.
! The size of `ans` is the number of DOFs of the variable times
! `SIZE(nodenum)`.
!
! The indices follow the storage format of `obj`.
! With `FMT_NODES`, they go node by node.
! With `FMT_DOF`, they go DOF by DOF.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIndex_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetIndex_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetIndex_5]]

INTERFACE GetIndex
  MODULE PURE FUNCTION obj_GetIndex5(obj, nodenum, ivar) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! locations of the DOFs of the variable at `nodenum`
  END FUNCTION obj_GetIndex5
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                                 GetIndex_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Gets the indices of all DOFs of a variable at several nodes,
!   no allocation
!
! This routine works like [[obj_GetIndex5]].
! It writes the result into `ans` and does not allocate memory.
! The caller must size `ans` to hold at least the number of DOFs of the
! variable times `SIZE(nodenum)`.
!
! The indices follow the storage format of `obj`.
! With `FMT_NODES`, they go node by node.
! With `FMT_DOF`, they go DOF by DOF.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIndex__test_1.F90)
!
! See also: [[obj_GetIndex5]]

INTERFACE GetIndex_
  MODULE PURE SUBROUTINE obj_GetIndex_5(obj, nodenum, ivar, ans, tsize)
    CLASS(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! locations, the routine sets only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`
  END SUBROUTINE obj_GetIndex_5
END INTERFACE GetIndex_

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the indices of all DOFs of a named variable at
!   several nodes
!
! This function returns the locations of all degrees of freedom of the
! physical variable `varname` at the nodes in `nodenum`.
! The size of `ans` is the number of DOFs of the variable times
! `SIZE(nodenum)`.
!
! The indices follow the storage format of `obj`.
! With `FMT_NODES`, they go node by node.
! With `FMT_DOF`, they go DOF by DOF.
! You can use them to read values from a `RealVector_` or a Fortran
! vector of real numbers.
!
! @note
! The variable must exist at every node in `nodenum`.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetIndex_test_1.F90)
!   with `FMT_NODES` storage
! - [test 2](|base|DOF/examples/GetIndex_test_2.F90)
!   with `FMT_DOF` storage
!
! See also: [[obj_GetIndex5]]

INTERFACE GetIndex
  MODULE PURE FUNCTION obj_GetIndex6(obj, nodenum, varname) RESULT(ans)
    CLASS(DOF_), INTENT(IN) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    CHARACTER(1), INTENT(IN) :: varname
    !! name of the physical variable
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! locations of the DOFs of the variable at `nodenum`
  END FUNCTION obj_GetIndex6
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

INTERFACE GetIndex
  MODULE PROCEDURE obj_GetNodeLoc5
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

INTERFACE GetIndex
  MODULE PROCEDURE obj_GetNodeLoc6
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

INTERFACE GetIndex
  MODULE PROCEDURE obj_GetNodeLoc7
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

INTERFACE GetIndex
  MODULE PROCEDURE obj_GetNodeLoc8
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                                  GetIndex_
!----------------------------------------------------------------------------

INTERFACE GetIndex_
  MODULE PROCEDURE obj_GetNodeLoc_6
END INTERFACE GetIndex_

!----------------------------------------------------------------------------
!                                                         GetIndex
!----------------------------------------------------------------------------

INTERFACE GetIndex_
  MODULE PROCEDURE obj_GetNodeLoc_8
END INTERFACE GetIndex_

END MODULE DOF_GetMethods
