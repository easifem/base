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

MODULE DOF_ConstructorMethods
USE BaseType, ONLY: DOF_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B

IMPLICIT NONE

PRIVATE

PUBLIC :: Initiate
PUBLIC :: DOF_Pointer
PUBLIC :: DEALLOCATE
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: DOF

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Initiates a `DOF_` object from the description of its variables.
!
! Fills `obj` with the layout of the degrees of freedom (DOFs).
! Each physical variable has a name and a number of nodes.
! It also has a number of space components and of time components.
!
! A variable has `spacecompo * timecompo` DOFs.
! A scalar variable, such as pressure or temperature, has
! `spacecompo = -1`. It has `timecompo` DOFs.
! A time-independent variable has `timecompo = 1`.
!
! A vector variable is one physical variable.
! Each of its components is a separate DOF.
!
! The routine also sets `mapRow` to the number of variables plus one,
! and `valMapSize` to the total number of DOFs plus one. These are the
! sizes of `map` along its rows and of `valMap`.
!
! @note
! `tNodes`, `names`, `spacecompo` and `timecompo` must have the same
! size, one entry per physical variable. Give `tNodes` for every
! variable, even when all variables have the same number of nodes.
! In a debug build the routine stops with an error if the sizes
! differ.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/Initiate_test_1.F90)
! - [test 6](|base|DOF/examples/Initiate_test_6.F90)
!
! See also: [[obj_Constructor1]], [[obj_Constructor2]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate1(obj, tNodes, names, spacecompo, &
                                       timecompo, storagefmt)
    CLASS(DOF_), INTENT(INOUT) :: obj
    !! degree of freedom object to initiate
    INTEGER(I4B), INTENT(IN) :: tNodes(:)
    !! number of nodes of each physical variable
    CHARACTER(1), INTENT(IN) :: names(:)
    !! name of each physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of each physical variable, -1 for a scalar
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of each physical variable, 1 if time independent
    INTEGER(I4B), INTENT(IN) :: storagefmt
    !! storage format, `FMT_DOF` or `FMT_NODES`
  END SUBROUTINE obj_Initiate1
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Allocates a real vector with the size given by a `DOF_` object.
!
! Reallocates `val` to the total number of values stored in `obj`.
! It then sets all values of `val` to zero.
!
! Examples
!
! - [test 2](|base|DOF/examples/Initiate_test_2.F90)
!
! See also: [[obj_Initiate3]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate2(val, obj)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: val(:)
    !! vector to allocate; the routine zeroes it
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
  END SUBROUTINE obj_Initiate2
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-10
! summary: Allocates two real vectors with the size given by a `DOF_`.
!
! Reallocates `Val1` and `Val2` to the total number of values stored in
! `obj`. It then sets all values of both vectors to zero.
!
! Examples
!
! - [test 3](|base|DOF/examples/Initiate_test_3.F90)
!
! See also: [[obj_Initiate2]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate3(Val1, Val2, obj)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: Val1(:), Val2(:)
    !! vectors to allocate; the routine zeroes them
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object
  END SUBROUTINE obj_Initiate3
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                       Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-25
! summary: Copies one `DOF_` object into another.
!
! Copies all fields of `obj2` into `obj1`: the storage format, the
! sizes `mapRow` and `valMapSize`, and the layout arrays
! `map` and `valMap`. The assignment `obj1 = obj2` calls this routine
! too.
!
! The routine first frees the old layout of `obj1`. So if `obj2` has
! no layout, `map` and `valMap` of `obj1` are not allocated afterwards.
!
! Examples
!
! - [test 4](|base|DOF/examples/Initiate_test_4.F90)
! - [test 5](|base|DOF/examples/Initiate_test_5.F90)

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate4(obj1, obj2)
    CLASS(DOF_), INTENT(INOUT) :: obj1
    !! destination object
    CLASS(DOF_), INTENT(IN) :: obj2
    !! source object
  END SUBROUTINE obj_Initiate4
END INTERFACE Initiate

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE obj_Initiate4
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                            DOF@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-10
! summary: Returns a new `DOF_` object.
!
! Creates a `DOF_` object from the description of its physical variables.
! The arguments have the same meaning as in [[obj_Initiate1]].
!
! Examples
!
! - [test 1](|base|DOF/examples/DOF_test_1.F90)
!
! See also: [[obj_Initiate1]], [[obj_Constructor2]]

INTERFACE DOF
  MODULE PURE FUNCTION obj_Constructor1(tNodes, names, spacecompo, &
                                        timecompo, storagefmt) RESULT(obj)
    TYPE(DOF_) :: obj
    !! new degree of freedom object
    INTEGER(I4B), INTENT(IN) :: tNodes(:)
    !! number of nodes of each physical variable
    CHARACTER(1), INTENT(IN) :: names(:)
    !! name of each physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of each physical variable, -1 for a scalar
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of each physical variable, 1 if time independent
    INTEGER(I4B), INTENT(IN) :: storagefmt
    !! storage format, `FMT_DOF` or `FMT_NODES`
  END FUNCTION obj_Constructor1
END INTERFACE DOF

!----------------------------------------------------------------------------
!                                                     DOF_Pointer@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-10
! summary: Returns a pointer to a new `DOF_` object.
!
! Allocates a `DOF_` object and initiates it from the description of its
! physical variables. The arguments have the same meaning as in
! [[obj_Initiate1]].
!
! Examples
!
! - [test 1](|base|DOF/examples/DOF_Pointer_test_1.F90)
!
! See also: [[obj_Initiate1]], [[obj_Constructor1]]

INTERFACE DOF_Pointer
  MODULE FUNCTION obj_Constructor2(tNodes, names, spacecompo, timecompo, &
                                   storagefmt) RESULT(obj)
    CLASS(DOF_), POINTER :: obj
    !! pointer to the new degree of freedom object
    INTEGER(I4B), INTENT(IN) :: tNodes(:)
    !! number of nodes of each physical variable
    CHARACTER(1), INTENT(IN) :: names(:)
    !! name of each physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of each physical variable, -1 for a scalar
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of each physical variable, 1 if time independent
    INTEGER(I4B), INTENT(IN) :: storagefmt
    !! storage format, `FMT_DOF` or `FMT_NODES`
  END FUNCTION obj_Constructor2
END INTERFACE DOF_Pointer

!----------------------------------------------------------------------------
!                                                 Deallocate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-10
! summary: Deallocates the data of a `DOF_` object.
!
! Frees the arrays `map` and `valMap` of `obj`.
! Nothing happens if they are not allocated.
! It also resets the other fields to their default values:
! `storageFMT` to `FMT_NODES`, `mapRow` and `valMapSize` to 0.
!
! Examples
!
! - [test 1](|base|DOF/examples/Deallocate_test_1.F90)
! - [test 2](|base|DOF/examples/Deallocate_test_2.F90)

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE obj_Deallocate(obj)
    CLASS(DOF_), INTENT(INOUT) :: obj
    !! degree of freedom object
  END SUBROUTINE obj_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DOF_ConstructorMethods
