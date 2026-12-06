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

MODULE RealVector_GetValueMethods
USE GlobalData, ONLY: DFP, I4B, LGT
USE BaseType, ONLY: DOF_, RealVector_

IMPLICIT NONE
PRIVATE

PUBLIC :: GetValue
PUBLIC :: GetValue_

INTERFACE GetValue_
MODULE PROCEDURE obj_GetValue1, obj_GetValue2, obj_GetValue3, obj_GetValue4, &
    obj_GetValue5, obj_GetValue6, obj_GetValue7, obj_GetValue8, &
    obj_GetValue9, obj_GetValue10, obj_GetValue11, obj_GetValue15, &
    obj_GetValue24
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies a strided range of `obj` into another `RealVector_`
!
! This routine copies `obj%val(istart:iend:stride)` into
! `VALUE%val(1:n)`, where `n = (iend - istart + stride) / stride`.
! A negative `stride` reads the range backwards, with `istart` larger
! than `iend`.
!
! If `VALUE%val` has at least `n` entries, the routine keeps its size
! and leaves `VALUE%val(n+1:)` unchanged.
! Otherwise it allocates `VALUE%val` with `n` entries.
!
! Examples
!
! - [test 1](|base|RealVector/examples/GetValue_test_1.F90)
! - [test 11](|base|RealVector/examples/GetValue_test_11.F90)
!
! See also: [[obj_GetValue_27]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue1(obj, VALUE, istart, iend, stride)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! source vector
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range in `obj`
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! destination vector, gets the range in `VALUE%val(1:n)`
  END SUBROUTINE obj_GetValue1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies the values of one degree of freedom of `obj`
!
! This routine copies the nodal values of the degree of freedom `idof`
! of `obj` into `VALUE%val(1:n)`. `n` is the number of nodes of `idof`.
! It reads the first index, last index and stride of `idof` from
! `dofobj`, the map of `obj`.
! Then it works like [[obj_GetValue1]].
!
! Examples
!
! - [test 2](|base|RealVector/examples/GetValue_test_2.F90)
! - [test 11](|base|RealVector/examples/GetValue_test_11.F90)
!
! See also: [[obj_GetValue1]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue2(obj, dofobj, VALUE, idof)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! source vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! destination vector, gets the values in `VALUE%val(1:n)`
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number
  END SUBROUTINE obj_GetValue2
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies the values of one degree of freedom of `obj`
!
! This routine works like [[obj_GetValue2]].
! You choose the degree of freedom with `idof`, a local number of the
! physical variable `ivar`.
!
! Examples
!
! - [test 2](|base|RealVector/examples/GetValue_test_2.F90)
! - [test 11](|base|RealVector/examples/GetValue_test_11.F90)
!
! See also: [[obj_GetValue1]], [[obj_GetValue2]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue3(obj, dofobj, VALUE, ivar, idof)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! source vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! destination vector, gets the values in `VALUE%val(1:n)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom of `ivar`
  END SUBROUTINE obj_GetValue3
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies the values of one degree of freedom of `obj`
!
! This routine works like [[obj_GetValue2]].
! You choose the degree of freedom with the space and time components
! of the physical variable `ivar`.
!
! Examples
!
! - [test 2](|base|RealVector/examples/GetValue_test_2.F90)
! - [test 11](|base|RealVector/examples/GetValue_test_11.F90)
!
! See also: [[obj_GetValue1]], [[obj_GetValue2]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue4(obj, dofobj, VALUE, ivar, &
                                  spaceCompo, timeCompo)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! source vector
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! destination vector, gets the values in `VALUE%val(1:n)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of `ivar`
  END SUBROUTINE obj_GetValue4
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies one degree of freedom of `obj` into `VALUE`
!
! This routine copies the values of degree of freedom `idofobj` of `obj`
! into degree of freedom `idofvalue` of `VALUE`.
! Allocate `VALUE` before the call.
!
! Examples
!
! - [test 3](|base|RealVector/examples/GetValue_test_3.F90)
!
! See also: [[obj_GetValue6]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue5(obj, dofobj, idofobj, &
                                  VALUE, dofvalue, idofvalue)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idofobj
    !! degree of freedom of `obj` to copy
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! vector to write to
    TYPE(DOF_), INTENT(IN) :: dofvalue
    !! degree of freedom map of `VALUE`
    INTEGER(I4B), INTENT(IN) :: idofvalue
    !! degree of freedom of `VALUE` to write
  END SUBROUTINE obj_GetValue5
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies several degrees of freedom of `obj` into `VALUE`
!
! This routine copies degree of freedom `idofobj(ii)` of `obj` into
! degree of freedom `idofvalue(ii)` of `VALUE`.
! It repeats this for each entry of `idofobj`.
! Allocate `VALUE` before the call.
!
! @note
! `idofvalue` must have at least `SIZE(idofobj)` entries.
! @endnote
!
! Examples
!
! - [test 3](|base|RealVector/examples/GetValue_test_3.F90)
!
! See also: [[obj_GetValue5]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue6(obj, dofobj, idofobj, &
                                  VALUE, dofvalue, idofvalue)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idofobj(:)
    !! degrees of freedom of `obj` to copy
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! vector to write to
    TYPE(DOF_), INTENT(IN) :: dofvalue
    !! degree of freedom map of `VALUE`
    INTEGER(I4B), INTENT(IN) :: idofvalue(:)
    !! degrees of freedom of `VALUE` to write
  END SUBROUTINE obj_GetValue6
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies one degree of freedom of `obj` into `VALUE`
!
! This routine copies one degree of freedom of `obj` into one degree of
! freedom of `VALUE`.
! You choose each degree of freedom with a local number `idofobj` or
! `idofvalue` of a physical variable `ivarobj` or `ivarvalue`.
! Allocate `VALUE` before the call.
!
! Examples
!
! - [test 3](|base|RealVector/examples/GetValue_test_3.F90)
!
! See also: [[obj_GetValue8]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue7(obj, dofobj, ivarobj, idofobj, &
                                  VALUE, dofvalue, ivarvalue, idofvalue)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivarobj
    !! physical variable of `obj`
    INTEGER(I4B), INTENT(IN) :: idofobj
    !! local degree of freedom of `ivarobj`
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! vector to write to
    TYPE(DOF_), INTENT(IN) :: dofvalue
    !! degree of freedom object for value
    INTEGER(I4B), INTENT(IN) :: ivarvalue
    !! physical variable for value
    INTEGER(I4B), INTENT(IN) :: idofvalue
    !! local degree of freedom of physical variable for value
  END SUBROUTINE obj_GetValue7
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies several degrees of freedom of `obj` into `VALUE`
!
! This routine copies degree of freedom `idofobj(ii)` of `ivarobj` in
! `obj` into degree of freedom `idofvalue(ii)` of `ivarvalue` in `VALUE`.
! It repeats this for each entry of `idofobj`.
! Allocate `VALUE` before the call.
!
! @note
! `idofvalue` must have at least `SIZE(idofobj)` entries.
! @endnote
!
! Examples
!
! - [test 3](|base|RealVector/examples/GetValue_test_3.F90)
!
! See also: [[obj_GetValue7]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue8(obj, dofobj, ivarobj, idofobj, &
                                  VALUE, dofvalue, ivarvalue, idofvalue)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object for obj
    INTEGER(I4B), INTENT(IN) :: ivarobj
    !! physical variable for obj
    INTEGER(I4B), INTENT(IN) :: idofobj(:)
    !! local degree of freedom of physical variable for obj
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! vector to write to
    TYPE(DOF_), INTENT(IN) :: dofvalue
    !! degree of freedom object for value
    INTEGER(I4B), INTENT(IN) :: ivarvalue
    !! physical variable for value
    INTEGER(I4B), INTENT(IN) :: idofvalue(:)
    !! local degree of freedom of physical variable for value
  END SUBROUTINE obj_GetValue8
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies one degree of freedom of `obj` into `VALUE`
!
! This routine copies one degree of freedom of `obj` into one degree of
! freedom of `VALUE`.
! You choose each degree of freedom with the space and time components
! of a physical variable.
! Allocate `VALUE` before the call.
!
! Examples
!
! - [test 4](|base|RealVector/examples/GetValue_test_4.F90)
!
! See also: [[obj_GetValue10]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue9(obj, dofobj, ivarobj, &
                    spaceCompoObj, timeCompoObj, VALUE, dofvalue, ivarvalue, &
                                  spaceCompoValue, timeCompoValue)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivarobj
    !! physical variable for obj
    INTEGER(I4B), INTENT(IN) :: spaceCompoObj
    !! space component for obj
    INTEGER(I4B), INTENT(IN) :: timeCompoObj
    !! time component for obj
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! vector to write to
    TYPE(DOF_), INTENT(IN) :: dofvalue
    !! dof for value
    INTEGER(I4B), INTENT(IN) :: ivarvalue
    !! physical variable for value
    INTEGER(I4B), INTENT(IN) :: spaceCompoValue
    !! space component for value
    INTEGER(I4B), INTENT(IN) :: timeCompoValue
    !! time component for value
  END SUBROUTINE obj_GetValue9
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies several time components of `obj` into `VALUE`
!
! This routine copies one degree of freedom of `obj` into `VALUE`.
! The source has space component `spaceCompoObj` and time component
! `timeCompoObj(ii)`.
! The target has space component `spaceCompoValue` and time component
! `timeCompoValue(ii)`.
! It repeats this for each entry of `timeCompoObj`.
! Allocate `VALUE` before the call.
!
! @note
! `timeCompoValue` must have at least `SIZE(timeCompoObj)` entries.
! @endnote
!
! Examples
!
! - [test 4](|base|RealVector/examples/GetValue_test_4.F90)
!
! See also: [[obj_GetValue9]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue10(obj, dofobj, ivarobj, &
                    spaceCompoObj, timeCompoObj, VALUE, dofvalue, ivarvalue, &
                                   spaceCompoValue, timeCompoValue)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivarobj
    !! physical variable for obj
    INTEGER(I4B), INTENT(IN) :: spaceCompoObj
    !! space component for obj
    INTEGER(I4B), INTENT(IN) :: timeCompoObj(:)
    !! time component for obj
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! vector to write to
    TYPE(DOF_), INTENT(IN) :: dofvalue
    !! dof value
    INTEGER(I4B), INTENT(IN) :: ivarvalue
    !! physical variable for value
    INTEGER(I4B), INTENT(IN) :: spaceCompoValue
    !! space compoenent for value
    INTEGER(I4B), INTENT(IN) :: timeCompoValue(:)
    !! time component for value
  END SUBROUTINE obj_GetValue10
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                   GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-19
! summary: Copies several space components of `obj` into `VALUE`
!
! This routine copies degrees of freedom of `obj` into `VALUE`.
! For each `ii`, the source has space component `spaceCompoObj(ii)`
! and time component `timeCompoObj`.
! The target has space component `spaceCompoValue(ii)` and time
! component `timeCompoValue`.
! It repeats this for each entry of `spaceCompoObj`.
! Allocate `VALUE` before the call.
!
! @note
! `spaceCompoValue` must have at least `SIZE(spaceCompoObj)` entries.
! @endnote
!
! Examples
!
! - [test 4](|base|RealVector/examples/GetValue_test_4.F90)
!
! See also: [[obj_GetValue9]], [[obj_GetValue10]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue11(obj, dofobj, ivarobj, &
                    spaceCompoObj, timeCompoObj, VALUE, dofvalue, ivarvalue, &
                                   spaceCompoValue, timeCompoValue)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivarobj
    !! physical variable of `obj`
    INTEGER(I4B), INTENT(IN) :: spaceCompoObj(:)
    !! space components of `obj`
    INTEGER(I4B), INTENT(IN) :: timeCompoObj
    !! time component of `obj`
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! vector to write to
    TYPE(DOF_), INTENT(IN) :: dofvalue
    !! degree of freedom map of `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivarvalue
    !! physical variable of `VALUE`
    INTEGER(I4B), INTENT(IN) :: spaceCompoValue(:)
    !! space components of `VALUE`
    INTEGER(I4B), INTENT(IN) :: timeCompoValue
    !! time component of `VALUE`
  END SUBROUTINE obj_GetValue11
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns some degrees of freedom at some nodes in one vector
!
! This routine returns the values of the degrees of freedom `idof` at
! the nodes listed in `nodenum`.
! It resizes `VALUE` and writes the result there.
! `storageFMT` sets the order of the values in `VALUE`.
! Use `DOF_FMT` to group the values by degree of freedom.
! Use `NODES_FMT` to group them by node.
!
! Examples
!
! - [test 5](|base|RealVector/examples/GetValue_test_5.F90)
!
! See also: [[obj_GetValue13]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue12(obj, dofobj, idof, VALUE, &
                                   storageFMT, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to read
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! returned values
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `DOF_FMT` or `NODES_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue12
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns some degrees of freedom at all nodes in one vector
!
! This routine returns the values of the degrees of freedom `idof` at
! all nodes.
! It resizes `VALUE` and writes the result there.
! `storageFMT` sets the order of the values in `VALUE`.
! Use `DOF_FMT` to group the values by degree of freedom.
! Use `NODES_FMT` to group them by node.
!
! Examples
!
! - [test 6](|base|RealVector/examples/GetValue_test_6.F90)
!
! See also: [[obj_GetValue12]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue13(obj, dofobj, idof, VALUE, &
                                   storageFMT)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to read
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! returned values
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `DOF_FMT` or `NODES_FMT`
  END SUBROUTINE obj_GetValue13
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns some degrees of freedom at all nodes as a matrix
!
! This routine returns the values of the degrees of freedom `idof` at
! all nodes.
! It resizes `VALUE` and writes the result there.
! Row `ii` holds the values of degree of freedom `idof(ii)`.
! Column `jj` holds the values at the `jj`-th node.
!
! If `force3D` is true, `VALUE` has three rows.
!
! Examples
!
! - [test 7](|base|RealVector/examples/GetValue_test_7.F90)
!
! See also: [[obj_GetValue13]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue14(obj, dofobj, idof, VALUE, &
                                   force3D)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to read
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:, :)
    !! returned values, one row per entry of `idof`, one column per node
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: force3D
    !! if true, the matrix has three rows
  END SUBROUTINE obj_GetValue14
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-20
! summary: Returns one degree of freedom at one node
!
! This routine returns the value of one degree of freedom at the node
! `nodenum`.
! The degree of freedom is the local number `idof` of the physical
! variable `ivar`.
!
! Examples
!
! - [test 8](|base|RealVector/examples/GetValue_test_8.F90)
!
! See also: [[obj_GetValue16]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue15(obj, dofobj, ivar, idof, &
                                   VALUE, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom of `ivar`
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! returned value
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
  END SUBROUTINE obj_GetValue15
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-20
! summary: Returns one degree of freedom at some nodes
!
! This routine returns the values of one degree of freedom at the nodes
! listed in `nodenum`.
! The degree of freedom is the local number `idof` of the physical
! variable `ivar`.
! It resizes `VALUE` and writes the result there.
! It has one entry for each node of `nodenum`, in the same order.
!
! Examples
!
! - [test 8](|base|RealVector/examples/GetValue_test_8.F90)
!
! See also: [[obj_GetValue15]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue16(obj, dofobj, ivar, idof, &
                                   VALUE, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom of `ivar`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! returned values, one per entry of `nodenum`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue16
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-20
! summary: Returns all degrees of freedom of a variable at some nodes
!
! This routine returns the values of all degrees of freedom of the
! physical variable `ivar` at the nodes listed in `nodenum`.
! It resizes `VALUE` and writes the result there.
! The order of the values follows the storage format of `dofobj`.
! With `DOF_FMT`, the values come degree of freedom by degree of freedom.
! The first degree of freedom comes first, at all nodes of `nodenum`.
! The next degree of freedom follows, and so on.
! With `NODES_FMT`, the values come node by node.
!
! Examples
!
! - [test 8](|base|RealVector/examples/GetValue_test_8.F90)
!
! See also: [[obj_GetValue16]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue17(obj, dofobj, ivar, VALUE, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! returned values, `SIZE(nodenum)` times the number of
    !! degrees of freedom of `ivar`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue17
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                  GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-20
! summary: Returns one space-time component at some nodes
!
! This routine returns the values of one degree of freedom at the nodes
! listed in `nodenum`.
! `spaceCompo` and `timeCompo` select the degree of freedom of the
! physical variable `ivar`.
! It resizes `VALUE` and writes the result there.
! It has one entry for each node of `nodenum`, in the same order.
!
! Examples
!
! - [test 8](|base|RealVector/examples/GetValue_test_8.F90)
!
! See also: [[obj_GetValue16]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue18(obj, dofobj, ivar, spaceCompo, &
                                   timeCompo, VALUE, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of `ivar`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! returned values, one per entry of `nodenum`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue18
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-20
! summary: Returns one degree of freedom at all nodes
!
! This routine returns the values of the degree of freedom `idof` at
! all nodes.
! It resizes `VALUE` and writes the result there.
! It has one entry for each node.
!
! Examples
!
! - [test 9](|base|RealVector/examples/GetValue_test_9.F90)
!
! See also: [[obj_GetValue20]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue19(obj, dofobj, VALUE, idof)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! returned values, one per node
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number
  END SUBROUTINE obj_GetValue19
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                  GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-20
! summary: Returns one degree of freedom of a variable at all nodes
!
! This routine returns the values of one degree of freedom of the
! physical variable `ivar` at all nodes.
! The degree of freedom is the local number `idof` of `ivar`.
! It resizes `VALUE` and writes the result there.
!
! Examples
!
! - [test 9](|base|RealVector/examples/GetValue_test_9.F90)
!
! See also: [[obj_GetValue19]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue20(obj, dofobj, VALUE, ivar, idof)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! returned values, one per node
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom of `ivar`
  END SUBROUTINE obj_GetValue20
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-20
! summary: Returns one space-time component of a variable at all nodes
!
! This routine returns the values of one degree of freedom of the
! physical variable `ivar` at all nodes.
! `spaceCompo` and `timeCompo` select the degree of freedom.
! It resizes `VALUE` and writes the result there.
! `VALUE` has one entry for each node.
!
! Examples
!
! - [test 9](|base|RealVector/examples/GetValue_test_9.F90)
!   with `ivar`, `spaceCompo` and `timeCompo`
!
! See also: [[obj_GetValue20]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue21(obj, dofobj, VALUE, ivar, &
                                   spaceCompo, timeCompo)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! returned values, one per node
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of `ivar`
  END SUBROUTINE obj_GetValue21
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns some degrees of freedom at some nodes in one vector
!
! This routine returns the values of the degrees of freedom `idof` at
! the nodes listed in `nodenum`.
! It resizes `VALUE` to `SIZE(idof) * SIZE(nodenum)` and writes the
! result there.
! The values follow the storage format of `dofobj`.
! With `DOF_FMT`, the values of one degree of freedom stay together.
! With `NODES_FMT`, the values of one node stay together.
!
! Examples
!
! - [test 5](|base|RealVector/examples/GetValue_test_5.F90)
!   shows the call without `storageFMT`
!
! See also: [[obj_GetValue12]], [[obj_GetValue23]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue22(obj, dofobj, idof, VALUE, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to read
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! returned values, `SIZE(idof) * SIZE(nodenum)` entries
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue22
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns some degrees of freedom at all nodes in one vector
!
! This routine returns the values of the degrees of freedom `idof` at
! all nodes.
! It resizes `VALUE` and writes the result there.
! The values follow the storage format of `dofobj`.
! With `DOF_FMT`, the values of one degree of freedom stay together.
! With `NODES_FMT`, the values of one node stay together.
!
! Examples
!
! - [test 6](|base|RealVector/examples/GetValue_test_6.F90)
!   shows the call without `storageFMT`
!
! See also: [[obj_GetValue13]], [[obj_GetValue22]]

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue23(obj, dofobj, idof, VALUE)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to read
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: VALUE(:)
    !! returned values
  END SUBROUTINE obj_GetValue23
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-10
! summary: Copies one `RealVector_` into another
!
! This routine copies all entries of `obj` into `VALUE`.
! After the call, `VALUE%val` has the size of `obj%val` and lower bound 1.
!
! @note
! `VALUE%val` can be unallocated, smaller or larger than `obj%val`.
! The routine keeps `VALUE%val` only when its size is right
! and its lower bound is 1.
! Otherwise it allocates `VALUE%val` again.
! If `obj%val` is not allocated, `VALUE%val` becomes unallocated.
! @endnote
!
! Examples
!
! - [test 10](|base|RealVector/examples/GetValue_test_10.F90)
!   copies into a vector of the same size
! - [test 12](|base|RealVector/examples/GetValue_test_12.F90)
!   copies into an unallocated, smaller or larger vector

INTERFACE GetValue
  MODULE SUBROUTINE obj_GetValue24(obj, VALUE)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(RealVector_), INTENT(INOUT) :: VALUE
    !! vector to write to
  END SUBROUTINE obj_GetValue24
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                   GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns some degrees of freedom at some nodes, no allocation
!
! This routine does the same as [[obj_GetValue12]].
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! `storageFMT` sets the order of the values in `VALUE`.
! Use `DOF_FMT` to group the values by degree of freedom.
! Use `NODES_FMT` to group them by node.
!
! @note
! `VALUE` needs at least `SIZE(idof) * SIZE(nodenum)` entries.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/GetValue__test_1.F90)
!
! See also: [[obj_GetValue12]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_12(obj, dofobj, idof, VALUE, &
                                    tsize, storageFMT, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to read
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `DOF_FMT` or `NODES_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue_12
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns some degrees of freedom at all nodes, no allocation
!
! This routine does the same as [[obj_GetValue13]].
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! `storageFMT` sets the order of the values in `VALUE`.
! Use `DOF_FMT` to group the values by degree of freedom.
! Use `NODES_FMT` to group them by node.
!
! @note
! `VALUE` needs one entry for each node and each entry of `idof`.
! @endnote
!
! Examples
!
! - [test 2](|base|RealVector/examples/GetValue__test_2.F90)
!
! See also: [[obj_GetValue13]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_13(obj, dofobj, idof, VALUE, &
                                    tsize, storageFMT)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to read
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `DOF_FMT` or `NODES_FMT`
  END SUBROUTINE obj_GetValue_13
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns some degrees of freedom at all nodes as a matrix,
!   no allocation
!
! This routine does the same as [[obj_GetValue14]].
! It does not resize `VALUE`.
! It writes the block `VALUE(1:nrow, 1:ncol)` and leaves the rest
! unchanged.
! Row `ii` holds the values of degree of freedom `idof(ii)`.
! Column `jj` holds the values at the `jj`-th node.
!
! If `force3D` is true, `VALUE` has three rows.
!
! Examples
!
! - [test 3](|base|RealVector/examples/GetValue__test_3.F90)
!
! See also: [[obj_GetValue14]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_14(obj, dofobj, idof, VALUE, &
                                    nrow, ncol, force3D)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to read
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! returned values, written to `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `VALUE`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: force3D
    !! if true, the matrix has three rows
  END SUBROUTINE obj_GetValue_14
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns one degree of freedom at some nodes, no allocation
!
! This routine does the same as [[obj_GetValue16]].
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! The degree of freedom is the local number `idof` of the physical
! variable `ivar`.
! `VALUE` has one entry for each node of `nodenum`, in the same order.
!
! @note
! `VALUE` needs at least `SIZE(nodenum)` entries.
! @endnote
!
! Examples
!
! - [test 4](|base|RealVector/examples/GetValue__test_4.F90)
!
! See also: [[obj_GetValue16]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_16(obj, dofobj, ivar, idof, &
                                    VALUE, tsize, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom of `ivar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue_16
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-20
! summary: Returns all degrees of freedom of a variable at some nodes,
!   no allocation
!
! This routine does the same as [[obj_GetValue17]].
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! The order of the values follows the storage format of `dofobj`.
! With `DOF_FMT`, the values come degree of freedom by degree of freedom.
! The first degree of freedom comes first, at all nodes of `nodenum`.
! The next degree of freedom follows, and so on.
! With `NODES_FMT`, the values come node by node.
!
! @note
! `VALUE` needs one entry for each node of `nodenum` and each degree of
! freedom of `ivar`.
! @endnote
!
! Examples
!
! - [test 4](|base|RealVector/examples/GetValue__test_4.F90)
!
! See also: [[obj_GetValue17]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_17(obj, dofobj, ivar, VALUE, &
                                    tsize, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue_17
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                  GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns one space-time component at some nodes, no allocation
!
! This routine does the same as [[obj_GetValue18]].
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! `spaceCompo` and `timeCompo` select the degree of freedom of the
! physical variable `ivar`.
! `VALUE` has one entry for each node of `nodenum`, in the same order.
!
! @note
! `VALUE` needs at least `SIZE(nodenum)` entries.
! @endnote
!
! Examples
!
! - [test 4](|base|RealVector/examples/GetValue__test_4.F90)
!
! See also: [[obj_GetValue18]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_18(obj, dofobj, ivar, spaceCompo, &
                                    timeCompo, VALUE, tsize, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of `ivar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue_18
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns one degree of freedom at all nodes, no allocation
!
! This routine does the same as [[obj_GetValue19]].
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! `idof` is the global number of the degree of freedom.
!
! @note
! `VALUE` needs one entry for each node of the degree of freedom.
! @endnote
!
! Examples
!
! - [test 5](|base|RealVector/examples/GetValue__test_5.F90)
!
! See also: [[obj_GetValue19]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_19(obj, dofobj, VALUE, tsize, idof)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom
  END SUBROUTINE obj_GetValue_19
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                 GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns one degree of freedom of a variable at all nodes,
!   no allocation
!
! This routine does the same as [[obj_GetValue20]].
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! The degree of freedom is the local number `idof` of the physical
! variable `ivar`.
!
! @note
! `VALUE` needs one entry for each node of the degree of freedom.
! @endnote
!
! Examples
!
! - [test 5](|base|RealVector/examples/GetValue__test_5.F90)
!
! See also: [[obj_GetValue20]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_20(obj, dofobj, VALUE, tsize, &
                                    ivar, idof)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom of `ivar`
  END SUBROUTINE obj_GetValue_20
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns one space-time component of a variable at all nodes,
!   no allocation
!
! This routine does the same as [[obj_GetValue21]].
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! `spaceCompo` and `timeCompo` select the degree of freedom of the
! physical variable `ivar`.
!
! @note
! `VALUE` needs one entry for each node of the degree of freedom.
! @endnote
!
! Examples
!
! - [test 5](|base|RealVector/examples/GetValue__test_5.F90)
!
! See also: [[obj_GetValue21]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_21(obj, dofobj, VALUE, tsize, ivar, &
                                    spaceCompo, timeCompo)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spaceCompo
    !! space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: timeCompo
    !! time component of `ivar`
  END SUBROUTINE obj_GetValue_21
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns some degrees of freedom at some nodes in one vector,
!   no allocation
!
! This routine does the same as [[obj_GetValue22]].
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! The order of the values follows the storage format of `dofobj`.
! With `DOF_FMT`, the values come degree of freedom by degree of freedom.
! The first entry of `idof` comes first, at all nodes of `nodenum`.
! The next entry of `idof` follows, and so on.
! With `NODES_FMT`, the values come node by node.
!
! @note
! `VALUE` needs one entry for each node of `nodenum` and each entry of
! `idof`.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/GetValue__test_1.F90)
!
! See also: [[obj_GetValue22]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_22(obj, dofobj, idof, VALUE, &
                                    tsize, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! global degrees of freedom to read
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue_22
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                  GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns some degrees of freedom at all nodes in one vector,
!   no allocation
!
! This routine does the same as [[obj_GetValue23]].
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! The order of the values follows the storage format of `dofobj`.
! With `DOF_FMT`, the values come degree of freedom by degree of freedom.
! The first entry of `idof` comes first, at all nodes.
! The next entry of `idof` follows, and so on.
! With `NODES_FMT`, the values come node by node.
!
! @note
! `VALUE` needs one entry for each node of each degree of freedom in
! `idof`.
! @endnote
!
! Examples
!
! - [test 2](|base|RealVector/examples/GetValue__test_2.F90)
!
! See also: [[obj_GetValue23]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_23(obj, dofobj, idof, VALUE, tsize)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! global degrees of freedom to read
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
  END SUBROUTINE obj_GetValue_23
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns some degrees of freedom at some nodes as a matrix,
!   no allocation
!
! This routine copies the values of the degrees of freedom `idof` at the
! nodes `nodenum` into the matrix `VALUE`.
! It does not resize `VALUE`.
! It writes the block `VALUE(1:nrow, 1:ncol)` and leaves the rest
! unchanged.
! `storageFMT` sets the layout of the matrix.
!
! - With `DOF_FMT`, each column holds one degree of freedom.
!   `nrow` is `SIZE(nodenum)` and `ncol` is `SIZE(idof)`.
! - With `NODES_FMT`, each column holds one node.
!   `nrow` is `SIZE(idof)` and `ncol` is `SIZE(nodenum)`.
!
! @note
! `storageFMT` is the layout of `VALUE`, not of `dofobj`.
! @endnote
!
! If `storageFMT` is neither `DOF_FMT` nor `NODES_FMT`, the routine
! does not write `VALUE` and sets `nrow` and `ncol` to 0.
! A debug build also prints an error message.
!
! Examples
!
! - [test 3](|base|RealVector/examples/GetValue__test_3.F90)
! - [test 8](|base|RealVector/examples/GetValue__test_8.F90)
!   uses an unknown `storageFMT`
!
! See also: [[obj_GetValue_25]], [[obj_GetValue_14]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_24(obj, dofobj, idof, VALUE, nrow, ncol, &
                                    storageFMT, nodenum)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! global degrees of freedom to read
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! returned values, written to `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `VALUE`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! layout of `VALUE`, `DOF_FMT` or `NODES_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
  END SUBROUTINE obj_GetValue_24
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns some degrees of freedom at all nodes as a matrix,
!   no allocation
!
! This routine copies the values of the degrees of freedom `idof` at all
! nodes into the matrix `VALUE`.
! It does not resize `VALUE`.
! It writes the block `VALUE(1:nrow, 1:ncol)` and leaves the rest
! unchanged.
! `storageFMT` sets the layout of the matrix.
!
! - With `DOF_FMT`, each column holds one degree of freedom.
!   `nrow` is the number of nodes and `ncol` is `SIZE(idof)`.
! - With `NODES_FMT`, each column holds one node.
!   `nrow` is `SIZE(idof)` and `ncol` is the number of nodes.
!
! @note
! `storageFMT` is the layout of `VALUE`, not of `dofobj`.
! @endnote
!
! If `storageFMT` is neither `DOF_FMT` nor `NODES_FMT`, the routine
! does not write `VALUE` and sets `nrow` and `ncol` to 0.
! A debug build also prints an error message.
!
! Examples
!
! - [test 3](|base|RealVector/examples/GetValue__test_3.F90)
! - [test 8](|base|RealVector/examples/GetValue__test_8.F90)
!   uses an unknown `storageFMT`
!
! See also: [[obj_GetValue_24]], [[obj_GetValue_14]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_25(obj, dofobj, idof, VALUE, nrow, ncol, &
                                    storageFMT)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! global degrees of freedom to read
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! returned values, written to `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `VALUE`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! layout of `VALUE`, `DOF_FMT` or `NODES_FMT`
  END SUBROUTINE obj_GetValue_25
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the entries of `obj` at given indices, no allocation
!
! This routine copies the entries `obj%val(nodenum)` into `VALUE`.
! It does not resize `VALUE`.
! It writes the first `tsize` entries of `VALUE` and leaves the rest
! unchanged.
! `VALUE(ii)` is the entry of `obj` at index `nodenum(ii)`.
! This routine ignores the degree of freedom layout.
!
! @note
! `VALUE` needs at least `SIZE(nodenum)` entries.
! @endnote
!
! Examples
!
! - [test 6](|base|RealVector/examples/GetValue__test_6.F90)

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_26(obj, nodenum, VALUE, tsize)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! indices of the entries to read
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
  END SUBROUTINE obj_GetValue_26
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns a strided range of `obj`, no allocation
!
! This routine copies the entries `istart`, `istart + stride`, ... up to
! `iend` of `obj` into `VALUE`.
! It does not resize `VALUE`.
! It writes `VALUE(1:tsize)` and leaves the rest unchanged.
! `tsize` is `(iend - istart + stride) / stride`.
! A negative `stride` reads the range backwards, with `istart` larger
! than `iend`.
! An empty range gives `tsize = 0`.
!
! @note
! `VALUE` needs at least `tsize` entries.
! @endnote
!
! Examples
!
! - [test 6](|base|RealVector/examples/GetValue__test_6.F90)
!
! See also: [[obj_GetValue_28]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_27(obj, istart, iend, stride, VALUE, tsize)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range to read
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values, written to `VALUE(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
  END SUBROUTINE obj_GetValue_27
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns a strided range of `obj` into a strided range of
!   `VALUE`, no allocation
!
! This routine copies the entries `istart`, `istart + stride`, ... up to
! `iend` of `obj` into `VALUE`.
! It does not resize `VALUE`.
! The first entry goes to `VALUE(istart_value)`.
! The next entries follow with step `stride_value`.
! `tsize` is `(iend - istart + stride) / stride`.
! A negative `stride` reads the range backwards, with `istart` larger
! than `iend`.
! A negative `stride_value` writes `VALUE` backwards from
! `istart_value`.
! An empty range gives `tsize = 0`.
!
! @note
! `VALUE` needs room for `tsize` entries from `istart_value` with step
! `stride_value`.
! @endnote
!
! @note
! The range `istart_value:iend_value:stride_value` must have `tsize`
! entries.
! The routine uses `iend_value` only for this check.
! In a debug build it stops with an error when the lengths differ.
! A release build does not check, and writes `tsize` entries.
! @endnote
!
! Examples
!
! - [test 6](|base|RealVector/examples/GetValue__test_6.F90)
! - [test 7](|base|RealVector/examples/GetValue__test_7.F90)
!   uses negative strides
!
! See also: [[obj_GetValue_27]]

INTERFACE GetValue_
  MODULE SUBROUTINE obj_GetValue_28(obj, istart, iend, stride, VALUE, &
                                tsize, istart_value, iend_value, stride_value)
    TYPE(RealVector_), INTENT(IN) :: obj
    !! vector to read from
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range to read
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! returned values
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written to `VALUE`
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! first index, last index and step of the range written in `VALUE`;
    !! `iend_value` is used only for a debug check
  END SUBROUTINE obj_GetValue_28
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE RealVector_GetValueMethods
