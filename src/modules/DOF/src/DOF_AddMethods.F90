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

MODULE DOF_AddMethods
USE BaseType, ONLY: DOF_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B

IMPLICIT NONE
PRIVATE

PUBLIC :: Add

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to all degrees of freedom at some nodes
!
! Adds `scale * VALUE` to the entries of `vec` that belong to the nodes
! in `nodenum`. This covers every degree of freedom at those nodes.
!
! The storage format of `obj` can be `NODES_FMT` or `DOF_FMT`. It
! decides where each entry sits inside `vec`.
!
! Let `n` be `SIZE(nodenum)` and `m` be `SIZE(VALUE)`. The routine reads
! `VALUE` in one of three ways.
!
! 1. If `m` equals `n`, `VALUE(i)` goes to all degrees of freedom of
!    node `nodenum(i)`.
! 2. If `m` is 1, `VALUE(1)` goes to all degrees of freedom of all nodes.
! 3. Otherwise `m` must be the number of degrees of freedom times `n`.
!    Then `conversion(1)` gives the layout of `VALUE`.
!
! In case 3 the layout of `VALUE` is as follows.
!
! - `obj` in `NODES_FMT` and `conversion(1)` equal to `DOFToNodes`:
!   `VALUE` is in `DOF_FMT` layout.
! - `obj` in `NODES_FMT` and any other `conversion(1)`: `VALUE` is in
!   `NODES_FMT` layout.
! - `obj` in `DOF_FMT` and `conversion(1)` equal to `NodesToDOF`:
!   `VALUE` is in `NODES_FMT` layout.
! - `obj` in `DOF_FMT` and any other `conversion(1)`: `VALUE` is in
!   `DOF_FMT` layout.
!
! @note
! The routine ignores `conversion` when `m` equals `n` or 1.
! @endnote
!
! @note
! `nodenum` must not have repeated entries. A repeated node does not
! add its value twice, and the result is undefined.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/Add_test_1.F90)
!
! See also: [[obj_Add2]], [[obj_Add3]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add1(vec, obj, nodenum, VALUE, scale, &
                             conversion)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers, without repeated entries
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, `SIZE(VALUE)` is `SIZE(nodenum)`, 1, or the
    !! number of degrees of freedom times `SIZE(nodenum)`
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: conversion(1)
    !! layout conversion of `VALUE`: `NONE`, `NodesToDOF` or `DOFToNodes`
  END SUBROUTINE obj_Add1
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds one scaled value to all degrees of freedom at some nodes
!
! Adds `scale * VALUE` to every entry of `vec` that belongs to a node in
! `nodenum`. This covers every degree of freedom at those nodes.
!
! The storage format of `obj` decides where each entry sits inside
! `vec`. It can be `NODES_FMT` or `DOF_FMT`.
!
! @note
! `nodenum` must not have repeated entries. A repeated node does not
! add its value twice, and the result is undefined.
! @endnote
!
! Examples
!
! - [test 2](|base|DOF/examples/Add_test_2.F90)
!
! See also: [[obj_Add1]], [[obj_Add3]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add2(vec, obj, nodenum, VALUE, scale)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers, without repeated entries
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
  END SUBROUTINE obj_Add2
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to one degree of freedom at some nodes
!
! Adds `scale * VALUE` to the entries of `vec` that belong to the
! degree of freedom `idof` at the nodes in `nodenum`.
!
! If `VALUE` has one entry, it goes to every node. Otherwise
! `VALUE(i)` goes to node `nodenum(i)`.
!
! The storage format of `obj` decides where each entry sits inside
! `vec`. It can be `NODES_FMT` or `DOF_FMT`.
!
! @note
! `nodenum` must not have repeated entries. A repeated node does not
! add its value twice, and the result is undefined.
! @endnote
!
! Examples
!
! - [test 3](|base|DOF/examples/Add_test_3.F90)
!
! See also: [[obj_Add4]], [[obj_Add5]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add3(vec, obj, nodenum, VALUE, scale, idof)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers, without repeated entries
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, one entry or `SIZE(nodenum)` entries
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
  END SUBROUTINE obj_Add3
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to one degree of freedom of a variable
!
! Adds `scale * VALUE` to one degree of freedom of the physical variable
! `ivar` at the nodes in `nodenum`. Here `idof` counts inside `ivar`.
!
! The routine finds the global degree of freedom number. Then it works
! like [[obj_Add3]].
!
! Examples
!
! - [test 3](|base|DOF/examples/Add_test_3.F90)
!
! See also: [[obj_Add3]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add4(vec, obj, nodenum, VALUE, scale, ivar, idof)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers, without repeated entries
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, one entry or `SIZE(nodenum)` entries
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number inside `ivar`
  END SUBROUTINE obj_Add4
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to one space-time component of a variable
!
! Adds `scale * VALUE` to the degree of freedom of the physical variable
! `ivar` given by `spacecompo` and `timecompo`. The values go to the
! nodes in `nodenum`.
!
! The routine finds the global degree of freedom number. Then it works
! like [[obj_Add3]].
!
! Examples
!
! - [test 3](|base|DOF/examples/Add_test_3.F90)
!
! See also: [[obj_Add3]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add5(vec, obj, nodenum, VALUE, scale, ivar, &
                             spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers, without repeated entries
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, one entry or `SIZE(nodenum)` entries
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
  END SUBROUTINE obj_Add5
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to one space component at many time steps
!
! Adds `scale * VALUE` to the degrees of freedom of the physical
! variable `ivar` given by the space component `spacecompo` and each
! time component in `timecompo`. The values go to the nodes in
! `nodenum`.
!
! If `VALUE` has one entry, it goes to every location. Otherwise
! `VALUE` has one entry for each node and time component. The entries
! go node by node: all time components of `nodenum(1)` come first.
!
! @note
! `nodenum` and `timecompo` must not have repeated entries. A repeated
! entry does not add its value twice, and the result is undefined.
! @endnote
!
! Examples
!
! - [test 4](|base|DOF/examples/Add_test_4.F90)
!
! See also: [[obj_Add5]], [[obj_Add7]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add6(vec, obj, nodenum, VALUE, scale, ivar, &
                             spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers, without repeated entries
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, one entry or one per node and time component
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components
  END SUBROUTINE obj_Add6
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to many space components at one time step
!
! Adds `scale * VALUE` to the degrees of freedom of the physical
! variable `ivar` given by each space component in `spacecompo` and the
! time component `timecompo`. The values go to the nodes in `nodenum`.
!
! If `VALUE` has one entry, it goes to every location. Otherwise
! `VALUE` has one entry for each node and space component. The entries
! go node by node: all space components of `nodenum(1)` come first.
!
! @note
! `nodenum` and `spacecompo` must not have repeated entries. A repeated
! entry does not add its value twice, and the result is undefined.
! @endnote
!
! Examples
!
! - [test 4](|base|DOF/examples/Add_test_4.F90)
!
! See also: [[obj_Add5]], [[obj_Add6]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add7(vec, obj, nodenum, VALUE, scale, ivar, &
                             spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers, without repeated entries
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, one entry or one per node and space component
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
  END SUBROUTINE obj_Add7
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds one scaled value to all degrees of freedom of one node
!
! Adds `scale * VALUE` to every degree of freedom of the node
! `nodenum`. This covers all physical variables and all components.
!
! Examples
!
! - [test 2](|base|DOF/examples/Add_test_2.F90)
! - [test 6](|base|DOF/examples/Add_test_6.F90)

INTERFACE Add
  MODULE SUBROUTINE obj_Add8(vec, obj, nodenum, VALUE, scale)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to add
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
  END SUBROUTINE obj_Add8
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds one scaled value to one degree of freedom of one node
!
! Adds `scale * VALUE` to the degree of freedom `idof` at the node
! `nodenum`.
!
! Examples
!
! - [test 3](|base|DOF/examples/Add_test_3.F90)
!
! See also: [[obj_Add10]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add9(vec, obj, nodenum, VALUE, scale, idof)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to add
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
  END SUBROUTINE obj_Add9
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds one scaled value to one degree of freedom of a variable
!
! Adds `scale * VALUE` to the degree of freedom `idof` of the physical
! variable `ivar` at the node `nodenum`.
!
! Examples
!
! - [test 3](|base|DOF/examples/Add_test_3.F90)
!
! See also: [[obj_Add9]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add10(vec, obj, nodenum, VALUE, scale, ivar, idof)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to add
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number inside the variable `ivar`
  END SUBROUTINE obj_Add10
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds one scaled value to one space-time component of a node
!
! Adds `scale * VALUE` to the degree of freedom of the physical variable
! `ivar` given by the space component `spacecompo` and the time component
! `timecompo`. The value goes to the node `nodenum`.
!
! Examples
!
! - [test 3](|base|DOF/examples/Add_test_3.F90)
!
! See also: [[obj_Add12]], [[obj_Add13]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add11(vec, obj, nodenum, VALUE, scale, &
                              ivar, spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to add
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
  END SUBROUTINE obj_Add11
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds one scaled value to one space component at many time steps
!
! Adds `scale * VALUE` to the degrees of freedom of the physical
! variable `ivar` given by the space component `spacecompo` and each
! time component in `timecompo`. The value goes to the node `nodenum`.
!
! @note
! `timecompo` must not have repeated entries. A repeated entry does not
! add its value twice, and the result is undefined.
! @endnote
!
! Examples
!
! - [test 4](|base|DOF/examples/Add_test_4.F90)
! - [test 6](|base|DOF/examples/Add_test_6.F90)
!
! See also: [[obj_Add11]], [[obj_Add13]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add12(vec, obj, nodenum, VALUE, scale, &
                              ivar, spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to add
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components
  END SUBROUTINE obj_Add12
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds one scaled value to many space components at one time step
!
! Adds `scale * VALUE` to the degrees of freedom of the physical
! variable `ivar` given by each space component in `spacecompo` and the
! time component `timecompo`. The value goes to the node `nodenum`.
!
! @note
! `spacecompo` must not have repeated entries. A repeated entry does
! not add its value twice, and the result is undefined.
! @endnote
!
! Examples
!
! - [test 4](|base|DOF/examples/Add_test_4.F90)
! - [test 6](|base|DOF/examples/Add_test_6.F90)
!
! See also: [[obj_Add11]], [[obj_Add12]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add13(vec, obj, nodenum, VALUE, scale, &
                              ivar, spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector to add values to
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object, it holds the storage pattern of `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to add
    REAL(DFP), INTENT(IN) :: scale
    !! scale factor of `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
  END SUBROUTINE obj_Add13
END INTERFACE Add

END MODULE DOF_AddMethods
