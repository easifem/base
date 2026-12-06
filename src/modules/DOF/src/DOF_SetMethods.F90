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

MODULE DOF_SetMethods
USE BaseType, ONLY: DOF_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B

IMPLICIT NONE
PRIVATE

PUBLIC :: Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set all dofs at several nodes of a vector
!
! Sets the values of all degrees of freedom (dofs) at the nodes
! `nodenum` in `vec`. Let `n = SIZE(nodenum)`, `m = SIZE(VALUE)` and
! `tdof` be the total number of dofs in `obj`.
!
! 1. If `m == n`, every dof at node `nodenum(i)` gets `VALUE(i)`.
! 2. If `m == 1`, every dof at every node gets `VALUE(1)`.
! 3. If `m == tdof * n`, each dof at each node gets its own value.
!    `conversion(1)` sets the order of the entries of `VALUE`.
!
! Any other `m` is an error. In debug mode the program stops with
! `ERROR STOP`. In release mode `vec` does not change.
!
! In case 3, the constants come from `GlobalData`.
! With the `DOF_FMT` storage of `obj`:
!
! - `NodesToDOF` means `VALUE` holds all dofs of node 1, then all dofs
!   of node 2, and so on.
! - Any other value means `VALUE` holds all nodes of dof 1, then all
!   nodes of dof 2, and so on.
!
! With the `NODES_FMT` storage of `obj`:
!
! - `DOFToNodes` means `VALUE` holds all nodes of dof 1, then all nodes
!   of dof 2, and so on.
! - Any other value means `VALUE` holds all dofs of node 1, then all
!   dofs of node 2, and so on.
!
! Examples
!
! - [test 1](|base|DOF/examples/Set_test_1.F90)

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set1(vec, obj, nodenum, VALUE, conversion)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the values
    CLASS(DOF_), INTENT(IN) :: obj
    !! `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    INTEGER(I4B), INTENT(IN) :: conversion(1)
    !! ordering of `VALUE`, one of `DOFToNodes`, `NodesToDOF`, `None`.
    !! It matters only when `SIZE(VALUE) == tdof * SIZE(nodenum)`.
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! nodal values of all dofs defined inside `obj`.
    !! The size is 1, `SIZE(nodenum)` or `tdof * SIZE(nodenum)`.
  END SUBROUTINE obj_Set1
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set all dofs at several nodes of a vector to one value
!
! Sets every degree of freedom (dof) at the nodes `nodenum` in `vec` to
! `VALUE`.
!
! Examples
!
! - [test 2](|base|DOF/examples/Set_test_2.F90)
!
! See also: [[obj_Set8]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set2(vec, obj, nodenum, VALUE)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the values
    CLASS(DOF_), INTENT(IN) :: obj
    !! `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value given to every dof at the nodes
  END SUBROUTINE obj_Set2
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one global dof at several nodes of a vector
!
! Sets one degree of freedom (dof) at the nodes `nodenum` in `vec`.
! The dof is the global dof number `idof`.
!
! 1. If `SIZE(VALUE) == SIZE(nodenum)`, node `nodenum(i)` gets
!    `VALUE(i)`.
! 2. Otherwise, every node gets `VALUE(1)`.
!
! @note
! In [[DOF_]], `idof` counts over all physical variables without a
! restart. The first dof of the second variable does not start from 1.
! @endnote
!
! Examples
!
! - [test 3](|base|DOF/examples/Set_test_3.F90)
!
! See also: [[obj_Set9]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set3(vec, obj, nodenum, VALUE, idof)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the values
    CLASS(DOF_), INTENT(IN) :: obj
    !! Object `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! nodal values of dof `idof`.
    !! The size is `SIZE(nodenum)` or 1.
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom in `obj`
  END SUBROUTINE obj_Set3
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one dof of a physical variable at several nodes
!
! Sets one degree of freedom (dof) at the nodes `nodenum` in `vec`.
! The dof is the local dof `idof` of the physical variable `ivar`.
!
! 1. If `SIZE(VALUE) == SIZE(nodenum)`, node `nodenum(i)` gets
!    `VALUE(i)`.
! 2. Otherwise, every node gets `VALUE(1)`.
!
! Examples
!
! - [test 4](|base|DOF/examples/Set_test_4.F90)
!
! See also: [[obj_Set10]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set4(vec, obj, nodenum, VALUE, ivar, idof)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the values
    CLASS(DOF_), INTENT(IN) :: obj
    !! Object `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! nodal values of dof `idof`.
    !! The size is `SIZE(nodenum)` or 1.
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom in the physical variable `ivar`
  END SUBROUTINE obj_Set4
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one space-time component at several nodes
!
! Sets one degree of freedom (dof) at the nodes `nodenum` in `vec`.
! The physical variable `ivar`, the space component `spacecompo` and
! the time component `timecompo` select the dof.
!
! 1. If `SIZE(VALUE) == SIZE(nodenum)`, node `nodenum(i)` gets
!    `VALUE(i)`.
! 2. Otherwise, every node gets `VALUE(1)`.
!
! Examples
!
! - [test 5](|base|DOF/examples/Set_test_5.F90)
!
! See also: [[obj_Set11]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set5(vec, obj, nodenum, VALUE, ivar, &
                                  spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the values
    CLASS(DOF_), INTENT(IN) :: obj
    !! Object `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! nodal values of the selected dof.
    !! The size is `SIZE(nodenum)` or 1.
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the physical variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the physical variable
  END SUBROUTINE obj_Set5
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one space component at several nodes and time components
!
! Sets several degrees of freedom (dofs) at the nodes `nodenum` in
! `vec`. The physical variable `ivar`, the space component
! `spacecompo` and the time components `timecompo` select the dofs.
!
! 1. If `SIZE(VALUE) == SIZE(nodenum) * SIZE(timecompo)`, the selected
!    entries of `vec` take the array `VALUE`. `VALUE` is ordered node
!    by node. Inside a node it follows the order of `timecompo`.
! 2. Otherwise, every selected entry gets `VALUE(1)`.
!
! Examples
!
! - [test 6](|base|DOF/examples/Set_test_6.F90)
! - [test 8](|base|DOF/examples/Set_test_8.F90)
!
! See also: [[obj_Set12]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set6(vec, obj, nodenum, VALUE, ivar, &
                                  spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the values
    CLASS(DOF_), INTENT(IN) :: obj
    !! Object `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! nodal values of the selected dofs
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the physical variable
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the physical variable
  END SUBROUTINE obj_Set6
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set several space components at several nodes, one time component
!
! Sets several degrees of freedom (dofs) at the nodes `nodenum` in
! `vec`. The physical variable `ivar`, the space components
! `spacecompo` and the time component `timecompo` select the dofs.
!
! 1. If `SIZE(VALUE) == SIZE(nodenum) * SIZE(spacecompo)`, the selected
!    entries of `vec` take the array `VALUE`. `VALUE` is ordered node
!    by node. Inside a node it follows the order of `spacecompo`.
! 2. Otherwise, every selected entry gets `VALUE(1)`.
!
! Examples
!
! - [test 7](|base|DOF/examples/Set_test_7.F90)
! - [test 8](|base|DOF/examples/Set_test_8.F90)
!
! See also: [[obj_Set13]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set7(vec, obj, nodenum, VALUE, ivar, &
                                  spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the values
    CLASS(DOF_), INTENT(IN) :: obj
    !! Object `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! nodal values of the selected dofs
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the physical variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the physical variable
  END SUBROUTINE obj_Set7
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set all dofs at one node of a vector to one value
!
! Sets every degree of freedom (dof) at the node `nodenum` in `vec` to
! `VALUE`.
!
! Examples
!
! - [test 2](|base|DOF/examples/Set_test_2.F90)
!
! See also: [[obj_Set2]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set8(vec, obj, nodenum, VALUE)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the value
    CLASS(DOF_), INTENT(IN) :: obj
    !! `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value given to every dof at the node
  END SUBROUTINE obj_Set8
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one global dof at one node of a vector
!
! Sets one entry of `vec`. The entry belongs to the node `nodenum` and
! the global degree of freedom (dof) number `idof`. It becomes `VALUE`.
!
! @note
! In [[DOF_]], `idof` counts over all physical variables without a
! restart. The first dof of the second variable does not start from 1.
! @endnote
!
! Examples
!
! - [test 3](|base|DOF/examples/Set_test_3.F90)
!
! See also: [[obj_Set3]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set9(vec, obj, nodenum, VALUE, idof)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the value
    CLASS(DOF_), INTENT(IN) :: obj
    !! Object `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value of dof `idof` at the node
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom in `obj`
  END SUBROUTINE obj_Set9
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one dof of a physical variable at one node
!
! Sets one entry of `vec`. The entry belongs to the node `nodenum`, the
! physical variable `ivar` and its local degree of freedom (dof)
! `idof`. It becomes `VALUE`.
!
! @note
! `idof` counts inside the variable `ivar`. It starts from 1 for every
! variable.
! @endnote
!
! Examples
!
! - [test 4](|base|DOF/examples/Set_test_4.F90)
!
! See also: [[obj_Set4]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set10(vec, obj, nodenum, VALUE, ivar, idof)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the value
    CLASS(DOF_), INTENT(IN) :: obj
    !! object `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value of dof `idof` at the node
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom in physical variable
  END SUBROUTINE obj_Set10
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one space-time component at one node
!
! Sets one degree of freedom (dof) at the node `nodenum` in `vec` to
! `VALUE`. The physical variable `ivar`, the space component
! `spacecompo` and the time component `timecompo` select the dof.
!
! Examples
!
! - [test 5](|base|DOF/examples/Set_test_5.F90)
!
! See also: [[obj_Set5]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set11(vec, obj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the value
    CLASS(DOF_), INTENT(IN) :: obj
    !! Object `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value of the selected dof at the node
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the physical variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the physical variable
  END SUBROUTINE obj_Set11
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one space component at one node and several time components
!
! Sets several degrees of freedom (dofs) at the node `nodenum` in `vec`
! to `VALUE`. The physical variable `ivar`, the space component
! `spacecompo` and the time components `timecompo` select the dofs.
!
! Examples
!
! - [test 6](|base|DOF/examples/Set_test_6.F90)
!
! See also: [[obj_Set6]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set12(vec, obj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the value
    CLASS(DOF_), INTENT(IN) :: obj
    !! Object `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every selected dof at the node
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of the physical variable
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of the physical variable
  END SUBROUTINE obj_Set12
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@SetMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set several space components at one node, one time component
!
! Sets several degrees of freedom (dofs) at the node `nodenum` in `vec`
! to `VALUE`. The physical variable `ivar`, the space components
! `spacecompo` and the time component `timecompo` select the dofs.
!
! Examples
!
! - [test 7](|base|DOF/examples/Set_test_7.F90)
!
! See also: [[obj_Set7]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set13(vec, obj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    REAL(DFP), INTENT(INOUT) :: vec(:)
    !! vector that receives the value
    CLASS(DOF_), INTENT(IN) :: obj
    !! Object `obj` contains the storage pattern of degrees of freedom
    !! inside `vec`.
    !! This storage pattern can be `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every selected dof at the node
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of the physical variable
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of the physical variable
  END SUBROUTINE obj_Set13
END INTERFACE Set

END MODULE DOF_SetMethods
