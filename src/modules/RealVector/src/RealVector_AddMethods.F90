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

MODULE RealVector_AddMethods
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B

IMPLICIT NONE
PRIVATE

PUBLIC :: Add

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds a scaled scalar to every entry of a real vector
!
! Adds `scale * VALUE` to every entry of `obj%val`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Add_test_1.F90)
!
! See also: [[obj_Add2]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add1(obj, VALUE, scale)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to every entry
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add1
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds a scaled array to a real vector
!
! Computes `obj%val = obj%val + scale * VALUE`.
!
! @note
! `VALUE` must have the same size as `obj%val`.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/Add_test_1.F90)
!
! See also: [[obj_Add1]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add2(obj, VALUE, scale)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, `SIZE(VALUE) = SIZE(obj%val)`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add2
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                        add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-05
! summary: Adds a scaled scalar to one entry of a real vector
!
! Adds `scale * VALUE` to the entry `obj%val(nodenum)`.
!
! Examples
!
! - [test 2](|base|RealVector/examples/Add_test_2.F90)
!
! See also: [[obj_Add4]], [[obj_Add5]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add3(obj, nodenum, VALUE, scale)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! index of the entry to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar to add
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add3
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds a scaled scalar to selected entries of a real vector
!
! Adds `scale * VALUE` to each entry `obj%val(nodenum(i))`.
!
! Examples
!
! - [test 2](|base|RealVector/examples/Add_test_2.F90)
!
! See also: [[obj_Add3]], [[obj_Add5]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add4(obj, nodenum, VALUE, scale)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! indices of the entries to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to each selected entry
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add4
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-05
! summary: Adds scaled values to selected entries of a real vector
!
! Adds `scale * VALUE(i)` to the entry `obj%val(nodenum(i))`.
!
! If `VALUE` has one entry, the routine adds it to every selected entry.
!
! Examples
!
! - [test 2](|base|RealVector/examples/Add_test_2.F90)
!
! See also: [[obj_Add3]], [[obj_Add4]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add5(obj, nodenum, VALUE, scale)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! indices of the entries to update
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, `SIZE(VALUE)` is 1 or `SIZE(nodenum)`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add5
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                          Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds a scaled scalar to a strided range of a real vector
!
! Adds `scale * VALUE` to the entries `obj%val(istart:iend:stride)`.
! A negative `stride` walks the range backwards.
!
! Examples
!
! - [test 3](|base|RealVector/examples/Add_test_3.F90)
! - [test 10](|base|RealVector/examples/Add_test_10.F90)
!
! See also: [[obj_Add7]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add6(obj, istart, iend, stride, VALUE, scale)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to each entry of the range
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add6
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds scaled values to a strided range of a real vector
!
! Adds `scale * VALUE(i)` to the i-th entry of the range
! `obj%val(istart:iend:stride)`.
! A negative `stride` walks the range backwards, so `VALUE(1)` goes
! to `obj%val(istart)`.
! Only the entries of the range change. The number of entries is
! `(iend - istart + stride) / stride`. An empty range changes nothing.
!
! @note
! `SIZE(VALUE)` must be at least the number of entries in the range.
! Extra entries of `VALUE` are not used. In a DEBUG build a shorter
! `VALUE` stops the program with an error.
! @endnote
!
! Examples
!
! - [test 3](|base|RealVector/examples/Add_test_3.F90)
! - [test 10](|base|RealVector/examples/Add_test_10.F90)
! - [test 11](|base|RealVector/examples/Add_test_11.F90)
!
! See also: [[obj_Add6]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add7(obj, istart, iend, stride, VALUE, scale)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, one per entry of the range
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add7
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds scaled values to all degrees of freedom of some nodes
!
! Adds `scale * VALUE` to the degrees of freedom of the nodes in
! `nodenum`. The layout of `obj%val` comes from `dofobj`.
! Let `n = SIZE(nodenum)` and `tdof` be the total number of dofs.
!
! - `SIZE(VALUE) = n`: `VALUE(i)` goes to every dof of `nodenum(i)`.
! - `SIZE(VALUE) = 1`: `VALUE(1)` goes to every dof of every node.
! - `SIZE(VALUE) = tdof * n`: `VALUE` holds one value per dof and node.
!
! In the last case, `VALUE` has the storage format of `dofobj` by
! default. Set `conversion(1)` to `NodesToDOF` for a `DOF_FMT` vector
! and `VALUE` in nodes format. Set it to `DofToNodes` for a
! `NODES_FMT` vector and `VALUE` in dof format.
!
! Examples
!
! - [test 4](|base|RealVector/examples/Add_test_4.F90)
!
! See also: [[obj_Add9]], [[obj_Add10]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add8(obj, dofobj, nodenum, VALUE, &
                             scale, conversion)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, ordered as set by `conversion`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: conversion(1)
    !! storage format of `VALUE`: `NONE`, `DofToNodes` or `NodesToDOF`
  END SUBROUTINE obj_Add8
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds a scaled scalar to all degrees of freedom of some nodes
!
! Adds `scale * VALUE` to every degree of freedom of the nodes in
! `nodenum`. The layout of `obj%val` comes from `dofobj`.
!
! Examples
!
! - [test 4](|base|RealVector/examples/Add_test_4.F90)
!
! See also: [[obj_Add8]], [[obj_Add10]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add9(obj, dofobj, nodenum, VALUE, &
                             scale)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to every degree of freedom of the nodes
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add9
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to one degree of freedom of some nodes
!
! Adds `scale * VALUE` to the degree of freedom `idof` at the nodes in
! `nodenum`. The layout of `obj%val` comes from `dofobj`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Add_test_5.F90)
!
! See also: [[obj_Add8]], [[obj_Add9]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add10(obj, dofobj, nodenum, VALUE, &
                              scale, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, one per node in `nodenum`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom index to update
  END SUBROUTINE obj_Add10
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds a scaled scalar to one degree of freedom of some nodes
!
! Adds `scale * VALUE` to the degree of freedom `idof` at the nodes in
! `nodenum`. The layout of `obj%val` comes from `dofobj`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Add_test_5.F90)
!
! See also: [[obj_Add10]], [[obj_Add12]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add11(obj, dofobj, nodenum, VALUE, &
                              scale, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to the degree of freedom at every node
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom index to update
  END SUBROUTINE obj_Add11
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to one degree of freedom of a variable
!
! Adds `scale * VALUE(i)` to the degree of freedom `idof` of the
! variable `ivar` at the node `nodenum(i)`.
!
! If `VALUE` has one entry, the routine adds it at every node.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Add_test_5.F90)
!
! See also: [[obj_Add10]], [[obj_Add13]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add12(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, `SIZE(VALUE)` is 1 or `SIZE(nodenum)`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom index inside the variable `ivar`
  END SUBROUTINE obj_Add12
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds a scaled scalar to one degree of freedom of a variable
!
! Adds `scale * VALUE` to the degree of freedom `idof` of the variable
! `ivar` at the nodes in `nodenum`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Add_test_5.F90)
!
! See also: [[obj_Add11]], [[obj_Add12]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add13(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to the degree of freedom at every node
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom index inside the variable `ivar`
  END SUBROUTINE obj_Add13
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to one space-time component of a variable
!
! Adds `scale * VALUE(i)` to the component (`spacecompo`, `timecompo`)
! of the variable `ivar` at the node `nodenum(i)`.
!
! If `VALUE` has one entry, the routine adds it at every node.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Add_test_6.F90)
!
! See also: [[obj_Add15]], [[obj_Add16]], [[obj_Add18]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add14(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, `SIZE(VALUE)` is 1 or `SIZE(nodenum)`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component to update
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component to update
  END SUBROUTINE obj_Add14
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds a scaled scalar to one space-time component of a variable
!
! Adds `scale * VALUE` to the component (`spacecompo`, `timecompo`) of
! the variable `ivar` at the nodes in `nodenum`.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Add_test_6.F90)
!
! See also: [[obj_Add14]], [[obj_Add17]], [[obj_Add19]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add15(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to the component at every node
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component to update
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component to update
  END SUBROUTINE obj_Add15
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to several time components of a variable
!
! Adds `scale * VALUE` to the components (`spacecompo`, `timecompo(j)`)
! of the variable `ivar` at the nodes in `nodenum`.
!
! `VALUE` lists the nodes one after another. Inside each node, the
! entries follow the order of `timecompo`.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Add_test_6.F90)
!
! See also: [[obj_Add14]], [[obj_Add17]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add16(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, one per node and time component
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component to update
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components to update
  END SUBROUTINE obj_Add16
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds a scaled scalar to several time components of a variable
!
! Adds `scale * VALUE` to the components (`spacecompo`, `timecompo(j)`)
! of the variable `ivar` at the nodes in `nodenum`.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Add_test_6.F90)
!
! See also: [[obj_Add15]], [[obj_Add16]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add17(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to every selected component at every node
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component to update
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components to update
  END SUBROUTINE obj_Add17
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds scaled values to several space components of a variable
!
! Adds `scale * VALUE` to the components (`spacecompo(j)`, `timecompo`)
! of the variable `ivar` at the nodes in `nodenum`.
!
! `VALUE` lists the nodes one after another. Inside each node, the
! entries follow the order of `spacecompo`.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Add_test_6.F90)
!
! See also: [[obj_Add14]], [[obj_Add19]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add18(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, one per node and space component
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components to update
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component to update
  END SUBROUTINE obj_Add18
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Adds a scaled scalar to several space components of a variable
!
! Adds `scale * VALUE` to the components (`spacecompo(j)`, `timecompo`)
! of the variable `ivar` at the nodes in `nodenum`.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Add_test_6.F90)
!
! See also: [[obj_Add15]], [[obj_Add18]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add19(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! nodes to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to every selected component at every node
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components to update
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component to update
  END SUBROUTINE obj_Add19
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds a scaled scalar to all degrees of freedom of one node
!
! Adds `scale * VALUE` to every degree of freedom of the node
! `nodenum`. The layout of `obj%val` comes from `dofobj`.
!
! Examples
!
! - [test 7](|base|RealVector/examples/Add_test_7.F90)
!
! See also: [[obj_Add9]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add20(obj, dofobj, nodenum, VALUE, &
                              scale)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to every degree of freedom of the node
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add20
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds a scaled scalar to one degree of freedom of one node
!
! Adds `scale * VALUE` to the degree of freedom `idof` of the node
! `nodenum`. Here `idof` counts over all degrees of freedom in `dofobj`.
!
! Examples
!
! - [test 7](|base|RealVector/examples/Add_test_7.F90)
!
! See also: [[obj_Add20]], [[obj_Add22]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add21(obj, dofobj, nodenum, VALUE, &
                              scale, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar to add
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number in `dofobj`
  END SUBROUTINE obj_Add21
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds a scaled scalar to one degree of freedom of a variable
!
! Adds `scale * VALUE` to the degree of freedom `idof` of the variable
! `ivar` at the node `nodenum`. Here `idof` counts inside the variable
! `ivar` only.
!
! Examples
!
! - [test 7](|base|RealVector/examples/Add_test_7.F90)
!
! See also: [[obj_Add21]], [[obj_Add23]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add22(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar to add
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number inside the variable `ivar`
  END SUBROUTINE obj_Add22
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds a scaled scalar to one space-time component at one node
!
! Adds `scale * VALUE` to the component (`spacecompo`, `timecompo`) of
! the variable `ivar` at the node `nodenum`.
!
! Examples
!
! - [test 7](|base|RealVector/examples/Add_test_7.F90)
!
! See also: [[obj_Add22]], [[obj_Add24]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add23(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar to add
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component to update
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component to update
  END SUBROUTINE obj_Add23
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds a scaled scalar to several time components at one node
!
! Adds `scale * VALUE` to the components (`spacecompo`, `timecompo(j)`)
! of the variable `ivar` at the node `nodenum`.
!
! Examples
!
! - [test 7](|base|RealVector/examples/Add_test_7.F90)
!
! See also: [[obj_Add23]], [[obj_Add25]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add24(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to every selected component
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component to update
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components to update
  END SUBROUTINE obj_Add24
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                         Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Adds a scaled scalar to several space components at one node
!
! Adds `scale * VALUE` to the components (`spacecompo(j)`, `timecompo`)
! of the variable `ivar` at the node `nodenum`.
!
! Examples
!
! - [test 7](|base|RealVector/examples/Add_test_7.F90)
!
! See also: [[obj_Add23]], [[obj_Add24]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add25(obj, dofobj, nodenum, VALUE, &
                              scale, ivar, spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node to update
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar added to every selected component
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable index
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components to update
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component to update
  END SUBROUTINE obj_Add25
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                        add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-09
! summary: Adds a scaled real vector to another real vector
!
! Adds `scale * VALUE` to `obj`, entry by entry. Both vectors must have
! the same size.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Add_test_1.F90)
!   the fifth block uses a `RealVector_` value
!
! See also: [[obj_Add27]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add26(obj, VALUE, scale)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    CLASS(RealVector_), INTENT(IN) :: VALUE
    !! vector to add, same size as `obj`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add26
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-29
! summary: Adds a scaled table of nodal values of all dofs to a vector
!
! Adds `scale * VALUE` to `obj`. Column `j` of `VALUE` holds the values
! of the global degree of freedom `j` at all nodes. Row `i` is node `i`.
! For each dof, only the rows of its nodes are used. The number of
! rows must be at least the largest node count of the dofs. The dofs
! may have different node counts.
!
! Examples
!
! - [test 8](|base|RealVector/examples/Add_test_8.F90)
! - [test 11](|base|RealVector/examples/Add_test_11.F90)
!
! See also: [[obj_Add28]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add27(obj, dofobj, VALUE, scale)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! nodal values, one row per node and one column per degree of freedom
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add27
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-29
! summary: Adds scaled nodal values of one dof to a vector
!
! Adds `scale * VALUE` to the global degree of freedom `idof` of `obj`.
! `VALUE(i)` goes to the node `i`.
! `SIZE(VALUE)` must be at least the node count of `idof`. Extra
! entries are not used.
!
! Examples
!
! - [test 8](|base|RealVector/examples/Add_test_8.F90)
!
! See also: [[obj_Add27]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add28(obj, dofobj, VALUE, scale, idof)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! nodal values, one per node
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number in `dofobj`
  END SUBROUTINE obj_Add28
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-29
! summary: Adds one dof of a real vector to one dof of another vector
!
! Adds `scale` times the degree of freedom `idof2` of `obj2` to the
! degree of freedom `idof1` of `obj1`. The two vectors may use
! different storage formats.
!
! @note
! The number of nodes comes from `dofobj1`. The degree of freedom
! `idof2` of `obj2` must hold at least as many nodes.
! @endnote
!
! Examples
!
! - [test 8](|base|RealVector/examples/Add_test_8.F90)
!
! See also: [[obj_Add28]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add29(obj1, dofobj1, idof1, obj2, dofobj2, idof2, &
                              scale)
    TYPE(RealVector_), INTENT(INOUT) :: obj1
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj1
    !! degree of freedom map of `obj1`
    INTEGER(I4B), INTENT(IN) :: idof1
    !! global degree of freedom number in `dofobj1`
    TYPE(RealVector_), INTENT(IN) :: obj2
    !! vector to add
    TYPE(DOF_), INTENT(IN) :: dofobj2
    !! degree of freedom map of `obj2`
    INTEGER(I4B), INTENT(IN) :: idof2
    !! global degree of freedom number in `dofobj2`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies the values of `obj2`
  END SUBROUTINE obj_Add29
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-30
! summary: Adds a scaled scalar to one dof at a strided range of nodes
!
! Adds `scale * VALUE` to the global degree of freedom `idof` at the
! nodes `istart`, `istart + stride`, and so on up to `iend`.
! A negative `stride` walks the nodes backwards.
!
! Examples
!
! - [test 9](|base|RealVector/examples/Add_test_9.F90)
!
! See also: [[obj_Add31]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add30(obj, dofobj, istart, iend, stride, VALUE, &
                              idof, scale)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first node, last node and step of the node range
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar to add
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number in `dofobj`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add30
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-30
! summary: Adds scaled values to one dof at a strided range of nodes
!
! Adds `scale * VALUE(k)` to the global degree of freedom `idof` at the
! k-th node of the range `istart`, `istart + stride`, up to `iend`.
! The first node of the range gets `VALUE(1)`.
!
! @note
! `VALUE` needs one entry for each node in the range.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 9](|base|RealVector/examples/Add_test_9.F90)
!
! See also: [[obj_Add30]], [[obj_Add32]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add31(obj, dofobj, istart, iend, stride, VALUE, &
                              idof, scale)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom map of `obj`
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first node, last node and step of the node range
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to add, one for each node of the range
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number in `dofobj`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add31
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-30
! summary: Adds a strided range of an array to a strided range of a vector
!
! Adds `scale * VALUE(istart_value:iend_value:stride_value)` to the
! entries `istart:iend:stride` of `obj`.
! The number of entries is `(iend - istart + stride) / stride`.
! Either stride may be negative. The k-th entry of the `VALUE` range
! goes to the k-th entry of the `obj` range.
!
! The count of entries comes from `istart`, `iend` and `stride`.
! `iend_value` is used only for a check in a debug build.
! There the program stops with an error message when the `VALUE`
! range and the `obj` range have different lengths.
! An empty `obj` range does nothing and skips the check.
!
! Examples
!
! - [test 3](|base|RealVector/examples/Add_test_3.F90)
! - [test 10](|base|RealVector/examples/Add_test_10.F90)
!
! See also: [[obj_Add31]]

INTERFACE Add
  MODULE SUBROUTINE obj_Add32(obj, istart, iend, stride, VALUE, &
                              istart_value, iend_value, stride_value, scale)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! vector to update
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range in `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! array that holds the values to add
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! first index, last index and step of the range in `VALUE`
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `VALUE`
  END SUBROUTINE obj_Add32
END INTERFACE Add

END MODULE RealVector_AddMethods
