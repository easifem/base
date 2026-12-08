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

MODULE RealVector_SetMethods
USE GlobalData, ONLY: DFP, I4B
USE BaseType, ONLY: RealVector_, DOF_
IMPLICIT NONE
PRIVATE

PUBLIC :: Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set all values of a real vector to a scalar
!
! Sets every entry of `obj` to `VALUE`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Set_test_1.F90)
!
! See also: [[RealVector_SetMethods:obj_Set2]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set1(obj, VALUE)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar assigned to every entry of `obj`
  END SUBROUTINE obj_Set1
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Copy a real array into all values of a real vector
!
! Copies `VALUE` into `obj`, so that `obj = VALUE`.
! The routine does not allocate or resize `obj`.
! It copies `MIN(SIZE(VALUE), SIZE(obj))` entries.
! If `VALUE` is shorter, only the leading entries of `obj` change.
! If `VALUE` is longer, its extra entries are not used.
! If `obj` is not allocated, it does not change.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Set_test_1.F90)
! - [test 10](|base|RealVector/examples/Set_test_10.F90)
!   uses arrays of different sizes
!
! See also: [[RealVector_SetMethods:obj_Set1]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set2(obj, VALUE)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values; the first `SIZE(obj)` entries are used
  END SUBROUTINE obj_Set2
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-05
! summary: Set one entry of a real vector to a scalar
!
! Sets the entry `nodenum` of `obj` to `VALUE`, so that
! `obj(nodenum) = VALUE`.
!
! @note
! `nodenum` is a plain index into the vector. This method does not use
! a [[DOF_]] object and does not check the range.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/Set_test_1.F90)
!
! See also: [[RealVector_SetMethods:obj_Set4]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set3(obj, nodenum, VALUE)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! index of the entry to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
  END SUBROUTINE obj_Set3
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set several entries of a real vector to one scalar
!
! Sets the entries listed in `nodenum` to `VALUE`, so that
! `obj(nodenum) = VALUE`.
!
! @note
! `nodenum` holds plain indices into the vector. It does not use a
! [[DOF_]] object and is not range checked.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/Set_test_1.F90)
!
! See also: [[RealVector_SetMethods:obj_Set5]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set4(obj, nodenum, VALUE)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! indices of the entries to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
  END SUBROUTINE obj_Set4
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-05
! summary: Set several entries of a real vector to an array of values
!
! Sets the entries listed in `nodenum` to the entries of `VALUE`, so
! that `obj(nodenum) = VALUE`.
!
! If `VALUE` has size 1, its only entry goes to every listed index.
!
! @note
! `nodenum` holds plain indices into the vector. It does not use a
! [[DOF_]] object and is not range checked.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/Set_test_1.F90)
!
! See also: [[RealVector_SetMethods:obj_Set4]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set5(obj, nodenum, VALUE)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! indices of the entries to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, its size is `SIZE(nodenum)` or 1
  END SUBROUTINE obj_Set5
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set a strided range of a real vector to a scalar
!
! Sets the entries `istart`, `istart + stride`, ... up to `iend` to
! `VALUE`, so that `obj(istart:iend:stride) = VALUE`.
! A negative `stride` is allowed, with `istart` larger than `iend`.
! An empty range changes nothing.
!
! @note
! `stride` must not be zero.
! @endnote
!
! Examples
!
! - [test 2](|base|RealVector/examples/Set_test_2.F90)
! - [test 8](|base|RealVector/examples/Set_test_8.F90)
!   uses negative strides
!
! See also: [[RealVector_SetMethods:obj_Set7]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set6(obj, istart, iend, stride, VALUE)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
  END SUBROUTINE obj_Set6
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set a strided range of a real vector to an array of values
!
! Copies the first entries of `VALUE` into the range
! `istart:iend:stride` of `obj`, so that
! `obj(istart:iend:stride) = VALUE(1:N)`.
! Here `N = (iend - istart + stride) / stride` is the length of the
! range. Only entries inside the range change.
!
! `VALUE` needs at least `N` entries. Extra entries are not used.
! In a debug build the program stops with an error message when
! `SIZE(VALUE)` is less than `N`. An empty range does nothing.
!
! A negative `stride` is allowed. Then the entries go backwards from
! `istart`.
!
! @note
! `stride` must not be zero.
! @endnote
!
! Examples
!
! - [test 2](|base|RealVector/examples/Set_test_2.F90)
! - [test 8](|base|RealVector/examples/Set_test_8.F90)
!   uses negative strides
! - [test 9](|base|RealVector/examples/Set_test_9.F90)
!   uses a `VALUE` longer than the range
!
! See also: [[RealVector_SetMethods:obj_Set6]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set7(obj, istart, iend, stride, VALUE)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first index, last index and step of the range
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values; the first `N` entries go into the range
  END SUBROUTINE obj_Set7
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set all degrees of freedom at some nodes, with conversion
!
! Sets the values of `obj` at the nodes in `nodenum`, using the
! layout stored in `dofobj`. The method sets all degrees of freedom of
! each node.
!
! `conversion` tells the ordering of the entries of `VALUE`. Use
! `NONE`, `NodesToDOF` or `DOFToNodes`.
!
! Examples
!
! - [test 3](|base|RealVector/examples/Set_test_3.F90)
!
! See also: [[RealVector_SetMethods:obj_Set9]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set8(obj, dofobj, nodenum, VALUE, conversion)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values
    INTEGER(I4B), INTENT(IN) :: conversion(1)
    !! ordering of `VALUE`: `NONE`, `NodesToDOF` or `DOFToNodes`
  END SUBROUTINE obj_Set8
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set all degrees of freedom at some nodes to a scalar
!
! Sets every degree of freedom at the nodes in `nodenum` to `VALUE`.
! The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 3](|base|RealVector/examples/Set_test_3.F90)
!
! See also: [[RealVector_SetMethods:obj_Set8]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set9(obj, dofobj, nodenum, VALUE)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
  END SUBROUTINE obj_Set9
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one degree of freedom at some nodes to an array of values
!
! Sets the degree of freedom `idof` at the nodes in `nodenum`. The
! entry `VALUE(i)` goes to the node `nodenum(i)`. The layout of `obj`
! comes from `dofobj`.
!
! Examples
!
! - [test 4](|base|RealVector/examples/Set_test_4.F90)
!
! See also: [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set10(obj, dofobj, nodenum, VALUE, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, `SIZE(VALUE)` equals `SIZE(nodenum)`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
  END SUBROUTINE obj_Set10
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one degree of freedom at some nodes to a scalar
!
! Sets the degree of freedom `idof` at the nodes in `nodenum` to
! `VALUE`. The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 4](|base|RealVector/examples/Set_test_4.F90)
!
! See also: [[RealVector_SetMethods:obj_Set10]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set11(obj, dofobj, nodenum, VALUE, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
  END SUBROUTINE obj_Set11
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one degree of freedom of a variable at some nodes to an array
!
! Sets the local degree of freedom `idof` of the physical variable
! `ivar` at the nodes in `nodenum`. The entry `VALUE(i)` goes to the
! node `nodenum(i)`. The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 4](|base|RealVector/examples/Set_test_4.F90)
!
! See also: [[RealVector_SetMethods:obj_Set13]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set12(obj, dofobj, nodenum, VALUE, ivar, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, `SIZE(VALUE)` equals `SIZE(nodenum)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number in physical variable
  END SUBROUTINE obj_Set12
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one degree of freedom of a variable at some nodes to a scalar
!
! Sets the local degree of freedom `idof` of the physical variable
! `ivar` at the nodes in `nodenum` to `VALUE`. The layout of `obj`
! comes from `dofobj`.
!
! Examples
!
! - [test 4](|base|RealVector/examples/Set_test_4.F90)
!
! See also: [[RealVector_SetMethods:obj_Set12]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set13(obj, dofobj, nodenum, VALUE, ivar, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number in physical variable
  END SUBROUTINE obj_Set13
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one space and time component at some nodes to an array
!
! Sets the degree of freedom given by the space component `spacecompo`
! and the time component `timecompo` of the physical variable `ivar`.
! The method sets it at the nodes in `nodenum`. The entry `VALUE(i)`
! goes to the node `nodenum(i)`. The layout of `obj` comes from
! `dofobj`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Set_test_5.F90)
!
! See also: [[RealVector_SetMethods:obj_Set15]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set14(obj, dofobj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, `SIZE(VALUE)` equals `SIZE(nodenum)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
  END SUBROUTINE obj_Set14
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set one space and time component at some nodes to a scalar
!
! Sets the degree of freedom given by the space component `spacecompo`
! and the time component `timecompo` of the physical variable `ivar`
! to `VALUE`. The method sets it at the nodes in `nodenum`. The layout
! of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Set_test_5.F90)
!
! See also: [[RealVector_SetMethods:obj_Set14]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set15(obj, dofobj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
  END SUBROUTINE obj_Set15
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set several time components at some nodes to an array
!
! Sets the degrees of freedom given by the space component
! `spacecompo` and each time component in `timecompo` of the physical
! variable `ivar`. The method sets them at the nodes in `nodenum`.
! The layout of `obj` comes from `dofobj`.
!
! `VALUE` lists the nodes one after another. Each node has one entry
! per time component. For two nodes and two time components, the order
! is `[n1t1, n1t2, n2t1, n2t2]`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Set_test_5.F90)
!
! See also: [[RealVector_SetMethods:obj_Set17]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set16(obj, dofobj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, `SIZE(VALUE)` equals `SIZE(nodenum) * SIZE(timecompo)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time component numbers
  END SUBROUTINE obj_Set16
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set several time components at some nodes to a scalar
!
! Sets the degrees of freedom given by the space component
! `spacecompo` and each time component in `timecompo` of the physical
! variable `ivar` to `VALUE`. The method sets them at the nodes in
! `nodenum`. The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Set_test_5.F90)
!
! See also: [[RealVector_SetMethods:obj_Set16]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set17(obj, dofobj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time component numbers
  END SUBROUTINE obj_Set17
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set several space components at some nodes to an array
!
! Sets the degrees of freedom given by each space component in
! `spacecompo` and the time component `timecompo` of the physical
! variable `ivar`. The method sets them at the nodes in `nodenum`.
! The layout of `obj` comes from `dofobj`.
!
! `VALUE` lists the nodes one after another. Each node has one entry
! per space component. For two nodes and two space components, the
! order is `[n1s1, n1s2, n2s1, n2s2]`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Set_test_5.F90)
!
! See also: [[RealVector_SetMethods:obj_Set19]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set18(obj, dofobj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, `SIZE(VALUE)` equals `SIZE(nodenum) * SIZE(spacecompo)`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space component numbers
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
  END SUBROUTINE obj_Set18
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-27
! summary: Set several space components at some nodes to a scalar
!
! Sets the degrees of freedom given by each space component in
! `spacecompo` and the time component `timecompo` of the physical
! variable `ivar` to `VALUE`. The method sets them at the nodes in
! `nodenum`. The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Set_test_5.F90)
!
! See also: [[RealVector_SetMethods:obj_Set18]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set19(obj, dofobj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space component numbers
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
  END SUBROUTINE obj_Set19
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set all degrees of freedom at one node to a scalar
!
! Sets every degree of freedom at the node `nodenum` to `VALUE`.
! The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 3](|base|RealVector/examples/Set_test_3.F90)
!
! See also: [[RealVector_SetMethods:obj_Set9]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set20(obj, dofobj, nodenum, VALUE)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
  END SUBROUTINE obj_Set20
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set one degree of freedom at one node to a scalar
!
! Sets the degree of freedom `idof` to `VALUE` at the node `nodenum`.
! The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 4](|base|RealVector/examples/Set_test_4.F90)
!
! See also: [[RealVector_SetMethods:obj_Set11]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set21(obj, dofobj, nodenum, VALUE, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
  END SUBROUTINE obj_Set21
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set one degree of freedom of a variable at one node to a scalar
!
! Sets the degree of freedom `idof` of the physical variable `ivar`
! to `VALUE` at the node `nodenum`.
! The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 4](|base|RealVector/examples/Set_test_4.F90)
!
! See also: [[RealVector_SetMethods:obj_Set12]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set22(obj, dofobj, nodenum, VALUE, ivar, idof)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number in physical variable
  END SUBROUTINE obj_Set22
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set one space and time component at one node to a scalar
!
! Sets the degree of freedom given by the space component
! `spacecompo` and the time component `timecompo` of the physical
! variable `ivar` to `VALUE`. The method sets it at the node
! `nodenum`. The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Set_test_5.F90)
!
! See also: [[RealVector_SetMethods:obj_Set15]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set23(obj, dofobj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
  END SUBROUTINE obj_Set23
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set several time components at one node to a scalar
!
! Sets the degrees of freedom given by the space component
! `spacecompo` and each time component in `timecompo` of the physical
! variable `ivar` to `VALUE`. The method sets them at the node
! `nodenum`. The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Set_test_5.F90)
!
! See also: [[RealVector_SetMethods:obj_Set17]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set24(obj, dofobj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time component numbers
  END SUBROUTINE obj_Set24
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Set several space components at one node to a scalar
!
! Sets the degrees of freedom given by each space component in
! `spacecompo` and the time component `timecompo` of the physical
! variable `ivar` to `VALUE`. The method sets them at the node
! `nodenum`. The layout of `obj` comes from `dofobj`.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Set_test_5.F90)
!
! See also: [[RealVector_SetMethods:obj_Set19]],
! [[DOF_Method:Set]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set25(obj, dofobj, nodenum, VALUE, ivar, &
                                   spacecompo, timecompo)
    TYPE(Realvector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number to set
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space component numbers
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
  END SUBROUTINE obj_Set25
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-09
! summary: Copy the values of one real vector into another
!
! Copies the values of `VALUE` into `obj`.
! The routine does not allocate or resize `obj`.
! It copies `MIN(SIZE(VALUE), SIZE(obj))` entries.
! If `VALUE` is shorter, only the leading entries of `obj` change.
! If `VALUE` is longer, its extra entries are not used.
! If `obj` or `VALUE` is not allocated, `obj` does not change.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Set_test_1.F90)
! - [test 10](|base|RealVector/examples/Set_test_10.F90)
!   uses vectors of different sizes
!
! See also: [[RealVector_SetMethods:obj_Set2]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set26(obj, VALUE)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(RealVector_), INTENT(IN) :: VALUE
    !! the vector to copy from
  END SUBROUTINE obj_Set26
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-29
! summary: Set all degrees of freedom at all nodes from a matrix
!
! Sets the values of all degrees of freedom at all nodes.
! Column `idof` of `VALUE` holds the nodal values of the degree of
! freedom `idof`. Row `i` of that column goes to the `i`-th node.
! The layout of `obj` comes from `dofobj`.
!
! Rows past the number of nodes of a degree of freedom are not used.
! In a debug build the program stops with an error message when
! `VALUE` has fewer rows than that number of nodes.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Set_test_6.F90)
! - [test 9](|base|RealVector/examples/Set_test_9.F90)
!   uses more rows than nodes
!
! See also: [[RealVector_SetMethods:obj_Set28]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set27(obj, dofobj, VALUE)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! new values, one row per node and one column per degree of freedom.
    !! It needs at least as many columns as `obj` has degrees of freedom,
    !! and at least as many rows as each degree of freedom has nodes.
    !! Extra rows are not used.
  END SUBROUTINE obj_Set27
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-29
! summary: Set one degree of freedom at all nodes to an array of values
!
! Sets the degree of freedom `idof` at every node to the entries of
! `VALUE`. The `i`-th entry of `VALUE` goes to the `i`-th node.
! The layout of `obj` comes from `dofobj`.
!
! Entries of `VALUE` past the number of nodes are not used.
! In a debug build the program stops with an error message when
! `VALUE` has fewer entries than nodes.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Set_test_6.F90)
! - [test 9](|base|RealVector/examples/Set_test_9.F90)
!   uses more values than nodes
!
! See also: [[RealVector_SetMethods:obj_Set27]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set28(obj, dofobj, VALUE, idof)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! new values, one per node; extra entries are not used
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number in `dofobj`
  END SUBROUTINE obj_Set28
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-29
! summary: Copy one degree of freedom of a real vector into another vector
!
! Copies the values of the degree of freedom `idof2` of `obj2` into
! the degree of freedom `idof1` of `obj1`. The layouts of the two
! vectors come from `dofobj2` and `dofobj1`.
!
! The number of values copied follows the degree of freedom `idof1`
! of `dofobj1`. The degree of freedom `idof2` must hold at least as
! many values.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Set_test_6.F90)
!
! See also: [[RealVector_SetMethods:obj_Set28]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set29(obj1, dofobj1, idof1, obj2, dofobj2, idof2)
    TYPE(RealVector_), INTENT(INOUT) :: obj1
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj1
    !! degree of freedom object that describes the layout of `obj1`
    INTEGER(I4B), INTENT(IN) :: idof1
    !! global degree of freedom number in `dofobj1`
    TYPE(RealVector_), INTENT(IN) :: obj2
    !! the vector to copy from
    TYPE(DOF_), INTENT(IN) :: dofobj2
    !! degree of freedom object that describes the layout of `obj2`
    INTEGER(I4B), INTENT(IN) :: idof2
    !! global degree of freedom number in `dofobj2`
  END SUBROUTINE obj_Set29
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-30
! summary: Set a strided range of nodes for one degree of freedom to a scalar
!
! Sets the degree of freedom `idof` to `VALUE` at the nodes
! `istart`, `istart + stride`, ... up to `iend`.
! The layout of `obj` comes from `dofobj`.
!
! The range counts nodes, not positions in `obj%val`.
!
! Examples
!
! - [test 7](|base|RealVector/examples/Set_test_7.F90)
!
! See also: [[RealVector_SetMethods:obj_Set31]],
! [[RealVector_SetMethods:obj_Set6]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set30(obj, dofobj, istart, iend, stride, VALUE, idof)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first node, last node and step of the node range
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
  END SUBROUTINE obj_Set30
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-30
! summary: Set a strided range of nodes for one degree of freedom to an array
!
! Sets the degree of freedom `idof` at the nodes `istart`,
! `istart + stride`, ... up to `iend`.
! The k-th node of the range gets `VALUE(k)`.
! The layout of `obj` comes from `dofobj`.
!
! The range counts nodes, not positions in `obj%val`.
! `stride` can be negative when `iend` is less than `istart`.
!
! @note
! `VALUE` needs at least one entry for each node of the range.
! @endnote
!
! Examples
!
! - [test 7](|base|RealVector/examples/Set_test_7.F90)
!
! See also: [[RealVector_SetMethods:obj_Set30]],
! [[RealVector_SetMethods:obj_Set32]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set31(obj, dofobj, istart, iend, stride, VALUE, idof)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    TYPE(DOF_), INTENT(IN) :: dofobj
    !! degree of freedom object that describes the layout of `obj`
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first node, last node and step of the node range
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values, one for each node of the range
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom number
  END SUBROUTINE obj_Set31
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-30
! summary: Copy a strided range of an array into a strided range of a vector
!
! Copies entries of `VALUE` into the entries `istart`, `istart + stride`,
! ... up to `iend` of `obj`.
! The copied entries of `VALUE` start at `istart_value` and step by
! `stride_value`.
!
! The number of entries copied is `(iend - istart + stride) / stride`.
! The code takes this count from the range of `obj` only.
! Negative `stride` and `stride_value` are allowed.
! An empty range changes nothing.
!
! `iend_value` is used only for a check in a debug build.
! There the program stops with an error message when the `VALUE`
! range and the `obj` range have different lengths.
! An empty `obj` range skips the check.
!
! @note
! `stride` and `stride_value` must not be zero.
! @endnote
!
! Examples
!
! - [test 4](|base|RealVector/examples/Set_test_2.F90)
! - [test 8](|base|RealVector/examples/Set_test_8.F90)
!   uses negative strides
!
! See also: [[RealVector_SetMethods:obj_Set7]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set32(obj, istart, iend, stride, VALUE, &
                              istart_value, iend_value, stride_value)
    TYPE(RealVector_), INTENT(INOUT) :: obj
    !! the vector to change
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! first position, last position and step in `obj`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! the array to copy from
    INTEGER(I4B), INTENT(IN) :: istart_value, iend_value, stride_value
    !! first position, last position and step in `VALUE`;
    !! `iend_value` is checked in a debug build only
  END SUBROUTINE obj_Set32
END INTERFACE Set

END MODULE RealVector_SetMethods
