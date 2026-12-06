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

MODULE DOF_GetValueMethods
USE BaseType, ONLY: DOF_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRIVATE

PUBLIC :: GetValue
PUBLIC :: GetValue_
PUBLIC :: Get

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the values of selected degrees of freedom at selected
!   nodes in a vector
!
! This subroutine extracts values from `val` and returns them in `v`.
! It picks the degrees of freedom in `idof` at the nodes in `nodenum`.
!
! It allocates `v` with size `SIZE(idof) * SIZE(nodenum)`.
! The argument `storageFMT` sets the order of the values in `v`.
!
! - `NODES_FMT`: the values go node by node. All the selected degrees
!   of freedom of the first node come first, then the second node, and so on.
! - `DOF_FMT`: the values go degree of freedom by degree of freedom. All
!   the selected nodes of the first degree of freedom come first, and so on.
!
! Examples
!
! - [test 1](|base|DOF/examples/GetValue_test_1.F90)
!
! See also: [[obj_GetValue_1]]

INTERFACE GetValue
  MODULE PURE SUBROUTINE obj_GetValue1(v, val, obj, idof, storageFMT, &
                                       nodenum)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: v(:)
    !! values to return, allocated with size `SIZE(idof) * SIZE(nodenum)`
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to extract
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `v`, `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to extract
  END SUBROUTINE obj_GetValue1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the values of selected degrees of freedom in a 2D array
!
! This subroutine extracts the values of the degrees of freedom in `idof`
! from `val`. It returns them in the matrix `v`.
!
! Row `i` of `v` holds the values of the degree of freedom `idof(i)`.
! Column `k` holds the `k`-th node of that degree of freedom.
! The number of columns is the largest number of nodes among the
! selected degrees of freedom.
!
! It allocates `v`. The number of rows is `SIZE(idof)`.
! If `force3D` is present and `SIZE(idof)` is less than 3, `v` has
! 3 rows.
!
! @note
! Only the presence of `force3D` matters. Its value is not read.
! @endnote
!
! Examples
!
! - [test 2](|base|DOF/examples/GetValue_test_2.F90)
!
! See also: [[obj_GetValue_2]]

INTERFACE GetValue
  MODULE PURE SUBROUTINE obj_GetValue2(v, val, obj, idof, force3D)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: v(:, :)
    !! values to return, allocated as `(nrow, ncol)`
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to extract
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: force3D
    !! if present, `v` gets at least 3 rows
  END SUBROUTINE obj_GetValue2
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the values of selected degrees of freedom in a vector
!
! This subroutine extracts the values of the degrees of freedom in `idof`
! at all nodes from `val`. It returns them in `v`.
!
! It allocates `v`. The size is the sum of the node counts of the
! selected degrees of freedom.
! The argument `storageFMT` sets the order of the values in `v`.
!
! - `NODES_FMT`: the values go node by node.
! - `DOF_FMT`: the values go degree of freedom by degree of freedom.
!
! Examples
!
! - [test 3](|base|DOF/examples/GetValue_test_3.F90)
!
! See also: [[obj_GetValue_3]]

INTERFACE GetValue
  MODULE PURE SUBROUTINE obj_GetValue3(v, val, obj, idof, storageFMT)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: v(:)
    !! values to return
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to extract
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `v`, `NODES_FMT` or `DOF_FMT`
  END SUBROUTINE obj_GetValue3
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                       Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the values of selected degrees of freedom at selected
!   nodes as a function result
!
! This function extracts the degrees of freedom in `idof` at the nodes
! in `nodenum` from `val`. It returns them in the vector `ans`.
!
! The argument `storageFMT` sets the order of the values in `ans`.
!
! @note
! The routine ignores `force3D`.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/Get_test_1.F90)
!
! See also: [[obj_GetValue1]]

INTERFACE Get
  MODULE PURE FUNCTION obj_get1(val, obj, idof, StorageFMT, nodenum, &
                                Force3D) RESULT(ans)
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to extract
    INTEGER(I4B), INTENT(IN) :: StorageFMT
    !! storage format of `ans`, `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to extract
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: force3D
    !! not used
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! extracted values, size `SIZE(idof) * SIZE(nodenum)`
  END FUNCTION obj_get1
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                                       Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-26
! summary: Returns the values of selected degrees of freedom at all nodes
!   as a function result
!
! This function extracts the degrees of freedom in `idof` at all nodes
! from `val`. It returns them in the vector `ans`.
!
! The argument `storageFMT` sets the order of the values in `ans`.
!
! @note
! The routine ignores `force3D`.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/Get_test_1.F90)
!
! See also: [[obj_GetValue3]]

INTERFACE Get
  MODULE PURE FUNCTION obj_get2(val, obj, idof, StorageFMT, &
                                Force3D) RESULT(ans)
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to extract
    INTEGER(I4B), INTENT(IN) :: StorageFMT
    !! storage format of `ans`, `NODES_FMT` or `DOF_FMT`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: force3D
    !! not used
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! extracted values
  END FUNCTION obj_get2
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                                  GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns the values of selected degrees of freedom at selected
!   nodes in a preallocated vector
!
! This subroutine does the same as [[obj_GetValue1]], but it never
! allocates. The caller passes `v` with enough space.
!
! It writes `SIZE(idof) * SIZE(nodenum)` values to the start of `v`
! and returns that number in `tsize`. It does not touch the rest of `v`.
!
! @note
! `SIZE(v)` must be at least `SIZE(idof) * SIZE(nodenum)`.
! @endnote
!
! Examples
!
! - [test 1](|base|DOF/examples/GetValue__test_1.F90)
!
! See also: [[obj_GetValue1]]

INTERFACE GetValue_
 MODULE PURE SUBROUTINE obj_GetValue_1(v, tsize, val, obj, idof, storageFMT, &
                                        nodenum)
    REAL(DFP), INTENT(INOUT) :: v(:)
    !! values to return, `v(1:tsize)` holds the result
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `v`
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to extract
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `v`, `NODES_FMT` or `DOF_FMT`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to extract
  END SUBROUTINE obj_GetValue_1
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                  GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns the values of selected degrees of freedom in a
!   preallocated 2D array
!
! This subroutine does the same as [[obj_GetValue2]], but it never
! allocates. The caller passes `v` with enough space.
!
! Row `i` of `v` holds the values of the degree of freedom `idof(i)`.
! The routine returns the used number of rows in `nrow` and columns
! in `ncol`. `nrow` is `SIZE(idof)`.
! If `force3D` is present and `SIZE(idof)` is less than 3, `nrow` is 3.
!
! @note
! `v` must have at least `nrow` rows and `ncol` columns.
! @endnote
!
! @note
! Only the presence of `force3D` matters. Its value is not read.
! The routine does not write the extra rows. Set them to zero before
! the call if you need zeros.
! @endnote
!
! Examples
!
! - [test 2](|base|DOF/examples/GetValue__test_2.F90)
!
! See also: [[obj_GetValue2]]

INTERFACE GetValue_
 MODULE PURE SUBROUTINE obj_GetValue_2(v, val, nrow, ncol, obj, idof, force3D)
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! values to return, `v(1:nrow, 1:ncol)` is the used part
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns used in `v`
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to extract
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: force3D
    !! if present, `nrow` is at least 3
  END SUBROUTINE obj_GetValue_2
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                  GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns the values of selected degrees of freedom at all nodes
!   in a preallocated vector
!
! This subroutine does the same as [[obj_GetValue3]], but it never
! allocates. The caller passes `v` with enough space.
!
! It writes the values to the start of `v` and returns their number
! in `tsize`. It does not touch the rest of `v`.
!
! @note
! `SIZE(v)` must be at least the sum of the node counts of the
! selected degrees of freedom.
! @endnote
!
! Examples
!
! - [test 3](|base|DOF/examples/GetValue__test_3.F90)
! - [test 6](|base|DOF/examples/GetValue__test_6.F90)
!
! See also: [[obj_GetValue3]]

INTERFACE GetValue_
  MODULE PURE SUBROUTINE obj_GetValue_3(v, tsize, val, obj, idof, storageFMT)
    REAL(DFP), INTENT(INOUT) :: v(:)
    !! values to return, `v(1:tsize)` holds the result
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `v`
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: idof(:)
    !! degrees of freedom to extract
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `v`, `NODES_FMT` or `DOF_FMT`
  END SUBROUTINE obj_GetValue_3
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                 GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns all degrees of freedom at one node in a preallocated
!   vector
!
! This subroutine copies the values of all degrees of freedom at the node
! `nodenum` from `val` into `v`. It never allocates.
!
! It writes the values to the start of `v`, in the order of the degrees
! of freedom. It returns their number in `tsize`.
!
! @note
! `SIZE(v)` must be at least the total number of degrees of freedom.
! @endnote
!
! Examples
!
! - [test 4](|base|DOF/examples/GetValue__test_4.F90)
!
! See also: [[obj_GetValue_5]]

INTERFACE GetValue_
  MODULE PURE SUBROUTINE obj_GetValue_4(v, tsize, val, obj, nodenum)
    REAL(DFP), INTENT(INOUT) :: v(:)
    !! values to return, `v(1:tsize)` holds the result
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `v`
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number to extract
  END SUBROUTINE obj_GetValue_4
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                 GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns the degrees of freedom of one physical variable at one
!   node in a preallocated vector
!
! This subroutine copies the values of the degrees of freedom of the
! physical variable `ivar` at the node `nodenum` from `val` into `v`.
! It never allocates.
!
! It writes the values to the start of `v`, in the order of the degrees
! of freedom of `ivar`. It returns their number in `tsize`.
!
! @note
! `SIZE(v)` must be at least the number of degrees of freedom of `ivar`.
! @endnote
!
! Examples
!
! - [test 4](|base|DOF/examples/GetValue__test_4.F90)
!
! See also: [[obj_GetValue_4]]

INTERFACE GetValue_
  MODULE PURE SUBROUTINE obj_GetValue_5(v, tsize, val, obj, nodenum, ivar)
    REAL(DFP), INTENT(INOUT) :: v(:)
    !! values to return, `v(1:tsize)` holds the result
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `v`
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number to extract
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
  END SUBROUTINE obj_GetValue_5
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                 GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-26
! summary: Returns all degrees of freedom at selected nodes in a
!   preallocated vector
!
! This subroutine copies the values of all degrees of freedom at the nodes
! in `nodenum` from `val` into `v`. It never allocates the output.
!
! It writes the values to the start of `v` and returns their number in
! `tsize`. The storage format of `obj` sets the order of the values.
!
! - `NODES_FMT`: the values go node by node.
! - `DOF_FMT`: the values go degree of freedom by degree of freedom.
!
! @note
! `SIZE(v)` must be at least `.tdof.obj * SIZE(nodenum)`.
! @endnote
!
! Examples
!
! - [test 4](|base|DOF/examples/GetValue__test_4.F90)
!
! See also: [[obj_GetValue_4]]

INTERFACE GetValue_
  MODULE PURE SUBROUTINE obj_GetValue_6(v, tsize, val, obj, nodenum)
    REAL(DFP), INTENT(INOUT) :: v(:)
    !! values to return, `v(1:tsize)` holds the result
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `v`
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to extract
  END SUBROUTINE obj_GetValue_6
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                  GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns one degree of freedom at selected nodes in a
!   preallocated vector
!
! This subroutine copies the values of the global degree of freedom
! `idof` at the nodes in `nodenum` from `val` into `v`.
! It never allocates the output.
!
! It writes the values to the start of `v`, in the order of `nodenum`.
! It returns their number in `tsize`, which is `SIZE(nodenum)`.
!
! @note
! `SIZE(v)` must be at least `SIZE(nodenum)`.
! @endnote
!
! Examples
!
! - [test 5](|base|DOF/examples/GetValue__test_5.F90)
!
! See also: [[obj_GetValue_8]]

INTERFACE GetValue_
  MODULE PURE SUBROUTINE obj_GetValue_7(v, tsize, val, obj, idof, nodenum)
    REAL(DFP), INTENT(INOUT) :: v(:)
    !! values to return, `v(1:tsize)` holds the result
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `v`
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom to extract
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers to extract
  END SUBROUTINE obj_GetValue_7
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!                                                                  GetValue_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-25
! summary: Returns one degree of freedom at all nodes in a preallocated
!   vector
!
! This subroutine copies the values of the global degree of freedom
! `idof` at all nodes from `val` into `v`. It never allocates the output.
!
! It writes the values to the start of `v`, in the order of the nodes.
! It returns their number in `tsize`, the number of nodes of `idof`.
!
! @note
! `SIZE(v)` must be at least the number of nodes of `idof`.
! @endnote
!
! @note
! The routine does not read `isidof`. It only keeps this interface
! distinct from [[obj_GetValue_4]]. Pass any value.
! @endnote
!
! Examples
!
! - [test 5](|base|DOF/examples/GetValue__test_5.F90)
!
! See also: [[obj_GetValue_7]]

INTERFACE GetValue_
  MODULE PURE SUBROUTINE obj_GetValue_8(v, tsize, val, obj, idof, isidof)
    REAL(DFP), INTENT(INOUT) :: v(:)
    !! values to return, `v(1:tsize)` holds the result
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `v`
    REAL(DFP), INTENT(IN) :: val(:)
    !! values to extract from
    TYPE(DOF_), INTENT(IN) :: obj
    !! degree of freedom object that describes `val`
    INTEGER(I4B), INTENT(IN) :: idof
    !! global degree of freedom to extract
    LOGICAL(LGT), INTENT(IN) :: isidof
    !! not used, it only keeps the interface distinct
  END SUBROUTINE obj_GetValue_8
END INTERFACE GetValue_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DOF_GetValueMethods
