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

SUBMODULE(RealVector_AddMethods) Methods
USE GlobalData, ONLY: DOF_FMT, NODES_FMT
USE GlobalData, ONLY: stderr

USE DOF_Method, ONLY: DOF_Add => Add, &
                      OPERATOR(.tdof.), &
                      GetNodeLoc

USE ErrorHandling, ONLY: ErrorMsg

USE F77_BLAS, ONLY: F77_AXPY

USE F95_BLAS, ONLY: F95_AXPY => AXPY

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add1
! obj%val = obj%val + scale * VALUE
REAL(DFP) :: aval(1)
INTEGER(I4B) :: N
aval(1) = VALUE
N = SIZE(obj%val)
CALL F77_AXPY(N=N, A=scale, X=aval, INCX=0_I4B, Y=obj%val, INCY=1_I4B)
END PROCEDURE obj_Add1

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add2
! obj%val = obj%val + scale * VALUE
CALL F95_AXPY(A=scale, X=VALUE, Y=obj%val)
END PROCEDURE obj_Add2

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add3
obj%val(nodenum) = obj%val(nodenum) + scale * VALUE
END PROCEDURE obj_Add3

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add4
obj%val(nodenum) = obj%val(nodenum) + scale * VALUE
END PROCEDURE obj_Add4

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add5
IF (SIZE(VALUE) .EQ. 1) THEN
  obj%val(nodenum) = obj%val(nodenum) + scale * VALUE(1)
  RETURN
END IF

obj%val(nodenum) = obj%val(nodenum) + scale * VALUE
END PROCEDURE obj_Add5

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add6
! obj%val(istart:iend:stride) = obj%val(istart:iend:stride) + scale * VALUE
REAL(DFP) :: aval(1)
INTEGER(I4B) :: N, iy
aval(1) = VALUE
N = INT((iend - istart + stride) / stride)
IF (N .LE. 0) RETURN
iy = BlasStart(istart=istart, n=N, stride=stride)
CALL F77_AXPY(N=N, A=scale, X=aval, INCX=0_I4B, Y=obj%val(iy:), &
              INCY=stride)
END PROCEDURE obj_Add6

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add7
! obj%val(istart:iend:stride) = obj%val(istart:iend:stride) + scale * VALUE
INTEGER(I4B) :: N, iy

N = INT((iend - istart + stride) / stride)
IF (N .LE. 0) RETURN

#ifdef DEBUG_VER
IF (SIZE(VALUE) .LT. N) THEN
  CALL ErrorMsg(msg="SIZE(VALUE) is less than the length of the range", &
                file=__FILE__, line=__LINE__, routine="obj_Add7()", &
                unitno=stderr)
  STOP
END IF
#endif

iy = BlasStart(istart=istart, n=N, stride=stride)
CALL F77_AXPY(N=N, A=scale, X=VALUE(1:N), INCX=1_I4B, Y=obj%val(iy:), &
              INCY=stride)
END PROCEDURE obj_Add7

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add8
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
             scale=scale, conversion=conversion)
END PROCEDURE obj_Add8

!----------------------------------------------------------------------------
!                                                                     add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add9
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
             scale=scale)
END PROCEDURE obj_Add9

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add10
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
             scale=scale, idof=idof)
END PROCEDURE obj_Add10

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add11
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=[VALUE], &
             scale=scale, idof=idof)
END PROCEDURE obj_Add11

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add12
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
             scale=scale, idof=idof, ivar=ivar)
END PROCEDURE obj_Add12

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add13
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=[VALUE], &
             scale=scale, idof=idof, ivar=ivar)
END PROCEDURE obj_Add13

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add14
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
           scale=scale, ivar=ivar, spacecompo=spacecompo, timecompo=timecompo)
END PROCEDURE obj_Add14

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add15
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=[VALUE], &
           scale=scale, ivar=ivar, spacecompo=spacecompo, timecompo=timecompo)
END PROCEDURE obj_Add15

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add16
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
           scale=scale, ivar=ivar, spacecompo=spacecompo, timecompo=timecompo)
END PROCEDURE obj_Add16

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add17
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=[VALUE], &
           scale=scale, ivar=ivar, spacecompo=spacecompo, timecompo=timecompo)
END PROCEDURE obj_Add17

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add18
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
           scale=scale, ivar=ivar, spacecompo=spacecompo, timecompo=timecompo)
END PROCEDURE obj_Add18

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add19
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=[VALUE], &
           scale=scale, ivar=ivar, spacecompo=spacecompo, timecompo=timecompo)
END PROCEDURE obj_Add19

!----------------------------------------------------------------------------
!                                                                     add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add20
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
             scale=scale)
END PROCEDURE obj_Add20

!----------------------------------------------------------------------------
!                                                                     add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add21
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
             scale=scale, idof=idof)
END PROCEDURE obj_Add21

!----------------------------------------------------------------------------
!                                                                     add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add22
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
             scale=scale, ivar=ivar, idof=idof)
END PROCEDURE obj_Add22

!----------------------------------------------------------------------------
!                                                                     add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add23
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
           scale=scale, ivar=ivar, spacecompo=spacecompo, timecompo=timecompo)
END PROCEDURE obj_Add23

!----------------------------------------------------------------------------
!                                                                     add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add24
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
           scale=scale, ivar=ivar, spacecompo=spacecompo, timecompo=timecompo)
END PROCEDURE obj_Add24

!----------------------------------------------------------------------------
!                                                                     add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add25
CALL DOF_Add(vec=obj%val, obj=dofobj, nodenum=nodenum, VALUE=VALUE, &
           scale=scale, ivar=ivar, spacecompo=spacecompo, timecompo=timecompo)
END PROCEDURE obj_Add25

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add26
! obj%val = obj%val + scale * VALUE%val
CALL F95_AXPY(A=scale, X=VALUE%val, Y=obj%val)
END PROCEDURE obj_Add26

!----------------------------------------------------------------------------
!                                                                       add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add27
INTEGER(I4B) :: tdof, s(3), idof

tdof = .tdof.dofobj

DO idof = 1, tdof
  s = GetNodeLoc(obj=dofobj, idof=idof)
  CALL obj_Add7(obj=obj, istart=s(1), iend=s(2), stride=s(3), scale=scale, &
                VALUE=VALUE(:, idof))
END DO

END PROCEDURE obj_Add27

!----------------------------------------------------------------------------
!                                                                      Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add28
INTEGER(I4B) :: s(3)
s = GetNodeLoc(obj=dofobj, idof=idof)
CALL obj_Add7(obj=obj, istart=s(1), iend=s(2), stride=s(3), scale=scale, &
              VALUE=VALUE)
END PROCEDURE obj_Add28

!----------------------------------------------------------------------------
!                                                                       set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add29
INTEGER(I4B) :: s1(3), s2(3)
INTEGER(I4B) :: N, ix, iy

s1 = GetNodeLoc(obj=dofobj1, idof=idof1)
s2 = GetNodeLoc(obj=dofobj2, idof=idof2)

N = (s1(2) - s1(1) + s1(3)) / s1(3)
IF (N .LE. 0) RETURN

ix = BlasStart(istart=s2(1), n=N, stride=s2(3))
iy = BlasStart(istart=s1(1), n=N, stride=s1(3))

CALL F77_AXPY(N=N, A=scale, X=obj2%val(ix:), INCX=s2(3), &
              Y=obj1%val(iy:), INCY=s1(3))
END PROCEDURE obj_Add29

!----------------------------------------------------------------------------
!                                                                       set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add30
INTEGER(I4B) :: ii, jj
DO ii = istart, iend, stride
  jj = GetNodeLoc(obj=dofobj, idof=idof, nodenum=ii)
  obj%val(jj) = obj%val(jj) + scale * VALUE
END DO
END PROCEDURE obj_Add30

!----------------------------------------------------------------------------
!                                                                       set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add31
INTEGER(I4B) :: ii, jj
DO ii = istart, iend, stride
  jj = GetNodeLoc(obj=dofobj, idof=idof, nodenum=ii)
  obj%val(jj) = obj%val(jj) + scale * VALUE((ii - istart + stride) / stride)
END DO
END PROCEDURE obj_Add31

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add32
INTEGER(I4B) :: tsize, ix, iy
#ifdef DEBUG_VER
INTEGER(I4B) :: nvalue
#endif

tsize = (iend - istart + stride) / stride
IF (tsize .LE. 0) RETURN

#ifdef DEBUG_VER
nvalue = MAX(0_I4B, (iend_value - istart_value + stride_value) / stride_value)
IF (nvalue .NE. tsize) THEN
  CALL ErrorMsg(msg="The ranges of obj and VALUE have different lengths", &
                file=__FILE__, line=__LINE__, routine="obj_Add32()", &
                unitno=stderr)
  STOP
END IF
#endif

ix = BlasStart(istart=istart_value, n=tsize, stride=stride_value)
iy = BlasStart(istart=istart, n=tsize, stride=stride)
CALL F77_AXPY(N=tsize, A=scale, X=VALUE(ix:), INCX=stride_value, &
              Y=obj%val(iy:), INCY=stride)
END PROCEDURE obj_Add32

!----------------------------------------------------------------------------
!                                                                 BlasStart
!----------------------------------------------------------------------------

! Returns the index of the array element to pass to a BLAS routine for
! the strided range `istart, istart + stride, ...` with `n` entries.
! For a negative `stride`, BLAS walks the passed array from its end
! back to its first element, so the lowest index of the range is passed.

PURE FUNCTION BlasStart(istart, n, stride) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: istart
  !! first index of the range
  INTEGER(I4B), INTENT(IN) :: n
  !! number of entries in the range, at least 1
  INTEGER(I4B), INTENT(IN) :: stride
  !! step of the range
  INTEGER(I4B) :: ans
  !! index to pass to BLAS

  ans = istart
  IF (stride .LT. 0) ans = istart + (n - 1) * stride
END FUNCTION BlasStart

END SUBMODULE Methods
