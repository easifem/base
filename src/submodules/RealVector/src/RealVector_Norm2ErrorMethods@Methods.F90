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

SUBMODULE(RealVector_Norm2ErrorMethods) Methods
USE DOF_Method, ONLY: GetIDOF
USE DOF_Method, ONLY: GetNodeLoc
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_norm2error_1
INTEGER(I4B) :: p(3), s(3)

s = GetNodeLoc(obj=dofobj, idof=GetIDOF(obj=dofobj, ivar=ivarobj, &
                                        idof=idofobj))
p = GetNodeLoc(obj=dofobj2, idof=GetIDOF(obj=dofobj2, ivar=ivarobj2, &
                                         idof=idofobj2))

ans = SQRT(SquaredError(obj, s, obj2, p))
END PROCEDURE obj_norm2error_1

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_norm2error_2
INTEGER(I4B) :: p(3), s(3), kk

#ifdef DEBUG_VER
CALL CheckLists(SIZE(idofobj), SIZE(idofobj2))
#endif

ans = 0.0_DFP
DO kk = 1, SIZE(idofobj)
  s = GetNodeLoc(obj=dofobj, idof=GetIDOF(obj=dofobj, ivar=ivarobj, &
                                          idof=idofobj(kk)))
  p = GetNodeLoc(obj=dofobj2, idof=GetIDOF(obj=dofobj2, ivar=ivarobj2, &
                                           idof=idofobj2(kk)))
  ans = ans + SquaredError(obj, s, obj2, p)
END DO

ans = SQRT(ans)
END PROCEDURE obj_norm2error_2

!----------------------------------------------------------------------------
!                                                                 Norm2Error
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_norm2error_3
INTEGER(I4B) :: p(3), s(3)

s = GetNodeLoc(obj=dofobj, idof=idofobj)
p = GetNodeLoc(obj=dofobj2, idof=idofobj2)

ans = SQRT(SquaredError(obj, s, obj2, p))
END PROCEDURE obj_norm2error_3

!----------------------------------------------------------------------------
!                                                                 Norm2Error
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_norm2error_4
INTEGER(I4B) :: p(3), s(3), kk

#ifdef DEBUG_VER
CALL CheckLists(SIZE(idofobj), SIZE(idofobj2))
#endif

ans = 0.0_DFP
DO kk = 1, SIZE(idofobj)
  s = GetNodeLoc(obj=dofobj, idof=idofobj(kk))
  p = GetNodeLoc(obj=dofobj2, idof=idofobj2(kk))
  ans = ans + SquaredError(obj, s, obj2, p)
END DO

ans = SQRT(ans)
END PROCEDURE obj_norm2error_4

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_norm2error_5
INTEGER(I4B) :: p(3), s(3)

s = GetNodeLoc(obj=dofobj, idof=GetIDOF(obj=dofobj, ivar=ivarobj, &
                            spaceCompo=spaceCompoObj, timeCompo=timeCompoObj))
p = GetNodeLoc(obj=dofobj2, idof=GetIDOF(obj=dofobj2, ivar=ivarobj2, &
                          spaceCompo=spaceCompoobj2, timeCompo=timeCompoobj2))

ans = SQRT(SquaredError(obj, s, obj2, p))
END PROCEDURE obj_norm2error_5

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_norm2error_6
INTEGER(I4B) :: p(3), s(3), kk

#ifdef DEBUG_VER
CALL CheckLists(SIZE(timeCompoObj), SIZE(timeCompoobj2))
#endif

ans = 0.0_DFP
DO kk = 1, SIZE(timeCompoObj)
  s = GetNodeLoc(obj=dofobj, idof=GetIDOF(obj=dofobj, ivar=ivarobj, &
                        spaceCompo=spaceCompoObj, timeCompo=timeCompoObj(kk)))
  p = GetNodeLoc(obj=dofobj2, idof=GetIDOF(obj=dofobj2, ivar=ivarobj2, &
                      spaceCompo=spaceCompoobj2, timeCompo=timeCompoobj2(kk)))
  ans = ans + SquaredError(obj, s, obj2, p)
END DO

ans = SQRT(ans)
END PROCEDURE obj_norm2error_6

!----------------------------------------------------------------------------
!                                                                Norm2Error
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_norm2error_7
INTEGER(I4B) :: p(3), s(3), kk

#ifdef DEBUG_VER
CALL CheckLists(SIZE(spaceCompoObj), SIZE(spaceCompoobj2))
#endif

ans = 0.0_DFP
DO kk = 1, SIZE(spaceCompoObj)
  s = GetNodeLoc(obj=dofobj, idof=GetIDOF(obj=dofobj, ivar=ivarobj, &
                        spaceCompo=spaceCompoObj(kk), timeCompo=timeCompoObj))
  p = GetNodeLoc(obj=dofobj2, idof=GetIDOF(obj=dofobj2, &
       ivar=ivarobj2, spaceCompo=spaceCompoobj2(kk), timeCompo=timeCompoobj2))
  ans = ans + SquaredError(obj, s, obj2, p)
END DO

ans = SQRT(ans)
END PROCEDURE obj_norm2error_7

!----------------------------------------------------------------------------
!                                                               SquaredError
!----------------------------------------------------------------------------

!> Returns the sum of (obj2 - obj)**2 over one pair of node ranges.
! s is the range (start, end, stride) in obj, p the range in obj2.
! In a debug build it stops when the two ranges differ in length.

PURE FUNCTION SquaredError(obj, s, obj2, p) RESULT(ans)
  CLASS(RealVector_), INTENT(IN) :: obj
  !! the first vector
  INTEGER(I4B), INTENT(IN) :: s(3)
  !! start, end and stride of the selection in obj
  CLASS(RealVector_), INTENT(IN) :: obj2
  !! the second vector
  INTEGER(I4B), INTENT(IN) :: p(3)
  !! start, end and stride of the selection in obj2
  REAL(DFP) :: ans
  !! sum of squared differences
  INTEGER(I4B) :: ii, jj

#ifdef DEBUG_VER
  CALL CheckNodes(s, p)
#endif

  ans = 0.0_DFP
  jj = p(1)
  DO ii = s(1), s(2), s(3)
    ans = ans + (obj2%val(jj) - obj%val(ii))**2
    jj = jj + p(3)
  END DO
END FUNCTION SquaredError

#ifdef DEBUG_VER
!----------------------------------------------------------------------------
!                                                                 CheckNodes
!----------------------------------------------------------------------------

!> Stops when the node ranges s and p of obj and obj2 differ in
! length. ERROR STOP is used because the callers are PURE.

PURE SUBROUTINE CheckNodes(s, p)
  INTEGER(I4B), INTENT(IN) :: s(3)
  !! start, end and stride of the selection in obj
  INTEGER(I4B), INTENT(IN) :: p(3)
  !! start, end and stride of the selection in obj2

  IF (MAX(0, (s(2) - s(1) + s(3)) / s(3)) &
      /= MAX(0, (p(2) - p(1) + p(3)) / p(3))) THEN
    ERROR STOP "Norm2Error: obj and obj2 selections differ in node count"
  END IF
END SUBROUTINE CheckNodes

!----------------------------------------------------------------------------
!                                                                 CheckLists
!----------------------------------------------------------------------------

!> Stops when the lists of obj and obj2 differ in size.
! ERROR STOP is used because the callers are PURE.

PURE SUBROUTINE CheckLists(n, n2)
  INTEGER(I4B), INTENT(IN) :: n
  !! size of the list of obj
  INTEGER(I4B), INTENT(IN) :: n2
  !! size of the list of obj2

  IF (n /= n2) THEN
    ERROR STOP "Norm2Error: obj and obj2 lists differ in size"
  END IF
END SUBROUTINE CheckLists
#endif

END SUBMODULE Methods
