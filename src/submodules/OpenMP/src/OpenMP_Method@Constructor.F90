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

SUBMODULE(OpenMP_Method) Constructor
USE BaseType, ONLY: OMP
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: OMP_THREADS_FORKED
USE GlobalData, ONLY: OMP_THREADS_JOINED
USE GlobalData, ONLY: stderr
!$ USE OMP_LIB, ONLY: omp_get_max_threads
!$ USE OMP_LIB, ONLY: omp_get_num_threads
!$ USE OMP_LIB, ONLY: omp_get_thread_num
!$ USE OMP_LIB, ONLY: omp_in_parallel
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_initiate
  OMP%State = OMP_THREADS_JOINED
  OMP%IS_INIT = .TRUE.
  OMP%DID_I_INIT = .TRUE.
  OMP%MAX_THREADS = 1
  OMP%NUM_THREADS = 1
  OMP%Rank = 0
  !$ IF (omp_in_parallel()) OMP%State = OMP_THREADS_FORKED
  !$ OMP%MAX_THREADS = omp_get_max_threads()
  !$ OMP%NUM_THREADS = omp_get_num_threads()
  !$ OMP%Rank = omp_get_thread_num()
END PROCEDURE obj_initiate

!----------------------------------------------------------------------------
!                                                                 Finalize
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_finalize
  OMP%State = OMP_THREADS_JOINED
  OMP%IS_INIT = .FALSE.
  OMP%DID_I_INIT = .FALSE.
  OMP%MAX_THREADS = 1
  OMP%NUM_THREADS = 1
  OMP%Rank = 0
END PROCEDURE obj_finalize

!----------------------------------------------------------------------------
!                                                                 Partition
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_partition_vec
  INTEGER(I4B) :: chunk, extra, first, tsize
  LOGICAL(LGT) :: isok

  isok = (OMP%RANK .GE. 0) .AND. (OMP%RANK .LT. OMP_NUM_THREADS)
  IF (.NOT. isok) THEN
    CALL ErrorMsg(msg="OMP%RANK should be in 0 to OMP_NUM_THREADS-1", &
                  file=__FILE__, routine="obj_partition_vec()", &
                  line=__LINE__, unitno=stderr)
    Ans = [1, 0, 1, 0]
    RETURN
  END IF

  ! each of the first `extra` ranks takes one more index
  chunk = N / OMP_NUM_THREADS
  extra = MOD(N, OMP_NUM_THREADS)
  first = chunk * OMP%RANK + MIN(OMP%RANK, extra) + 1
  tsize = chunk
  IF (OMP%RANK .LT. extra) tsize = tsize + 1

  Ans = [first, first + tsize - 1, 1, tsize]
END PROCEDURE obj_partition_vec

END SUBMODULE Constructor
