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

!> author: Vikas Sharma, Ph. D.
! date:         9 March 2021
! summary:         This module contains openmp methods

MODULE OpenMP_Method
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE
PUBLIC :: OMP_Initiate
PUBLIC :: OMP_Finalize
PUBLIC :: OMP_Partition

!----------------------------------------------------------------------------
!                                                      Initiate@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-09
! summary: Sets the OpenMP state of the calling thread at the start of a
!   parallel region.
!
! Marks the OpenMP state as initiated.
! It stores the maximum number of threads, the current number of
! threads and the rank of the calling thread.
! Without OpenMP, both counts are 1 and the rank is 0.
!
! Inside a parallel region with more than one thread, the state is
! `OMP_THREADS_FORKED`. Elsewhere it is `OMP_THREADS_JOINED`.
!
! @note
! The OpenMP state `OMP` is private to each thread.
! Call `OMP_Initiate` from every thread inside the parallel region.
! @endnote
!
! Changes:
!   - 2026-12-11: The state is joined in serial code
!
! Examples
!
! - [test 1](|base|OpenMP/examples/OMP_Initiate_test_1.F90)
! - [test 2](|base|OpenMP/examples/OMP_Initiate_test_2.F90)
!
! See also: [[OMP_Finalize]], [[OMP_Partition]]

INTERFACE OMP_Initiate
  MODULE SUBROUTINE obj_initiate
  END SUBROUTINE obj_initiate
END INTERFACE OMP_Initiate

!----------------------------------------------------------------------------
!                                                       Finalize@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-09
! summary: Resets the OpenMP state of the calling thread at the end of a
!   parallel region.
!
! Marks the threads as joined and clears the initiated flag.
! It sets the thread counts to 1 and the rank to 0.
! It changes only the state of the calling thread.
!
! Examples
!
! - [test 1](|base|OpenMP/examples/OMP_Finalize_test_1.F90)
!
! See also: [[OMP_Initiate]]

INTERFACE OMP_Finalize
  MODULE SUBROUTINE obj_finalize
  END SUBROUTINE obj_finalize
END INTERFACE OMP_Finalize

!----------------------------------------------------------------------------
!                                                      Partition@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-09
! summary: Splits the index range `1:N` among the OpenMP threads.
!
! Returns the part of `1:N` that belongs to the calling thread.
! It uses the rank of the calling thread, stored in `OMP%RANK`.
!
! The result `Ans` has four entries.
!
! - `Ans(1)` is the first index.
! - `Ans(2)` is the last index.
! - `Ans(3)` is the stride, always 1.
! - `Ans(4)` is the number of indices.
!
! Each thread gets `N / OMP_NUM_THREADS` indices, rounded down.
! Each of the first `MOD(N, OMP_NUM_THREADS)` threads gets one more.
!
! If `N` is smaller than `OMP_NUM_THREADS`, some threads are idle.
! An idle thread gets the empty range `[N + 1, N, 1, 0]`.
! A loop from `Ans(1)` to `Ans(2)` then runs zero times.
!
! @note
! Call [[OMP_Initiate]] first. It stores the rank of the thread.
! @endnote
!
! @warning
! A thread that skips [[OMP_Initiate]] keeps rank 0.
! It then repeats the part of thread 0 without an error.
! @endwarning
!
! The rank must be less than `OMP_NUM_THREADS`.
! Otherwise the routine prints an error and returns `[1, 0, 1, 0]`.
!
! Changes:
!   - 2026-12-11: Idle threads get an empty range, not index 0
!   - 2026-12-11: A rank outside the thread count gives an error
!   - 2026-12-11: The first threads share the remaining indices
!
! Examples
!
! - [test 1](|base|OpenMP/examples/OMP_Partition_test_1.F90)
! - [test 2](|base|OpenMP/examples/OMP_Partition_test_2.F90)
! - [test 3](|base|OpenMP/examples/OMP_Partition_test_3.F90)
! - [test 4](|base|OpenMP/examples/OMP_Partition_test_4.F90)
! - [test 5](|base|OpenMP/examples/OMP_Partition_test_5.F90)
! - [test 6](|base|OpenMP/examples/OMP_Partition_test_6.F90)
!
! See also: [[OMP_Initiate]]

INTERFACE OMP_Partition
  MODULE FUNCTION obj_partition_vec(N, OMP_NUM_THREADS) RESULT(Ans)
    INTEGER(I4B), INTENT(IN) :: N
    !! length of the index range `1:N`
    INTEGER(I4B), INTENT(IN) :: OMP_NUM_THREADS
    !! number of threads sharing the range, must be positive
    INTEGER(I4B) :: Ans(4)
    !! first index, last index, stride and count for the calling thread
  END FUNCTION obj_partition_vec
END INTERFACE OMP_Partition

END MODULE OpenMP_Method
