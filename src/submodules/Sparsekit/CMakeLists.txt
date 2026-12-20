# This program is a part of EASIFEM library Copyright (C) 2020-2026  Vikas
# Sharma, Ph.D
#
# This program is free software: you can redistribute it and/or modify it under
# the terms of the GNU General Public License as published by the Free Software
# Foundation, either version 3 of the License, or (at your option) any later
# version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE.  See the GNU General Public License for more
# details.
#
# You should have received a copy of the GNU General Public License along with
# this program.  If not, see <https: //www.gnu.org/licenses/>
#

set(src_path "${CMAKE_CURRENT_LIST_DIR}/src/")
target_sources(
  ${PROJECT_NAME}
  PRIVATE ${src_path}/Sparsekit_AlgebraMethods@Methods.F90
          ${src_path}/Sparsekit_FormatsMethods@Methods.F90
          ${src_path}/Sparsekit_GraphMethods@ColoringMethods.F90
          ${src_path}/Sparsekit_GraphMethods@ConnectedComponentMethods.F90
          ${src_path}/Sparsekit_GraphMethods@PartitionMethods.F90
          ${src_path}/Sparsekit_ILUMethods@Methods.F90
          ${src_path}/Sparsekit_IOMethods@Methods.F90
          ${src_path}/Sparsekit_IOMethods@ReportMethods.F90
          ${src_path}/Sparsekit_IterativeSolverMethods@Methods.F90
          ${src_path}/Sparsekit_MatvecMethods@Methods.F90
          ${src_path}/Sparsekit_StatisticsMethods@Methods.F90
          ${src_path}/Sparsekit_UnaryMethods@Methods.F90)
