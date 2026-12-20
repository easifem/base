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
  PRIVATE ${src_path}/Sparsekit_AlgebraMethods.F90
          ${src_path}/Sparsekit_BlasMethods.F90
          ${src_path}/Sparsekit_FormatsMethods.F90
          ${src_path}/Sparsekit_GraphMethods.F90
          ${src_path}/Sparsekit_ILUMethods.F90
          ${src_path}/Sparsekit_IOMethods.F90
          ${src_path}/Sparsekit_IterativeSolverMethods.F90
          ${src_path}/Sparsekit_MatvecMethods.F90
          ${src_path}/Sparsekit_StatisticsMethods.F90
          ${src_path}/Sparsekit_UnaryMethods.F90
          ${src_path}/Sparsekit.F90)
