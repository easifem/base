# This file is a part of easifem-base
# (c) 2021, Vikas Sharma, Ph.D.
# All right reserved
#
# log
# 16/02/2021 this file was created
#-----------------------------------------------------------------------

SET(src_path "${CMAKE_CURRENT_LIST_DIR}/src/")

TARGET_SOURCES(
  ${PROJECT_NAME} PRIVATE
  ${src_path}/DisplayBoxUtility.F90
  ${src_path}/DisplayCardUtility.F90
  ${src_path}/DisplayColorUtility.F90
  ${src_path}/DisplayInt16_Method.F90
  ${src_path}/DisplayInt32_Method.F90
  ${src_path}/DisplayInt64_Method.F90
  ${src_path}/DisplayInt8_Method.F90
  ${src_path}/DisplayLogical_Method.F90
  ${src_path}/DisplayOutputUtility.F90
  ${src_path}/DisplayReal128_Method.F90
  ${src_path}/DisplayReal32_Method.F90
  ${src_path}/DisplayReal64_Method.F90
  ${src_path}/DisplayString_Method.F90
  ${src_path}/DisplayTableUtility.F90
  ${src_path}/DisplayValue_Method.F90
  ${src_path}/Display_Method.F90
)