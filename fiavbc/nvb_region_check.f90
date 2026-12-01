!===============================!
!   fiavbc : nvb_region_check   !
!===============================!
! External compatibility wrapper for NVB_REGION_CHECK_MOD's NVB_REGION_CHECK
! (MOD12f). It keeps the legacy external symbol and argument types for any
! caller not using the module.
subroutine NVB_REGION_CHECK()
  use NVB_REGION_CHECK_MOD, only: NVB_REGION_CHECK_CHECKED => NVB_REGION_CHECK
  implicit none
  call NVB_REGION_CHECK_CHECKED()
  return
end subroutine NVB_REGION_CHECK
