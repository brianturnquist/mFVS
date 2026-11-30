!============================!
!   Create event variables   !
!============================!
! BASE $Id$
! External compatibility wrapper for EVMKV_MOD's EVMKV (MOD11b). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.
subroutine EVMKV(CTOK)
  use EVMKV_MOD, only: EVMKV_CHECKED => EVMKV
  implicit none
  character(len=*) :: CTOK
  call EVMKV_CHECKED(CTOK)
  return
end subroutine EVMKV
