!===========================!
!   Run stand projections   !
!===========================!
! BASE $Id$
! External compatibility wrappers for FVS_MOD's FVS (MOD13g). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine FVS(IRTNCD)
  use FVS_MOD, only: FVS_CHECKED => FVS
  implicit none
!DEC$ ATTRIBUTES DLLEXPORT, C, DECORATE, ALIAS : "FVS" :: FVS
!DEC$ ATTRIBUTES REFERENCE :: IRTNCD
  integer :: IRTNCD
  call FVS_CHECKED(IRTNCD)
  return
end subroutine FVS
