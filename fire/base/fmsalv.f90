!========================!
!   fire/base : fmsalv   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSALV_MOD's FMSALV (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSALV(IYR,SALVTPA)
  use FMSALV_MOD, only: FMSALV_CHECKED => FMSALV
  implicit none
  integer :: IYR
  real :: SALVTPA
  call FMSALV_CHECKED(IYR,SALVTPA)
  return
end subroutine FMSALV
