!==========================!
!   fire/base : fmmodsel   !
!==========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMMODSEL_MOD's FMMODSEL (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMMODSEL(LDYN,FMD)
  use FMMODSEL_MOD, only: FMMODSEL_CHECKED => FMMODSEL
  implicit none
  logical :: LDYN
  integer :: FMD
  call FMMODSEL_CHECKED(LDYN,FMD)
  return
end subroutine FMMODSEL
