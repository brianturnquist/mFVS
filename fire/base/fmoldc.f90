!========================!
!   fire/base : fmoldc   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMOLDC_MOD's FMOLDC (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMOLDC()
  use FMOLDC_MOD, only: FMOLDC_CHECKED => FMOLDC
  implicit none
  call FMOLDC_CHECKED()
  return
end subroutine FMOLDC
