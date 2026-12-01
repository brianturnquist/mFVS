!==========================!
!   fire/base : fmchkfwt   !
!==========================!
! FIRE-BASE $Id$
  ! Variables
! External compatibility wrapper for FMCHKFWT_MOD's FMCHKFWT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
function FMCHKFWT(I2)
  use FMCHKFWT_MOD, only: FMCHKFWT_CHECKED => FMCHKFWT
  implicit none
  integer :: I2
  logical :: FMCHKFWT
  FMCHKFWT = FMCHKFWT_CHECKED(I2)
  return
end function FMCHKFWT
