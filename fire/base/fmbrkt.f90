!=========================!
!   fire/base : fmbrkt   !
!=========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMBRKT_MOD's FMBRKT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
function FMBRKT(DBH,ISP)
  use FMBRKT_MOD, only: FMBRKT_CHECKED => FMBRKT
  implicit none
  real :: DBH
  integer :: ISP
  real :: FMBRKT
  FMBRKT = FMBRKT_CHECKED(DBH,ISP)
  return
end function FMBRKT
