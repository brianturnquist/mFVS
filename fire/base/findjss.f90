!==================================!
!   Find structural stage column   !
!==================================!
! FIRE-BASE $Id$
!  Find column in CWHR fuel model table, given structural stage/density string
! External compatibility wrapper for FINDJSS_MOD's FINDJSS (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
function FINDJSS(STR)
  use FINDJSS_MOD, only: FINDJSS_CHECKED => FINDJSS
  implicit none
  character(len=3) :: STR
  integer :: FINDJSS
  FINDJSS = FINDJSS_CHECKED(STR)
  return
end function FINDJSS
