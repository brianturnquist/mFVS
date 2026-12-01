!=====================!
!   clim/bc : clhab   !
!=====================!
! CLIM-BC $Id$
! External compatibility wrapper for CLHAB_MOD's CLHAB (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine CLHAB(MAT,LOK)
  use CLHAB_MOD, only: CLHAB_CHECKED => CLHAB
  implicit none
  real :: MAT
  logical :: LOK
  call CLHAB_CHECKED(MAT,LOK)
  return
end subroutine CLHAB
