!=========================!
!   fire/base : fmmois   !
!=========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMMOIS_MOD's FMMOIS (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMMOIS(FMOIS,MOIS)
  use FMMOIS_MOD, only: FMMOIS_CHECKED => FMMOIS
  implicit none
  integer :: FMOIS
  real :: MOIS(2,5)
  call FMMOIS_CHECKED(FMOIS,MOIS)
  return
end subroutine FMMOIS
