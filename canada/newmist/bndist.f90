!=============================!
!   canada/newmist : bndist   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrappers for BNDIST_MOD's BNDIST and GAMMLN (SP08 +
! MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine BNDIST(M,V,ERR,UBOUND,PDF,END)
  use BNDIST_MOD, only: BNDIST_CHECKED => BNDIST
  implicit none
  real :: M
  real :: V
  logical :: ERR
  integer :: UBOUND
  real :: PDF(*)
  integer :: END
  call BNDIST_CHECKED(M,V,ERR,UBOUND,PDF,END)
  return
end subroutine BNDIST

function GAMMLN(ARG)
  use BNDIST_MOD, only: GAMMLN_CHECKED => GAMMLN
  implicit none
  real :: ARG
  real :: GAMMLN
  GAMMLN = GAMMLN_CHECKED(ARG)
  return
end function GAMMLN
