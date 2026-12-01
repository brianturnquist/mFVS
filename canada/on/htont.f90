!=======================!
!   canada/on : htont   !
!=======================!
! CANADA-ON $Id$
! External compatibility wrappers for HTONT_MOD's HTONT, ONHTDBH (MOD12f).
! They keep the legacy external symbol and argument types for any caller not
! using the module.
subroutine HTONT(ISPC,D_IN,Q_IN,BA_FT,HT_FT)
  use HTONT_MOD, only: HTONT_CHECKED => HTONT
  implicit none
  integer :: ISPC
  real :: D_IN
  real :: Q_IN
  real :: BA_FT
  real :: HT_FT
  call HTONT_CHECKED(ISPC,D_IN,Q_IN,BA_FT,HT_FT)
  return
end subroutine HTONT
subroutine ONHTDBH(ISPC2,D2_IN,BA2_FT,HT2_FT,Q2_IN,NEWDBH_IN)
  use HTONT_MOD, only: ONHTDBH_CHECKED => ONHTDBH
  implicit none
  integer :: ISPC2
  real :: D2_IN
  real :: BA2_FT
  real :: HT2_FT
  real :: Q2_IN
  real :: NEWDBH_IN
  call ONHTDBH_CHECKED(ISPC2,D2_IN,BA2_FT,HT2_FT,Q2_IN,NEWDBH_IN)
  return
end subroutine ONHTDBH
