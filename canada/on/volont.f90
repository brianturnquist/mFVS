!========================!
!   canada/on : volont   !
!========================!
! CANADA-ON $Id$
! External compatibility wrappers for VOLONT_MOD's VOLONT, HONER, ZAKVOL,
! ZAKHT, MOWRASKI (MOD12f). They keep the legacy external symbol and argument
! types for any caller not using the module.
subroutine VOLONT()
  use VOLONT_MOD, only: VOLONT_CHECKED => VOLONT
  implicit none
  call VOLONT_CHECKED()
  return
end subroutine VOLONT
subroutine HONER(VN,VM,ISPC,D_IN,H_FT,IT)
  use VOLONT_MOD, only: HONER_CHECKED => HONER
  implicit none
  real :: VN
  real :: VM
  integer :: ISPC
  real :: D_IN
  real :: H_FT
  integer :: IT
  call HONER_CHECKED(VN,VM,ISPC,D_IN,H_FT,IT)
  return
end subroutine HONER
subroutine ZAKVOL(VN,ISPC,D_IN,H_FT,U_FT,IT,BARK,LTOTAL)
  use VOLONT_MOD, only: ZAKVOL_CHECKED => ZAKVOL
  implicit none
  real :: VN
  integer :: ISPC
  real :: D_IN
  real :: H_FT
  real :: U_FT
  integer :: IT
  real :: BARK
  logical :: LTOTAL
  call ZAKVOL_CHECKED(VN,ISPC,D_IN,H_FT,U_FT,IT,BARK,LTOTAL)
  return
end subroutine ZAKVOL
subroutine ZAKHT(D_IN,H_FT,BARK,ISPC,IT,ZHT)
  use VOLONT_MOD, only: ZAKHT_CHECKED => ZAKHT
  implicit none
  real :: D_IN
  real :: H_FT
  real :: BARK
  integer :: ISPC
  integer :: IT
  real :: ZHT
  call ZAKHT_CHECKED(D_IN,H_FT,BARK,ISPC,IT,ZHT)
  return
end subroutine ZAKHT
subroutine MOWRASKI(VM,IT,ISPC,CV)
  use VOLONT_MOD, only: MOWRASKI_CHECKED => MOWRASKI
  implicit none
  real :: VM
  integer :: IT
  integer :: ISPC
  real :: CV
  call MOWRASKI_CHECKED(VM,IT,ISPC,CV)
  return
end subroutine MOWRASKI
