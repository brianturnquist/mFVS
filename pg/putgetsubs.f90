!=====================!
!   pg : putgetsubs   !
!=====================!
! PG $Id$
! External compatibility wrappers for PUTGETSUBS_MOD's BFREAD, BFWRIT, CHREAD,
! CHWRIT, LFREAD, LFWRIT, IFREAD and IFWRIT (MOD13g). They keep the legacy
! external symbols and argument types for API clients and any caller not yet
! using the module.

subroutine BFREAD(BUFFER,IPNT,ILIMIT,VARBLE,ILEN,IBEGIN)
  use PUTGETSUBS_MOD, only: BFREAD_CHECKED => BFREAD
  implicit none
  real :: BUFFER(*)
  integer :: IPNT
  integer :: ILIMIT
  real :: VARBLE(*)
  integer :: ILEN
  integer :: IBEGIN
  call BFREAD_CHECKED(BUFFER,IPNT,ILIMIT,VARBLE,ILEN,IBEGIN)
  return
end subroutine BFREAD

subroutine BFWRIT(BUFFER,IPNT,ILIMIT,VARBLE,ILEN,IBEGIN)
  use PUTGETSUBS_MOD, only: BFWRIT_CHECKED => BFWRIT
  implicit none
  real :: BUFFER(*)
  integer :: IPNT
  integer :: ILIMIT
  real :: VARBLE(*)
  integer :: ILEN
  integer :: IBEGIN
  call BFWRIT_CHECKED(BUFFER,IPNT,ILIMIT,VARBLE,ILEN,IBEGIN)
  return
end subroutine BFWRIT

subroutine CHREAD(CBUFF,IPNT,LNCBUF,CVARBL,IBEGIN)
  use PUTGETSUBS_MOD, only: CHREAD_CHECKED => CHREAD
  implicit none
  character(len=1) :: CBUFF(LNCBUF)
  integer :: IPNT
  integer :: LNCBUF
  character(len=1) :: CVARBL
  integer :: IBEGIN
  call CHREAD_CHECKED(CBUFF,IPNT,LNCBUF,CVARBL,IBEGIN)
  return
end subroutine CHREAD

subroutine CHWRIT(CBUFF,IPNT,LNCBUF,CVARBL,IBEGIN)
  use PUTGETSUBS_MOD, only: CHWRIT_CHECKED => CHWRIT
  implicit none
  character(len=1) :: CBUFF(LNCBUF)
  integer :: IPNT
  integer :: LNCBUF
  character(len=1) :: CVARBL
  integer :: IBEGIN
  call CHWRIT_CHECKED(CBUFF,IPNT,LNCBUF,CVARBL,IBEGIN)
  return
end subroutine CHWRIT

subroutine LFREAD(BUFFER,IPNT,ILIMIT,LVAR,ILEN,IBEGIN)
  use PUTGETSUBS_MOD, only: LFREAD_CHECKED => LFREAD
  implicit none
  real :: BUFFER(*)
  integer :: IPNT
  integer :: ILIMIT
  logical :: LVAR(*)
  integer :: ILEN
  integer :: IBEGIN
  call LFREAD_CHECKED(BUFFER,IPNT,ILIMIT,LVAR,ILEN,IBEGIN)
  return
end subroutine LFREAD

subroutine LFWRIT(BUFFER,IPNT,ILIMIT,LVAR,ILEN,IBEGIN)
  use PUTGETSUBS_MOD, only: LFWRIT_CHECKED => LFWRIT
  implicit none
  real :: BUFFER(*)
  integer :: IPNT
  integer :: ILIMIT
  logical :: LVAR(*)
  integer :: ILEN
  integer :: IBEGIN
  call LFWRIT_CHECKED(BUFFER,IPNT,ILIMIT,LVAR,ILEN,IBEGIN)
  return
end subroutine LFWRIT

subroutine IFREAD(BUFFER,IPNT,ILIMIT,IVAR,ILEN,IBEGIN)
  use PUTGETSUBS_MOD, only: IFREAD_CHECKED => IFREAD
  implicit none
  real :: BUFFER(*)
  integer :: IPNT
  integer :: ILIMIT
  integer :: IVAR(*)
  integer :: ILEN
  integer :: IBEGIN
  call IFREAD_CHECKED(BUFFER,IPNT,ILIMIT,IVAR,ILEN,IBEGIN)
  return
end subroutine IFREAD

subroutine IFWRIT(BUFFER,IPNT,ILIMIT,IVAR,ILEN,IBEGIN)
  use PUTGETSUBS_MOD, only: IFWRIT_CHECKED => IFWRIT
  implicit none
  real :: BUFFER(*)
  integer :: IPNT
  integer :: ILIMIT
  integer :: IVAR(*)
  integer :: ILEN
  integer :: IBEGIN
  call IFWRIT_CHECKED(BUFFER,IPNT,ILIMIT,IVAR,ILEN,IBEGIN)
  return
end subroutine IFWRIT
