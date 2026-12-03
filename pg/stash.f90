!================!
!   pg : stash   !
!================!
! PG $Id$
! External compatibility wrappers for STASH_MOD's STASH, CHSTSH, DSTASH and
! CHDSTH (MOD13g). They keep the legacy external symbols and argument types for
! API clients and any caller not yet using the module.

subroutine STASH(BUFFER,ILIMIT)
  use STASH_MOD, only: STASH_CHECKED => STASH
  implicit none
  real :: BUFFER(ILIMIT)
  integer :: ILIMIT
  call STASH_CHECKED(BUFFER,ILIMIT)
  return
end subroutine STASH

subroutine CHSTSH(CBUFF,LNCBUF)
  use STASH_MOD, only: CHSTSH_CHECKED => CHSTSH
  implicit none
  character(len=1) :: CBUFF(LNCBUF)
  integer :: LNCBUF
  call CHSTSH_CHECKED(CBUFF,LNCBUF)
  return
end subroutine CHSTSH

subroutine DSTASH(BUFFER,IPNT)
  use STASH_MOD, only: DSTASH_CHECKED => DSTASH
  implicit none
  real :: BUFFER(IPNT)
  integer :: IPNT
  call DSTASH_CHECKED(BUFFER,IPNT)
  return
end subroutine DSTASH

subroutine CHDSTH(CBUFF,IPNT)
  use STASH_MOD, only: CHDSTH_CHECKED => CHDSTH
  implicit none
  character(len=1) :: CBUFF(IPNT)
  integer :: IPNT
  call CHDSTH_CHECKED(CBUFF,IPNT)
  return
end subroutine CHDSTH
