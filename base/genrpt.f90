!===================================!
!   Handle multiple print reports   !
!===================================!
! BASE $Id$
! External compatibility wrappers for GENRPT_MOD's GENRPT, GETID, GETLUN,
! GENPRT, GETNRPTS and SETNRPTS (MOD13a). They keep the legacy external symbols
! and argument types for API clients and any caller not yet using the module.

subroutine GENRPT()
  use GENRPT_MOD, only: GENRPT_CHECKED => GENRPT
  implicit none
!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE,ALIAS:'GENRPT'::GENRPT
  call GENRPT_CHECKED()
  return
end subroutine GENRPT

subroutine GETID(IFID)
  use GENRPT_MOD, only: GETID_CHECKED => GETID
  implicit none
!DEC$ ATTRIBUTES REFERENCE :: IFID
  integer :: IFID
  call GETID_CHECKED(IFID)
  return
end subroutine GETID

subroutine GETLUN(JROUT)
  use GENRPT_MOD, only: GETLUN_CHECKED => GETLUN
  implicit none
!DEC$ ATTRIBUTES REFERENCE :: JROUT
  integer :: JROUT
  call GETLUN_CHECKED(JROUT)
  return
end subroutine GETLUN

subroutine GENPRT()
  use GENRPT_MOD, only: GENPRT_CHECKED => GENPRT
  implicit none
  call GENPRT_CHECKED()
  return
end subroutine GENPRT

subroutine GETNRPTS(IFID)
  use GENRPT_MOD, only: GETNRPTS_CHECKED => GETNRPTS
  implicit none
!DEC$ ATTRIBUTES REFERENCE :: IFID
  integer :: IFID
  call GETNRPTS_CHECKED(IFID)
  return
end subroutine GETNRPTS

subroutine SETNRPTS(IFID)
  use GENRPT_MOD, only: SETNRPTS_CHECKED => SETNRPTS
  implicit none
!DEC$ ATTRIBUTES REFERENCE :: IFID
  integer :: IFID
  call SETNRPTS_CHECKED(IFID)
  return
end subroutine SETNRPTS
