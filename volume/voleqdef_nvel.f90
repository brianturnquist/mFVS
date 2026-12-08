!================================!
!   volume : voleqdef_nvel_mod   !
!================================!
! VOLUME $Id$
! NVEL implementation of FVS's VOLEQDEF calls (SP12), for the 23 variants that
! take their default volume equations from NVEL. VOLEQDEF_NVEL calls NVEL's own
! external VOLEQDEF (volume/NVEL/voleqdef.f90, the NVEL boundary, unchanged)
! with the same arguments. Each of these variants' BINDIMPL routine binds it to
! the dispatcher in dispatch/voleqdef_dispatch.f90 when the program is loaded. BC
! binds VOLEQDEF_BC, its older copy, instead.
module VOLEQDEF_NVEL_MOD
  implicit none
  private
  public :: VOLEQDEF_NVEL

contains

  subroutine VOLEQDEF_NVEL(VAR,REGN,FORST,DIST,SPEC,PROD,VOLEQ,ERRFLAG)
    implicit none
    character(len=2) :: VAR
    integer :: REGN
    character(len=2) :: FORST
    character(len=2) :: DIST
    integer :: SPEC
    character(len=2) :: PROD
    character(len=10) :: VOLEQ
    integer :: ERRFLAG

    interface
      subroutine VOLEQDEF(VAR,REGN,FORST,DIST,SPEC,PROD,VOLEQ,ERRFLAG)
        implicit none
        character(len=2) :: VAR
        integer :: REGN
        character(len=2) :: FORST
        character(len=2) :: DIST
        integer :: SPEC
        character(len=2) :: PROD
        character(len=10) :: VOLEQ
        integer :: ERRFLAG
      end subroutine VOLEQDEF
    end interface

    call VOLEQDEF(VAR,REGN,FORST,DIST,SPEC,PROD,VOLEQ,ERRFLAG)
  end subroutine VOLEQDEF_NVEL

end module VOLEQDEF_NVEL_MOD
