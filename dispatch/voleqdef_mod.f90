!=========================!
!   dispatch : voleqdef   !
!=========================!
! DISPATCH $Id$
! Per-variant dispatcher for VOLEQDEF (SP12). FVS's callers (SITSET and
! INVVOLEQNUM) import VOLEQDEF from this module, so the compiler checks their
! arguments. Each call goes to the implementation that the variant's BINDIMPL
! routine bound when the program or library was loaded (base/blkinit.c runs
! BLKINIT, which calls it). Implementations: VOLEQDEF_BC (BC), BC's copy of an
! older NVEL voleqdef.f90; VOLEQDEF_NVEL (the other 23 variants), which calls
! NVEL's VOLEQDEF. The external name VOLEQDEF belongs to NVEL
! (volume/NVEL/voleqdef.f90), whose own routines call it directly, so this
! dispatcher keeps no legacy external wrapper.
module VOLEQDEF_MOD
  implicit none
  private

  public :: VOLEQDEF, VOLEQDEF_BIND

  abstract interface
    subroutine VOLEQDEF_IFACE(VAR,REGN,FORST,DIST,SPEC,PROD,VOLEQ,ERRFLAG)
      implicit none
      character(len=2) :: VAR
      integer :: REGN
      character(len=2) :: FORST
      character(len=2) :: DIST
      integer :: SPEC
      character(len=2) :: PROD
      character(len=10) :: VOLEQ
      integer :: ERRFLAG
    end subroutine VOLEQDEF_IFACE
  end interface

  procedure(VOLEQDEF_IFACE), pointer :: VOLEQDEF_IMPL => null()

contains

  subroutine VOLEQDEF_BIND(IMPL)
    procedure(VOLEQDEF_IFACE) :: IMPL
    VOLEQDEF_IMPL => IMPL
  end subroutine VOLEQDEF_BIND

  subroutine VOLEQDEF(VAR,REGN,FORST,DIST,SPEC,PROD,VOLEQ,ERRFLAG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=2) :: VAR
    integer :: REGN
    character(len=2) :: FORST
    character(len=2) :: DIST
    integer :: SPEC
    character(len=2) :: PROD
    character(len=10) :: VOLEQ
    integer :: ERRFLAG
    if (.not.associated(VOLEQDEF_IMPL)) call DISPATCH_UNBOUND('VOLEQDEF')
    call VOLEQDEF_IMPL(VAR,REGN,FORST,DIST,SPEC,PROD,VOLEQ,ERRFLAG)
  end subroutine VOLEQDEF

end module VOLEQDEF_MOD
