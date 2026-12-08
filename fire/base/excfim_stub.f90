!========================!
!   fire/base : excfim   !
!========================!
! FIRE-BASE $Id$
! Stubs of the Canadian crown fire extension for AK, BM, CA, CI, CR, CS, EC,
! EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC and WS, which do not
! link it (SP08 + MOD14). EXCFIM's ENTRY points FMCANC and FMCFIM are renamed
! FMCANC_STUB and FMCFIM_STUB. Each of these variants' BINDIMPL routine binds
! them to the dispatcher in dispatch/excfim_mod.f90 when the program is loaded;
! callers use the dispatcher. The stub bodies are unchanged, except that
! FMCFIM's flame length FLAME is REAL, as in BC's FMCFIM and its callers (it
! was INTEGER), and is copied to the real scratch variable. EXCFIM keeps its
! name: fire/base/excfim.f90 keeps the legacy external procedure.
module EXCFIM_STUB_MOD
  implicit none
  private
  public :: EXCFIM, FMCANC_STUB, FMCFIM_STUB

contains

  subroutine EXCFIM
    implicit none

    !     EXTRA EXTERNAL REFERENCES FOR THE CFIM (Crown Fire Initiation Model) FROM FVS-BC
    !     FOR USE WHEN CFIM IS NOT LINKED TO FFE

    ! Variables
    character(len=8) :: CFTMP
    integer :: IYR,FMOIS,CANBURN,FCLS,FMD
    real    :: ROS,INTSTY,UWIND,IBYRAM,FLAME
    real    :: RDANUW
    integer :: IDANUW
    character(len=8) :: CDANUW

    !  ENTRY FMCANC

    entry FMCANC_STUB (IYR,FMOIS,CFTMP,CANBURN,ROS,INTSTY,FCLS)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    IDANUW = IYR
    IDANUW = FMOIS
    IDANUW = CANBURN
    IDANUW = FCLS
    CDANUW(1:8) = CFTMP(1:8)
    RDANUW = ROS
    RDANUW = INTSTY

    return

    !  ENTRY FMCFIM

    entry FMCFIM_STUB(IYR,FMD,UWIND,IBYRAM,FLAME,CANBURN,ROS)

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    IDANUW = IYR
    IDANUW = FMD
    RDANUW = FLAME
    IDANUW = CANBURN
    RDANUW = UWIND
    RDANUW = IBYRAM
    RDANUW = ROS

    return
  end subroutine EXCFIM

end module EXCFIM_STUB_MOD
