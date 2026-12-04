!=================================!
!   Compute volume form factors   !
!=================================!
! SO $Id$
! SO implementation of FORMCL (MOD12 + SP10), renamed FORMCL_FVS_SO. The SO
! BINDIMPL routine binds it to the dispatcher in dispatch/formcl_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module FORMCL_FVS_SO_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_SO
  implicit none
  private
  public :: FORMCL_FVS_SO

contains

  subroutine FORMCL_FVS_SO(ISPC,IFOR,D,FC)
    use CONTRL_MOD, only: FRMCLS
    implicit none

    ! THIS PROGRAM CALCULATES FORM FACTORS FOR CALCULATING CUBIC AND
    ! BOARD FOOT VOLUMES.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: DESHFC(MAXSP,5),FREMFC(MAXSP,5),WINEFC(MAXSP,5)
    real    :: FC,D
    integer :: IFOR,ISPC,IFCDBH

    !  FOREST ORDER: (IFOR)
    !  1=DESCHUTES(601)    2=FREMONT(602)    3=WINEMA(620)       4=KLAMATH(505)
    !  5=LASSEN(506)       6=MODOC(509)      7=PLUMAS(511)       8=INDUSTRY(701)
    !  9=SHASTA(514) MAPPED TO KLAMATH(505) 10=WARM SPRINGS(799)

    !  SPECIES ORDER:
    !  1=WP,  2=SP,  3=DF,  4=WF,  5=MH,  6=IC,  7=LP,  8=ES,  9=SH,  10=PP,
    ! 11=JU, 12=GF, 13=AF, 14=SF, 15=NF, 16=WB, 17=WL, 18=RC, 19=WH,  20=PY,
    ! 21=WA, 22=RA, 23=BM, 24=AS, 25=CW, 26=CH, 27=WO, 28=WI, 29=GC,  30=MC,
    ! 31=MB, 32=OS, 33=OH

    !  DESCHUTES FORM CLASS VALUES

    data DESHFC(1:MAXSP_TABLE,:)/&
         &80., 78., 80., 80., 78., 65., 82., 82., 80., 76.,&
         &60., 80., 80., 82., 80., 80., 80., 69., 78., 56.,&
         &70., 76., 76., 77., 76., 76., 70., 77., 75., 77.,&
         &77., 80., 77.,&

         &81., 78., 80., 80., 78., 65., 82., 82., 80., 76.,&
         &60., 80., 80., 82., 80., 81., 80., 70., 78., 60.,&
         &70., 76., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 80., 77.,&

         &81., 78., 78., 78., 78., 65., 82., 82., 78., 79.,&
         &60., 78., 78., 82., 78., 81., 80., 70., 78., 60.,&
         &70., 77., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 78., 77.,&

         &82., 80., 76., 78., 76., 65., 82., 82., 78., 80.,&
         &60., 78., 78., 82., 78., 82., 80., 68., 78., 60.,&
         &70., 77., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 76., 77.,&

         &82., 80., 76., 76., 74., 65., 82., 82., 76., 80.,&
         &60., 76., 76., 82., 76., 82., 80., 68., 78., 60.,&
         &70., 76., 78., 76., 78., 78., 70., 76., 75., 76.,&
         &76., 76., 76./

    !  FREMONT FORM CLASS VALUES

    data FREMFC(1:MAXSP_TABLE,:) /&
         &83., 70., 66., 68., 64., 64., 83., 77., 66., 70.,&
         &34., 76., 78., 82., 80., 83., 78., 69., 76., 56.,&
         &70., 76., 76., 77., 76., 76., 70., 77., 75., 77.,&
         &77., 66., 77.,&

         &82., 82., 68., 76., 64., 66., 82., 79., 74., 82.,&
         &48., 78., 76., 82., 80., 82., 78., 70., 78., 60.,&
         &70., 76., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 68., 77.,&

         &80., 82., 68., 82., 66., 66., 80., 80., 80., 82.,&
         &48., 77., 74., 82., 78., 80., 80., 70., 80., 60.,&
         &70., 77., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 65., 77.,&

         &80., 84., 68., 83., 66., 66., 80., 80., 81., 84.,&
         &50., 76., 74., 84., 78., 80., 80., 68., 80., 60.,&
         &70., 77., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 68., 77.,&

         &80., 78., 68., 80., 66., 66., 80., 81., 78., 80.,&
         &50., 76., 74., 84., 76., 80., 80., 68., 82., 60.,&
         &70., 76., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 68., 77./

    !  WINEMA FORM CLASS VALUES

    data WINEFC(1:MAXSP_TABLE,:)/&
         &78., 72., 78., 76., 75., 62., 83., 80., 76., 73.,&
         &60., 76., 81., 82., 80., 81., 78., 69., 76., 56.,&
         &70., 76., 76., 77., 76., 76., 70., 77., 75., 77.,&
         &77., 78., 77.,&

         &79., 76., 77., 77., 78., 65., 82., 80., 78., 78.,&
         &60., 78., 81., 82., 80., 82., 78., 70., 76., 60.,&
         &70., 76., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 77., 77.,&

         &80., 76., 75., 78., 79., 64., 80., 80., 78., 80.,&
         &60., 77., 81., 82., 78., 82., 80., 70., 76., 60.,&
         &70., 77., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 75., 77.,&

         &79., 77., 74., 78., 79., 62., 80., 79., 78., 80.,&
         &60., 76., 78., 84., 78., 80., 80., 68., 74., 60.,&
         &70., 77., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 74., 77.,&

         &78., 77., 73., 76., 78., 62., 80., 78., 78., 80.,&
         &60., 76., 74., 84., 76., 80., 80., 68., 74., 60.,&
         &70., 76., 78., 77., 78., 78., 70., 77., 75., 77.,&
         &77., 73., 77./

    !  FOR REGION 6 FORESTS, LOAD THE FORM CLASS USING TABLE VALUES.
    !  IF A FORM CLASS HAS BEEN ENTERED VIA KEYWORD, USE IT INSTEAD.

    !  REGION 5 VOLUME ROUTINES DON'T USE FORM CLASS.

    if ((IFOR.le.3.or. IFOR.eq.10) .and. FRMCLS(ISPC).le.0.) then
       IFCDBH = INT((D - 1.0) / 10.0 + 1.0)
       if (IFCDBH .lt.1) IFCDBH = 1
       if (D.gt.40.9) IFCDBH = 5
       if (IFOR.eq.1.or. IFOR.eq.10) then
          FC = DESHFC(ISPC,IFCDBH)
       else if (IFOR.eq.2) then
          FC = FREMFC(ISPC,IFCDBH)
       else
          FC = WINEFC(ISPC,IFCDBH)
       end if
    else
       FC = FRMCLS(ISPC)
       if (FC .le.0.) FC = 80.
    end if

    return
  end subroutine FORMCL_FVS_SO

end module FORMCL_FVS_SO_MOD
