!=================================!
!   Compute volume form factors   !
!=================================!
! PN $Id$
! OP, PN implementation of FORMCL (MOD12 + SP10), renamed FORMCL_FVS_PN. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/formcl_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module FORMCL_FVS_PN_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_PN
  implicit none
  private
  public :: FORMCL_FVS_PN

contains

  subroutine FORMCL_FVS_PN(ISPC,IFOR,D,FC)
    use CONTRL_MOD, only: FRMCLS
    implicit none

    ! THIS PROGRAM CALCULATES FORM FACTORS FOR CALCULATING CUBIC AND
    ! BOARD FOOT VOLUMES.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: OLYMFC(MAXSP,5),SIUSFC(MAXSP,5),BLM708(MAXSP),BLM709(MAXSP),BLM712(MAXSP)
    real    :: FC,D
    integer :: IFOR,ISPC,IFCDBH

    !  FOREST ORDER: (IFOR)
    !  1=OLYMPIC(609)  2=SIUSLAW(612)  3=QUINAULT(800)  4=BLM SALAM (708)
    !  5=BLM EUGENE (709)  6=BLM COOS BAY (712)

    !  SPECIES ORDER: (ISPC)
    !  1=SF  2=WF  3=GF  4=AF  5=RF  6=    7=NF  8=YC  9=IC 10=ES
    ! 11=LP 12=JP 13=SP 14=WP 15=PP 16=DF 17=RW 18=RC 19=WH 20=MH
    ! 21=BM 22=RA 23=WA 24=PB 25=GC 26=AS 27=CW 28=WO 29=J  30=LL
    ! 31=WB 32=KP 33=PY 34=DG 35=HT 36=CH 37=WI 38=   39=OT

    !  OLYMPIC FORM CLASS VALUES  (ALSO USE FOR QUINAULT)

    data OLYMFC(1:MAXSP_TABLE,:)/&
         &97., 97., 86., 97., 83., 89., 88., 99., 81., 90., 96.,&
         &92., 79., 95., 89., 82., 82., 93., 96., 98., 86., 84.,&
         &79., 79., 87., 85., 82., 95., 81., 92., 96., 96., 76.,&
         &95., 95., 86., 92., 84., 84.,&

         &97., 97., 86., 97., 83., 89., 88., 99., 81., 90., 96.,&
         &92., 79., 95., 89., 82., 82., 93., 96., 98., 86., 84.,&
         &79., 79., 87., 85., 82., 95., 81., 92., 96., 96., 76.,&
         &95., 95., 86., 92., 84., 84.,&

         &91., 93., 83., 97., 80., 86., 84., 88., 72., 86., 96.,&
         &82., 76., 91., 82., 79., 79., 87., 93., 95., 84., 81.,&
         &76., 76., 81., 81., 80., 82., 81., 92., 96., 89., 69.,&
         &86., 95., 86., 92., 84., 80.,&

         &90., 91., 82., 95., 80., 84., 82., 87., 71., 85., 93.,&
         &80., 76., 90., 80., 78., 78., 86., 91., 94., 82., 80.,&
         &76., 74., 79., 80., 79., 82., 81., 92., 96., 87., 65.,&
         &82., 95., 84., 92., 84., 79.,&

         &90., 91., 82., 95., 79., 84., 82., 86., 70., 85., 93.,&
         &79., 75., 90., 80., 78., 78., 86., 91., 93., 82., 79.,&
         &75., 74., 79., 79., 79., 82., 74., 92., 96., 86., 65.,&
         &82., 95., 84., 92., 84., 78./

    !  SIUSLAW FORM CLASS VALUES

    data SIUSFC(1:MAXSP_TABLE,:)/&
         &95., 97., 86., 96., 83., 89., 88., 88., 81., 90., 98.,&
         &92., 79., 93., 89., 73., 82., 68., 75., 89., 86., 84.,&
         &79., 79., 87., 85., 82., 95., 81., 92., 96., 96., 76.,&
         &95., 95., 86., 92., 84., 84.,&

         &95., 97., 86., 96., 83., 89., 88., 88., 81., 90., 98.,&
         &92., 79., 93., 89., 73., 82., 68., 75., 89., 86., 84.,&
         &79., 79., 87., 85., 82., 95., 81., 92., 96., 96., 76.,&
         &95., 95., 86., 92., 84., 84.,&

         &89., 93., 83., 93., 80., 86., 84., 79., 72., 86., 93.,&
         &82., 76., 89., 82., 71., 79., 63., 72., 83., 84., 81.,&
         &76., 76., 81., 81., 80., 82., 81., 92., 96., 89., 69.,&
         &86., 95., 86., 92., 80., 80.,&

         &88., 91., 82., 91., 80., 84., 82., 77., 71., 85., 90.,&
         &80., 76., 88., 80., 70., 78., 63., 71., 82., 82., 80.,&
         &76., 74., 79., 80., 79., 82., 81., 92., 96., 87., 65.,&
         &82., 95., 84., 92., 79., 79.,&

         &88., 91., 82., 91., 79., 84., 82., 76., 70., 85., 90.,&
         &79., 75., 88., 80., 70., 78., 62., 71., 81., 82., 79.,&
         &75., 74., 79., 79., 79., 82., 74., 92., 96., 86., 65.,&
         &82., 95., 84., 92., 78., 78./

    data BLM708(1:MAXSP_TABLE)/&
         &84., 86., 84., 82., 75., 80., 84., 73., 73., 77., 68.,&
         &75., 75., 76., 82., 80., 75., 76., 88., 72., 84., 88.,&
         &70., 70., 75., 75., 74., 70., 60., 75., 82., 82., 60.,&
         &70., 70., 75., 75., 74., 74./

    data BLM709(1:MAXSP_TABLE)/&
         &82., 78., 82., 78., 78., 78., 78., 78., 70., 78., 78.,&
         &78., 72., 78., 70., 78., 78., 72., 80., 78., 78., 80.,&
         &78., 78., 80., 78., 82., 78., 78., 78., 78., 78., 78.,&
         &78., 78., 78., 78., 78., 78./

    data BLM712(1:MAXSP_TABLE)/&
         &80., 84., 86., 80., 75., 80., 78., 70., 70., 72., 80.,&
         &75., 76., 80., 80., 74., 75., 70., 84., 72., 82., 82.,&
         &82., 70., 82., 75., 74., 70., 60., 75., 82., 82., 82.,&
         &70., 70., 86., 75., 74., 74./

    !  FOR REGION 6 FORESTS, LOAD THE FORM CLASS USING TABLE VALUES.
    !  IF A FORM CLASS HAS BEEN ENTERED VIA KEYWORD, USE IT INSTEAD.

    if (FRMCLS(ISPC).le.0.) then
       IFCDBH = INT((D - 1.0) / 10.0 + 1.0)
       if (IFCDBH .lt.1) IFCDBH = 1
       if (D.gt.40.9) IFCDBH = 5
       if (IFOR.eq.1.or. IFOR.eq.3) then
          FC = OLYMFC(ISPC,IFCDBH)
       else if (IFOR.eq.4) then
          FC = BLM708(ISPC)
       else if (IFOR.eq.5) then
          FC = BLM709(ISPC)
       else if (IFOR.eq.6) then
          FC = BLM712(ISPC)
       else
          FC = SIUSFC(ISPC,IFCDBH)
       end if
    else
       FC = FRMCLS(ISPC)
    end if

    return
  end subroutine FORMCL_FVS_PN

end module FORMCL_FVS_PN_MOD
