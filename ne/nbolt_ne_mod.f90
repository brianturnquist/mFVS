!================!
!   ne : nbolt   !
!================!
! NE $Id$
! NE implementation of NBOLT (MOD12 + SP10), renamed NBOLT_NE. The NE BINDIMPL
! routine binds it to the dispatcher in dispatch/nbolt_mod.f90 when the
! program is loaded; callers use the dispatcher. The bodies are unchanged.
module NBOLT_NE_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_NE
  implicit none
  private
  public :: NBOLT_NE

contains

  subroutine NBOLT_NE(ISPC,H,D,DBHMIN,BFMIND,SINDX,TOPDOB,BFTDOB,&
       &JOSTND,DEBUG,IHT1,IHT2)
    implicit none

    ! THIS ROUTINE CALCULATES THE NUMBER OF 8' BOLTS TO SPECIFIED SAWTIMBER
    ! TOP DIAMETER AND THE NUMBER OF 8' BOLTS TO A SPECIFIED PULPWOOD TOP
    ! DIAMETER.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'VARCOM.f90'
    include 'PLOT.f90'

    ! Variables
    logical :: DEBUG

    real    :: B1(MAXSP),B2(MAXSP),B3(MAXSP),B4(MAXSP),B5(MAXSP),B6(MAXSP),DBHMIN(MAXSP),BFMIND(MAXSP)
    integer :: IHT1,IHT2,JOSTND,ISPC
    real    :: BFTDOB,TOPDOB,SINDX,D,H,FACTOR,ESTTHT,ESTCHT,PULBOL
    real    :: ESTSHT,SAWBOL

    if (DEBUG) write(JOSTND,10)
    10 format(' ENTERING NBOLT ')

    !  LOADING SPECIES SPECIFIC COEFFICIENTS FOR HEIGHT EQUATIONS.

    data B1(1:MAXSP_TABLE)/14.3040,13.6200,5*31.9570,36.8510,2*16.2810,16.9340,&
         &4*8.2079,2*5.3117,8*36.8510,6.8600,3*5.3416,3*7.1852,&
         &2*7.2773,5*6.1034,9.2078,8*8.1782,5*6.4301,8.1782,&
         &5*9.2078,7*3.8011,31*6.6844,11*13.6250/

    data B2(1:MAXSP_TABLE)/0.19894,.24255,5*.18511,.08298,2*.08621,.12972,&
         &4*.19672,2*.10357,8*.08298,.27725,3*.23044,3*.28384,&
         &2*.22721,5*.17368,.22208,8*.27316,5*.23545,.27316,&
         &5*.22208,7*.39213,31*.19049,11*.28668/

    data B3(1:MAXSP_TABLE)/1.4195,1.2885,5*1.7020,4*1.0000,4*1.3112,10*1.0000,1.4287,&
         &3*1.1529,3*1.4417,8*1.0000,8*1.7250,5*1.3380,1.7250,&
         &5*1.0000,7*2.9053,31*1.0000,11*1.6124/

    data B4(1:MAXSP_TABLE)/0.23349,.25831,5*.0,.00001,2*.16220,.20854,4*.33978,&
         &2*.68454,8*.00001,.40115,3*.54194,3*.38884,2*.41179,&
         &5*.44725,.31723,8*.38694,5*.47370,.38694,5*.31723,&
         &7*.55634,31*.43972,11*.30651/

    data B5(1:MAXSP_TABLE)/.76878,.68128,5*.68967,.63884,2*.86833,.77792,4*.76173,&
         &2*.71410,8*.63884,.85299,3*.83440,3*.82157,2*.76498,&
         &5*1.02370,.83560,8*.75822,5*.73385,.75822,5*.83560,&
         &7*.84317,31*.82962,11*1.02920/

    data B6(1:MAXSP_TABLE)/.12399,.10771,5*.16200,.18231,2*.23316,.12902,4*.11666,&
         &2*.0,8*.18231,.12403,3*.06372,3*.11411,2*.11046,5*.14610,&
         &.13465,8*.10847,5*.08228,.10847,5*.13465,7*.09593,&
         &31*.10806,11*.07460/

    !  IF SPECIES IS RED SPRUCE AND SITE INDEX IS LESS THAN 35 THEN
    !  PREDICT HEIGHT WITH BLACK SPRUCE COEFFICIENTS INSTEAD OF WHITE
    !  SPRUCE.

    if (ISPC .eq.4.and. SINDX .lt.35) then
       B1(4) = 20.03800
       B2(4) = 0.18981
       B3(4) = 1.2909
       B4(4) = 0.17836
       B5(4) = 0.57343
       B6(4) = 0.10159
    end if

    !  COMPUTE ESTIMATED TOTAL TREE HEIGHT.

    if (D .lt. DBHMIN(ISPC)) then
       IHT1 = 0
       IHT2 = 0
       go to 100
    else
       FACTOR = 0.0
       ESTTHT = 4.5+B1(ISPC)*(1.0-EXP(-1.0*B2(ISPC)*D))&
            &**B3(ISPC)*SINDX**B4(ISPC)*(1.00001-FACTOR)&
            &**B5(ISPC)*BA**B6(ISPC)
       if (DEBUG)write(JOSTND,*)' ESTTHT=',ESTTHT,' ISPC=',ISPC,&
            &' B1=',B1(ISPC),' B2=',B2(ISPC),' B3=',B3(ISPC),' B4=',&
            &B4(ISPC),' B5=',B5(ISPC),' B6=',B6(ISPC),' D=',D,' H=',H,&
            &' SINDX=',SINDX,' TOP/D=',TOPDOB/D,' BA=',BA,&
            &' TOPDOB=',TOPDOB
    end if

    !  COMPUTE THE NUMBER OF 8' BOLTS TO SPECIFIED PULPWOOD TOP DIAMETER.

    if (D .lt. DBHMIN(ISPC)) then
       IHT1 = 0
       IHT2 = 0
       go to 100
    else
       FACTOR = TOPDOB/D
       if (FACTOR .gt.1.0) FACTOR = 1.0
       ESTCHT = 4.5+B1(ISPC)*(1.0-EXP(-1.0*B2(ISPC)*D))&
            &**B3(ISPC)*SINDX**B4(ISPC)*(1.00001-FACTOR)&
            &**B5(ISPC)*BA**B6(ISPC)
       if (DEBUG)write(JOSTND,*)' ESTCHT=',ESTCHT,' ISPC=',ISPC,&
            &' B1=',B1(ISPC),' B2=',B2(ISPC),' B3=',B3(ISPC),' B4=',&
            &B4(ISPC),' B5=',B5(ISPC),' B6=',B6(ISPC),' D=',D,' H=',H,&
            &' SINDX=',SINDX,' TOP/D=',TOPDOB/D,' BA=',BA,&
            &' TOPDOB=',TOPDOB
       PULBOL = ESTCHT*(H/ESTTHT)
       IHT2 = INT(PULBOL/8.333333)
       if (DEBUG)write(JOSTND,*)' No. PULPWOOD BOLTS (IHT2)= ',IHT2
    end if

    !  COMPUTE THE NUMBER OF 8' BOLTS TO A SPECIFIED SAWTIMBER TOP
    !  DIAMETER.

    if (D .lt. BFMIND(ISPC)) then
       IHT1 = 0
       go to 100
    else
       FACTOR = BFTDOB/D
       if (FACTOR .gt.1.0) FACTOR = 1.0
       ESTSHT = 4.5+B1(ISPC)*(1.0-EXP(-1.0*B2(ISPC)*D))&
            &**B3(ISPC)*SINDX**B4(ISPC)*(1.00001-FACTOR)&
            &**B5(ISPC)*BA**B6(ISPC)
       if (DEBUG)write(JOSTND,*)' B1=',B1(ISPC),' B2=',B2(ISPC),&
            &' B3=',B3(ISPC),' B4=',B4(ISPC),' B5=',B5(ISPC),' B6=',&
            &B6(ISPC),' ISPC=',ISPC,' BA=',BA,' SINDX=',SINDX,&
            &' BFT/D=',BFTDOB/D,' D=',D,' H=',H,' ESTSHT=',ESTSHT
       SAWBOL = ESTSHT*(H/ESTTHT)
       IHT1 = INT(SAWBOL/8.333333)
       if (DEBUG)write(JOSTND,*)' No. SAWWOOD BOLTS (IHT1)= ',IHT1
    end if
    100 continue
    return
  end subroutine NBOLT_NE

end module NBOLT_NE_MOD
