!======================================!
!   Number of 8-foot bolts in a tree   !
!======================================!
! CS, LS, NE and ON share the bolt equations and differ in their
! height coefficients. NE predicts red spruce on poor sites with black
! spruce coefficients by overwriting its table (bug 96), so the
! tables are saved module variables rather than constants.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   NBOLT_CS  cs/nbolt.f         CS
!   NBOLT_LS  ls/nbolt.f         LS
!   NBOLT_NE  ne/nbolt.f         NE
!   NBOLT_ON  canada/on/nbolt.f  ON
module NBOLT_FAMILY_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_CS, MAXSP_LS, MAXSP_NE, MAXSP_ON
  implicit none
  private
  public :: NBOLT_FAMILY

  ! CS height coefficients (formerly NBOLT_CS).
  real :: NBOLT_B1_CS(MAXSP_CS),NBOLT_B2_CS(MAXSP_CS),NBOLT_B3_CS(MAXSP_CS),&
       &NBOLT_B4_CS(MAXSP_CS),NBOLT_B5_CS(MAXSP_CS),NBOLT_B6_CS(MAXSP_CS)
  data NBOLT_B1_CS(1:MAXSP_CS)/2*8.2079,3*16.934,2*16.281,2*13.625,4*6.86,10*6.1034,&
       &5.3416,3*11.291,13.625,3*6.86,7.2773,8*8.458,2*6.3628,&
       &5.3416,3*8.1782,9.2078,2*6.6844,3*3.8011,4*9.2078,&
       &3*3.8011,8*9.2078,10*6.4301,7*6.9572,12*13.6200/
  data NBOLT_B2_CS(1:MAXSP_CS)/2*.19672,3*.12972,2*.08621,2*.28668,4*.27725,10*.17368,&
       &.23044,3*.2525,.28668,3*.27725,.22721,8*.27527,2*.27859,&
       &.23044,3*.27316,.22208,2*.19049,3*.39213,4*.22208,&
       &3*.39213,8*.22208,10*.23545,7*.26564,12*.24255/
  data NBOLT_B3_CS(1:MAXSP_CS)/2*1.3112,5*1.0,2*1.6124,4*1.4287,10*1.0,1.1529,3*1.5466,&
       &1.6124,3*1.4287,1.0,8*1.9602,2*1.8677,1.1529,3*1.7250,&
       &3*1.0,3*2.9053,4*1.0,3*2.9053,8*1.0,10*1.3380,7*1.0000,&
       &12*1.2885/
  data NBOLT_B4_CS(1:MAXSP_CS)/2*.33978,3*.20854,2*.16220,2*.30651,4*.40115,10*.44725,&
       &.54194,3*.35711,.30651,3*.40115,.41179,8*.34894,2*.49589,&
       &.54194,3*.38694,.31723,2*.43972,3*.55634,4*.31723,&
       &3*.55634,8*.31723,10*.47370,7*.48660,12*.25831/
  data NBOLT_B5_CS(1:MAXSP_CS)/2*.76173,3*.77792,2*.86833,2*1.0292,4*.85299,10*1.0237,&
       &.83440,3*.7506,1.0292,3*.85299,.76498,8*.89213,2*.76169,&
       &.83440,3*.75822,.8356,2*.82962,3*.84317,4*.8356,&
       &3*.84317,8*.83560,10*.73385,7*.76954,12*.68128/
  data NBOLT_B6_CS(1:MAXSP_CS)/2*.11666,3*.12902,2*.23316,2*.0746,4*.12403,10*.14610,&
       &.06372,3*.06859,.0746,3*.12403,.11046,8*.12594,2*.05841,&
       &.06372,3*.10847,.13465,2*.10806,3*.09593,4*.13465,&
       &3*.09593,8*.13465,10*.08228,7*.01618,12*.10771/

  ! LS height coefficients (formerly NBOLT_LS).
  real :: NBOLT_B1_LS(MAXSP_LS),NBOLT_B2_LS(MAXSP_LS),NBOLT_B3_LS(MAXSP_LS),&
       &NBOLT_B4_LS(MAXSP_LS),NBOLT_B5_LS(MAXSP_LS),NBOLT_B6_LS(MAXSP_LS)
  data NBOLT_B1_LS(1:MAXSP_LS)/&
       &2*16.934,2*36.851,16.281,2*31.957,14.304,20.038,13.62,&
       &8.2079, 5.3117,2*16.934,2*11.291,13.625,6.9572,2*6.86,&
       &3*8.458,7.1852,6.3628,3*5.3416,8.1782,4*9.2078,6.6844,&
       &2*3.8011,3*6.1034,5.5346,2*6.4301, 7.2773,&
       &25*6.4301/
  data NBOLT_B2_LS(1:MAXSP_LS)/&
       &2*.12972,2*.08298,.08621,2*.18511,.19894,.18981,.24255,.19672,&
       &.10357,2*.12972,2*.25250,.28668,.26564,2*.27725,3*.27527,&
       &.28384,.27859,3*.23044,.27316,4*.22208,.19049,2*.39213,&
       &3*.17368,.22637,2*.23545,.22721,25*.23545/
  data NBOLT_B3_LS(1:MAXSP_LS)/&
       &5*1.0,2*1.7020,1.4195,1.2909,1.2885,1.3112,&
       &3*1.0,2*1.5466,1.6124,1.0,2*1.4287,3*1.9602,1.4417,&
       &1.8677,3*1.1529,1.7250,5*1.00,2*2.9053,4*1.00,&
       &2*1.3380,1.0000,25*1.3380/
  data NBOLT_B4_LS(1:MAXSP_LS)/&
       &2*.20854,2*.00001,.16220,2*.0,.23349,.17836,.25831,.33978,&
       &.68454,2*.20854,2*.35711,.30651,.48660,2*.40115,3*.34894,&
       &.38884,.49589,3*.54194,.38694,4*.31723,.43972,2*.55634,&
       &3*.44725,.46918,2*.47370,.41179,25*.47370/
  data NBOLT_B5_LS(1:MAXSP_LS)/&
       &2*.77792,2*.63884,.86833,2*.68967,.76878,.57343,.68128,.76173,&
       &.7141,2*.77792,2*.7506,1.0292,.76954,2*.85299,3*.89213,.82157,&
       &.76169,3*.8344,.75822,4*.8356,.82962,2*.84317,3*1.02370,.72456,&
       &2*.73385,.76498,25*.73385/
  data NBOLT_B6_LS(1:MAXSP_LS)/&
       &2*.12902,2*.18231,.23316,2*.162,.12399,.10159,.10771,.11666,&
       &.00,2*.12902,2*.06859,.07460,.01618,2*.12403,3*.12594,.11411,&
       &.05841,3*.06372,.10847,4*.13465,.10806,2*.09593,3*.1461,.11782,&
       &2*.08228,.11046,25*.08228/

  ! NE height coefficients (formerly NBOLT_NE).
  real :: NBOLT_B1_NE(MAXSP_NE),NBOLT_B2_NE(MAXSP_NE),NBOLT_B3_NE(MAXSP_NE),&
       &NBOLT_B4_NE(MAXSP_NE),NBOLT_B5_NE(MAXSP_NE),NBOLT_B6_NE(MAXSP_NE)
  data NBOLT_B1_NE(1:MAXSP_NE)/14.3040,13.6200,5*31.9570,36.8510,2*16.2810,16.9340,&
       &4*8.2079,2*5.3117,8*36.8510,6.8600,3*5.3416,3*7.1852,&
       &2*7.2773,5*6.1034,9.2078,8*8.1782,5*6.4301,8.1782,&
       &5*9.2078,7*3.8011,31*6.6844,11*13.6250/
  data NBOLT_B2_NE(1:MAXSP_NE)/0.19894,.24255,5*.18511,.08298,2*.08621,.12972,&
       &4*.19672,2*.10357,8*.08298,.27725,3*.23044,3*.28384,&
       &2*.22721,5*.17368,.22208,8*.27316,5*.23545,.27316,&
       &5*.22208,7*.39213,31*.19049,11*.28668/
  data NBOLT_B3_NE(1:MAXSP_NE)/1.4195,1.2885,5*1.7020,4*1.0000,4*1.3112,10*1.0000,1.4287,&
       &3*1.1529,3*1.4417,8*1.0000,8*1.7250,5*1.3380,1.7250,&
       &5*1.0000,7*2.9053,31*1.0000,11*1.6124/
  data NBOLT_B4_NE(1:MAXSP_NE)/0.23349,.25831,5*.0,.00001,2*.16220,.20854,4*.33978,&
       &2*.68454,8*.00001,.40115,3*.54194,3*.38884,2*.41179,&
       &5*.44725,.31723,8*.38694,5*.47370,.38694,5*.31723,&
       &7*.55634,31*.43972,11*.30651/
  data NBOLT_B5_NE(1:MAXSP_NE)/.76878,.68128,5*.68967,.63884,2*.86833,.77792,4*.76173,&
       &2*.71410,8*.63884,.85299,3*.83440,3*.82157,2*.76498,&
       &5*1.02370,.83560,8*.75822,5*.73385,.75822,5*.83560,&
       &7*.84317,31*.82962,11*1.02920/
  data NBOLT_B6_NE(1:MAXSP_NE)/.12399,.10771,5*.16200,.18231,2*.23316,.12902,4*.11666,&
       &2*.0,8*.18231,.12403,3*.06372,3*.11411,2*.11046,5*.14610,&
       &.13465,8*.10847,5*.08228,.10847,5*.13465,7*.09593,&
       &31*.10806,11*.07460/

  ! ON height coefficients (formerly NBOLT_ON).
  real :: NBOLT_B1_ON(MAXSP_ON),NBOLT_B2_ON(MAXSP_ON),NBOLT_B3_ON(MAXSP_ON),&
       &NBOLT_B4_ON(MAXSP_ON),NBOLT_B5_ON(MAXSP_ON),NBOLT_B6_ON(MAXSP_ON)
  data NBOLT_B1_ON(1:MAXSP_ON)/&
       &2*16.934,2*36.851,16.281,2*31.957,14.304,20.038,13.62,&
       &8.2079, 5.3117,2*16.934,2*11.291,13.625,6.9572,2*6.86,&
       &3*8.458,7.1852,6.3628,3*5.3416,8.1782,4*9.2078,6.6844,&
       &2*3.8011,3*6.1034,5.5346,2*6.4301, 7.2773,&
       &25*6.4301,16.934,16.281,31.957,20.038/
  data NBOLT_B2_ON(1:MAXSP_ON)/&
       &2*.12972,2*.08298,.08621,2*.18511,.19894,.18981,.24255,.19672,&
       &.10357,2*.12972,2*.25250,.28668,.26564,2*.27725,3*.27527,&
       &.28384,.27859,3*.23044,.27316,4*.22208,.19049,2*.39213,&
       &3*.17368,.22637,2*.23545,.22721,25*.23545,&
       &.12972,.08621,.18511,.18981/
  data NBOLT_B3_ON(1:MAXSP_ON)/&
       &5*1.0,2*1.7020,1.4195,1.2909,1.2885,1.3112,&
       &3*1.0,2*1.5466,1.6124,1.0,2*1.4287,3*1.9602,1.4417,&
       &1.8677,3*1.1529,1.7250,5*1.00,2*2.9053,4*1.00,&
       &2*1.3380,1.0000,25*1.3380,2*1.0,1.7020,1.2909/
  data NBOLT_B4_ON(1:MAXSP_ON)/&
       &2*.20854,2*.00001,.16220,2*.0,.23349,.17836,.25831,.33978,&
       &.68454,2*.20854,2*.35711,.30651,.48660,2*.40115,3*.34894,&
       &.38884,.49589,3*.54194,.38694,4*.31723,.43972,2*.55634,&
       &3*.44725,.46918,2*.47370,.41179,25*.47370,&
       &.20854,.16220,.0,.17836/
  data NBOLT_B5_ON(1:MAXSP_ON)/&
       &2*.77792,2*.63884,.86833,2*.68967,.76878,.57343,.68128,.76173,&
       &.7141,2*.77792,2*.7506,1.0292,.76954,2*.85299,3*.89213,.82157,&
       &.76169,3*.8344,.75822,4*.8356,.82962,2*.84317,3*1.02370,.72456,&
       &2*.73385,.76498,25*.73385,.77792,.86833,.68967,.57343/
  data NBOLT_B6_ON(1:MAXSP_ON)/&
       &2*.12902,2*.18231,.23316,2*.162,.12399,.10159,.10771,.11666,&
       &.00,2*.12902,2*.06859,.07460,.01618,2*.12403,3*.12594,.11411,&
       &.05841,3*.06372,.10847,4*.13465,.10806,2*.09593,3*.1461,.11782,&
       &2*.08228,.11046,25*.08228,.12902,.23316,.162,.10159/

contains

  subroutine NBOLT_FAMILY(ISPC,H,D,DBHMIN,BFMIND,SINDX,TOPDOB,BFTDOB,&
       &JOSTND,DEBUG,IHT1,IHT2)
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    ! THIS ROUTINE CALCULATES THE NUMBER OF 8' BOLTS TO SPECIFIED SAWTIMBER
    ! TOP DIAMETER AND THE NUMBER OF 8' BOLTS TO A SPECIFIED PULPWOOD TOP
    ! DIAMETER.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG
    real    :: DBHMIN(MAXSP),BFMIND(MAXSP)
    integer :: IHT1,IHT2,JOSTND,ISPC
    real    :: BFTDOB,TOPDOB,SINDX,D,H

    select case (CFG_VARIANTCD)
    case ('CS')
      call COUNT_BOLTS(NBOLT_B1_CS,NBOLT_B2_CS,NBOLT_B3_CS,NBOLT_B4_CS,NBOLT_B5_CS,NBOLT_B6_CS,.false.)
    case ('LS')
      call COUNT_BOLTS(NBOLT_B1_LS,NBOLT_B2_LS,NBOLT_B3_LS,NBOLT_B4_LS,NBOLT_B5_LS,NBOLT_B6_LS,.false.)
    case ('NE')
      call COUNT_BOLTS(NBOLT_B1_NE,NBOLT_B2_NE,NBOLT_B3_NE,NBOLT_B4_NE,NBOLT_B5_NE,NBOLT_B6_NE,.true.)
    case ('ON')
      call COUNT_BOLTS(NBOLT_B1_ON,NBOLT_B2_ON,NBOLT_B3_ON,NBOLT_B4_ON,NBOLT_B5_ON,NBOLT_B6_ON,.false.)
    case default
      call DISPATCH_UNBOUND('NBOLT_FAMILY')
    end select

  contains

    subroutine COUNT_BOLTS(B1,B2,B3,B4,B5,B6,RED_SPRUCE_SITE)
      use PLOT_MOD, only: BA
      implicit none

      real, intent(inout) :: B1(:),B2(:),B3(:),B4(:),B5(:),B6(:)
      logical, intent(in) :: RED_SPRUCE_SITE
      real    :: FACTOR,ESTTHT,ESTCHT,PULBOL
      real    :: ESTSHT,SAWBOL

      if (DEBUG) write(JOSTND,10)
      10 format(' ENTERING NBOLT ')

      if (RED_SPRUCE_SITE) then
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
    end subroutine COUNT_BOLTS

  end subroutine NBOLT_FAMILY

end module NBOLT_FAMILY_MOD
