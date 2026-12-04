!=====================!
!   fire/ut : fmcba   !
!=====================!
! FIRE-UT $Id$
! UT implementation of FMCBA, SNGCOE (SP11 + MOD14), renamed FMCBA_UT,
! SNGCOE_UT. The UT BINDIMPL routine binds them to the dispatcher in
! dispatch/fmcba_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module FMCBA_UT_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_UT
  implicit none
  private
  public :: FMCBA_UT, SNGCOE_UT

contains

  subroutine FMCBA_UT (IYR,ISWTCH)
    use ALGSLP_MOD, only: ALGSLP
    use VARCFG_MOD, only: CFG_MAXSP
    use FMPHOTOVAL_MOD, only: FMPHOTOVAL
    use DBCHK_MOD, only: DBCHK
    use RCDSET_MOD, only: RCDSET
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE
    use FMCOM_MOD, only: COVTYP, CURKIL, CWD, DKRCLS, FLIVE, FMPROB, FMTBA, OLDCOVTYP, PERCOV
    use ARRAYS_MOD, only: CRWDTH, DBH, ISP
    use PLOT_MOD, only: ITYPE
    use CONTRL_MOD, only: ICYC, ITRN, JOSTND, IY
    implicit none

    !     SINGLE-STAND VERSION
    !     CALLED FROM: FMMAIN

    !  Purpose:
    !     Find the dominant species (by basal area). Set the initial live
    !     and dead fuel values as well. The dead fuels are only initialized
    !     in the first year, but COVTYP and the live fuels must be done
    !     each year.

    !  Local variable definitions:
    !     BAMOST:  The highest basal area in a single species
    !     CAREA:   The area covered by the crown at its widest point (sqft)
    !     COVINI:  The seral cover type to be used for initiating fuels in
    !              bare stands
    !     CRL:     Crown length
    !     CWIDTH:  The maximum width of the crowns (ft)
    !     FUINIE:  The initial fuel loadings for established stands (from JBrown)
    !     FUINII:  The initial fuel loadings for initiating stands (from JBrown)
    !     FULIVE:  The herb/shrub/regen for established stands (from JBrown)
    !     FULIVI:  The herb/shrub/regen for initiating stands (from JBrown)
    !     ISWTCH:  =1 if called by SVSTART
    !              =0 if called by any other subroutine (FMMAIN, FMPPHV)
    !     TOTBA:   The total basal area in the stand (used in the fuels calcs)
    !     TOTCRA:  The sum of the area of the crowns, per acre (sqft)

    !  Common block variables and parameters:

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    !.... Variable declarations.

    !     MAXIMUM NUMBER OF VEGETATION CODES; MUST MATCH THE
    !     DIMENSION OF THE VEGETATION CODE ARRAY IN HABTYP

    ! Variables
    integer :: MXVCODE
    parameter (MXVCODE = 363)

    real    :: BAMOST,TOTCRA,CWIDTH
    integer*2 :: COVINI(MXVCODE)
    real    :: FULIVE(2,MAXSP),FULIVI(2,MAXSP)
    real    :: FUINIE(MXFLCL,MAXSP),FUINII(MXFLCL,MAXSP)
    real    :: STFUEL(MXFLCL,2),XCOV(2),YLOAD(2),FOTOVAL(MXFLCL)
    real    :: PRMS(12),FOTOVALS(9)
    logical :: DEBUG

    integer :: MYACT(3)

    integer :: IYR,KSP,I,ISZ,J,NPRM,IACTK,ISWTCH,JYR,IDC
    real    :: BIGDBH,TOTBA,CAREA,PRCL,ADD

    ! SPECIES ORDER FOR UTAH VARIANT:

    !  1=WB,  2=LM,  3=DF,  4=WF,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
    ! 11=PI, 12=WJ, 13=GO, 14=PM, 15=RM, 16=UJ, 17=GB, 18=NC, 19=FC, 20=MC,
    ! 21=BI, 22=BE, 23=OS, 24=OH

    ! VARIANT EXPANSION:
    ! GO AND OH USE OA (OAK SP.) EQUATIONS FROM UT
    ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
    ! RM AND UJ USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
    ! GB USES BC (BRISTLECONE PINE) EQUATIONS FROM CR
    ! NC, FC, AND BE USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
    ! MC USES MC (CURL-LEAF MTN-MAHOGANY) EQUATIONS FROM SO
    ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
    ! OS USES OT (OTHER SP.) EQUATIONS FROM UT

    ! NOTE: THE SO VARIANT DOESN'T HAVE FUEL LOADINGS LIKE THESE, SO FOR THOSE
    !       TWO SPECIES I LOOKED AT WHAT SURROGATES OTHER VARIANTS ARE USING
    !       AND CHOSE UT ASPEN FOR MTN MAH; AND UT DF FOR BIGLEAF MAPLE; THESE
    !       MAY NEED TO BE CHANGED.  GED 11/30/09

    !     INITIAL LIVE FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER

    !                  herbs, shrubs

    data FULIVE(:,1:MAXSP_TABLE) /&
         &0.20,  0.10,& !1  whitebark pine - use LP
         &0.20,  0.10,& !2  limber pine - use LP
         &0.20,  0.20,& !3  Douglas-fir
         &0.15,  0.10,& !4  white fir / grand fir
         &0.15,  0.20,& !5  blue spruce - use ES
         &0.25,  0.25,& !6  quaking aspen - Ottmar, 2000
         &0.20,  0.10,& !7  lodgepole pine
         &0.15,  0.20,& !8  Engelmann spruce
         &0.15,  0.20,& !9  subalpine fir
         &0.20,  0.25,& !10 ponderosa pine
         &0.04,  0.05,& !11 common pinyon - Ottmar, 2000
         &0.04,  0.05,& !12 western juniper - Ottmar, 2000
         &0.23,  0.22,& !13 Gambel oak - Ottmar, 2000
         &0.04,  0.05,& !14 singleleaf pinyon - use UT PI
         &0.04,  0.05,& !15 Rocky Mtn juniper - use UT WJ
         &0.04,  0.05,& !16 Utah juniper - use UT WJ
         &0.04,  0.05,& !17 GB bristlecone pine - use CR BC
         &0.25,  0.25,& !18 narrowleaf cottonwood - use CR NC
         &0.25,  0.25,& !19 Fremont cottonwood - use CR NC
         &0.25,  0.25,& !20 curlleaf mtn-mahogany - use CR AS
         &0.20,  0.20,& !21 bigtooth maple - use CR DF
         &0.25,  0.25,& !22 box elder - use CR NC
         &0.20,  0.10,& !23 other softwoods - use whitebark
         &0.23,  0.22/ !24 other hardwoods - use UT GO

    !     INITIAL LIVE FUEL LOADING FOR 'INTIALIZING STANDS WITH 10% COVER

    !                  herbs, shrubs

    data FULIVI(:,1:MAXSP_TABLE) /&
         &0.40, 1.00,& !1  whitebark pine - use LP
         &0.40, 1.00,& !2  limber pine - use LP
         &0.40, 2.00,& !3  Douglas-fir
         &0.30, 2.00,& !4  white fire / grand fir
         &0.30, 2.00,& !5  blue spruce - use ES
         &0.18, 1.32,& !6  quaking aspen - Ottmar, 2000
         &0.40, 1.00,& !7  lodgepole pine
         &0.30, 2.00,& !8  Engelmann spruce
         &0.30, 2.00,& !9  subalpine fir
         &0.25, 0.10,& !10 ponderosa pine
         &0.13, 1.63,& !11 common pinyon - Ottmar, 2000
         &0.13, 1.63,& !12 western juniper - Ottmar, 2000
         &0.55, 0.35,& !13 Gambel oak - Ottmar, 2000
         &0.13, 1.63,& !14 singleleaf pinyon - use UT PI
         &0.13, 1.63,& !15 Rocky Mtn juniper - use UT WJ
         &0.13, 1.63,& !16 Utah juniper - use UT WJ
         &0.13, 1.63,& !17 GB bristlecone pine - use CR BC
         &0.18, 1.32,& !18 narrowleaf cottonwood - use CR NC
         &0.18, 1.32,& !19 Fremont cottonwood - use CR NC
         &0.18, 1.32,& !20 curlleaf mtn-mahogany - use CR AS
         &0.40, 2.00,& !21 bigtooth maple - use CR DF
         &0.18, 1.32,& !22 box elder - use CR NC
         &0.40, 1.00,& !23 other softwoods - use whitebark pine
         &0.55, 0.35/ !24 other hardwoods - use UT GO

    !     INITIAL FUEL LOADING FOR 'ESTABLISHED' STANDS WITH 60% COVER
    !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

    !                  <.25 to1  1-3  3-6  6-12  12-20 20-35 35-50 >50  Lit  Duf

    data FUINIE(:,1:MAXSP_TABLE) /&
         &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !1  whitebark pine - use LP
         &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !2  limber pine - use LP
         &0.9, 0.9, 1.6,  3.5, 3.5, 0.0, 0.0,0.0,0.0,0.6,10.0,& !3  Douglas-fir
         &0.7, 0.7, 3.0,  7.0, 7.0, 0.0, 0.0,0.0,0.0,0.6,25.0,& !4  white fire / grand fir
         &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !5  blue spruce - use ES
         &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !6  quaking aspen - Ottmar, 2000
         &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !7  lodgepole pine
         &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !8  Engelmann spruce
         &1.1, 1.1, 2.2, 10.0,10.0, 0.0, 0.0,0.0,0.0,0.6,30.0,& !9  subalpine fir
         &0.7, 0.7, 1.6,  2.5, 2.5, 0.0, 0.0,0.0,0.0,1.4, 5.0,& !10 ponderosa pine
         &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !11 common pinyon - Ottmar, 2000
         &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !12 western juniper - Ottmar, 2000
         &0.3, 0.7, 1.4,  0.2, 0.1, 0.0, 0.0,0.0,0.0,3.9, 0.0,& !13 Gambel oak - Ottmar, 2000
         &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !14 singleleaf pinyon - use UT PI
         &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !15 Rocky Mtn juniper - use UT WJ
         &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !16 Utah juniper - use UT WJ
         &0.2, 0.8, 2.3,  1.4, 3.0, 0.0, 0.0,0.0,0.0,0.5, 0.0,& !17 GB bristlecone pine - use CR BC
         &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !18 narrowleaf cottonwood - use CR NC
         &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !19 Fremont cottonwood - use CR NC
         &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !20 curlleaf mtn-mahogany - use CR AS
         &0.9, 0.9, 1.6,  3.5, 3.5, 0.0, 0.0,0.0,0.0,0.6,10.0,& !21 bigtooth maple - use CR DF
         &0.2, 0.6, 2.4,  3.6, 5.6, 0.0, 0.0,0.0,0.0,1.4,16.8,& !22 box elder - use CR NC
         &0.9, 0.9, 1.2,  7.0, 8.0, 0.0, 0.0,0.0,0.0,0.6,15.0,& !23 other softwoods - use whitebark pine
         &0.3, 0.7, 1.4,  0.2, 0.1, 0.0, 0.0,0.0,0.0,3.9, 0.0/ !24 other hardwoods - use UT GO

    !     INITIAL FUEL LOADING FOR 'INITIALIZING' STANDS WITH 10% COVER
    !     THIS CAN BE MODIFIED BY THE *FUELINIT** KEYWORD

    !                  <.25 to1  1-3  3-6  6-12  12-20 20-35 35-50 >50  Lit  Duf

    data FUINII(:,1:MAXSP_TABLE) /&
         &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !1  whitebark pine - use LP
         &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !2  limber pine - use LP
         &0.5, 0.5, 1.0,  1.4, 1.4, 0.0, 0.0,0.0,0.0,0.3, 5.0,& !3  Douglas-fir
         &0.5, 0.5, 2.0,  2.8, 2.8, 0.0, 0.0,0.0,0.0,0.3,12.0,& !4  white fire / grand fir
         &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !5  blue spruce - use ES
         &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !6  quaking aspen - Ottmar, 2000
         &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !7  lodgepole pine
         &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !8  Engelmann spruce
         &0.7, 0.7, 1.6,  4.0, 4.0, 0.0, 0.0,0.0,0.0,0.3,12.0,& !9  subalpine fir
         &0.1, 0.1, 0.2,  0.5, 0.5, 0.0, 0.0,0.0,0.0,0.5, 0.8,& !10 ponderosa pine
         &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !11 common pinyon - Ottmar, 2000
         &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !12 western juniper - Ottmar, 2000
         &0.1, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,2.9, 0.0,& !13 Gambel oak - Ottmar, 2000
         &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !14 singleleaf pinyon - use UT PI
         &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !15 Rocky Mtn juniper - use UT WJ
         &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !16 Utah juniper - use UT WJ
         &0.0, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,0.3, 0.0,& !17 GB bristlecone pine - use CR BC
         &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !18 narrowleaf cottonwood - use CR NC
         &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !19 Fremont cottonwood - use CR NC
         &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !20 curlleaf mtn-mahogany - use CR AS
         &0.5, 0.5, 1.0,  1.4, 1.4, 0.0, 0.0,0.0,0.0,0.3, 5.0,& !21 bigtooth maple - use CR DF
         &0.1, 0.4, 5.0,  2.2, 2.3, 0.0, 0.0,0.0,0.0,0.8, 5.6,& !22 box elder - use CR NC
         &0.6, 0.7, 0.8,  2.8, 3.2, 0.0, 0.0,0.0,0.0,0.3, 7.0,& !23 other softwoods - use whitebark pine
         &0.1, 0.1, 0.0,  0.0, 0.0, 0.0, 0.0,0.0,0.0,2.9, 0.0/ !24 other hardwoods - use UT GO

    !     DOMINANT SPECIES FOR EACH (OPTIONAL) VEGETATION CODE.
    !     DERIVED FROM R4 VEG CODES AND VARIANT **HABTYP**

    data (COVINI(I), I = 1,  50) /&
         &2,  2,  2,  2,  2, 10, 10, 10, 10, 10,&
         &10, 10, 10, 10, 10, 10,  2, 10, 10, 10,&
         &10,  3,  5,  8,  9,  9,  9,  9,  9,  9,&
         &9,  9,  9,  9,  4,  4,  7,  7,  7,  7,&
         &10, 10, 10, 10, 10, 10, 10,  3,  3,  3/
    data (COVINI(I), I = 51, 100) /&
         &3,  5,  5,  9,  9,  9,  4,  4,  4,  4,&
         &4,  4,  4,  6,  6,  6,  6,  6,  6,  6,&
         &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
         &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
         &6,  6,  6,  6,  6,  6,  6,  6,  6,  6/
    data (COVINI(I), I = 101, 150) /&
         &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
         &6,  6,  6,  6,  6,  6,  6,  6,  6,  6,&
         &6,  6,  6,  6,  6,  6,  6,  5,  5,  5,&
         &5,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
         &0,  0,  0,  0,  0,  0,  0,  0,  0,  0/
    data (COVINI(I), I = 151, 200) /&
         &23, 23, 23, 23, 23, 23, 23, 18, 18, 18,&
         &18, 22, 22,  0,  0,  0,  0,  0,  0,  0,&
         &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
         &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
         &0,  0,  0,  0,  0,  0,  0,  0,  9,  0/
    data (COVINI(I), I = 201, 250) /&
         &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
         &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
         &0,  0, 20,  0,  0,  0,  0,  0,  0,  0,&
         &0, 23, 23, 18, 18,  0,  0,  0,  0,  0,&
         &0,  0,  0,  0,  0,  0,  0,  0,  0,  0/
    data (COVINI(I), I = 251, 300) /&
         &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
         &0,  0,  0,  0,  0,  0,  0,  0,  0,  0,&
         &0,  0,  0,  2,  2,  2,  2, 10, 10, 10,&
         &3,  3,  3,  3,  3,  3,  3,  3,  3,  3,&
         &3,  3,  3,  3,  3,  3,  3,  3,  3,  3/
    data (COVINI(I), I = 301, 350) /&
         &3,  3,  3,  3,  3,  3,  5,  8,  8,  8,&
         &8,  8,  8,  8,  9,  9,  9,  9,  9,  9,&
         &9,  9,  9,  9,  9,  9,  9,  9,  9,  9,&
         &9,  9,  9,  9,  9,  9,  9,  9,  9,  9,&
         &9,  9,  9,  9,  9,  9,  9,  9,  9,  9/
    data (COVINI(I), I = 351, 363) /&
         &9,  9,  9,  9,  9,  9,  4,  4,  4,  7,&
         &7,  7,  7/

    data MYACT / 2521, 2548, 2553 /

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'FMCBA',5,ICYC)
    if (DEBUG) write(JOSTND,7) ICYC
    7 format(' ENTERING FMCBA CYCLE = ',I2)

    !.... Begin routine.

    !     Zero out the cummulative variables

    COVTYP = 0
    PERCOV = 0.0
    BIGDBH = 0.0
    TOTBA = 0.0

    !     Loop through the tree list

    if (ITRN.gt.0) then

       !       Zero out the cummulative variables

       BAMOST = 0.0
       TOTCRA = 0.0

       do KSP = 1,CFG_MAXSP
          FMTBA(KSP) = 0.0
       end do

       do I = 1,ITRN
          if (FMPROB(I) .gt.0.0) then

             KSP = ISP(I)

             FMTBA(KSP) = FMTBA(KSP) +&
                  &FMPROB(I) * DBH(I) * DBH(I) * 0.0054542

             if (DBH(I) .gt. BIGDBH) BIGDBH = DBH(I)

             !           Calculate the crown width of the tree and total the area
             !           encompassed by all trees

             CWIDTH = CRWDTH(I)

             CAREA = 3.1415927*CWIDTH*CWIDTH/4.0
             TOTCRA = TOTCRA + CAREA*FMPROB(I)
          end if

          !         Use this loop to zero this variable, for lack of a better place.

          CURKIL(I) = 0.0

       end do

       !        Determine which species has the most basal area
       !        -> that will be the cover type

       do KSP = 1,CFG_MAXSP
          if (FMTBA(KSP) .gt. BAMOST) then
             BAMOST = FMTBA(KSP)
             COVTYP = KSP
          end if
          TOTBA = TOTBA + FMTBA(KSP)
       end do

       !       Use the crown width information to determine the percent cover
       !       of the stand. Use the equation sent by Nick which assumes that
       !       crowns are randomly distrubuted in the stand:

       !       PerCov = 100*(1-exp(-total crown areas per acre / sqft in an acre))

       PERCOV = 100. * (1.0 - EXP(-TOTCRA/43560.))

    end if

    !     If there are no trees (COVTYP=0) in cycle 1,
    !     use the optional ITYPE if it is valid. Otherwise
    !     issue a warning and use a default LP cover. After the
    !     first cycle, use the previous cover type if no cover is
    !     present.

    if (COVTYP .eq.0) then
       if (IYR .eq. IY(1)) then
          if (ITYPE .ge.1.and. ITYPE .le. MXVCODE)&
               &COVTYP = COVINI(ITYPE)
          if (COVTYP .eq.0) then
             WRITE (JOSTND,"(/1X,'*** FFE MODEL WARNING: NO INITIAL ',  &
                  &       'BASAL AREA AND NO VALID HABITAT INFORMATION:',            &
                  &       /1X,'*** COVER TYPE SET TO LODGEPOLE PINE',/1X)")
             call RCDSET (2,.true.)
             COVTYP = 7
          end if
       else
          COVTYP = OLDCOVTYP
       end if
    end if

    OLDCOVTYP = COVTYP

    !     Load live fuels as a function of PERCOV...assume that the initiating
    !     stands correspond to about 10% cover and established are 60% or more.

    XCOV(1) = 10.
    XCOV(2) = 60.
    do I = 1,2
       YLOAD(1) = FULIVI(I,COVTYP)
       YLOAD(2) = FULIVE(I,COVTYP)
       FLIVE(I) = ALGSLP(PERCOV,XCOV,YLOAD,2)
    end do

    if (DEBUG) write(JOSTND,8) COVTYP,PERCOV,FLIVE(1),FLIVE(2)
    8 format(' IN FMCBA, COVTYP=',I3,' PERCOV=',F6.2,' FLIVE(1&2)=',&
         &2F6.3)

    !     Initialize the dead fuels only for the first year of the simulation

    if (IYR .eq. IY(1)) then

       !sng    IF (IYR .EQ. IY(1)) THEN

       !       Load dead fuels as a function of PERCOV...assume that the initiating
       !       stands correspond to about 10% cover and established are 60% or more.

       XCOV(1) = 10.
       XCOV(2) = 60.
       do ISZ = 1, MXFLCL
          YLOAD(1) = FUINII(ISZ,COVTYP)
          YLOAD(2) = FUINIE(ISZ,COVTYP)
          STFUEL(ISZ,2) = ALGSLP(PERCOV,XCOV,YLOAD,2)
          STFUEL(ISZ,1) = 0
       end do

       !       CHANGE THE INITIAL FUEL LEVELS BASED ON PHOTO SERIES INFO INPUT

       call OPFIND(1,MYACT(2),J)
       if (J .gt.0) then
          call OPGET(J,2,JYR,IACTK,NPRM,PRMS)
          if ((PRMS(1) .ge.0) .and. (PRMS(2) .ge.0)) then
             call FMPHOTOVAL(NINT(PRMS(1)), NINT(PRMS(2)), FOTOVAL,&
                  &FOTOVALS)
             do I = 1, MXFLCL
                if (FOTOVAL(I) .ge.0) STFUEL(I,2) = FOTOVAL(I)
                if (I .le.9) STFUEL(I,1) = FOTOVALS(I)
             end do

             !           IF FOTOVAL(1) IS NEGATIVE, THEN AN INVALID CODE WAS ENTERED.
             !           DON'T MARK EVENT DONE IF THIS IS A CALL FROM SVSTART--WILL
             !           NEED TO REPROCESS EVENT WHEN CALLED FROM FMMAIN.

             if (FOTOVAL(1).ge.0.and. ISWTCH.ne.1) call OPDONE(J,IYR)

          else
             WRITE (JOSTND,"(/1X,'*** FFE MODEL WARNING: INCORRECT ',    &
                  &      'PHOTO REFERENCE OR PHOTO CODE ENTERED.  BOTH FIELDS ARE ', &
                  &      'REQUIRED.',/1X)")
             call RCDSET (2,.true.)
          end if
       end if

       !       CHANGE THE INITIAL FUEL LEVELS BASED ON INPUT FROM THE USER
       !       FIRST DO FUELHARD (FUELINIT) THEN FUELSOFT

       call OPFIND(1,MYACT(1),J)
       if (J .gt.0) then
          call OPGET(J,12,JYR,IACTK,NPRM,PRMS)
          if (PRMS(2) .ge.0) STFUEL(3,2) = PRMS(2)
          if (PRMS(3) .ge.0) STFUEL(4,2) = PRMS(3)
          if (PRMS(4) .ge.0) STFUEL(5,2) = PRMS(4)
          if (PRMS(5) .ge.0) STFUEL(6,2) = PRMS(5)
          if (PRMS(6) .ge.0) STFUEL(10,2) = PRMS(6)
          if (PRMS(7) .ge.0) STFUEL(11,2) = PRMS(7)
          if (PRMS(8) .ge.0) STFUEL(1,2) = PRMS(8)
          if (PRMS(9) .ge.0) STFUEL(2,2) = PRMS(9)
          if (PRMS(1) .ge.0) then
             if ((PRMS(8) .lt.0) .and. (PRMS(9) .lt.0)) then
                STFUEL(1,2) = PRMS(1) * 0.5
                STFUEL(2,2) = PRMS(1) * 0.5
             end if
             if ((PRMS(8) .lt.0) .and. (PRMS(9) .ge.0)) then
                STFUEL(1,2) = MAX(PRMS(1) - PRMS(9),0.)
             end if
             if ((PRMS(8) .ge.0) .and. (PRMS(9) .lt.0)) then
                STFUEL(2,2) = MAX(PRMS(1) - PRMS(8),0.)
             end if
          end if
          if (PRMS(10) .ge.0) STFUEL(7,2) = PRMS(10)
          if (PRMS(11) .ge.0) STFUEL(8,2) = PRMS(11)
          if (PRMS(12) .ge.0) STFUEL(9,2) = PRMS(12)

          !         DON'T MARK EVENT DONE IF THIS IS A CALL FROM SVSTART--WILL
          !         NEED TO REPROCESS EVENT WHEN CALLED FROM FMMAIN.

          if ( ISWTCH .ne.1 ) call OPDONE(J,IYR)

       end if

       call OPFIND(1,MYACT(3),J)
       if (J .gt.0) then
          call OPGET(J,9,JYR,IACTK,NPRM,PRMS)
          if (PRMS(1) .ge.0) STFUEL(1,1) = PRMS(1)
          if (PRMS(2) .ge.0) STFUEL(2,1) = PRMS(2)
          if (PRMS(3) .ge.0) STFUEL(3,1) = PRMS(3)
          if (PRMS(4) .ge.0) STFUEL(4,1) = PRMS(4)
          if (PRMS(5) .ge.0) STFUEL(5,1) = PRMS(5)
          if (PRMS(6) .ge.0) STFUEL(6,1) = PRMS(6)
          if (PRMS(7) .ge.0) STFUEL(7,1) = PRMS(7)
          if (PRMS(8) .ge.0) STFUEL(8,1) = PRMS(8)
          if (PRMS(9) .ge.0) STFUEL(9,1) = PRMS(9)

          !         DON'T MARK EVENT DONE IF THIS IS A CALL FROM SVSTART--WILL
          !         NEED TO REPROCESS EVENT WHEN CALLED FROM FMMAIN.

          if ( ISWTCH .ne.1 ) call OPDONE(J,IYR)

       end if

       !       DIVIDE THE FUELS INTO DECAY CLASSES ACCORDING TO THE RELATIVE AMOUNTS
       !       OF BASAL AREA IN THE STAND. ASSUME THE FUELS ARE UNPILED AND HARD.
       !       THIS LAST ASSUMPTION MAY CHANGE IN THE FUTURE.

       do ISZ = 1,MXFLCL
          if (TOTBA .gt.0.0) then
             do KSP = 1,CFG_MAXSP
                if (FMTBA(KSP) .gt.0.0) then
                   do J = 1,2
                      PRCL = FMTBA(KSP) / TOTBA
                      IDC = DKRCLS(KSP)
                      ADD = PRCL * STFUEL(ISZ,J)
                      CWD(1,ISZ,J,IDC) = CWD(1,ISZ,J,IDC) + ADD
                   end do
                end if
             end do
          else
             IDC = DKRCLS(COVTYP)
             do J = 1,2
                CWD(1,ISZ,J,IDC) = CWD(1,ISZ,J,IDC) + STFUEL(ISZ,J)
             end do
          end if
       end do

    end if

    entry SNGCOE_UT

    !     ENTRY POINT FOR SETTING SNAGFALL/DECAY PARAMETERS WHEN FFE
    !     IS NOT ACTIVE. CALLED FROM SVSTART. USED ONLY FOR SO.

    return
  end subroutine FMCBA_UT

end module FMCBA_UT_MOD
