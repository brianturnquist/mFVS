!=======================================!
!   Read stand data from the database   !
!=======================================!
! DBSSTANDIN runs a STANDSQL query and stores the stand data of its first
! record. Fuel loadings become scheduled fire model activities.
! BC and ON read and print metric units, name the fuel columns after metric
! sizes and read whole numbers of years for the growth measurement periods.
! They ignore STDORGCD. BC takes its BEC zone from ECOREGION.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: 5d725206.
!   DBSSTANDIN_METRIC     metric/vdbsqlite/dbsstandin.f  BC, ON
!   DBSSTANDIN_VDBSQLITE  vdbsqlite/dbsstandin.f  AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS
module DBSSTANDIN_FAMILY_MOD
  use UNITS_MOD, only: IF_METRIC, UNIT_TEXT
  implicit none
  private
  public :: DBSSTANDIN_FAMILY

  ! Fuel columns: 12 hard fuels, in the order of the FUELINIT activity's
  ! parameters, then 9 soft fuels, in the order of FUELSOFT's. The listing
  ! prints the second name, which is also a column name except for fuel 1.
  integer, parameter :: NHARD = 12, NFUEL = 21
  character(len=15), parameter :: COLUMN_US(NFUEL) = (/&
       &'FUEL_0_1       ','FUEL_1_3       ','FUEL_3_6       ','FUEL_6_12      ','FUEL_12_20     ',&
       &'FUEL_LITTER    ','FUEL_DUFF      ','FUEL_0_25      ','FUEL_25_1      ','FUEL_20_35     ',&
       &'FUEL_35_50     ','FUEL_GT_50     ','FUEL_0_25_S    ','FUEL_25_1_S    ','FUEL_1_3_S     ',&
       &'FUEL_3_6_S     ','FUEL_6_12_S    ','FUEL_12_20_S   ','FUEL_20_35_S   ','FUEL_35_50_S   ',&
       &'FUEL_GT_50_S   '/)
  character(len=15), parameter :: LISTED_US(NFUEL) = (/&
       &'FUEL_0_1_H     ','FUEL_1_3_H     ','FUEL_3_6_H     ','FUEL_6_12_H    ','FUEL_12_20_H   ',&
       &'FUEL_LITTER    ','FUEL_DUFF      ','FUEL_0_25_H    ','FUEL_25_1_H    ','FUEL_20_35_H   ',&
       &'FUEL_35_50_H   ','FUEL_GT_50_H   ','FUEL_0_25_S    ','FUEL_25_1_S    ','FUEL_1_3_S     ',&
       &'FUEL_3_6_S     ','FUEL_6_12_S    ','FUEL_12_20_S   ','FUEL_20_35_S   ','FUEL_35_50_S   ',&
       &'FUEL_GT_50_S   '/)
  character(len=15), parameter :: COLUMN_METRIC(NFUEL) = (/&
       &'FUEL_0_25      ','FUEL_25_76     ','FUEL_76_152    ','FUEL_152_305   ','FUEL_305_508   ',&
       &'FUEL_LITTER    ','FUEL_DUFF      ','FUEL_0_06      ','FUEL_06_25     ','FUEL_508_889   ',&
       &'FUEL_889_1270  ','FUEL_GT_1270   ','FUEL_0_06_S    ','FUEL_06_25_S   ','FUEL_25_76_S   ',&
       &'FUEL_76_152_S  ','FUEL_152_305_S ','FUEL_305_508_S ','FUEL_508_889_S ','FUEL_889_1270_S',&
       &'FUEL_GT_1270_S '/)
  character(len=15), parameter :: LISTED_METRIC(NFUEL) = (/&
       &'FUEL_0_25_H    ','FUEL_25_76_H   ','FUEL_76_152_H  ','FUEL_152_305_H ','FUEL_305_508_H ',&
       &'FUEL_LITTER    ','FUEL_DUFF      ','FUEL_0_06_H    ','FUEL_06_25_H   ','FUEL_508_889_H ',&
       &'FUEL_889_1270_H','FUEL_GT_1270_H ','FUEL_0_06_S    ','FUEL_06_25_S   ','FUEL_25_76_S   ',&
       &'FUEL_76_152_S  ','FUEL_152_305_S ','FUEL_305_508_S ','FUEL_508_889_S ','FUEL_889_1270_S',&
       &'FUEL_GT_1270_S '/)

contains

  ! Number of the fuel in a database column, or 0.

  pure function FUEL_NUMBER(NAME) result(K)
    character(len=*), intent(in) :: NAME
    integer :: K

    do K = 1,NFUEL
       if (NAME .eq. UNIT_TEXT(COLUMN_US(K),COLUMN_METRIC(K))) return
       if (K.gt.1 .and. NAME .eq. LISTED(K)) return
    end do
    K = 0
    if (NAME .eq. UNIT_TEXT('FUEL_GT_12','FUEL_GT_305')) K = 5
  end function FUEL_NUMBER

  ! Name of a fuel in the listing.

  pure function LISTED(K)
    integer, intent(in) :: K
    character(len=15) :: LISTED

    LISTED = UNIT_TEXT(LISTED_US(K),LISTED_METRIC(K))
  end function LISTED

  subroutine DBSSTANDIN_FAMILY(SQLSTR,LKECHO)
    use VARCFG_MOD, only: CFG_MAXSP, CFG_LMETRICVAR
    use DBSCASE_MOD, only: DBSCASE
    use DBSOPEN_MOD, only: DBSOPEN
    use UPCASE_MOD, only: UPCASE
    use DBSSTANDDESIGN_MOD, only: DBSSTANDDESIGN_READ,DBSSTANDDESIGN
    use DUNN_MOD, only: DUNN
    use FORKOD_MOD, only: FORKOD
    use HABTYP_MOD, only: HABTYP
    use FMPHOTOCODE_MOD, only: FMPHOTOCODE
    use FMINIT_MOD, only: FMLNKD
    use RCDSET_MOD, only: RCDSET
    use OPNEW_MOD, only: OPNEW
    use FORTYP_MOD, only: FORTYP
    use DB_STATE_MOD, only: IINDBREF
    use HTCAL_MOD, only: IFINTH, IHTG, FINTH
    use VARCOM_MOD, only: LBAMAX, LFLAGV
    use METRIC_MOD, only: MTOFT, FTTOM, HATOACR, ACRTOHA, TMTOTI, TITOTM, M2PHATOFT2PACR, &
         &FT2PACRTOM2PHA
    use BCPLOT_MOD, only: BEC
    use PLOT_MOD, only: ECOREG, CPVREF, NPLT, DBCN, FIAJSP, NSP, PLNJSP, IAGE, ICNTY, IFINT, &
         &IFORTP, IMODTY, IPHREG, IPTINV, ISISP, ISTATE, KODFOR, KODTYP, NONSTK, ISTDORG, ASPECT, &
         &BAF, BRK, ELEV, FINT, FPA, GROSPC, SAMWT, SLOPE, TLAT, TLONG, SDIDEF, SITEAR
    use CONTRL_MOD, only: VARACD, LSITE, ICL5, IDG, JOSTND, IY, BAMAX, FINTM
    implicit none

    !     PURPOSE: TO POPULATE FVS STAND LEVEL DATA FROM THE DATABASE
    !     AUTH: D. GAMMEL -- SEM -- AUGUST 2002
    !     OVERHAUL: NL CROOKTON -- RMRS MOSCOW -- SEPTEMBER 2004

    ! Common blocks
    include  'PRGPRM.f90'













    ! Variables
    integer,parameter :: MxCname = 50,MxMsg = 500
    integer,parameter :: NullInt = -88885672
    real,parameter    :: NullReal = -88885672.
    character(LEN = *),parameter :: NullChar = CHAR(0)
    character(LEN = MxCname) :: ColName
    character(LEN = *) :: SQLSTR
    character(LEN = MxMsg) :: Msg
    character(len=10) :: KARD2
    character(len=20) :: KARD12
    character(LEN = 11) :: CHAB
    character(LEN = 30) :: CECOREG
    character(LEN = 15) :: CFotoCode
    character(LEN = LEN(DBCN)+1) :: TMP_DBCN
    character(LEN = LEN(NPLT)+1) :: CSTAND
    character(len=10) :: CSITECODE
    character(len=40) :: PHOTOREF(32)
    character(len=40) :: REF
    real    :: ARRAY2,X(1)
    real    :: XXG,FOTODATA(2),RSTANDDATA(64),DUM1,XTMP
    integer(KIND = 4) :: ISTANDDATA(64)
    equivalence (RSTANDDATA,ISTANDDATA)
    integer :: J,I,KODE,FKOD,NUMPVREF,IXTMP,IXF,iRet
    integer :: ColNumber,NameLen,ColumnCount
    integer :: K,LENHAB,LENECO
    real    :: FUEL(NFUEL)
    logical :: LFUEL(NFUEL)
    logical :: LFMLK,LFMYES,LKECHO,LFMD,LFOTO,LFOTO2,LFMYES2

    integer :: fsql3_prepare,fsql3_step,fsql3_finalize,fsql3_errmsg,fsql3_colname,fsql3_colcnt,&
         &fsql3_colint,fsql3_coltext
    real*4  :: fsql3_colreal

    integer :: IY_LI,Lat_LI,Long_LI,Location_LI,Habitat_LI,Age_LI,Aspect_LI,Slope_LI,MaxSDI_LI,Elev_LI,Basal_LI,&
         &PlotArea_LI,BPDBH_LI,NumPlots_LI,NonStock_LI,SamWt_LI,Stock_LI,DGT_LI,DGM_LI,HTT_LI,HTM_LI,SiteSp_LI,&
         &SiteIndx_LI,Mort_LI,MaxB_LI,Model_LI,PhysioR_LI,ForType_LI,Stand_LI,DBCN_LI,Region_LI,Forest_LI,&
         &District_LI,Compartment_LI,Ecoregion_LI,ElevFT_LI,State_LI,Connty_LI,FuelModel_LI,FotoRef_LI,&
         &FotoCode_LI,PvRefCode_LI,StdOrgCd_LI

    data PHOTOREF / 'Fischer INT-96                      ',&
         &'Fischer INT-97                      ',&
         &'Fischer INT-98                      ',&
         &'                                    ',&
         &'Koski and Fischer INT-46            ',&
         &'Maxwell and Ward PNW-52             ',&
         &'Blonski and Schramel PSW-56         ',&
         &'Maxwell and Ward PNW-105            ',&
         &'Ottmar and Hardy PNW-GTR-231        ',&
         &'                                    ',&
         &'Maxwell A-89-6-82                   ',&
         &'Southwestern region compilation     ',&
         &'Maxwell and Ward PNW-51             ',&
         &'Ottmar and others Volume I          ',&
         &'Ottmar and others Volume I          ',&
         &'Ottmar and Vihnanek Volume II / IIa ',&
         &'Ottmar and others Volume III        ',&
         &'Ottmar and others Volume V / Va     ',&
         &'Ottmar and others Volume VI / VIa   ',&
         &'Maxwell A-89-1-90                   ',&
         &'Ottmar and others Volume IV         ',&
         &'Wright and others PNW-GTR-545       ',&
         &'Ottmar and others PNW-GTR-258       ',&
         &'Lynch and Horton NA-FR-25           ',&
         &'Wilcox and others NA-FR-22          ',&
         &'Scholl and Waldrop GTR-SRS-26       ',&
         &'Ottmar and others Volume VII        ',&
         &'Maxwell and Ward PNW-95             ',&
         &'Sanders and Van Lear GTR-SE-49      ',&
         &'Wade and others GTR-SE-82           ',&
         &'Blank GTR-NC-77                     ',&
         &'Popp and Lundquist RMRS-GTR-172     ' /

    ! Text lengths read from HABITAT and ECOREGION

    LENHAB = 10
    LENECO = 10
    if (CFG_LMETRICVAR) then
       LENHAB = 11
       LENECO = 30
    end if

    LFUEL = .false.
    IY_LI = NullInt
    Lat_LI = NullInt
    Long_LI = NullInt
    Location_LI = NullInt
    Habitat_LI = NullInt
    Age_LI = NullInt
    Aspect_LI = NullInt
    Slope_LI = NullInt
    MaxSDI_LI = NullInt
    Elev_LI = NullInt
    Basal_LI = NullInt
    PlotArea_LI = NullInt
    BPDBH_LI = NullInt
    NumPlots_LI = NullInt
    NonStock_LI = NullInt
    SamWt_LI = NullInt
    Stock_LI = NullInt
    DGT_LI = NullInt
    DGM_LI = NullInt
    HTT_LI = NullInt
    HTM_LI = NullInt
    SiteSp_LI = NullInt
    SiteIndx_LI = NullInt
    Mort_LI = NullInt
    MaxB_LI = NullInt
    Model_LI = NullInt
    PhysioR_LI = NullInt
    ForType_LI = NullInt
    Stand_LI = NullInt
    DBCN_LI = NullInt
    Region_LI = NullInt
    Forest_LI = NullInt
    District_LI = NullInt
    Compartment_LI = NullInt
    Ecoregion_LI = NullInt
    ElevFT_LI = NullInt
    State_LI = NullInt
    Connty_LI = NullInt
    FuelModel_LI = NullInt
    PvRefCode_LI = NullInt
    FotoRef_LI = NullInt
    FotoCode_LI = NullInt
    StdOrgCd_LI = NullInt

    if (LKECHO)write(JOSTND,'(/T12,''STAND-LEVEL DATA BASE READ:'')')

    !     MAKE SURE WE HAVE AN OPEN CONNECTION

    if (IinDBref.eq.-1) call DBSOPEN(.false.,.true.,KODE)
    iRet = fsql3_prepare(IinDBref,trim(SQLSTR)//CHAR(0))
    if (iRet.gt.0) then
       iRet = fsql3_errmsg(IinDBref, Msg, MxMsg)
       write (JOSTND,5) TRIM(SQLSTR), Msg(:iRet)
       5 format(/T12,'SQL=',A/T12,'Error Msg=',A/,&
            &'********   ERROR: SQL COMMAND FAILED.')
       call RCDSET (2,.true.)
       return
    end if

    !     Get the first record...do not step through all records.

    iRet = fsql3_step(IinDBref)
    if (iRet.ne.1) return

    !     Stand data is ready for processing. Create Cases record so that any
    !     warnings or errors can be written to error table.
    if (.not.CFG_LMETRICVAR) call DBSCASE(1)

    !     GET NUMBER OF COLUMNS RETURNED

    ColumnCount = fsql3_colcnt(IinDBref)

    do ColNumber = 0,ColumnCount-1

       iRet = fsql3_colname(IinDBref,ColNumber,ColName,MxCname)
       ColName((iRet+1):) = ''

       select case(ColName)

       case('STAND_CN')
          iRet = fsql3_coltext (IinDBref,ColNumber,TMP_DBCN,&
               &LEN(TMP_DBCN),NullChar)
          if (iRet.lt.LEN(TMP_DBCN)) TMP_DBCN((iRet+1):) = ' '
          if (TMP_DBCN .ne. NullChar) DBCN_LI = 1

       case('STAND_ID')
          iRet = fsql3_coltext (IinDBref,ColNumber,CSTAND,&
               &LEN(CSTAND),NullChar)
          if (iRet.lt.LEN(CSTAND)) CSTAND((iRet+1):) = ' '
          if (CSTAND .ne. NullChar) Stand_LI = 1

       case('INV_YEAR')
          ISTANDDATA(1) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(1) .ne. NullInt) IY_LI = 1

       case('LATITUDE')
          RSTANDDATA(2) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(2) .ne. NullReal) Lat_LI = 1

       case('LONGITUDE')
          RSTANDDATA(3) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(3) .ne. NullReal) Long_LI = 1

       case('REGION')
          ISTANDDATA(29) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(29) .ne. NullInt) Region_LI = 1

       case('FOREST')
          ISTANDDATA(30) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(30) .ne. NullInt) Forest_LI = 1

       case('DISTRICT')
          ISTANDDATA(31) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(31) .ne. NullInt) District_LI = 1

       case('COMPARTMENT')
          ISTANDDATA(32) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(32) .ne. NullInt) Compartment_LI = 1

       case('ECOREGION')
          iRet = fsql3_coltext (IinDBref,ColNumber,CECOREG,&
               &LENECO,NullChar)
          CECOREG((MIN(iRet,LENECO)+1):) = ' '
          if (CECOREG .ne. NullChar .and. (CFG_LMETRICVAR .or.&
               &LEN_TRIM(ADJUSTL(CECOREG)) .gt.0)) Ecoregion_LI = 1

       case('LOCATION')
          ISTANDDATA(4) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(4) .ne. NullInt) Location_LI = 1

       case('HABITAT','PV_CODE')
          iRet = fsql3_coltext (IinDBref,ColNumber,CHAB,&
               &LENHAB,NullChar)
          CHAB((MIN(iRet,LENHAB)+1):) = ' '
          if (CHAB .ne. ' ') Habitat_LI = 1

       case('PV_REF_CODE')
          NUMPVREF = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (NUMPVREF .ne. NullInt) PvRefCode_LI = 1

       case('AGE')
          ISTANDDATA(6) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(6) .ne. NullInt) Age_LI = 1

       case('ASPECT')
          RSTANDDATA(7) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(7) .ne. NullReal) Aspect_LI = 1

       case('SLOPE')
          RSTANDDATA(8) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(8) .ne. NullReal) Slope_LI = 1

       case('ELEVATION')
          RSTANDDATA(9) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(9) .ne. NullReal) Elev_LI = 1
          RSTANDDATA(9) = IF_METRIC(RSTANDDATA(9),MtoFt,100.)

       case('ELEVFT')
          RSTANDDATA(33) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(33) .ne. NullReal) ElevFt_LI = 1

       case('BASAL_AREA_FACTOR')
          RSTANDDATA(10) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          call DBSSTANDDESIGN_READ(RSTANDDATA(10),10,Basal_LI,NullReal)

       case('INV_PLOT_SIZE')
          RSTANDDATA(11) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          call DBSSTANDDESIGN_READ(RSTANDDATA(11),11,PlotArea_LI,NullReal)

       case('BRK_DBH')
          RSTANDDATA(12) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          call DBSSTANDDESIGN_READ(RSTANDDATA(12),12,BPDBH_LI,NullReal)

       case('NUM_PLOTS')
          ISTANDDATA(13) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(13) .ne. NullInt) NumPlots_LI = 1

       case('NONSTK_PLOTS')
          ISTANDDATA(14) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(14) .ne. NullInt) NonStock_LI = 1

       case('SAM_WT')
          RSTANDDATA(15) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(15) .ne. NullReal) SamWt_LI = 1

       case('STK_PCNT')
          RSTANDDATA(16) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(16) .ne. NullReal) Stock_LI = 1

       case('DG_TRANS')
          ISTANDDATA(17) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(17) .ne. NullInt) DGT_LI = 1

       case('DG_MEASURE')
          if (CFG_LMETRICVAR) then
             ISTANDDATA(18) = fsql3_colint(IinDBref,ColNumber,NullInt)
             if (ISTANDDATA(18) .ne. NullInt) DGM_LI = 1
          else
             RSTANDDATA(18) = fsql3_colreal(IinDBref,ColNumber,NullReal)
             if (RSTANDDATA(18) .ne. NullReal) DGM_LI = 1
          end if

       case('HTG_TRANS')
          ISTANDDATA(19) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(19) .ne. NullInt) HTT_LI = 1

       case('HTG_MEASURE')
          if (CFG_LMETRICVAR) then
             ISTANDDATA(20) = fsql3_colint(IinDBref,ColNumber,NullInt)
             if (ISTANDDATA(20) .ne. NullInt) HTM_LI = 1
          else
             RSTANDDATA(20) = fsql3_colreal(IinDBref,ColNumber,NullReal)
             if (RSTANDDATA(20) .ne. NullReal) HTM_LI = 1
          end if

       case('MORT_MEASURE')
          if (CFG_LMETRICVAR) then
             ISTANDDATA(21) = fsql3_colint(IinDBref,ColNumber,NullInt)
             if (ISTANDDATA(21) .ne. NullInt) Mort_LI = 1
          else
             RSTANDDATA(21) = fsql3_colreal(IinDBref,ColNumber,NullReal)
             if (RSTANDDATA(21) .ne. NullReal) Mort_LI = 1
          end if

       case('SITE_SPECIES')
          iRet = fsql3_coltext (IinDBref,ColNumber,CSITECODE,&
               &LEN(CSITECODE),NullChar)
          if (iRet.lt.LEN(CSITECODE)) CSITECODE((iRet+1):) = ' '
          if (CSITECODE .ne. ' ') SiteSp_LI = 1

       case('SITE_INDEX')
          RSTANDDATA(35) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(35) .ne. NullReal) SiteIndx_LI = 1
          RSTANDDATA(35) = IF_METRIC(RSTANDDATA(35),MtoFt)

       case('MAX_BA')
          RSTANDDATA(22) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(22) .ne. NullReal) MaxB_LI = 1
          RSTANDDATA(22) = IF_METRIC(RSTANDDATA(22),M2pHAtoFT2pACR)

       case('MAX_SDI')
          RSTANDDATA(36) = fsql3_colreal(IinDBref,ColNumber,NullReal)
          if (RSTANDDATA(36) .ne. NullReal) MaxSDI_LI = 1
          RSTANDDATA(36) = IF_METRIC(RSTANDDATA(36),1.0,HAtoACR)

       case('MODEL_TYPE')
          ISTANDDATA(25) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(25) .ne. NullInt) Model_LI = 1

       case('PHYSIO_REGION')
          ISTANDDATA(26) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(26) .ne. NullInt) PhysioR_LI = 1

       case('FOREST_TYPE')
          ISTANDDATA(27) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(27) .ne. NullInt) ForType_LI = 1

       case('STATE')
          ISTANDDATA(37) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(37) .ne. NullInt) State_LI = 1

       case('COUNTY')
          ISTANDDATA(38) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(38) .ne. NullInt) Connty_LI = 1

       case('FUEL_MODEL')
          ISTANDDATA(51) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(51) .ne. NullInt) FuelModel_LI = 1
       case('PHOTO_REF')
          ISTANDDATA(52) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(52) .ne. NullInt) FotoRef_LI = 1
       case('PHOTO_CODE')
          iRet = fsql3_coltext (IinDBref,ColNumber,CFotoCode,&
               &LEN(CFotoCode),NullChar)
          if (iRet.lt.LEN(CFotoCode)) CFotoCode((iRet+1):) = ' '
          if (CFotoCode .ne. ' ') FotoCode_LI = 1
       case('STDORGCD')
          ISTANDDATA(64) = fsql3_colint(IinDBref,ColNumber,NullInt)
          if (ISTANDDATA(64) .ne. NullInt) StdOrgCd_LI = 1
       case default
          K = FUEL_NUMBER(ColName)
          if (K.gt.0) then
             FUEL(K) = fsql3_colreal(IinDBref,ColNumber,NullReal)
             if (FUEL(K) .ne. NullReal) LFUEL(K) = .true.
             FUEL(K) = IF_METRIC(FUEL(K),TMtoTI,HAtoACR)
          end if

       end select

    end do

    iRet = fsql3_finalize(IinDBref)

    !     CHECK FOR NULLS AND ASSIGN VALUES THAT WERE NOT NULL

    !     PROCESS STAND IDENTIFICATION CODE.
    !     STAND CONTROL NUMBER SET BY KEYWORD (STANDCN OR STDIDENT)
    !     IS HIGHEST PROIORITY. OTHERWISE USE VALUE FROM DATA BASE

    if (DBCN.eq.' ') then
       if (DBCN_LI.gt.0) then
          TMP_DBCN = ADJUSTL(TMP_DBCN)
          DBCN = TMP_DBCN(:LEN(DBCN))
          if (LKECHO)write(JOSTND,'(T12,''STAND_CN: '',A)') TRIM(DBCN)
       end if
    else
       DBCN = TRIM(ADJUSTL(DBCN))
    end if
    if (NPLT.eq.' ') then
       if (Stand_LI.gt.0) then
          CSTAND = ADJUSTL(CSTAND)
          NPLT = CSTAND(:LEN(NPLT))
          if (LKECHO)write(JOSTND,'(T12,''STAND_ID: '',A)') TRIM(NPLT)
       end if
    else
       NPLT = TRIM(ADJUSTL(NPLT))
    end if

    if (IY_LI.ne.NullInt) then
       IY(1) = ISTANDDATA(1)
       if (LKECHO)write(JOSTND,'(T12,''INV_YEAR: '',T34,I6)') IY(1)
    end if
    if ((Region_LI.ne.NullInt).and.&
         &LKECHO)write(JOSTND,'(T12,''REGION: '',T34,I6)')&
         &ISTANDDATA(29)
    if ((Forest_LI.ne.NullInt).and.&
         &LKECHO)write(JOSTND,'(T12,''FOREST: '',T34,I6)')&
         &ISTANDDATA(30)
    if ((District_LI.ne.NullInt).and.&
         &LKECHO)write(JOSTND,'(T12,''DISTRICT: '',T34,I6)')&
         &ISTANDDATA(31)
    if ((Compartment_LI.ne.NullInt).and.&
         &LKECHO)write(JOSTND,'(T12,''COMPARTMENT: '',T34,I6)')&
         &ISTANDDATA(32)

    !     CONVERT REGION, FOREST, DISTRICT, COMPARTMENT INTO LOCATION
    !     FOLLOWING VARIANT-SPECIFIC RULES.

    if (Region_LI.ne.NullInt .and.& ! Start with RFF
         &Forest_LI.ne.NullInt) then
       KODFOR = ISTANDDATA(29) * 100 + ISTANDDATA(30)
       if (VARACD.eq.'KT' .or.& ! Convert to RFFDD
            &VARACD.eq.'WS' .or.&
            &VARACD.eq.'SN') then
          KODFOR = KODFOR * 100
          if (District_LI.ne.NullInt)&
               &KODFOR = KODFOR + ISTANDDATA(31)
       end if
       if (VARACD.eq.'KT') then ! Convert to RFFDDCCC
          KODFOR = KODFOR * 1000
          if (Compartment_LI.ne.NullInt)&
               &KODFOR = KODFOR + ISTANDDATA(32)
       end if
       if (LKECHO)write(JOSTND,'(T12,'' COMPOSITE LOC: '',T32,I8)')&
            &KODFOR
       call FORKOD
    end if

    !     Location code overrides.

    if (Location_LI.ne.NullInt) then
       KODFOR = ISTANDDATA(4)
       if (LKECHO)write(JOSTND,'(T12,''LOCATION: '',T32,I8)') KODFOR
       call FORKOD
    end if

    !     SET DEFAULT LOCATION CODE IF NOT PRESENT IN INPUT DATA

    if (KODFOR.eq.0)call FORKOD

    if (Long_LI.ne.NullInt) then
       TLONG = RSTANDDATA(3)
       if (LKECHO)write(JOSTND,'(T12,''LONGITUDE: '',T29,F11.4)') TLONG
    end if

    if (Lat_LI.ne.NullInt) then
       TLAT = RSTANDDATA(2)
       if (LKECHO)write(JOSTND,'(T12,''LATITUDE: '',T29,F11.4)') TLAT
    end if

    if (PvRefCode_LI.ne.NullInt) then
       if (NUMPVREF.le.0) then
          CPVREF = ' '
       else
          write(CPVREF,'(I10)')NUMPVREF
       end if
    end if
    if (Habitat_LI.ne.NullInt) then
       CHAB = ADJUSTL(CHAB)
       read (CHAB,'(I10)',ERR = 40)  ISTANDDATA(5)
       goto 45
       40 continue
       ISTANDDATA(5) = 0
       45 continue
       KARD2 = ADJUSTL(CHAB(1:10))
       ARRAY2 = ISTANDDATA(5)
       if ((VARACD.eq.'SN').and.&
            &(Ecoregion_LI.ne.NullInt)) then
          KODTYP = 0
          ICL5 = 0
          if (LKECHO)write(JOSTND,'(T12,'' HABITAT/PV_CODE IGNORED.'')')
       else if (CHAB .ne. ' ') then
          KODTYP = IFIX(ARRAY2)
          ICL5 = KODTYP
          call HABTYP (KARD2,ARRAY2)
          if (ICL5.le.0) ICL5 = KODTYP
          if (KODTYP.ne.ICL5) then
             if (LKECHO)write (JOSTND,50) ADJUSTR(CHAB(:LENHAB)),KODTYP
             if (LKECHO)write (JOSTND,62) ADJUSTR(CPVREF)
          else
             if (LKECHO)write (JOSTND,50) ADJUSTR(CHAB(:LENHAB))
             if (LKECHO)write (JOSTND,62) ADJUSTR(CPVREF)
          end if
          50 format (T12,'HABITAT/PV_CODE:',T29,A:&
               &' CONVERTED TO CODE: ',I4)
          62 format (T12,'PV REFERENCE CODE:',T30,A)
       end if
    end if

    if (Ecoregion_LI.gt.0) then
       CECOREG = ADJUSTL(CECOREG)
       if (.not.CFG_LMETRICVAR) ECOREG = CECOREG(:4)
       if (VARACD.eq.'SN') then
          read (CECOREG,'(I10)',ERR = 41)  ISTANDDATA(54)
          goto 46
          41 continue
          ISTANDDATA(54) = 0
          46 continue
          KARD2 = ADJUSTL(CECOREG(1:10))
          ARRAY2 = ISTANDDATA(54)
          KODTYP = IFIX(ARRAY2)
          ICL5 = KODTYP
          call HABTYP (KARD2,ARRAY2)
          if (ICL5.le.0) ICL5 = KODTYP
          if (KODTYP.ne.ICL5) then
             if (LKECHO)write (JOSTND,51) ADJUSTR(CECOREG(:LENECO)),KODTYP
          else
             if (LKECHO)write (JOSTND,51) ADJUSTR(CECOREG(:LENECO))
          end if
          51 format (T12,'ECOLOGICAL UNIT:',T29,A:&
               &' CONVERTED TO CODE: ',I4)
       else if (VARACD.eq.'BC') then
          KODTYP = 0
          ICL5 = 0
          KARD12 = ADJUSTL(CECOREG(:LEN(CECOREG)))
          call HABTYP (KARD12,0.)
          CECOREG = TRIM(BEC%Region)// '-' //TRIM(BEC%PrettyName)
          J = 20-LEN(TRIM(CECOREG))
          do i = 1, j
             CECOREG = ' ' // TRIM(CECOREG)
          end do
          if (LKECHO)write(JOSTND,39) TRIM(CECOREG)
          39 format (T12,'BEC:',T20,A)
       end if
    end if

    if (Age_LI.ne.NullInt) then
       IAGE = ISTANDDATA(6)
       if (LKECHO)write(JOSTND,'(T12,''AGE: '',T34,I6)') IAGE
    end if
    if (Aspect_LI.ne.NullInt) then
       ASPECT = RSTANDDATA(7)
       if (LKECHO)write(JOSTND,'(T12,''ASPECT: '',T34,F6.1)') ASPECT
    end if
    if (Slope_LI.ne.NullInt) then
       SLOPE = RSTANDDATA(8)
       if (LKECHO)write(JOSTND,'(T12,''SLOPE: '',T34,F6.2)') SLOPE
    end if
    if (Elev_LI.ne.NullInt .and.&
         &ElevFT_LI.eq.NullInt) then
       if (RSTANDDATA(9).gt.0)ELEV = RSTANDDATA(9)
       if (LKECHO)write(JOSTND,'(T12,''ELEVATION: '',T34,F6.1)')&
            &IF_METRIC(IF_METRIC(ELEV,FTtoM),100.)
    end if
    if (ElevFT_LI.ne.NullInt ) then
       if (RSTANDDATA(33).gt.0.)ELEV = RSTANDDATA(33)*.01
       if (LKECHO)write(JOSTND,10) RSTANDDATA(33),ELEV
       10 format (T12,'ELEVFT: ',T34,F6.1,' CONVERTED TO: ',F6.1)
    end if
    call DBSSTANDDESIGN(RSTANDDATA(10:12),Basal_LI,PlotArea_LI, &
         &BPDBH_LI,NullInt,JOSTND,LKECHO,BAF,FPA,BRK)
    if (NumPlots_LI.ne.NullInt) then
       IPTINV = ISTANDDATA(13)
       if (LKECHO)write(JOSTND,'(T12,''NUM_PLOTS: '',T34,I6)') IPTINV
    end if
    if (NonStock_LI.ne.NullInt) then
       NONSTK = ISTANDDATA(14)
       if (LKECHO)write(JOSTND,'(T12,''NONSTK_PLOTS: '',T34,I6)')&
            &NONSTK
    end if
    if (SamWt_LI.ne.NullInt) then
       SAMWT = RSTANDDATA(15)
       if (LKECHO)write(JOSTND,'(T12,''SAM_WT: '',T24,F16.6)') SAMWT
    end if
    if (Stock_LI.ne.NullInt) then
       if (RSTANDDATA(16).gt.1.0.and. RSTANDDATA(16).le.100.)&
            &GROSPC = RSTANDDATA(16)*.01
       if (RSTANDDATA(16).gt.0.0.and. RSTANDDATA(16).le.1.0)&
            &GROSPC = RSTANDDATA(16)
       if (GROSPC.lt.0.) then
          XXG = 1.0
          if (IPTINV.gt.0.and. NONSTK.gt.0.and.&
               &IPTINV-NONSTK.gt.0) XXG = (FLOAT(IPTINV)-FLOAT(NONSTK))/&
               &FLOAT(IPTINV)
       else
          XXG = GROSPC
       end if
       if (LKECHO)write(JOSTND,'(T12,''STK_PCNT: '',T34,F6.3)') XXG
    end if
    if (DGT_LI.ne.NullInt) then
       IDG = ISTANDDATA(17)
       if (LKECHO)write(JOSTND,'(T12,''DG_TRANS: '',T34,I6)') IDG
    end if
    if (DGM_LI.ne.NullInt) then
       if (CFG_LMETRICVAR) then
          if (ISTANDDATA(18).gt.0.)IFINT = ISTANDDATA(18)
          FINT = FLOAT(IFINT)
          if (LKECHO)write(JOSTND,'(T12,''DG_MEASURE: '',T34,I6)') IFINT
       else
          if (RSTANDDATA(18).gt.0.)FINT = RSTANDDATA(18)
          IFINT = IFIX(FINT)
          if (LKECHO)write(JOSTND,'(T12,''DG_MEASURE: '',T36,F4.1)') FINT
       end if
    end if
    if (HTT_LI.ne.NullInt) then
       IHTG = ISTANDDATA(19)
       if (LKECHO)write(JOSTND,'(T12,''HTG_TRANS: '',T34,I6)') IHTG
    end if
    if (HTM_LI.ne.NullInt) then
       if (CFG_LMETRICVAR) then
          if (ISTANDDATA(20).gt.0.)IFINTH = ISTANDDATA(20)
          FINTH = FLOAT(IFINTH)
          if (LKECHO)write(JOSTND,'(T12,''HTG_MEASURE: '',T34,I6)') IFINTH
       else
          if (RSTANDDATA(20).gt.0.)FINTH = RSTANDDATA(20)
          IFINTH = IFIX(FINTH)
          if (LKECHO)write(JOSTND,'(T12,''HTG_MEASURE: '',T36,F4.1)')&
               &FINTH
       end if
    end if
    if (Mort_LI.ne.NullInt) then
       if (CFG_LMETRICVAR) then
          FINTM = FLOAT(ISTANDDATA(21))
          if (FINTM.le.0.)FINTM = 5.
          if (LKECHO)write(JOSTND,'(T12,''MORT_MEASURE: '',T34,I6)')&
               &IFIX(FINTM)
       else
          FINTM = RSTANDDATA(21)

          if (FINTM.le.0.)FINTM = 5.
          if (LKECHO)write(JOSTND,'(T12,''MORT_MEASURE: '',T36,F4.1)')&
               &FINTM
       end if
    end if

    !     SITE SPECIES CODE PROCESSING
    if (SiteSp_LI.gt.0) then
       CSITECODE = ADJUSTL(CSITECODE)
       NAMELEN = LEN_TRIM(CSITECODE)
       do J = 1,NAMELEN
          call UPCASE(CSITECODE(J:J))
       end do

       if (LEN_TRIM(CSITECODE).le.2) then
          if ((ICHAR(ADJUSTL(CSITECODE(1:1))).ge.48).and.&
               &(ICHAR(ADJUSTL(CSITECODE(1:1))).le.57).and.&
               &(ICHAR(ADJUSTL(CSITECODE(2:2))).ge.48).and.&
               &(ICHAR(ADJUSTL(CSITECODE(2:2))).le.57)) then
             CSITECODE = ADJUSTL(CSITECODE)
             CSITECODE = '0'//CSITECODE(:LEN(CSITECODE)-1)
          end if
       end if

       do I = 1,CFG_MAXSP
          if (CSITECODE.eq.NSP(I,1)(1:2).or.CSITECODE.eq.PLNJSP(I).or.&
               &CSITECODE.eq.FIAJSP(I)) then
             ISISP = I
             LSITE = .true.
             exit
          end if
       end do
       if (LSITE) then
          if (LKECHO)write (JOSTND,20) ADJUSTR(CSITECODE),&
               &NSP(ISISP,1)(1:2)
          20 format (T12,'SITE_SPECIES: ',T30,A,&
               &' MAPPED TO INTERNAL CODE: ',A)
       else
          write (JOSTND,25) ADJUSTR(CSITECODE)
          25 format (T12,'SITE_SPECIES: ',T30,A,' WAS NOT RECOGNIZED')
       end if
    end if

    !     SITE INDEX PROCESSING

    if (SiteIndx_LI.ne.NullInt) then
       if (RSTANDDATA(35).le.7.) then ! DUNNING CODE.
          select case (VARACD)
          case('CA','NC','SO','WS')
             if (LKECHO)write(JOSTND,27)
             27 format(38X,'   SITE INDEX IS GREATER THAN 8 AND ',&
                  &'WILL BE INTERPRETED AS A DUNNING CODE.')
          end select
          call DUNN(RSTANDDATA(35))
          if (LKECHO)write(JOSTND,&
               &'(T12,''SITE_INDEX (DUNNING CODE): '',T34,F6.1)')&
               &RSTANDDATA(35)
          CSITECODE = 'ALL'
       else
          if (ISISP.eq.0) then
             do I = 1,CFG_MAXSP
                SITEAR(I) = RSTANDDATA(35)
             end do
             CSITECODE = 'ALL'
          else
             SITEAR(ISISP) = RSTANDDATA(35)
             CSITECODE = NSP(ISISP,1)(1:2)
          end if
       end if
       if (LKECHO)write(JOSTND,30) IF_METRIC(RSTANDDATA(35),FTtoM),TRIM(CSITECODE)
       30 format (T12,'SITE_INDEX: ',T34,F6.1,' FOR SPECIES: ',A)

    end if

    if (MaxB_LI.ne.NullInt) then
       BAMAX = RSTANDDATA(22)
       if (BAMAX.gt.0.)LBAMAX = .true.
       if (LKECHO)write(JOSTND,'(T12,''MAX_BA: '',T34,F6.1)')&
            &IF_METRIC(BAMAX,FT2pACRtoM2pHA)
    end if
    if (MaxSDI_LI.ne.NullInt) then
       do I = 1,CFG_MAXSP
          SDIDEF(I) = RSTANDDATA(36)
       end do
       if (LKECHO)write(JOSTND,'(T12,''MAX_SDI: '',T34,F6.1)')&
            &IF_METRIC(SDIDEF(1),1.0,ACRtoHA)
    end if
    if (Model_LI.ne.NullInt) then
       IMODTY = ISTANDDATA(25)
       if (LKECHO)write(JOSTND,'(T12,''MODEL_TYPE: '',T34,I6)') IMODTY
    end if
    if (PhysioR_LI.ne.NullInt) then
       IPHREG = ISTANDDATA(26)
       if (LKECHO)write(JOSTND,'(T12,''PHYSIO_REGION: '',T34,I6)')&
            &IPHREG
    end if
    if (ForType_LI.ne.NullInt) then
       IFORTP = ISTANDDATA(27)
       if (IFORTP .gt.999) then

          !  THE LAST 3 CHARACTERS INDICATE THE FOREST TYPE AND THE FIRST
          !  CHARACTER INDICATES THAT THE USER SET THE FOREST TYPE TO BE
          !  CONSTANT FOR ALL CYCLES.  THE FIELD 3 INPUT IS DECODED
          !  AND LFLAGV IS SET TO TRUE TO INDICATE CONSTANT FOREST TYPE

          XTMP = FLOAT(IFORTP)
          XTMP = XTMP/1000. + 0.00001
          IXTMP = INT(XTMP)
          IFORTP = INT((XTMP-FLOAT(IXTMP))*1000)
          LFLAGV = .true.
       end if

       !  CALL FORTYP TO CHECK FOR VALID USER INPUT OF IFORTP VALUE

       DUM1 = 0.
       IXF = 1
       call FORTYP(IXF,DUM1)
       if (LKECHO)write(JOSTND,'(T12,''FOREST_TYPE: '',T34,I6)') IFORTP
    end if
    if (State_LI.ne.NullInt) then
       ISTATE = ISTANDDATA(37)
       if (LKECHO)write(JOSTND,'(T12,''STATE: '',T34,I6)') ISTATE
    end if
    if (Connty_LI.ne.NullInt) then
       ICNTY = ISTANDDATA(38)
       if (LKECHO)write(JOSTND,'(T12,''COUNTY: '',T34,I6)') ICNTY
    end if

    !     FUEL LOAD PARAMETERS

    do K = 1,NFUEL
       if (.not.LFUEL(K)) then
          FUEL(K) = -1.
       else if (LKECHO) then
          write(JOSTND,'(T12,A,'': '',T32,F8.3)') TRIM(LISTED(K)),&
               &IF_METRIC(FUEL(K),TItoTM,ACRtoHA)
       end if
    end do
    LFMYES = any(LFUEL(:NHARD))
    LFMYES2 = any(LFUEL(NHARD+1:))

    if (StdOrgCd_LI.ne.NullInt .and. .not.CFG_LMETRICVAR) ISTDORG = ISTANDDATA(64)

    !     FUEL MODEL

    LFMD = .false.
    if (FuelModel_LI.ne.NullInt) then
       LFMD = .true.
       if (LKECHO)write(JOSTND,'(T12,''FUEL_MODEL: '',T34,I6)')&
            &ISTANDDATA(51)
    else
       ISTANDDATA(51) = -1
    end if

    !     FUEL PHOTO REFERENCE

    LFOTO = .false.
    if (FOTOREF_LI.ne.NullInt) then
       LFOTO = .true.

       if ((ISTANDDATA(52) .ne.4) .and. (ISTANDDATA(52) .ne.10)&
            &.and. (ISTANDDATA(52) .ge.1) .and. (ISTANDDATA(52) .le.32))&
            &then
          REF = PHOTOREF(ISTANDDATA(52))
       else
          REF = 'UNKNOWN'
          LFOTO = .false.
       end if
       if (LKECHO)write (JOSTND,55) ISTANDDATA(52), REF

       55 format (T12,'PHOTO_REF: ',T34,I6, ' = ',A)

    else
       ISTANDDATA(52) = -1
    end if

    !     FUEL PHOTO CODE

    FKOD = -1
    LFOTO2 = .false.
    if (FotoCode_LI.gt.0) then
       LFOTO2 = .true.
       I = INDEX(CFotocode,CHAR(0))
       if (I.gt.0) CFotoCode(I:) = ' '
       if (CFotoCode .ne. ' ') then
          CFotoCode = ADJUSTL(CFotoCode)
          read (CFotoCode,'(I10)',ERR = 58)  ISTANDDATA(53)
          58 continue
          call FMPHOTOCODE(ISTANDDATA(52),CFotoCode(1:13),FKOD,1)
          if (LKECHO)write (JOSTND,60) ADJUSTR(CFotoCode),FKOD
          60 format (T12,'PHOTO_CODE:',T26,A:&
               &' CONVERTED TO CODE: ',I4)
          if (FKOD .eq. -1) LFOTO2 = .false.
       end if
    end if

    FOTODATA(1) = ISTANDDATA(52)
    FOTODATA(2) = FKOD

    !     Schedule an activity that changes the initial fuel values. This mimics
    !     the method used in the fire model.  First the fuels photo series photo
    !     selected is set, followed by tons/acre entered directly.

    call  FMLNKD(LFMLK)

    if (LFMLK.and.LFOTO.and.LFOTO2) then
       call OPNEW(I,1,2548,2,FOTODATA(1))
    else if (LFOTO.and.LFOTO2.and..not. LFMLK) then
       write(JOSTND,&
            &'(T12,''FIRE MODEL NOT LINKED, FUELS PHOTO DATA IGNORED.'')')
    else if ((FOTOREF_LI.gt.0).or.(FotoCode_LI.gt.0)) then
       WRITE(JOSTND,'(T12,''MISSING PHOTO '',                          &
            &  ''REFERENCE OR PHOTO CODE, FUELS PHOTO DATA IGNORED.'')')
    end if

    if (LFMLK.and.LFMYES) call OPNEW(I,1,2521,12,FUEL)
    if (LFMYES.and..not. LFMLK) write(JOSTND,&
         &'(T12,''FIRE MODEL NOT LINKED, FUELS DATA IGNORED.'')')

    if (LFMLK.and.LFMYES2) call OPNEW(I,1,2553,9,FUEL(NHARD+1))
    if (LFMYES2.and..not. LFMLK) write(JOSTND,&
         &'(T12,''FIRE MODEL NOT LINKED, SOFT FUELS DATA IGNORED.'')')

    !     Schedule an activity that changes the initial fuel model. This mimics
    !     the method used in the fire model.

    if (LFMLK.and.LFMD) then
       X(1) = FLOAT(ISTANDDATA(51))
       call OPNEW(I,1,2538,1,X)
    end if

    if (LFMD.and..not. LFMLK) write(JOSTND,&
         &'(T12,''FIRE MODEL NOT LINKED, FUEL MODEL IGNORED.'')')

    if (LKECHO)write(JOSTND,'(T12,''END OF DATA BASE READ.'')')

    return
  end subroutine DBSSTANDIN_FAMILY

end module DBSSTANDIN_FAMILY_MOD
