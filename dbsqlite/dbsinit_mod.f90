!========================!
!   dbsqlite : dbsinit   !
!========================!
! DBSQLITE $Id$
! Checked home of DBSINIT and DBSACTV (MOD11d). Internal callers import them
! from this module, so the compiler checks their arguments;
! dbsqlite/dbsinit.f90 keeps the legacy external procedures.
module DBSINIT_MOD
  implicit none
  private
  public :: DBSINIT, DBSACTV

contains

  subroutine DBSINIT
    use DB_STATE_MOD, only: ISUMARY, ICOMPUTE, ITREELIST, IPOTFIRE, IFUELS, ITREEIN, ICUTLIST, &
         &IDM1, IDM2, IDM3, IDM5, IDM6, IFUELC, IBURN, IMORTF, ISSUM, ISDET, ISTRCLAS, IBMMAIN, &
         &IBMBKP, IBMTREE, IBMVOL, ISPOUT6, ISPOUT17, IDWDVOL, IDWDCOV, IATRTLIST, IRD1, IRD2, &
         &IRD3, ISPOUT21, ISPOUT23, ISPOUT30, ISPOUT31, ICLIM, I_CMPU, IADDCMPU, ICMRPT, &
         &ICHRPT, ICANPR, ISTATS1, ISTATS2, IREG1, IREG2, IREG3, IREG4, IREG5, IPOTFIREC, &
         &IVBCSUM, IVBCTRELST, IVBCCUTLST, IVBCATRLST, IRGIN, CASEID
    implicit none

    ! Common blocks

    !  Table name           Subroutine  Control Var  Organization                   Metric version

    !  FVS_ATRTList         dbsatrtls   IATRTLIST    case, cycle, tree              Yes
    !  FVS_Cases            dbscase     CASEID       case                             -
    !  FVS_CalibStats       dbscalib    ICALIB       case, sizeclass, species         -
    !  FVS_Climate          dbsclsum    ICLIM        case, cycle, species           Yes
    !  FVS_Compute          dbscmpu     ICOMPUTE     case, cycle                      -
    !  FVS_CutList          dbscuts     ICUTLIST     case, cycle, tree              Yes
    !  FVS_EconHarvestValue dbsecharv   IDBSECON     case, cycle                    Yes
    !  FVS_EconSummary      dbsecsum    IDBSECON     case, cycle                    Yes
    !  FVS_BurnReport       dbsfmburn   IBURN        case, cycle                      -
    !  FVS_CanProfile       dbsfmcanpr  ICANPR       case, cycle, height class        -
    !  FVS_Carbon           dbsfmcrpt   ICMRPT       case, cycle                      -
    !  FVS_SnagDet          dbsfmdsnag  ISDET        case, cycle, species, dbhclass   -
    !  FVS_Down_Wood_Cov    dbsfmdwcov  IDWDCOV      case, cycle                    Yes
    !  FVS_Down_Wood_Vol    dbsfmdwvol  IDWDVOL      case, cycle                    Yes
    !  FVS_Consumption      dbsfmfuel   IFUELC       case, cycle                    Yes
    !  FVS_Hrv_Carbon       dbsfmhrpt   ICHRPT       case, cycle                      -
    !  FVS_Mortality        dbsfmmort   IMORTF       case, cycle                      -
    !  FVS_PotFire_East     dbsfmpf     IPOTFIRE     case, cycle                      -
    !  FVS_PotFire          dbsfmpf     IPOTFIRE     case, cycle                      -
    !  FVS_SnagSum          dbsfmssnag  ISSUM        case, cycle                      -
    !  FVS_Fuels            dbsfuels    IFUELS       case, cycle                    Yes
    !  FVS_DM_Spp_Sum       dbsmis      IDM1         case, cycle, species           Yes
    !  FVS_DM_Stnd_Sum      dbsmis      IDM2         case, cycle                    Yes
    !  FVS_DM_Sz_Sum        dbsmis      IDM3         case, cycle                    Yes
    !  FVS_DM_TreeList      dbsmis      IDM5         case, cycle                    Yes
    !  FVS_Regen_Sprouts    dbssprt     IREG1        case, cycle, species           Yes
    !  FVS_Regen_SitePrep   dbssiteprep IREG2        case, cycle                      -
    !  FVS_Regen_HabType    dbsplothab  IREG3        case, habitat/forest type        -
    !  FVS_Regen_Tally      dbstally    IREG4        case, cycle, species           Yes
    !  FVS_Regen_Ingrow     dbsingrow   IREG5        case, cycle, species           Yes
    !  FVS_RD_Sum           dbsrd       IRD1         case, cycle                    Yes
    !  FVS_RD_Det           dbsrd       IRD2         case, cycle                    Yes
    !  FVS_RD_Beetle        dbsrd       IRD3         case, cycle                    Yes
    !  FVS_Stats_Species    dbsstats    ISTATS1      case, species                  Yes
    !  FVS_Stats_Stand      dbsstats    ISTATS2      case                             -
    !  FVS_StrClass         dbsstrclass ISTRCLAS     case, cycle                      -
    !  FVS_Summary2_East    dbssumry2   ISUMARY      case, cycle, RmvCode           Yes
    !  FVS_Summary2         dbssumry2   ISUMARY      case, cycle, RmvCode           Yes
    !  FVS_Summary_East     dbssumry    ISUMARY      case, cycle                    Yes
    !  FVS_Summary          dbssumry    ISUMARY      case, cycle                    Yes
    !  FVS_TreeList         dbstrls     ITREELIST    case, cycle, tree              Yes

    CASEID = ""
    ISUMARY = 0
    ICOMPUTE = 0
    IATRTLIST = 0
    ITREELIST = 0
    ICUTLIST = 0
    IVBCSUM = 0
    IVBCTRELST = 0
    IVBCCUTLST = 0
    IVBCATRLST = 0
    IDM1 = 0
    IDM2 = 0
    IDM3 = 0
    IDM5 = 0
    IDM6 = 0
    IPOTFIRE = 0
    IPOTFIREC = 0
    IFUELS = 0
    ITREEIN = 0
    IRGIN = 0
    IFUELC = 0
    ICMRPT = 0
    ICHRPT = 0
    ICLIM = 0
    IBURN = 0
    IMORTF = 0
    ISSUM = 0
    ISDET = 0
    IADDCMPU = 0
    I_CMPU = 0
    ISTRCLAS = 0
    IBMMAIN = 0
    IBMBKP = 0
    IBMTREE = 0
    IBMVOL = 0
    ICANPR = 0
    ISPOUT6 = 0
    ISPOUT17 = 0
    ISPOUT21 = 0
    ISPOUT23 = 0
    ISPOUT30 = 0
    ISPOUT31 = 0
    IDWDVOL = 0
    IDWDCOV = 0
    IRD1 = 0
    IRD2 = 0
    IRD3 = 0
    ISTATS1 = 0
    ISTATS2 = 0
    IREG1 = 0
    IREG2 = 0
    IREG3 = 0
    IREG4 = 0
    IREG5 = 0
    return
  end subroutine DBSINIT

  subroutine DBSACTV(LACTV)
    ! Variables
    logical :: LACTV
    LACTV = .true.
    return
  end subroutine DBSACTV

end module DBSINIT_MOD
