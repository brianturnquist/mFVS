/* C interfaces for the GNU FVS character-data adapters. */
#ifndef FVS_APISUBSC_H
#define FVS_APISUBSC_H

#ifdef __cplusplus
extern "C" {
#endif

/* Direct Fortran BIND(C) interfaces. */
/* Select before using simulation APIs. Supply a two-letter code and its
 * length (2). Status: 0 success, 5 selection required by the called API,
 * 6 invalid variant, 7 a different variant is already selected. */
void fvsSelectVariantC(const char *code,const int *length,int *rtnCode);
/* Status 8 indicates a component configuration error before run input opens. */
void fvsSetCmdLineC(char  *theCmdLine,int *lenCL,int *IRTNCD);
void fvsTreeAttrC(char  *name,int *nch,char  *action,int *ntrees,
                  double *attr,int *rtnCode);
void fvsSpeciesAttrC(char *name,int *nch,char *action,
                     double *attr,int *rtnCode);
void fvsEvmonAttrC(char  *name,int *nch,char  *action,double *attr, int *rtnCode);
void fvsSpeciesCodeC(char  *fvs_code,char  *fia_code,char  *plant_code,int *indx);
void fvsStandIDC(char  *sID,char  *sCN,char  *mID,char  *mCASE);
void fvsUnitConversionC(char  *name,int *nch, double *value, int *rtnCode);
void fvsCloseFileC(char  *name,int *nch);
void fvsSVSObjDataC(char  *name,int *nch,char  *action,int *nobjs,
                    double *attr,int *rtnCode);
void fvsFFEAttrsC(char  *name,int *nch,char  *action,int *nobjs,
                  double *attr,int *rtnCode);

/* Character-pointer adapters used by R and other legacy callers. */
void CfvsSelectVariant(char **code,int *length,int *rtnCode);
void CfvsSetCmdLine(char **theCmdLine,int *lenCL,int *IRTNCD);
void CfvsTreeAttr(char **name,int *nch,char **action,int *ntrees,
                  double *attr, int *rtnCode);
void CfvsSpeciesAttr(char **name,int *nch,char **action,
                     double *attr, int *rtnCode);
void CfvsEvmonAttr(char **name,int *nch,char **action,double *attr, int *rtnCode);
void CfvsSpeciesCode(char **fvs_code,char **fia_code,char **plant_code,int *indx);
void CfvsStandID(char **sID,char **sCN,char **mID,char **mCASE);
void CfvsUnitConversion(char **name,int *nch, double *value, int *rtnCode);
void CfvsCloseFile(char **name,int *nch);
void CfvsSVSObjData(char **name,int *nch,char **action,int *nobjs,
                    double *attr,int *rtnCode);
void CfvsFFEAttrs(char **name,int *nch,char **action,int *nobjs,
                  double *attr, int *rtnCode);

#ifdef __cplusplus
}
#endif

#endif
