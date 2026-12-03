#include <stdlib.h>
#include <string.h>

// BASE $Id$

// this is a collection of C-language callable API routines that pass
// character data to or from correspoinding Fortran subroutines in FVS.
// Nick Crookston, September 2019, Moscow, ID

#ifdef CMPgcc

#include "apisubsc.h"

void CfvsSelectVariant(char **code,int *length,int *rtnCode)
{
  fvsSelectVariantC(*code,length,rtnCode);
}

void CfvsSetCmdLine(char **theCmdLine,int *lenCL,int *IRTNCD)
{
  fvsSetCmdLineC(*theCmdLine,lenCL,IRTNCD);  
}  

void CfvsTreeAttr(char **name,int *nch,char **action,int *ntrees,
                  double *attr, int *rtnCode)
{
  fvsTreeAttrC(*name,nch,*action,ntrees,attr,rtnCode);  
}

void CfvsSpeciesAttr(char **name,int *nch,char **action,
                     double *attr, int *rtnCode)
{
  fvsSpeciesAttrC(*name,nch,*action,attr,rtnCode);  
}

void CfvsEvmonAttr(char **name,int *nch,char **action,double *attr, int *rtnCode)
{
  fvsEvmonAttrC(*name,nch,*action,attr,rtnCode);  
}

void CfvsSpeciesCode(char **fvs_code,char **fia_code,char **plant_code,int *indx)
{
  fvsSpeciesCodeC(*fvs_code,*fia_code,*plant_code,indx);  
}
 
void CfvsStandID(char **sID,char **sCN,char **mID,char **mCASE)
{
    fvsStandIDC(*sID,*sCN,*mID,*mCASE);
}

void CfvsUnitConversion(char **name,int *nch, double *value, int *rtnCode)
{
  fvsUnitConversionC(*name,nch,value,rtnCode);  
}

void CfvsCloseFile(char **name,int *nch)
{
  fvsCloseFileC(*name,nch);  
}

void CfvsSVSObjData(char **name,int *nch,char **action,int *nobjs,
                    double *attr,int *rtnCode)
{
  fvsSVSObjDataC(*name,nch,*action,nobjs,attr,rtnCode);  
}

void CfvsFFEAttrs(char **name,int *nch,char **action,int *nobjs,
                  double *attr, int *rtnCode)
{
  fvsFFEAttrsC(*name,nch,*action,nobjs,attr,rtnCode);  
}

#endif