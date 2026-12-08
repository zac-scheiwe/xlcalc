pub struct ArgMask {
    pub name: &'static str,
    pub period: u8,
    pub head: &'static [u32],
}

pub static ARG_MASK: &[ArgMask] = &[
    ArgMask {
        name: "ABS",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ACCRINT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ACCRINTM",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ACOS",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ACOSH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ACOT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ACOTH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ADDRESS",
        period: 1,
        head: &[0x1, 0x81, 0x81, 0x84, 0x82],
    },
    ArgMask {
        name: "AGGREGATE",
        period: 1,
        head: &[0x1, 0x1, 0x48, 0x9, 0x8],
    },
    ArgMask {
        name: "AMORDEGRC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "AMORLINC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "AND",
        period: 1,
        head: &[0x4c],
    },
    ArgMask {
        name: "ARABIC",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "AREAS",
        period: 1,
        head: &[0x8],
    },
    ArgMask {
        name: "ARRAYTOTEXT",
        period: 1,
        head: &[0x40, 0x1],
    },
    ArgMask {
        name: "ASC",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "ASIN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ASINH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ATAN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ATAN2",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ATANH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "AVEDEV",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "AVERAGE",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "AVERAGEA",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "AVERAGEIF",
        period: 2,
        head: &[0x8, 0x17],
    },
    ArgMask {
        name: "AVERAGEIFS",
        period: 2,
        head: &[0x8, 0x8, 0x17],
    },
    ArgMask {
        name: "BAHTTEXT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "BASE",
        period: 1,
        head: &[0x1, 0x1, 0x81],
    },
    ArgMask {
        name: "BESSELI",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "BESSELJ",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "BESSELK",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "BESSELY",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "BETA.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4, 0x81],
    },
    ArgMask {
        name: "BETA.INV",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x81],
    },
    ArgMask {
        name: "BETADIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x81],
    },
    ArgMask {
        name: "BETAINV",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x81],
    },
    ArgMask {
        name: "BIN2DEC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "BIN2HEX",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "BIN2OCT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "BINOM.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "BINOM.DIST.RANGE",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x81],
    },
    ArgMask {
        name: "BINOM.INV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "BINOMDIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "BITAND",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "BITLSHIFT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "BITOR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "BITRSHIFT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "BITXOR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CEILING",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CEILING.MATH",
        period: 1,
        head: &[0x1, 0x81],
    },
    ArgMask {
        name: "CEILING.PRECISE",
        period: 1,
        head: &[0x1, 0x81],
    },
    ArgMask {
        name: "CELL",
        period: 1,
        head: &[0x2, 0x8],
    },
    ArgMask {
        name: "CHAR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CHIDIST",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CHIINV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CHISQ.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "CHISQ.DIST.RT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CHISQ.INV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CHISQ.INV.RT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CHISQ.TEST",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "CHITEST",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "CHOOSE",
        period: 1,
        head: &[0x41, 0x7f],
    },
    ArgMask {
        name: "CHOOSECOLS",
        period: 1,
        head: &[0x48, 0x41],
    },
    ArgMask {
        name: "CHOOSEROWS",
        period: 1,
        head: &[0x48, 0x41],
    },
    ArgMask {
        name: "CLEAN",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "CODE",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "COLUMN",
        period: 1,
        head: &[0x8],
    },
    ArgMask {
        name: "COLUMNS",
        period: 1,
        head: &[0x48],
    },
    ArgMask {
        name: "COMBIN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "COMBINA",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "COMPLEX",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "CONCAT",
        period: 1,
        head: &[0xca],
    },
    ArgMask {
        name: "CONCATENATE",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "CONFIDENCE",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CONFIDENCE.NORM",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CONFIDENCE.T",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CONVERT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "CORREL",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "COS",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "COSH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "COT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "COTH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "COUNT",
        period: 1,
        head: &[0x59],
    },
    ArgMask {
        name: "COUNTA",
        period: 1,
        head: &[0xd9],
    },
    ArgMask {
        name: "COUNTBLANK",
        period: 1,
        head: &[0x8],
    },
    ArgMask {
        name: "COUNTIF",
        period: 1,
        head: &[0x8, 0x17],
    },
    ArgMask {
        name: "COUNTIFS",
        period: 2,
        head: &[0x8, 0x17],
    },
    ArgMask {
        name: "COUPDAYBS",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "COUPDAYS",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "COUPDAYSNC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "COUPNCD",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "COUPNUM",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "COUPPCD",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "COVAR",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "COVARIANCE.P",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "COVARIANCE.S",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "CRITBINOM",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CSC",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CSCH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "CUBEKPIMEMBER",
        period: 2,
        head: &[0x2, 0x2, 0x1],
    },
    ArgMask {
        name: "CUBEMEMBER",
        period: 2,
        head: &[0x2, 0x4a],
    },
    ArgMask {
        name: "CUBEMEMBERPROPERTY",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "CUBERANKEDMEMBER",
        period: 2,
        head: &[0x2, 0x2, 0x1],
    },
    ArgMask {
        name: "CUBESET",
        period: 2,
        head: &[0x2, 0x4a, 0x2, 0x1],
    },
    ArgMask {
        name: "CUBESETCOUNT",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "CUBEVALUE",
        period: 1,
        head: &[0x2, 0x4a],
    },
    ArgMask {
        name: "CUMIPMT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "CUMPRINC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "DATE",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "DATEDIF",
        period: 1,
        head: &[0x1, 0x1, 0x2],
    },
    ArgMask {
        name: "DATESTRING",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "DATEVALUE",
        period: 1,
        head: &[0x3],
    },
    ArgMask {
        name: "DAVERAGE",
        period: 1,
        head: &[0x8, 0xb, 0xa],
    },
    ArgMask {
        name: "DAY",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "DAYS",
        period: 1,
        head: &[0x3],
    },
    ArgMask {
        name: "DAYS360",
        period: 1,
        head: &[0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "DB",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "DBCS",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "DCOUNT",
        period: 1,
        head: &[0x8, 0x8b, 0xa],
    },
    ArgMask {
        name: "DCOUNTA",
        period: 1,
        head: &[0x8, 0x8b, 0xa],
    },
    ArgMask {
        name: "DDB",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "DEC2BIN",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "DEC2HEX",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "DEC2OCT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "DECIMAL",
        period: 1,
        head: &[0x2, 0x1],
    },
    ArgMask {
        name: "DEGREES",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "DELTA",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "DEVSQ",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "DGET",
        period: 1,
        head: &[0x8, 0xb, 0xa],
    },
    ArgMask {
        name: "DISC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "DMAX",
        period: 1,
        head: &[0x8, 0xb, 0xa],
    },
    ArgMask {
        name: "DMIN",
        period: 1,
        head: &[0x8, 0xb, 0xa],
    },
    ArgMask {
        name: "DOLLAR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "DOLLARDE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "DOLLARFR",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "DPRODUCT",
        period: 1,
        head: &[0x8, 0xb, 0xa],
    },
    ArgMask {
        name: "DROP",
        period: 1,
        head: &[0x48, 0x81],
    },
    ArgMask {
        name: "DSTDEV",
        period: 1,
        head: &[0x8, 0xb, 0xa],
    },
    ArgMask {
        name: "DSTDEVP",
        period: 1,
        head: &[0x8, 0xb, 0xa],
    },
    ArgMask {
        name: "DSUM",
        period: 1,
        head: &[0x8, 0xb, 0xa],
    },
    ArgMask {
        name: "DURATION",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "DVAR",
        period: 1,
        head: &[0x8, 0xb, 0xa],
    },
    ArgMask {
        name: "DVARP",
        period: 1,
        head: &[0x8, 0xb, 0xa],
    },
    ArgMask {
        name: "EDATE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "EFFECT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ENCODEURL",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "EOMONTH",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ERF",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ERF.PRECISE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ERFC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ERFC.PRECISE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ERROR.TYPE",
        period: 1,
        head: &[0x17],
    },
    ArgMask {
        name: "EVEN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "EXACT",
        period: 1,
        head: &[0x800002],
    },
    ArgMask {
        name: "EXP",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "EXPAND",
        period: 1,
        head: &[0x140, 0x81, 0x81, 0x8001d7],
    },
    ArgMask {
        name: "EXPON.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "EXPONDIST",
        period: 1,
        head: &[0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "F.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "F.DIST.RT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "F.INV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "F.INV.RT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "F.TEST",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "FACT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "FACTDOUBLE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "FDIST",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "FIELDVALUE",
        period: 1,
        head: &[0x800017, 0x2],
    },
    ArgMask {
        name: "FILTER",
        period: 1,
        head: &[0x48, 0x48, 0xd7],
    },
    ArgMask {
        name: "FILTERXML",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "FIND",
        period: 1,
        head: &[0x2, 0x2, 0x1],
    },
    ArgMask {
        name: "FINDB",
        period: 1,
        head: &[0x2, 0x2, 0x1],
    },
    ArgMask {
        name: "FINV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "FISHER",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "FISHERINV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "FIXED",
        period: 1,
        head: &[0x1, 0x81, 0x4],
    },
    ArgMask {
        name: "FLOOR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "FLOOR.MATH",
        period: 1,
        head: &[0x1, 0x81],
    },
    ArgMask {
        name: "FLOOR.PRECISE",
        period: 1,
        head: &[0x1, 0x81],
    },
    ArgMask {
        name: "FORECAST",
        period: 1,
        head: &[0x1, 0x40],
    },
    ArgMask {
        name: "FORECAST.ETS",
        period: 1,
        head: &[0x1, 0x48, 0x48, 0x81],
    },
    ArgMask {
        name: "FORECAST.ETS.CONFINT",
        period: 1,
        head: &[0x1, 0x48, 0x48, 0x81],
    },
    ArgMask {
        name: "FORECAST.ETS.SEASONALITY",
        period: 1,
        head: &[0x48, 0x48, 0x81],
    },
    ArgMask {
        name: "FORECAST.ETS.STAT",
        period: 1,
        head: &[0x48, 0x48, 0x1, 0x81],
    },
    ArgMask {
        name: "FORECAST.LINEAR",
        period: 1,
        head: &[0x1, 0x40],
    },
    ArgMask {
        name: "FORMULATEXT",
        period: 1,
        head: &[0x8],
    },
    ArgMask {
        name: "FREQUENCY",
        period: 1,
        head: &[0x48],
    },
    ArgMask {
        name: "FTEST",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "FV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "FVSCHEDULE",
        period: 1,
        head: &[0x9f, 0xdf],
    },
    ArgMask {
        name: "GAMMA",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "GAMMA.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "GAMMA.INV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "GAMMADIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "GAMMAINV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "GAMMALN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "GAMMALN.PRECISE",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "GAUSS",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "GCD",
        period: 1,
        head: &[0xdf],
    },
    ArgMask {
        name: "GEOMEAN",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "GESTEP",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "GETPIVOTDATA",
        period: 2,
        head: &[0xa, 0xa, 0x2, 0x97],
    },
    ArgMask {
        name: "GROWTH",
        period: 1,
        head: &[0x48, 0xc8, 0xc8, 0x8c],
    },
    ArgMask {
        name: "HARMEAN",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "HEX2BIN",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "HEX2DEC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "HEX2OCT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "HLOOKUP",
        period: 1,
        head: &[0x800007, 0x49, 0x49, 0x4],
    },
    ArgMask {
        name: "HOUR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "HSTACK",
        period: 1,
        head: &[0x48],
    },
    ArgMask {
        name: "HYPERLINK",
        period: 1,
        head: &[0x2, 0x47],
    },
    ArgMask {
        name: "HYPGEOM.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "HYPGEOMDIST",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "IF",
        period: 1,
        head: &[0x44, 0x80007f],
    },
    ArgMask {
        name: "IFERROR",
        period: 1,
        head: &[0x57, 0x7f],
    },
    ArgMask {
        name: "IFNA",
        period: 1,
        head: &[0x57, 0x7f],
    },
    ArgMask {
        name: "IFS",
        period: 2,
        head: &[0x54, 0x7f],
    },
    ArgMask {
        name: "IMABS",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMAGE",
        period: 1,
        head: &[0x2, 0x82, 0x81],
    },
    ArgMask {
        name: "IMAGINARY",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMARGUMENT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMCONJUGATE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMCOS",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMCOSH",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMCOT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMCSC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMCSCH",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMDIV",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMEXP",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMLN",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMLOG10",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMLOG2",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMPOWER",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMPRODUCT",
        period: 1,
        head: &[0xdf],
    },
    ArgMask {
        name: "IMREAL",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMSEC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMSECH",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMSIN",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMSINH",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMSQRT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMSUB",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IMSUM",
        period: 1,
        head: &[0xdf],
    },
    ArgMask {
        name: "IMTAN",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "INDEX",
        period: 1,
        head: &[0x48, 0x1],
    },
    ArgMask {
        name: "INDIRECT",
        period: 1,
        head: &[0x2, 0x4],
    },
    ArgMask {
        name: "INFO",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "INT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "INTERCEPT",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "INTRATE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "IPMT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "IRR",
        period: 1,
        head: &[0x48, 0x1],
    },
    ArgMask {
        name: "ISBLANK",
        period: 1,
        head: &[0x117],
    },
    ArgMask {
        name: "ISERR",
        period: 1,
        head: &[0x17],
    },
    ArgMask {
        name: "ISERROR",
        period: 1,
        head: &[0x17],
    },
    ArgMask {
        name: "ISEVEN",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ISFORMULA",
        period: 1,
        head: &[0x8],
    },
    ArgMask {
        name: "ISLOGICAL",
        period: 1,
        head: &[0x117],
    },
    ArgMask {
        name: "ISNA",
        period: 1,
        head: &[0x17],
    },
    ArgMask {
        name: "ISNONTEXT",
        period: 1,
        head: &[0x117],
    },
    ArgMask {
        name: "ISNUMBER",
        period: 1,
        head: &[0x117],
    },
    ArgMask {
        name: "ISO.CEILING",
        period: 1,
        head: &[0x1, 0x81],
    },
    ArgMask {
        name: "ISODD",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ISOMITTED",
        period: 1,
        head: &[0x8003df],
    },
    ArgMask {
        name: "ISOWEEKNUM",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ISPMT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ISREF",
        period: 1,
        head: &[0x5f],
    },
    ArgMask {
        name: "ISTEXT",
        period: 1,
        head: &[0x117],
    },
    ArgMask {
        name: "ISTHAIDIGIT",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "KURT",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "LARGE",
        period: 1,
        head: &[0x49, 0x1],
    },
    ArgMask {
        name: "LCM",
        period: 1,
        head: &[0xdf],
    },
    ArgMask {
        name: "LEFT",
        period: 1,
        head: &[0x2, 0x11],
    },
    ArgMask {
        name: "LEFTB",
        period: 1,
        head: &[0x2, 0x11],
    },
    ArgMask {
        name: "LEN",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "LENB",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "LINEST",
        period: 1,
        head: &[0x48, 0xc8, 0x8c],
    },
    ArgMask {
        name: "LN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "LOG",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "LOG10",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "LOGEST",
        period: 1,
        head: &[0x48, 0xc8, 0x8c],
    },
    ArgMask {
        name: "LOGINV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "LOGNORM.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "LOGNORM.INV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "LOGNORMDIST",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "LOOKUP",
        period: 1,
        head: &[0x800007, 0x48],
    },
    ArgMask {
        name: "LOWER",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "MATCH",
        period: 1,
        head: &[0x800007, 0x800049, 0x9],
    },
    ArgMask {
        name: "MAX",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "MAXA",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "MAXIFS",
        period: 2,
        head: &[0x8, 0x8, 0x17],
    },
    ArgMask {
        name: "MDETERM",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "MDURATION",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "MEDIAN",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "MID",
        period: 1,
        head: &[0x2, 0x1],
    },
    ArgMask {
        name: "MIDB",
        period: 1,
        head: &[0x2, 0x1],
    },
    ArgMask {
        name: "MIN",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "MINA",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "MINIFS",
        period: 2,
        head: &[0x8, 0x8, 0x17],
    },
    ArgMask {
        name: "MINUTE",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "MINVERSE",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "MIRR",
        period: 1,
        head: &[0x48, 0x1],
    },
    ArgMask {
        name: "MMULT",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "MOD",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "MODE",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "MODE.MULT",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "MODE.SNGL",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "MONTH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "MROUND",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "MULTINOMIAL",
        period: 1,
        head: &[0xdf],
    },
    ArgMask {
        name: "MUNIT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "N",
        period: 1,
        head: &[0xf],
    },
    ArgMask {
        name: "NEGBINOM.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "NEGBINOMDIST",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "NETWORKDAYS",
        period: 1,
        head: &[0x9f, 0x9f, 0xdf],
    },
    ArgMask {
        name: "NETWORKDAYS.INTL",
        period: 1,
        head: &[0x9f, 0x9f, 0x93, 0xdf],
    },
    ArgMask {
        name: "NOMINAL",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "NORM.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "NORM.INV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "NORM.S.DIST",
        period: 1,
        head: &[0x1, 0x4],
    },
    ArgMask {
        name: "NORM.S.INV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "NORMDIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "NORMINV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "NORMSDIST",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "NORMSINV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "NOT",
        period: 1,
        head: &[0x4],
    },
    ArgMask {
        name: "NPER",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "NPV",
        period: 1,
        head: &[0x1, 0x49],
    },
    ArgMask {
        name: "NUMBERSTRING",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "NUMBERVALUE",
        period: 1,
        head: &[0x2, 0x82],
    },
    ArgMask {
        name: "OCT2BIN",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "OCT2DEC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "OCT2HEX",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ODD",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ODDFPRICE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ODDFYIELD",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ODDLPRICE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "ODDLYIELD",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "OFFSET",
        period: 1,
        head: &[0x8, 0x81],
    },
    ArgMask {
        name: "OR",
        period: 1,
        head: &[0x4c],
    },
    ArgMask {
        name: "PDURATION",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "PEARSON",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "PERCENTILE",
        period: 1,
        head: &[0x49, 0x1],
    },
    ArgMask {
        name: "PERCENTILE.EXC",
        period: 1,
        head: &[0x49, 0x1],
    },
    ArgMask {
        name: "PERCENTILE.INC",
        period: 1,
        head: &[0x49, 0x1],
    },
    ArgMask {
        name: "PERCENTRANK",
        period: 1,
        head: &[0x49, 0x1, 0x81],
    },
    ArgMask {
        name: "PERCENTRANK.EXC",
        period: 1,
        head: &[0x49, 0x1, 0x81],
    },
    ArgMask {
        name: "PERCENTRANK.INC",
        period: 1,
        head: &[0x49, 0x1, 0x81],
    },
    ArgMask {
        name: "PERMUT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "PERMUTATIONA",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "PHI",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "PHONETIC",
        period: 1,
        head: &[0x8],
    },
    ArgMask {
        name: "PMT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "POISSON",
        period: 1,
        head: &[0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "POISSON.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "POWER",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "PPMT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "PRICE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "PRICEDISC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "PRICEMAT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "PROB",
        period: 1,
        head: &[0x40, 0x40, 0x1, 0x81],
    },
    ArgMask {
        name: "PRODUCT",
        period: 1,
        head: &[0xc9],
    },
    ArgMask {
        name: "PROPER",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "PV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "QUARTILE",
        period: 1,
        head: &[0x49, 0x1],
    },
    ArgMask {
        name: "QUARTILE.EXC",
        period: 1,
        head: &[0x49, 0x1],
    },
    ArgMask {
        name: "QUARTILE.INC",
        period: 1,
        head: &[0x49, 0x1],
    },
    ArgMask {
        name: "QUOTIENT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "RADIANS",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "RANDARRAY",
        period: 1,
        head: &[0x81, 0x81, 0x81, 0x81, 0x84],
    },
    ArgMask {
        name: "RANDBETWEEN",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "RANK",
        period: 1,
        head: &[0x1, 0x8, 0x4],
    },
    ArgMask {
        name: "RANK.AVG",
        period: 1,
        head: &[0x1, 0x8, 0x4],
    },
    ArgMask {
        name: "RANK.EQ",
        period: 1,
        head: &[0x1, 0x8, 0x4],
    },
    ArgMask {
        name: "RATE",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "RECEIVED",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "REPLACE",
        period: 1,
        head: &[0x2, 0x1, 0x1, 0x2],
    },
    ArgMask {
        name: "REPLACEB",
        period: 1,
        head: &[0x2, 0x1, 0x1, 0x2],
    },
    ArgMask {
        name: "REPT",
        period: 1,
        head: &[0x2, 0x1],
    },
    ArgMask {
        name: "RIGHT",
        period: 1,
        head: &[0x2, 0x11],
    },
    ArgMask {
        name: "RIGHTB",
        period: 1,
        head: &[0x2, 0x11],
    },
    ArgMask {
        name: "ROMAN",
        period: 1,
        head: &[0x1, 0x5],
    },
    ArgMask {
        name: "ROUND",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ROUNDBAHTDOWN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ROUNDBAHTUP",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ROUNDDOWN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ROUNDUP",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "ROW",
        period: 1,
        head: &[0x8],
    },
    ArgMask {
        name: "ROWS",
        period: 1,
        head: &[0x48],
    },
    ArgMask {
        name: "RRI",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "RSQ",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "SEARCH",
        period: 1,
        head: &[0x2, 0x2, 0x1],
    },
    ArgMask {
        name: "SEARCHB",
        period: 1,
        head: &[0x2, 0x2, 0x1],
    },
    ArgMask {
        name: "SEC",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "SECH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "SECOND",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "SEQUENCE",
        period: 1,
        head: &[0x81],
    },
    ArgMask {
        name: "SERIESSUM",
        period: 1,
        head: &[0x9f, 0x9f, 0x9f, 0xdf],
    },
    ArgMask {
        name: "SHEET",
        period: 1,
        head: &[0x4a],
    },
    ArgMask {
        name: "SHEETS",
        period: 1,
        head: &[0x48],
    },
    ArgMask {
        name: "SIGN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "SIN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "SINGLE",
        period: 1,
        head: &[0x8003cf],
    },
    ArgMask {
        name: "SINH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "SKEW",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "SKEW.P",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "SLN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "SLOPE",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "SMALL",
        period: 1,
        head: &[0x49, 0x1],
    },
    ArgMask {
        name: "SORT",
        period: 1,
        head: &[0x140, 0xc0, 0xc0, 0x4],
    },
    ArgMask {
        name: "SORTBY",
        period: 2,
        head: &[0x140, 0x140, 0x81],
    },
    ArgMask {
        name: "SQRT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "SQRTPI",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "STANDARDIZE",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "STDEV",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "STDEV.P",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "STDEV.S",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "STDEVA",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "STDEVP",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "STDEVPA",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "STEYX",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "STOCKHISTORY",
        period: 1,
        head: &[0x800002, 0x1, 0x81],
    },
    ArgMask {
        name: "SUBSTITUTE",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "SUBTOTAL",
        period: 1,
        head: &[0x1, 0x8],
    },
    ArgMask {
        name: "SUM",
        period: 1,
        head: &[0x800049],
    },
    ArgMask {
        name: "SUMIF",
        period: 2,
        head: &[0x8, 0x17],
    },
    ArgMask {
        name: "SUMIFS",
        period: 2,
        head: &[0x8, 0x8, 0x17],
    },
    ArgMask {
        name: "SUMPRODUCT",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "SUMSQ",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "SUMX2MY2",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "SUMX2PY2",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "SUMXMY2",
        period: 1,
        head: &[0x40],
    },
    ArgMask {
        name: "SWITCH",
        period: 1,
        head: &[0x57, 0x7f],
    },
    ArgMask {
        name: "SYD",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "T",
        period: 1,
        head: &[0xf],
    },
    ArgMask {
        name: "T.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "T.DIST.2T",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "T.DIST.RT",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "T.INV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "T.INV.2T",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "T.TEST",
        period: 1,
        head: &[0x40, 0x40, 0x1],
    },
    ArgMask {
        name: "TAKE",
        period: 1,
        head: &[0x48, 0x81],
    },
    ArgMask {
        name: "TAN",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "TANH",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "TBILLEQ",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "TBILLPRICE",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "TBILLYIELD",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "TDIST",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "TEXT",
        period: 1,
        head: &[0x800007, 0x2],
    },
    ArgMask {
        name: "TEXTAFTER",
        period: 1,
        head: &[0x2, 0x42, 0x81, 0x81, 0x81, 0x92],
    },
    ArgMask {
        name: "TEXTBEFORE",
        period: 1,
        head: &[0x2, 0x42, 0x81, 0x81, 0x81, 0x92],
    },
    ArgMask {
        name: "TEXTJOIN",
        period: 1,
        head: &[0xca, 0x84, 0xca],
    },
    ArgMask {
        name: "TEXTSPLIT",
        period: 1,
        head: &[0x2, 0xc2, 0xc2, 0x84, 0x81, 0x8001d7],
    },
    ArgMask {
        name: "THAIDAYOFWEEK",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "THAIDIGIT",
        period: 1,
        head: &[0x3],
    },
    ArgMask {
        name: "THAIMONTHOFYEAR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "THAINUMSOUND",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "THAINUMSTRING",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "THAISTRINGLENGTH",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "THAIYEAR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "TIME",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "TIMEVALUE",
        period: 1,
        head: &[0x3],
    },
    ArgMask {
        name: "TINV",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "TOCOL",
        period: 1,
        head: &[0x48, 0x81, 0x84],
    },
    ArgMask {
        name: "TOROW",
        period: 1,
        head: &[0x48, 0x81, 0x84],
    },
    ArgMask {
        name: "TRANSPOSE",
        period: 1,
        head: &[0x47],
    },
    ArgMask {
        name: "TREND",
        period: 1,
        head: &[0x48, 0xc8, 0xc8, 0x8c],
    },
    ArgMask {
        name: "TRIM",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "TRIMMEAN",
        period: 1,
        head: &[0x49, 0x1],
    },
    ArgMask {
        name: "TRUNC",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "TTEST",
        period: 1,
        head: &[0x40, 0x40, 0x1],
    },
    ArgMask {
        name: "TYPE",
        period: 1,
        head: &[0x57],
    },
    ArgMask {
        name: "UNICHAR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "UNICODE",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "UNIQUE",
        period: 1,
        head: &[0x140, 0x4],
    },
    ArgMask {
        name: "UPPER",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "USDOLLAR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "VALUE",
        period: 1,
        head: &[0x7],
    },
    ArgMask {
        name: "VALUETOTEXT",
        period: 1,
        head: &[0x800117, 0x1],
    },
    ArgMask {
        name: "VAR",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "VAR.P",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "VAR.S",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "VARA",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "VARP",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "VARPA",
        period: 1,
        head: &[0x49],
    },
    ArgMask {
        name: "VDB",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "VLOOKUP",
        period: 1,
        head: &[0x800007, 0x49, 0x49, 0x4],
    },
    ArgMask {
        name: "VSTACK",
        period: 1,
        head: &[0x48],
    },
    ArgMask {
        name: "WEBSERVICE",
        period: 1,
        head: &[0x2],
    },
    ArgMask {
        name: "WEEKDAY",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "WEEKNUM",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "WEIBULL",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "WEIBULL.DIST",
        period: 1,
        head: &[0x1, 0x1, 0x1, 0x4],
    },
    ArgMask {
        name: "WORKDAY",
        period: 1,
        head: &[0x9f, 0x9f, 0xdf],
    },
    ArgMask {
        name: "WORKDAY.INTL",
        period: 1,
        head: &[0x9f, 0x9f, 0x93, 0xdf],
    },
    ArgMask {
        name: "WRAPCOLS",
        period: 1,
        head: &[0x40, 0x1, 0x800197],
    },
    ArgMask {
        name: "WRAPROWS",
        period: 1,
        head: &[0x40, 0x1, 0x800197],
    },
    ArgMask {
        name: "XIRR",
        period: 1,
        head: &[0xdf, 0xdf, 0x9f],
    },
    ArgMask {
        name: "XLOOKUP",
        period: 1,
        head: &[0x800107, 0x48, 0x48, 0x8001df, 0x81],
    },
    ArgMask {
        name: "XMATCH",
        period: 1,
        head: &[0x800107, 0x48, 0x81],
    },
    ArgMask {
        name: "XNPV",
        period: 1,
        head: &[0x9f, 0xdf],
    },
    ArgMask {
        name: "XOR",
        period: 1,
        head: &[0x4c],
    },
    ArgMask {
        name: "YEAR",
        period: 1,
        head: &[0x1],
    },
    ArgMask {
        name: "YEARFRAC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "YIELD",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "YIELDDISC",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "YIELDMAT",
        period: 1,
        head: &[0x9f],
    },
    ArgMask {
        name: "Z.TEST",
        period: 1,
        head: &[0x49, 0x1],
    },
    ArgMask {
        name: "ZTEST",
        period: 1,
        head: &[0x49, 0x1],
    },
];
