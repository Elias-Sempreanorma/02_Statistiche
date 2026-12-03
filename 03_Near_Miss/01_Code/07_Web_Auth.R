# Modalita' iframe: contratto di accesso identico alla dashboard 5SAN web.
# L'OTP viene verificato sul server. L'URL non assegna da solo permessi.
# Modalita' internal invariata; senza OTP_SECRET nessun accesso web.
verifica_accesso_portale <- function(query, coupon_autorizzati) {
  if(!requireNamespace("otp",quietly=TRUE)) return(NULL)
  secret <- trimws(Sys.getenv("OTP_SECRET"))
  if(!nzchar(secret)) return(NULL)
  coupon <- query[["coupon"]]
  codice <- query[["otp"]]
  if(is.null(coupon) || length(coupon)!=1L ||
     is.null(codice) || length(codice)!=1L) return(NULL)
  coupon <- trimws(as.character(coupon))
  codice <- trimws(as.character(codice))
  digits <- suppressWarnings(as.integer(Sys.getenv("OTP_DIGITS","6")))
  period <- suppressWarnings(as.numeric(Sys.getenv("OTP_PERIOD","30")))
  behind <- suppressWarnings(as.integer(Sys.getenv("OTP_BEHIND","1")))
  algorithm <- tolower(Sys.getenv("OTP_ALGORITHM","sha1"))
  if(is.na(digits) || digits<6L || digits>10L) return(NULL)
  if(is.na(period) || period<=0) return(NULL)
  if(is.na(behind) || behind<0L || behind>3L) return(NULL)
  if(!algorithm %in% c("sha1","sha256","sha512")) return(NULL)
  if(!nzchar(coupon) || !coupon %in% coupon_autorizzati ||
     !grepl(paste0("^\\d{",digits,"}$"),codice)) return(NULL)
  ok <- tryCatch({
    verifier <- otp::TOTP$new(secret=secret,digits=digits,
                              period=period,algorithm=algorithm)
    !is.null(verifier$verify(codice,behind=behind))
  },error=function(e) FALSE)
  if(!isTRUE(ok)) return(NULL)
  coupon
}
