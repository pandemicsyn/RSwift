# The very early dirty beginnings of RSwift 
# TODO: everything, close connections
# PRESENT: Authentication, Getting Acccount/Container/Object Info, 
# Creating & Deleting a container
# Beginnings of Object Listing.
# Retrieving a file, Getting CDN Container listing. CDN Enabling a container
# Enabling CDN log retention. 
#source("/Users/fhines/Documents/RSwift/RSwift.R")
library("RCurl")
library("rjson")

timeout <- 30

authurl <- c("https://auth.api.rackspacecloud.com/v1.0")
xstorageuser <- c("testuser")
xstoragepass <- c("sUp3rSekritApiKeyGoesHere")

PerformAuth <- function() {
  rhdr <- basicTextGatherer()
  result <- getURL(authurl, httpheader = c('x-storage-user' = xstorageuser, 'x-storage-pass' = xstoragepass), header = TRUE, headerfunction = rhdr$update, .opts = list(timeout = timeout))
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  storage.url <<- result.headers[1,"X-Storage-Url"]
  storage.token <<- result.headers[1,"X-Storage-Token"]
  storage.auth <<- result.headers[1,"X-Auth-Token"]
  cdn.mgmturl <<- result.headers[1, "X-CDN-Management-Url"]
  
  #need exception handling
  if(exists("storage.url")) {
  	return(TRUE)
  } else {
  	return(FALSE)	
  }
}

GetAccountInfo <- function() {
  rhdr <- basicTextGatherer()
  result <- getURL(storage.url, httpheader = c(storage.auth), header = TRUE, headerfunction = rhdr$update, customrequest = "HEAD", .opts = list(timeout = timeout))
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  account.object.count <<- result.headers[1,"X-Account-Object-Count"]
  account.bytes.used <<- result.headers[1,"X-Account-Bytes-Used"]
  account.container.count <<- result.headers[1,"X-Account-Container-Count"]
  
  #need exception handling
  if(exists("account.bytes.used")) {
  	return(TRUE)
  } else {
  	return(FALSE)
  }
}

CreateContainer <- function(container, debug=FALSE) {
  rhdr <- basicTextGatherer()
  h <- getCurlHandle()
  curlSetOpt(h, timeout = timeout)
  url <- paste(storage.url, container, sep="")
  result <- getURL(url, httpheader=c(storage.auth), header=TRUE, headerfunction=rhdr$update, customrequest="PUT", curl=h, nobody=TRUE, verbose=debug)
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  if (getCurlInfo(h)$response.code == 201) {
	print(result.headers)
	return(TRUE)
  } else if (getCurlInfo(h)$response.code == 202) {
  	print("202 Accepted")
  	return(TRUE)
  } else if (getCurlInfo(h)$response.code == 404) {
  	print("404 Container Not Found")
  	return(FALSE)
  } else {
  	print(paste("Request failed, encountered:", getCurlInfo(h)$response.code))
  	print(result)
  	return(FALSE)	
  }	
}

DeleteContainer <- function(container, debug=FALSE) {
  rhdr <- basicTextGatherer()
  h <- getCurlHandle()
  curlSetOpt(h, timeout = timeout)
  url <- paste(storage.url, container, sep="")
  result <- getURL(url, httpheader=c(storage.auth), header=TRUE, headerfunction=rhdr$update, customrequest="DELETE", curl=h, nobody=TRUE, verbose=debug)
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  if (getCurlInfo(h)$response.code == 204) {
	return(TRUE)
  } else if (getCurlInfo(h)$response.code == 404) {
  	print("404 Container Not Found")
  	return(FALSE)
  } else {
  	print(paste("Request failed, encountered:", getCurlInfo(h)$response.code))
  	print(result)
  	return(FALSE)	
  }	
}

ListObjects <- function(container, limit=NA, prefix=NA, marker=NA, debug=FALSE) {
  args <- c("/?format=json")
  if (is.na(marker)) {
  		print(marker)
  }
  if (is.na(limit)) {
  		print(marker)
  }
  if (is.na(prefix)) {
  		print(marker)
  }
  uri <- paste(container, args, sep="")
  rhdr <- basicTextGatherer()
  h <- getCurlHandle()
  curlSetOpt(h, timeout = timeout)
  url <- paste(storage.url, uri, sep="")
  result <- getURL(url, httpheader=c(storage.auth), header=TRUE, headerfunction=rhdr$update, customrequest="GET", curl=h, nobody=FALSE)
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  jdata <- fromJSON(strsplit(result, "\r\n\r\n")[[1]][2])
  container.listing <<- data.frame(jdata)
  if (getCurlInfo(h)$response.code == 200) { 
	print(result)
	return(TRUE)
  } else if (getCurlInfo(h)$response.code == 204) {
  	print("204 Container Empty")
  	return(TRUE)
  } else if (getCurlInfo(h)$response.code == 404) {
  	print("404 Container Not Found")
  	return(FALSE)
  } else {
  	print(paste("Request failed, encountered:", getCurlInfo(h)$response.code))
  	return(FALSE)
  }
}

#just sets cdn.containers to the data.frame of the json result
GetCDNContainers <- function() {
  uri <- c("/?format=json")
  rhdr <- basicTextGatherer()
  h <- getCurlHandle()
  curlSetOpt(h, timeout = timeout)
  url <- paste(cdn.mgmturl, uri, sep="")
  result <- getURL(url, httpheader=c(storage.auth), header=TRUE, headerfunction=rhdr$update, customrequest="GET", curl=h, nobody=FALSE)
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  jdata <- fromJSON(strsplit(result, "\r\n\r\n")[[1]][2])
  cdn.containers <<- data.frame(jdata)
  #need exception handling
  if(getCurlInfo(h)$response.code == 200) {
  	return(TRUE)
  } else if (getCurlInfo(h)$response.code == 204) {
  	print("204 No CDN Enabled Containers")
  	return(TRUE)
  } else {
  	return(FALSE)
  }
}

GetContainerInfo <-function(container, debug=FALSE) {
  rhdr <- basicTextGatherer()
  h <- getCurlHandle()
  curlSetOpt(h, timeout = timeout)
  url <- paste(storage.url, container, sep="")
  result <- getURL(url, httpheader=c(storage.auth), header=TRUE, headerfunction=rhdr$update, customrequest="HEAD", curl=h, nobody=TRUE, verbose=debug)
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  if (getCurlInfo(h)$response.code == 204) { 
	print(result.headers)
	return(TRUE)
  } else if (getCurlInfo(h)$response.code == 404) {
  	print("404 Container Not Found")
  	return(FALSE)
  } else {
  	print(paste("Request failed, encountered:", getCurlInfo(h)$response.code))
  	return(FALSE)	
  }
}

#Allows you to CDN enable a container
#cdnEnableContainer("/mycontainer")
cdnEnableContainer <-function(container, debug=FALSE) {
  rhdr <- basicTextGatherer()
  h <- getCurlHandle()
  curlSetOpt(h, timeout = timeout)
  url <- paste(cdn.mgmturl, container, sep="")
  result <- getURL(url, httpheader=c(storage.auth), header=TRUE, headerfunction=rhdr$update, customrequest="PUT", curl=h, nobody=TRUE, verbose=debug)
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  if (getCurlInfo(h)$response.code == 201) {
    cdn.uri <<- result.headers[1,"X-CDN-URI"]
	print(result.headers)
	return(TRUE)
  } else if (getCurlInfo(h)$response.code == 202) {
  	cdn.uri <<- result.headers[1,"X-CDN-URI"]
  	print("202 Accepted")
  	return(TRUE)
  } else if (getCurlInfo(h)$response.code == 404) {
  	print("404 Container Not Found")
  	return(FALSE)
  } else {
  	print(paste("Request failed, encountered:", getCurlInfo(h)$response.code))
  	print(result)
  	return(FALSE)	
  }
}

#disable or enable cdn log retention
#cdnLogRetention("/mycontainer", logretention=TRUE)
cdnLogRetention <-function(container, logretention=FALSE, debug=FALSE) {
  rhdr <- basicTextGatherer()
  h <- getCurlHandle()
  curlSetOpt(h, timeout = timeout)
  headers <- c(storage.auth, 'x-log-retention' = logretention)
  url <- paste(cdn.mgmturl, container, sep="")
  result <- getURL(url, httpheader=headers, header=TRUE, headerfunction=rhdr$update, customrequest="POST", curl=h, nobody=TRUE, verbose=debug)
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  if (getCurlInfo(h)$response.code == 202) {
    cdn.uri <<- result.headers[1,"X-CDN-URI"]
	return(TRUE)
  } else if (getCurlInfo(h)$response.code == 404) {
  	print("404 Container Not Found")
  	return(FALSE)
  } else {
  	print(paste("Request failed, encountered:", getCurlInfo(h)$response.code))
  	print(result)
  	return(FALSE)	
  }
}

GetObjectInfo <-function(container, object, debug=FALSE) {
  rhdr <- basicTextGatherer()
  h <- getCurlHandle()
  curlSetOpt(h, timeout = timeout)
  url <- paste(storage.url, container, object,  sep="")
  result <- getURL(url, httpheader=c(storage.auth), header=TRUE, headerfunction=rhdr$update, customrequest="HEAD", curl=h, nobody=TRUE, verbose=debug)
  result
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  if (getCurlInfo(h)$response.code == 200) { 
	return(result.headers)
  } else if (getCurlInfo(h)$response.code == 404) {
  	if(debug == TRUE) {
  	  print("404 File Not Found")
  	}
  	return(result.headers)
  } else {
  	if(debug == TRUE) {
  	  print(paste("Requested failed, encountered", getCurlInfo(h)$response.code))
  	}
  	return(FALSE)	
  }
}

#using getURLContent with BINARY=NA for now
GetObject <-function(container, object, debug=FALSE) {
  rhdr <- basicTextGatherer()
  h <- getCurlHandle()
  curlSetOpt(h, timeout = timeout)
  url <- paste(storage.url, container, object,  sep="")
  result <- getURLContent(url, httpheader=c(storage.auth), curl=h, verbose=debug, binary=NA)
  if (getCurlInfo(h)$response.code == 200) { 
	return(result)
  } else if (getCurlInfo(h)$response.code == 404) {
  	if(debug == TRUE) {
  	  print("404 File Not Found")
  	}
  	return(result)
  } else {
  	if(debug == TRUE) {
  	  print(paste("Requested failed, encountered", getCurlInfo(h)$response.code))
  	}
  	return(FALSE)	
  }
}



testGET <-function() {
  uri <- c("/rapitest")
  rhdr <- basicTextGatherer()
  h <- getCurlHandle()
  curlSetOpt(h, timeout = timeout)
  url <- paste(cdn.mgmturl, uri, sep="")
  result <- getURL(url, httpheader=c(storage.auth), header=TRUE, headerfunction=rhdr$update, customrequest="PUT", curl=h, nobody=TRUE)
  result.headers <- read.dcf(textConnection(paste(rhdr$value(NULL)[-1], collapse="")))
  return(result.headers)
}