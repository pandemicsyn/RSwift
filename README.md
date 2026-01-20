RSwift: R API Bindings for OpenStack Swift Object Storage
==========================================================

This package provides R bindings for the OpenStack Swift object storage API, with additional support for Rackspace CloudFiles specific features like CDN operations.

## Dependencies

Requires the following R packages:
- RCurl
- rjson

Install with:
```r
install.packages(c("RCurl", "rjson"))
```

## Features

- Authentication
- Account/Container/Object information retrieval
- Container creation and deletion
- Object listing and retrieval
- Rackspace CloudFiles CDN operations (container listing, enabling CDN, log retention)

## TODO

- Improve error handling
- Refactor to avoid global variables
- Add more Swift API features
- Better documentation and examples

## Installation

Clone or download the repository and source the R file:

```r
source("RSwift.R")
```

#### Set your user and apikey:
    xstorageuser <- c("testuser")
    xstoragepass <- c("sUp3rSekritApiKeyGoesHere")

#### Make an auth call
    > PerformAuth()
    [1] TRUE
    > storage.url
    X-Storage-Url  "https://storage101.dfw1.clouddrive.com/v1/MossoCloudFS_9e7f94e2-ff60-47a6-89ae-42cf2d68ecc0" 
    > storage.auth
      X-Auth-Token "8d3bdafa-48da-448e-b39c-1586ced6025b" 
    > cdn.mgmturl
      X-CDN-Management-Url "https://cdn1.clouddrive.com/v1/MossoCloudFS_9e7f94e2-ff60-47a6-89ae-42cf2d68ecc0" 

#### Get an object
    > file <- GetObject("/rapitest", "/cdn-test.txt")

    # Get a list of CDN Containers
    > GetCDNContainers()
    [1] TRUE
    > typeof(cdn.containers)
    [1] "list"

    # Get your account info
    > GetAccountInfo()
    [1] TRUE
    > account.bytes.used
    X-Account-Bytes-Used 
         "498195347"

...and so forth.
