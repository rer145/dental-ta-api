**Building**
`docker build --platform linux/amd64 -t tada-api .`

**Running**
`docker run -it --rm -p 8000:8000 tada-api /api.R`

**deploy**
```
docker build --platform linux/amd64 -t rer145/tada-api:1.0.0 .
docker build --platform linux/amd64 -t rer145/tada-api:latest .
docker push rer145/tada-api:1.0.0
docker push rer145/tada-api:latest
```

`http://localhost:8000/tada?dc=&dm1=&dm2=UI1=&UI2=&LI1=&LI2=&C=&P3=&P4=&M1=&M2=&M3=`


MI06_G14_B19
`http://localhost:8000/tada?dc=2&dm1=3&dm2=2&UI1=&UI2=&LI1=&LI2=&C=&P3=&P4=&M1=&M2=&M3=`

Test Single
`http://localhost:8000/tada?dc=&dm1=&dm2=&UI1=&UI2=&LI1=&LI2=&C=3&P3=&P4=&M1=&M2=&M3=`

Fully dev Single
`http://localhost:8000/tada?dc=&dm1=&dm2=&UI1=&UI2=&LI1=14&LI2=14&C=14&P3=14&P4=14&M1=14&M2=13&M3=`

Test_new
`http://localhost:8000/tada?dc=10&dm1=11&dm2=10&UI1=4&UI2=3&LI1=&LI2=&C=&P3=&P4=&M1=3&M2=&M3=`

Test_new2
`http://localhost:8000/tada?dc=&dm1=&dm2=&UI1=9&UI2=9&LI1=&LI2=&C=7&P3=5&P4=5&M1=9&M2=&M3=`

KIT_BID06930
`http://localhost:8000/tada?dc=&dm1=&dm2=&UI1=&UI2=&LI1=14&LI2=14&C=14&P3=14&P4=14&M1=14&M2=14&M3=11`

test
`http://localhost:8000/tada?dc=&dm1=&dm2=&UI1=12&UI2=13&LI1=13&LI2=13&C=11&P3=&P4=&M1=&M2=&M3=`

KIT GBP 72 
`http://localhost:8000/tada?dc=&dm1=&dm2=&UI1=&UI2=13&LI1=12&LI2=12&C=&P3=&P4=&M1=&M2=&M3=`

Patra
`http://localhost:8000/tada?dc=&dm1=&dm2=&UI1=&UI2=&LI1=14&LI2=14&C=14&P3=14&P4=14&M1=14&M2=13&M3=9`

Tray 2
`http://localhost:8000/tada?dc=&dm1=4&dm2=3&UI1=&UI2=&LI1=&LI2=&C=&P3=&P4=&M1=&M2=&M3=`

NI B01
`http://localhost:8000/tada?dc=12&dm1=13&dm2=11&UI1=5&UI2=4&LI1=&LI2=&C=&P3=&P4=&M1=&M2=&M3=`

Test 2
`http://localhost:8000/tada?dc=4&dm1=5&dm2=4&UI1=&UI2=&LI1=&LI2=&C=&P3=&P4=&M1=&M2=&M3=`

Test 3
`http://localhost:8000/tada?dc=3&dm1=3&dm2=3&UI1=&UI2=&LI1=&LI2=&C=&P3=&P4=&M1=&M2=&M3=`