INLA:::inla.my.update()

r=inla(y~1,data=data.frame(y=0), inla.call="remote")
summary(r)

r=inla(y~1,data=data.frame(y=0), inla.call="inla.remote")
summary(r)

inla.setOption(inla.call = "remote")
r=inla(y~1,data=data.frame(y=0))
summary(r)

inla.setOption(inla.call = "inla.remote")
r=inla(y~1,data=data.frame(y=0))
summary(r)

inla.setOption(inla.call = "/home/hrue/bin/inla.mkl.work")
r=inla(y~1,data=data.frame(y=0))
summary(r)

inla.setOption(inla.call = "inla.mkl.work")
r=inla(y~1,data=data.frame(y=0))
summary(r)

inla.setOption(inla.call = NULL)
r=inla(y~1,data=data.frame(y=0))
summary(r)


inla.setOption(inla.call = "inla.mkl.work")
r=inla(y~1,data=data.frame(y=0))
summary(r)

