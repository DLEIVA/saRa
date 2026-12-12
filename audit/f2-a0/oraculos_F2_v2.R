# Referencias independientes del candidato; ejecutar con Rscript --vanilla.
# No carga saRa. No constituye aceptación productiva.
set.seed(20261212)
n <- 36L
x <- seq(-1,1,length.out=n); z <- sin(seq_len(n)); f <- factor(rep(c('A','B','C'),12))
y <- 2+x-0.4*z+as.numeric(f)/3+sin(seq_len(n)*1.7)/10
D <- data.frame(id=100L+seq_len(n),y,x,z,f)
P <- data.frame(x=c(-.7,.2,.9),z=c(.4,-.3,.5),f=factor(c('A','B','C'),levels=levels(f)))
fit <- function(M,y) lm.fit(M,y)
close <- function(a, b, tol = 1e-9) {
    stopifnot(is.numeric(a), is.numeric(b))
    stopifnot(identical(dim(a), dim(b)))
    stopifnot(length(a) == length(b))

    result <- all.equal(
        as.numeric(a),
        as.numeric(b),
        tolerance = tol,
        check.attributes = FALSE
    )

    if (!isTRUE(result)) {
        print(result)
        stop("Numerical comparison failed.")
    }

    invisible(TRUE)
}
check <- function(id,expr) { force(expr); cat(id,': PASS referencia\n',sep='') }
ref <- list(data=D,profiles=P)
check('T01',{m<-model.matrix(~x,D); close(fit(m,y)$fitted.values,fitted(lm(y~x,D))); ref$T01<-m})
check('T02',{m<-cbind(1,x,z);close(fit(m,y)$fitted.values,fitted(lm(y~x+z,D)));ref$T02<-m})
check('T03',{m<-cbind(1,as.integer(f=='B'),as.integer(f=='C'));close(m,model.matrix(~f,D));ref$T03<-m})
check('T04',{m<-cbind(1,x,z,as.integer(f=='B'),as.integer(f=='C'));close(m,model.matrix(~x+z+f,D));ref$T04<-m})
check('T05',{close(fitted(lm(y~x+f,D)),fitted(lm(y~x+relevel(f,'B'),D)))})
check('T06',{m<-cbind(x,x^2,x^3);close(m,poly(x,3,raw=TRUE));ref$T06<-m})
check('T07',{b<-poly(x,3);close(crossprod(b),diag(3));close(colSums(b),rep(0,3));ref$T07<-b})
check('T08',{close(fitted(lm(y~poly(x,3),D)),fitted(lm(y~poly(x,3,raw=TRUE),D)))})
check('T09',{v<-x-mean(x);close(fitted(lm(y~v+I(v^2)+I(v^3))),fitted(lm(y~x+I(x^2)+I(x^3))));ref$T09<-cbind(v,v^2,v^3)})
check('T10',{stopifnot(inherits(try(poly(rep(1:2,3),3),silent=TRUE),'try-error'))})
check('T11',{b<-splines::bs(x,df=4);stopifnot(ncol(b)==4);ref$T11<-b})
check('T12',{b<-splines::ns(x,df=4);stopifnot(ncol(b)==4);ref$T12<-b})
check('T13',{b<-splines::ns(x,knots=c(-.4,.4),Boundary.knots=c(-1,1));stopifnot(ncol(b)==3);ref$T13<-b})
# T14: rechazo de parámetros es contrato del constructor; no asumir que R rechaza todas las opciones inválidas.
check('T15',{m<-cbind(x,x^2,z,x*z,x^2*z);stopifnot(ncol(m)==5);ref$T15<-m})
check('T16',{m<-cbind(x,x^2,z,z^2,z^3,x*z,x*z^2,x*z^3,x^2*z,x^2*z^2,x^2*z^3);stopifnot(ncol(m)==11);ref$T16<-m})
check('T17',{a<-cbind(x,x^2,x^3);b<-cbind(as.integer(f=='B'),as.integer(f=='C'));m<-cbind(a,b,a*b[,1],a*b[,2]);stopifnot(ncol(m)==11);ref$T17<-m})
check('T18',{m<-model.matrix(~x*z*f,D);stopifnot(ncol(m)==12);ref$T18<-m})
check('T19',{a<-splines::ns(x,df=4);m<-cbind(a*as.integer(f=='B'),a*as.integer(f=='C'));stopifnot(ncol(m)==8);ref$T19<-m})
check('T20',{ref$T20<-cbind(x^2*z);stopifnot(ncol(ref$T20)==1)})
# T21–T29: expectativas literales de estructura en matriz; requieren candidato para cotejo.
check('T30',{d<-D;d$z[3]<-NA; ids<-d$id[complete.cases(d[c('y','x','z')])];stopifnot(identical(ids,D$id[-3]));ref$T30<-ids})
check('T31',{ref$T31<-D$id[-c(2,7)];stopifnot(length(ref$T31)==34)})
check('T32',{v<-c(1e200,2,3);stopifnot(identical(is.finite(v^2),c(FALSE,TRUE,TRUE)))})
check('T33',{idx<-setdiff(seq_len(n),c(3,8)); b<-poly(x[idx],3);close(crossprod(b),diag(3));ref$T33<-list(ids=D$id[idx],basis=b)})
check('T34',{b<-poly(x,3);p<-predict(b,P$x);close(p,poly(P$x,3,coefs=attr(b,'coefs')));ref$T34<-p})
check('T35',{b<-ref$T12;p<-predict(b,P$x);close(p,splines::ns(P$x,knots=attr(b,'knots'),Boundary.knots=attr(b,'Boundary.knots'),intercept=attr(b,'intercept')));ref$T35<-p})
check('T36',{d<-D[D$f!='C',];m<-model.matrix(~x+f,d);stopifnot(all(m[,'fC']==0));ref$T36<-list(design=m,profile=c(1,.2,0,1))})
check('T37',{a<-cbind(P$x,P$x^2,P$x^3);b<-as.integer(P$f=='B');ref$T37<-cbind(a,b,a*b);stopifnot(ncol(ref$T37)==7)})
# T38–T40 requieren integración; reproducibilidad del oráculo se comprueba por repetición externa.
out<-commandArgs(TRUE); if(length(out)) saveRDS(ref,out[1],version=3,compress=FALSE)
cat('Referencias locales ejecutadas: 27/40 escenarios (parciales); T14, T21–T29, T38–T40 requieren cotejo de contrato/candidato.\n')
