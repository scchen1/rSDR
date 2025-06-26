fun_2d_plot<-function(datin,colors,title.name,x.var='V1',y.var='V2',group.var='group',group.name='group',
                      x.name="First SDR Direction",y.name="Second SDR Direction"){

  datin$x<-datin[,x.var]
  datin$y<-datin[,y.var]
  datin$group<-datin[,group.var]

  p2<-ggplot(datin, aes(x=V1, y=V2,color=group)) + geom_point(size=0.5)+
    labs(x=x.name,y=y.name,color='Group',
         title=title.name)+
    theme_bw()+
    theme(legend.direction = 'horizontal',
          legend.position = 'top',
          plot.title = element_text(size = rel(1)))
  if (is.null(colors)){
    p2<-p2+scale_color_jama()
  } else{
    p2<-p2+scale_color_manual(values=colors)
  }
  p2
}

