# Training to use classes as task of Day 2

# Create the following three S3 objects
point1D <- setClass("Point1D", slots = list(x = "numeric"))
point2D <- setClass("Point2D", slots = list(x = "numeric", y = "numeric"))
point3D <- setClass("Point3D", slots = list(x = "numeric",y = "numeric", 
                                            z = "numeric"))

setGeneric("point", function(point1, point2, ...) { # Why can I not say function (point1, ...)
  standardGeneric("point")
})


setMethod("point", signature = c(point1 = "Point1D", point2 = "Point1D"),
          function(point1, point2) {
            result <- (point1@x - point2@x)
            return(result)
          })

setMethod("point", signature = c(point1 = "Point2D", point2 = "Point2D"),
          function(point1, point2) {
            result <- sqrt((point1@x - point2@x)^2 + (point1@y - point2@y)^2)
            return(result)
          })

setMethod("point", signature = c(point1 = "Point3D", point2 = "Point3D"),
          function(point1, point2) {
            result <- sqrt((point1@x - point2@x)^2 + 
                             (point1@y - point2@y)^2 + 
                             (point1@z - point2@z)^2)
            return(result)
          })


my_1D <- vector("list", 10)
my_2D <- vector("list", 10)
my_3D <- vector("list", 10)

# We could add them all in one object in a way and lapply here right? But 
# might get tricky with the additional Point.D
for (i in 1:length(my_1D)) {
  my_1D[[i]] <- list(x = sample(1:10, 1))
  class(my_1D[[i]]) <- "Point1D"
}

for (i in 1:length(my_2D)) {
  my_2D[[i]] <- list(x = sample(1:10, 1))
  class(my_2D[[i]]) <- "Point2D"
}

for (i in 1:length(my_3D)) {
  my_3D[[i]] <- list(x = sample(1:10, 1))
  class(my_3D[[i]]) <- "Point3D"
}


point_distance <- function (origin, end_points) {
  distance <- c()
  for (a in 1:length(end_points)) {
    distance <- c(distance, point(origin,(end_points[[a]])))
  }
  return(distance)
}

point_distance(origin = point1D, my_1D)
# same for point_2D/my_2D and so on, but already didn't work. 

#I also have a hard time understanding the Why of each step. For instance, I 
#I don't understand how we try to fill our my_.D lists? And should I have
#created actual points at some step? I feel like I keep making functions but
#end up not really using them.


