import scala.jdk.CollectionConverters._
import scala.concurrent.{Await, Future, ExecutionContext}
import scala.concurrent.duration._
import java.util.concurrent.Executors

@main
  def main(): Unit =
    def bucketSort(min:Int, max:Int, data:Seq[Double], threadsNumber:Int):Seq[Double] = {
      val buckets = Array.fill(max - min + 1)(List.empty[Double])
      data.foreach { value =>
        val bucketIndex = ((value - min) * (buckets.length - 1) / (max - min)).toInt
        val safeIndex = Math.min(Math.max(bucketIndex, 0), buckets.length - 1)
        buckets(safeIndex) = value :: buckets(safeIndex)
      }

      val sortedBuckets = if (threadsNumber > 1) {
        val executor = Executors.newFixedThreadPool(threadsNumber)
        implicit val ec = ExecutionContext.fromExecutor(executor)
        try {
          val futures = buckets.map { bucket =>
            Future {
              if (bucket.length > 1) Sort(bucket) else bucket
            }
          }
          val result = Future.sequence(futures.toSeq)
          Await.result(result, Duration.Inf)
        } finally {
          executor.shutdown()
        }
      } else {
        buckets.map { bucket =>
          if (bucket.length > 1) Sort(bucket) else bucket
        }.toSeq
      }
      sortedBuckets.flatten
    }
    def Sort(bucket: List[Double]): List[Double] = {
      def insert(x: Double, sorted: List[Double]): List[Double] = sorted match {
        case Nil => List(x)
        case h :: t => if (x <= h) x :: sorted else h :: insert(x, t)
      }

      bucket.foldLeft(List.empty[Double])((sorted, x) => insert(x, sorted))
    }

    val a=0
    val b=10
    val seqlen = 300
    val rand = new java.util.Random()
    val Arr = new Array[Double](seqlen)
    for (i <- Arr.indices){
      Arr(i) = Math.round(rand.nextDouble(b)*1000) .toDouble/ 1000
    }
    var rs: Seq[Double] = Arr
    println(rs)
    var newdata = bucketSort(a,b,rs,3)
    println(newdata)