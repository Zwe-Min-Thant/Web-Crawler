import java.net.URL
import scala.concurrent.{Await, ExecutionContext, Future}
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration.*
import org.jsoup.*

import scala.jdk.CollectionConverters.*
import java.util.concurrent.ConcurrentHashMap
import scala.collection.mutable
import scala.util.Try

object Crawler {




  sealed case class WebStats(
    // the total number of (unique) files found
    numFiles: Int,
    // the total number of (unique) file extensions (.jpg is different from .jpeg)
    numExts: Int,
    // a map storing the total number of files for each extension.
    extCounts: Map[String, Int],
    // the total number of words in all html files combined, excluding
    // all html tags, attributes and html comments.
    totalWordCount: Long
  )

  sealed case class PageStats
  (FileExtension: Option[String],
   totalWordCount: Long,
   nextFrontier: Set[String]
  )

  var accWebStats: WebStats = this.synchronized(WebStats(0, 0, Map(), 0L))

  //function to get rid of fragments.
  def fragmentRemover(curURL: URL): URL = {
    new URL(curURL.getProtocol, curURL.getHost, curURL.getPort, curURL.getPath)
  }

  def getFileextension(URL: URL): Option[String] = {
    val fileName = URL.getFile
    val index = fileName.lastIndexOf(".")
    val lastSlash = fileName.lastIndexOf("/")
    if (index > 0 && index < fileName.length - 1 && index > lastSlash){
      Option(fileName.substring(index + 1).toLowerCase)
    }
    else None
  }

  val visited: mutable.Set[String] = ConcurrentHashMap.newKeySet[String]().asScala

  //not tail recursive
  def BFS(curFrontier: List[String],
          allStats: List[PageStats],
          basePath: String)
         (implicit ec:ExecutionContext): Future[List[PageStats]] = curFrontier match {
    case Nil => Future.successful(allStats)
    case _ =>
      val futurePageStats = curFrontier.map(x => processURL(basePath, x))
      val completedPageStats = Future.sequence(futurePageStats)
      completedPageStats.flatMap { completedPageStats =>
        val newAllStats = allStats ::: completedPageStats
        val newLinks = completedPageStats.flatMap(_.nextFrontier).distinct
        BFS(newLinks, newAllStats, basePath)
      }

  }


  def processURL(basePath: String, curURL: String): Future[PageStats] = {
    Future {
      val URLwithoutFragments = fragmentRemover(new URL(curURL))
      val FileExtension = getFileextension(URLwithoutFragments)

      Try {
          val doc = Jsoup.connect(curURL).get()
          val allText = doc.body.text.toLowerCase()
          val totalWords = allText.split("\\s+").filter(_.nonEmpty).count(x => x.head.isLower && x.head.isLetter)

          val allAbsoluteLinks = doc.select("a[href]").asScala.map(_.attr("abs:href"))
          val validLinks = allAbsoluteLinks.filter(link => link.startsWith("http://") || link.startsWith("https://"))
          val allLinks = validLinks.map(x => fragmentRemover(new URL(x)).toString).toList
          val cananoicalBase = fragmentRemover(new URL(basePath)).toString
          val nextFrontier = allLinks.flatMap(rawLinks => {
            if rawLinks.startsWith(cananoicalBase) && visited.add(rawLinks) then
              Some(rawLinks)
            else None
          }
          ).toSet
          nextFrontier.filter(x => !(x == "html"))
          PageStats(FileExtension, totalWords, nextFrontier)
        }.getOrElse {
        PageStats(FileExtension, 0L, Set.empty)
      }
    }
  }

  def crawlForStats(basePath: String): WebStats = {
    visited.add(basePath)
    val initialFrontier = List(basePath)
    val allStats = BFS(initialFrontier, List.empty, basePath)
    val finalStatsList = Await.result(allStats, Duration.Inf)
    val webStats = WebStats(0, 0, Map.empty, 0L)
    val combinedWebStats = finalStatsList.foldLeft(webStats){
      (acc, PageStats) =>
        val newWordCount = acc.totalWordCount + PageStats.totalWordCount
        val newExtCounts = PageStats.FileExtension match {
          case Some(ext) =>
            val currenCount = acc.extCounts.getOrElse(ext, 0)
            acc.extCounts + (ext -> (currenCount + 1))
          case None => acc.extCounts
        }

        val newNumFiles = acc.numFiles + 1

        acc.copy(numFiles = newNumFiles, extCounts = newExtCounts, totalWordCount = newWordCount)
    }

    val finalWebStats = combinedWebStats.copy(numExts = combinedWebStats.extCounts.keySet.size)
    finalWebStats
  }

  def main(args: Array[String]) = {
    val sampleBasePath = "https://cs.muic.mahidol.ac.th/courses/ooc/api/"
    val ws = crawlForStats(sampleBasePath)

    println(ws)
  }
}






