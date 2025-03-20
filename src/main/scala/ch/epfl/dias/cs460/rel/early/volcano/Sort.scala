package ch.epfl.dias.cs460.rel.early.volcano

import ch.epfl.dias.cs460.helpers.builder.skeleton
import ch.epfl.dias.cs460.helpers.rel.RelOperator.{Elem, Tuple}
import org.apache.calcite.rel.RelCollation

import scala.jdk.CollectionConverters._

/**
  * @inheritdoc
  * @see [[ch.epfl.dias.cs460.helpers.builder.skeleton.Sort]]
  * @see [[ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator]]
  */
class Sort protected (
    input: ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator,
    collation: RelCollation,
    offset: Option[Int],
    fetch: Option[Int]
) extends skeleton.Sort[
      ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator
    ](input, collation, offset, fetch)
    with ch.epfl.dias.cs460.helpers.rel.early.volcano.Operator {
  /**
    * Hint: See superclass documentation for info on collation i.e.
    * sort keys and direction
    */

  private val numberOfValue:Int = fetch match
    case Some(value) => value
    case None => Int.MaxValue

  private val offsetNumber:Int = offset match
    case Some(value) => value
    case None => 0

  private var outputList:List[Option[(Long, Tuple)]] = Nil


  /**
    * @inheritdoc
    */
  override def open(): Unit = {
    //INITIALIZE
    input.open()

    // GET THE DATA
    var valuesToExtract = collation.getKeys.toIntArray.sorted
    var j = 0
    for (j <- 0 until offsetNumber) {
      valuesToExtract = valuesToExtract.tail // This for loop let's us not take into account the offset.
    }
    val listOfImportantKeys = valuesToExtract.clone()


    val bufferOfValues: scala.collection.mutable.Buffer[(Long,Tuple)] = scala.collection.mutable.Buffer[(Long,Tuple)]()
    var t = input.next()
    var i:Long = 0
    //Extract the right number of data required
    while(t.isDefined && i < numberOfValue && !valuesToExtract.isEmpty) {


      if(i == valuesToExtract.head) {
        bufferOfValues.append((i, t.get))
        valuesToExtract = valuesToExtract.tail
      }

      i += 1
      t = input.next()
    }



    //Goal : Order the data correctly
    var valueList = bufferOfValues.toList
    listOfImportantKeys.foreach(a => outputList = valueList.find((b,_) => a == b) :: outputList)



  }

  /**
    * @inheritdoc
    */
  override def next(): Option[Tuple] = {
    if (outputList.isEmpty) {
      print("AAAA EMPTY")
      None
    } else {
      outputList.head match
        case Some(value) => value match
          case (a, b) => Some(b)
          case _ => print("AAAAAAAAAAAAAAAAAAAAAAAAAAa"); None
        case _ => None
    }
  }

  /**
    * @inheritdoc
    */
  override def close(): Unit = {
    input.close()
    outputList = Nil
  }
}
