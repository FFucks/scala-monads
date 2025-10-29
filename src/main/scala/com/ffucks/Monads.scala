package com.ffucks

object Monads {

    case class SafeValue[+T](private val internalValue: T) {
        def get: T = synchronized{
            internalValue
        }

        def flatMap[S](transformer: T => SafeValue[S]): SafeValue[S] = synchronized{
            transformer(internalValue)
        }
    }

    //"external" API
    def gimmeSafeValue[T](value: T): SafeValue[T] = SafeValue(value)

    val safeString: SafeValue[String] = gimmeSafeValue("Scala is awesome")
    //extract
    val string = safeString.get
    //transform
    val upperString = string.toUpperCase()
    //wrap
    val upperSafeString =  SafeValue(upperString)

    //compressed:
    val upperSafeString2 = safeString.flatMap(s => SafeValue(s.toUpperCase()))

    //Examples

    //Example 1: census

    case class Person(firstName: String, lastName: String) {
        assert(firstName != null && lastName != null)
    }

    //census API
    def getPerson(firstName: String, lasName: String): Person =
        if (firstName != null) {
            if (lasName != null) {
                Person(firstName, lasName)
            } else {
                null
            }
        } else {
            null
        }

    def getPersonBetter(firstName: String, lastName: String): Option[Person] =
        Option(firstName).flatMap { fName =>
            Option(lastName).flatMap { lName =>
                Option(Person(fName, lName))
            }
        }

    def getPersonFor(firstName: String, lastName: String): Option[Person] = for {
        fName <- Option(firstName)
        lName <- Option(lastName)
    } yield Person(fName, lName)

}
