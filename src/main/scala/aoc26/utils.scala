package aoc26

import cats.data.NonEmptyList

def groupByNEL[T, K](items: Iterable[T])(keyGen: T => K): Map[K, NonEmptyList[T]] = {
  items.foldLeft(Map.empty[K, NonEmptyList[T]]) { (map, item) => 
    val key = keyGen(item)
    
    map.updatedWith(key) {
      case None => Some(NonEmptyList.one(item))
      case Some(existingItems) => Some(existingItems.prepend(item))
    }
  }
}