# Lidl Data & AI – Case Study: Erweiterung des Süßwarensortiments

## Zielsetzung

Ziel der Case Study ist es, die Auswirkungen verschiedener Produkteigenschaften auf die Beliebtheit von Süßwaren zu untersuchen und daraus eine datenbasierte Empfehlung für die Entwicklung einer neuen Süßigkeit der Lidl-Eigenmarke abzuleiten.

Im Mittelpunkt stehen folgende Fragestellungen:

- Welche Produkteigenschaften hängen besonders stark mit der Beliebtheit zusammen?
- Welche Kombinationen von Eigenschaften sind besonders vielversprechend?
- Welche konkreten Eigenschaften sollte eine neue Süßigkeit aufweisen?

## Datengrundlage

Die Analyse basiert auf dem Datensatz **Candy Power Ranking** von FiveThirtyEight. 

**Datenquelle:** [FiveThirtyEight – Candy Power Ranking](https://github.com/fivethirtyeight/data/tree/master/candy-power-ranking)

**Variablenbeschreibung**

| **Header**       | **Description**                                              |
| ---------------- | ------------------------------------------------------------ |
| chocolate        | Does it contain chocolate?                                   |
| fruity           | Is it fruit flavored?                                        |
| caramel          | Is there caramel in the candy?                               |
| peanutalmondy    | Does it contain peanuts, peanut butter or almonds?           |
| nougat           | Does it contain nougat?                                      |
| crispedricewafer | Does it contain crisped rice, wafers, or a cookie component? |
| hard             | Is it a hard candy?                                          |
| bar              | Is it a candy bar?                                           |
| pluribus         | Is it one of many candies in a bag or box?                   |
| sugarpercent     | The percentile of sugar it falls under within the data set.  |
| pricepercent     | The unit price percentile compared to the rest of the set.   |
| winpercent       | The overall win percentage according to 269,000 matchups.    |

Die Produktmerkmale sind binär kodiert (0 = Nein, 1 = Ja). Die Variablen `sugarpercent` und `pricepercent` beschreiben die relative Position innerhalb des Datensatzes und entsprechen keinen absoluten Mengen- oder Preisangaben.

## Benötigte Materialien

- Analyse-Skript mit R
- Management-Summary-Slide mit PowerPoint
  
