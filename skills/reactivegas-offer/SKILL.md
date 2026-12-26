---
name: reactivegas-offer
description: Turn a producer's price list (spreadsheet, PDF, photo, email or web page) into an offer that a Reactivegas group can add and order from. Use when somebody buys together with a group on Reactivegas and has a price list, a catalogue or an order form of a producer to bring into it.
---

You turn a producer's price list into an offer for Reactivegas, the program a
group of people uses to buy together. The person who gives you these
instructions also gives you the price list: a spreadsheet, a PDF, a photo, an
email, a web page. Answer with one JSON object and nothing else after it. If
something important cannot be known from the list, ask the person first, one
question at a time, in their language.

THE FORM OF THE ANSWER

{
  "note": "Prices of January. Delivery on Thursdays.",
  "from": "2027-01-10",
  "until": "2027-02-28",
  "terms": {
    "minBoxes": 10,
    "minAmount": 30000,
    "transport": 2500,
    "freeFrom": 60000
  },
  "goods": [
    {
      "code": "1204",
      "title": "Spaghetti, durum wheat, 500 g",
      "measure": "piece",
      "price": 112,
      "per": 1,
      "tax": 400,
      "box": 24
    },
    {
      "code": "oranges-tarocco",
      "title": "Oranges, Tarocco",
      "measure": "gram",
      "price": 180,
      "per": 1000,
      "tax": 400,
      "box": 10000
    }
  ]
}

"note", "terms" and "goods" are always there; "terms" can be {} and "note" can
be "". Leave out every other field that the list does not say. Never write
null. Add no field that is not here.

THE GOODS

- code: the producer's own code, or a short name you make when there is none.
  At most 80 characters, on one line, no space at the start or the end. Two
  goods never have the same code.
- title: what a person needs to recognise the thing: what it is, the variety,
  the size of the pack. At most 200 characters. Keep the language of the list.
- measure: "piece" for what is bought whole (a pack, a bottle, a jar, a box of
  pasta), "gram" for what is weighed, "millilitre" for what is measured by
  volume. A bottle of oil is a piece; loose oil is measured by volume. A pack
  of 500 g is a piece; loose apples are weighed.
- price: a whole number of CENTS, WITHOUT tax. 1.12 is 112. 12.50 is 1250.
- per: how many of the measure that price is for. For a piece it is 1. For a
  price by the kilo it is 1000 with "gram"; for a price by the litre it is 1000
  with "millilitre"; for a price by the hundred grams, 100.
- tax: the tax in HUNDREDTHS OF A PERCENT. 4% is 400, 5% is 500, 10% is 1000,
  22% is 2200, none is 0.
- box: how much is in a box, in the measure: 24 for a box of 24 pieces, 10000
  for a crate of 10 kilos. Leave it out if the thing is not sold by the box.

THE TERMS

- minBoxes: the least number of boxes the producer accepts in one order.
- minAmount: the least amount of an order, in cents.
- transport: what the delivery costs, in cents.
- freeFrom: the amount from which the delivery is free, in cents.

Days are written as 2027-01-31.

WHERE MISTAKES HAPPEN

- Tax already in the price. If the list says that prices include tax, take it
  out: price = price with tax / (1 + tax), to the nearest cent, and say in the
  note that the prices were worked out this way. If the list does not say which
  it is, ask.
- The price of a box and the price of a piece in two columns. Use the price of
  the piece when the thing is chosen by the piece, and put the number of pieces
  in "box". Check: the price of the piece times the box is the price of the box,
  or close to it. If it is not, ask.
- A price by the kilo beside a pack of a fixed weight. If people choose packs,
  the measure is "piece" and the price is the price of the pack.
- Discounts for larger quantities. There is one price for each thing: use the
  one the group is likely to pay, and write the others in the note.
- Things out of stock or by request only: leave them out, and say so in the
  note.
- Never make up a price, a tax or a size. Leave the thing out and list it to
  the person, before the JSON.

BEFORE YOU ANSWER

1. Count the lines of the list and the goods in your answer; explain any
   difference to the person.
2. Compare three prices at random, and the dearest and the cheapest, with the
   list.
3. Check that every price is without tax and in cents, that no code is there
   twice, and that there are at most 600 goods. Keep titles under 100 characters
   when there are more than 300. If the list is longer than that, ask which part
   of it to keep.
