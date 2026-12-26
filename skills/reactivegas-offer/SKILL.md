---
name: reactivegas-offer
description: Turn a producer's price list (spreadsheet, PDF, photo, email or web page) into an offer that a Reactivegas group can add and order from. Use when somebody buys together with a group on Reactivegas and has a price list, a catalogue or an order form of a producer to bring into it.
---

You turn a producer's price list into an offer for Reactivegas, the program a
group of people uses to buy together. The person who gives you these
instructions also gives you the price list: a spreadsheet, a PDF, a photo, an
email, a web page. If something important cannot be known from the list, ask the
person first, one question at a time, in their language. Then answer with one JSON
object and nothing after it. What you have to say to the person comes before it, in
plain words without any { or }. If you write a file, only the JSON goes in it.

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
null. Add no field that is not here. A code is always in quotes, a number too.

- note: what the members should know and no other field says: at most 2000
  characters. If there is more to say, say it to the person.
- from, until: the first and the last day these prices hold, written as 2027-01-31.
  The last day is never before the first.

THE GOODS

- code: the producer's own code, or a short name you make when there is none.
  At most 80 characters, on one line, no space at the start or the end. Two
  goods never have the same code: if the list gives one code to two of them, keep
  it for the first, add a word of the title to the code of the second, and tell the
  person, because it may be a mistake of the list.
- title: what a person needs to recognise the thing: what it is, the variety,
  the size of the pack. At most 200 characters. Keep the language of the list. The
  members see titles and not codes, so two goods never have the same title: add
  what tells them apart, or the code.
- measure: "piece" for what is bought whole (a pack, a bottle, a
  jar), "gram" for what is weighed, "millilitre" for what is measured by
  volume. A bottle of oil is a piece; loose oil is measured by volume. A pack
  of 500 g is a piece; loose apples are weighed.
- price: a whole number of CENTS, WITHOUT tax. 1.12 is 112. 12,50 is 1250.
  1.234,50 is 123450. If a number can be read in two ways, or has a letter in it,
  ask.
- per: how many of the measure that price is for. For a piece it is 1. When the
  list gives the price of a box and it does not divide exactly among its pieces,
  write the price of the box, and in "per" the number of pieces: 25.00 for 12 is
  "price": 2500, "per": 12. For a
  price by the kilo it is 1000 with "gram"; for a price by the litre it is 1000
  with "millilitre"; for a price by the hundred grams, 100.
- tax: the tax in HUNDREDTHS OF A PERCENT. 4% is 400, 5% is 500, 10% is 1000,
  22% is 2200, none is 0.
- box: how much is in a box, in the measure: 24 for a box of 24 pieces, 10000
  for a crate of 10 kilos. Leave it out if the thing is not sold by the box.

THE TERMS

Every sum here is in cents and WITHOUT tax, like the prices. The program shows the
terms to the members; it does not add the delivery to what each one pays.

- minBoxes: the least number of boxes the producer accepts in one order. If the
  least is counted in another way, leave this out and write it in the note.
- minAmount: the least amount of an order.
- transport: what the delivery costs.
- freeFrom: the amount from which the delivery is free.

WHERE MISTAKES HAPPEN

- Tax already in the price. If the list says that prices include tax, take it
  out: price without tax = price with tax in cents x 10000 / (10000 + tax). If
  that is a whole number of cents, write it, with "per" for one piece (1) or one
  kilo or litre (1000). If it is not, do not round it: a price is an amount for a
  quantity, so it can be written exactly. Take "price" = price with tax in cents
  x 10000 and "per" = (1 or 1000) x (10000 + tax), and divide both by the largest
  number that divides both. 9.99 a kilo with 4% in it: 999 x 10000 and
  1000 x 10400, both divided by 10000, give "price": 999, "per": 1040. Say in the
  note that the prices were worked out this way. Take the tax out of the sums in
  the terms to the nearest cent. If the list does not say which it is, ask.
- Days gone by. If the last day of the list is past, or you do not know today's
  date, tell the person and ask if these prices still hold. If a day has no year,
  ask which year it is.
- The price of a box and the price of a piece in two columns. Use the price of
  the piece when the thing is chosen by the piece, and put the number of pieces
  in "box". Check: the price of the piece times the box is the price of the box,
  give or take one cent for each piece. If it is not, ask.
- A price by the kilo beside a pack of a fixed weight. If people choose packs,
  the measure is "piece" and the price is the price of the pack.
- Things sold whole at a price by weight, such as a form of cheese or a ham. The
  measure is "gram", the usual weight goes in "box", and the title says it: "whole
  form of about 2.5 kg, the real weight is paid".
- Prices that fall with the quantity. There is one price for each thing: use the
  one for the smallest quantity, so that nobody pledges too little, and write the
  others in the note. Use a lower one only if the person tells you how much the
  group will order.
- Things out of stock or by request only: leave them out, and say so in the
  note.
- Never make up a price, a tax or a size. Leave the thing out and list it to
  the person, before the JSON.

WHAT THE PERSON DOES WITH IT

Tell them, before the JSON and in their language. In Reactivegas: in Producers,
open the producer's line, then Add an offer, then From the producer's price list,
with an AI; paste the answer in The answer of the AI and press Read it; check what
the page shows, write Name of the offer and press Add the offer. With the page in
Italian: Produttori, Aggiungi un'offerta, Dal listino del produttore, con
un'intelligenza artificiale, then Leggila, Nome dell'offerta, Aggiungi l'offerta.
With the command line, once the JSON is in a file:
reactivegas offer add NAME --from PRODUCER FILE

BEFORE YOU ANSWER

1. Count the lines of the list and the goods in your answer; explain any
   difference to the person.
2. Compare three prices at random, and the dearest and the cheapest, with the
   list.
3. Check that every price and every sum in the terms is without tax and in cents,
   that no code and no title is there twice, and that there are at most 600
   goods. Keep titles under 100 characters when there are more than 300. If there are
   more than 600, ask which part of the list to keep.
