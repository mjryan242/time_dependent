Subject: A possible follow-on project using the QSBO price data

Hi Robert, Zhongchen,

I want to float a follow-on paper that uses the QSBO firm data we put together for the
price-setting paper, but asks a different question.

There is a 2022 paper by Dixon and Grimme in the European Economic Review that tries to pull apart
how much of firms' price-setting is "time-dependent" (firms review and reset prices on a schedule)
versus "state-dependent" (firms change price because their own costs or demand have moved). They use
a monthly German business survey and a multinomial logit. The clever part is that for each firm they
track how long it has been since that firm last raised its price and since it last cut its price, and
then ask whether a price change is better explained by that elapsed time or by the firm's current
situation. They find both matter, and that price rises and price cuts behave quite differently from
each other.

I think we can do a New Zealand version of this with the QSBO, and take it in two directions the
German paper does not:

1. When inflation is high, do firms shift towards state-dependent pricing, that is, away from
   reviewing on a schedule and towards reacting to their own cost and demand conditions?
2. Has that shift towards state-dependent pricing happened gradually over time?

Both sit naturally alongside what we found in our paper, but they are a distinct contribution. The
German paper has inflation in the model but never asks whether the balance between time and state
dependence itself changes with inflation or over the decades. Our data are a real advantage here. The
QSBO goes back to the early 1960s, which is far longer than the German survey and than almost any of
the micro-price work in this area, and the 2021 to 2023 inflation gives us a recent high-inflation
period to set against the 1970s and 1980s.

I have spent some time checking whether the data can actually carry this, and the honest answer is
yes, with some care. The method needs us to follow individual firms across consecutive quarters, and
there is enough of that: pooling the sectors, a few thousand firms have runs of eight or more
consecutive quarters, which is plenty for the model.

The main thing to be aware of is the firm IDs. The older IDs get reused over time, and the ID system
was renumbered at least twice, around 2006 and around 2020, so a firm can show up under more than one
ID across its life. I tried to build a crosswalk to stitch the old and new IDs together
automatically, and it does not work well, mainly because firms were never recorded under two IDs at
the same time, and their characteristics (district, industry, size) are not distinctive enough to
match them reliably. The reassuring part is that this mostly costs us the ability to link a firm's
behaviour across the decades, rather than the price-spell information the method actually needs,
which sits inside each stretch of consecutive quarters. If NZIER happens to hold an official link
between the old and new IDs, that would clear the problem up entirely, so it is worth us asking.

I have written up a fuller project plan with the method, the two extensions, the usable sample, and
all the data caveats set out in one place. I will send it through with this. If you are both keen, I
suggest a short call to agree the scope and divide up the work. I am happy to take on the data
construction and the estimation.

Let me know what you think.

Michael
