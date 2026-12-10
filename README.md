# Final_proj
Final project for PA 446

Introduction:
I will be investigating 311 service requests from the past year and answering the questions: 
Does the area of the service request the time to respond? I have heard some concern regarding 
where 311 reports come from. Some residents think that calling in a 311 service request for 
a more developed area in Chicago, would get faster response time.

Data:
I found the data set from the Chicago Data Portal. The data set has the method of reporting the 
request, the initial request time and as well as the completion time and date. Furthermore, the 
data set includes the service type, the location of the service request and the department the 
request is assigned. 

After evaluating the data I see that community area #28 has a larger presence in the data with 
4942 service requests. On the other hand, community areas such as #47 only have 8 service requests. 
I will keep this in mind as I do my analysis. 

Instructions:
In order to replicate project please go into the report.qmd and change one or both of the community 
areas. You can also change the number of top requests you see by changing the top_n output. You can 
also change if the pdf includes the plot. It is set to "TRUE" can be set to "FALSE" so plots don't
auto populate. Everything else will change automatically once those settings are changed. 

In order to reproduce the entire project please start with the data r script to load the data with filters. 
Then, complete the report qmd and then complete the machine learning (ML for short) r script. Be sure to 
Run all documents from top to bottom and load libraries first!

Ethics & Fairness Reflection:
Limitations I can foresee in the data is the accessibility and knowledge of 311 services. Everyone may not
be aware of them and that can leave vulnerable communities out of the data. I do not foresee any bias in the
data except for the number of requests completed within 5 days vs those that took longer. There was about 3x 
more reports that were completed within 5 days and therefore that set of data had more to strength in numbers.
Finally, since the data does not reveal any personal or sensitive information about residents, I would be able
to present my findings to policy makers without having to further clean my data. However, I would want to make
it easier to digest and more accessible to people outside of data analytics. 

AI Policy: I used AI to help me with the confusion matrix in the ML file. I needed to know how to code for the matrix.