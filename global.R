# global.R
# Carga de preguntas y opciones para el módulo formulario

# Vector de enunciados (preguntas 1 a 23)
preguntas <- c(
  # 1-8
  "Does the company have a Policy approved at the highest level and publicly available in which it commits to respect human rights and the United Nations Guiding Principles on Business and Human Rights (UNGPs) (with a due diligence approach) with scope to your business partners?",
  "Does the company have an approved and publicly available Policy in which it undertakes to avoid any type of discrimination in the workplace, taking as reference the fundamental ILO Conventions on the matter?",
  "Does the company have an approved and publicly available Policy in which it undertakes to respect the minimum age for admission to work with conditions that favor physical and mental development, and to prohibit the worst forms of child labor, taking as reference the ILO Conventions on the matter?",
  "Does the company have an approved and publicly available Policy in which it undertakes to eliminate and prohibit any form of forced or compulsory labor, explicitly indicating the physical, psychological or any other measures that may exercise an obligation to work or remain in the workplace taking as reference the fundamental ILO Conventions on the matter?",
  "Does the company have an approved and publicly available Policy undertaking to respect the rights of freedom of association and collective bargaining, taking as reference the ILO Conventions on the matter?",
  "Does the company have an approved and publicly available Policy setting guidelines to provide a safe and healthy work environment on a physical and mental level, and effective measures against the use of machinery or tools, handling of agrochemical products and exposure to extreme weather conditions?",
  "From the following options, please select those the company has described as policies or explicit statements seeking to mitigate, eliminate, protect or promote additional complementary situations of respect for human rights: (you may choose more than one option)",
  "Of the following options, indicate which ones are applied by the company to disclose its policy commitments to all its stakeholders: (Please feel free to choose more than one option)",
  # 9-16
  "Does the company have a specific position and/or area/person responsible for the management of human rights risks?",
  "Has a multi-department team been designated to coordinate and supervise the implementation of the measures derived from the exercise of due diligence and to reduce and adequately manage the risks?",
  "Does the company have a position and/or area responsible for implementing the management of respect for human rights with the necessary financial and human capital resources?",
  "Has the company carried out processes to identify potential and actual adverse impacts on own operations and resulting from business relationships according to the UNGPs?",
  "Has the company made an assessment of the identified adverse impacts, in its direct and indirect operations, prioritizing them by their relevance and types of connection according to the UNGPs?",
  "Based on the findings of the risk and adverse impact assessment, has the company established concrete actions for the prevention and mitigation of adverse impacts on human rights through an action plan with defined deadlines?",
  "Is the company in dialogue with social and/or union organizations to ensure respect for the human rights of specific groups present in the territory?",
  "Is there a system to ensure the monitoring of the measures taken by the company to prevent and mitigate adverse impacts on human rights with specific indicators?",
  # 17-23
  "Is there a description of the established processes or guidelines for due diligence implementation per UNGPs, including measures to verify compliance in indirect operations?",
  "Does the company communicate its prevention and mitigation measures, including grievance mechanisms, and is it accountable to rights holders and stakeholders?",
  "Does the company have formal processes for rights holders to effectively raise their concerns and request redress for adverse impacts?",
  "Does the company have a specific and relevant human rights training program for workers and supply-chain actors?",
  "Does the company have a training program on labor abuse and hidden labor exploitation indicators in the coffee sector?",
  "Does the company have an operational team for effective due diligence implementation and follow-up?",
  "Does the company have a budget allocated at the highest level to finance logistical and payroll expenses of the operational team?"
)

# Lista de data.frames para cada pregunta (1 a 23)
opciones <- list(
  # Pregunta 1
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There are specific policies and explicit declarations of respect for human rights in formal documents.",
               "There are some explicit statements regarding the respect of human rights in some formal documents.",
               "There is a publicly available policy committing to respect human rights, but it could do with reference to the UNGPs.",
               "Yes, there is a publicly available policy that declares respect for human rights and the UNGPs.",
               "In addition to the previous item, the policy also extends to business partners, who are expected to respect human rights."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 2
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There are specific policies and statements regarding non-discrimination in the workplace in formal documents.",
               "There are some explicit statements on non-discrimination in the workplace contained in some formal documents.",
               "There is a declared policy establishing guidelines to avoid any type of discrimination in the workplace.",
               "In addition, the policy applies to commercial partners.",
               "Moreover, the policy guidelines make explicit reference to ILO Conventions No. 111 on Discrimination (employment and occupation) and No. 100 on equal remuneration."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 3
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There are certain declarations regarding minimum ages and the prohibition of the worst forms of child labor in formal documents.",
               "There are explicit statements regarding the respect for minimum age and the prohibition of the worst forms of child labor in some formal documents.",
               "There is a publicly available policy that establishes guidelines for respecting minimum age and prohibiting the worst forms of child labor.",
               "In addition to the previous item, the policy applies to commercial partners.",
               "In addition to the previous item, the policy makes explicit reference to ILO Conventions No. 138 on Minimum Age and No. 182 on Worst Forms of Child Labor."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 4
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There are some declarations of commitment to the elimination and prohibition of forced or compulsory labor in other formal documents.",
               "There are explicit statements on the commitment to the elimination and prohibition of any form of forced or compulsory labor in other formal documents.",
               "There is a publicly available policy that establishes effective measures to eliminate or prohibit any form of forced or compulsory labor.",
               "In addition, the policy applies to commercial partners.",
               "Further, the effective policy measures make explicit reference to ILO Conventions No. 29 on Forced Labor and No. 105 on the Abolition of Forced Labor."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 5
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There are some declarations of commitment to respect for freedom of association and collective bargaining in other formal documents.",
               "There are explicit statements of commitment to respect for freedom of association and collective bargaining in other formal documents.",
               "There is a publicly available policy that establishes guidelines for respect for freedom of association and collective bargaining.",
               "In addition, the policy applies to commercial partners.",
               "Moreover, the policy makes explicit reference to ILO Conventions No. 87 on Freedom of Association and the Protection of the Right to Organize, and No. 98 on the Right to Organize and Collective Bargaining."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 6
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There are some declarations of commitment to providing a safe and healthy work environment in other formal documents.",
               "There are explicit statements of commitment to providing a safe and healthy work environment in other formal documents.",
               "The company has a policy setting guidelines to provide a safe and healthy work environment on a physical and mental level, and effective measures against the use of machinery or tools, handling of agrochemical products and exposure to extreme weather conditions, including initial health and safety training.",
               "In addition, the policy applies to business partners and the initial OHS training provided to the workers is monitored.",
               "Further, the policy makes explicit reference to the Rotterdam and Stockholm Conventions, as well as the WHO classification of agrochemicals with active ingredients technical grade Class Ia/Ib."
             ), stringsAsFactors=FALSE),
  
  
  # Pregunta 7
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=rep(0,5),
             texto=c(
               "Discriminatory, abusive and dangerous practices with pregnant or lactating women, applicable to business partners.",
               "Gender violence that can cause physical, sexual or mental harm or suffering to women, applicable to business partners.",
               "Physical, sexual, psychological or verbal harassment or abuse in the workplace.",
               "Respect for labor standards in relation to working hours that cannot exceed 48 hours in a regular week or 60 hours including overtime.",
               "Establishment of wages for piecework performed during normal working hours."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 8
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=rep(0,5),
             texto=c(
               "Policy commitments are available for consultation on the company website.",
               "Policy commitments are disclosed through social networks where contact is maintained with workers and business partners.",
               "Policy commitments are available and published through posters or notices in purchasing agencies, cooperatives and organizations with whom a commercial relationship is maintained.",
               "Policy commitments are disseminated through small brochures or other physical material given to commercial partners during the purchasing and payment processes in agencies, cooperatives and organizations with commercial relations.",
               "Policy commitments are disclosed during the registration processes when a business partner enters the AAA Program."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 9
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There is no specific position and/or area/person expressly designated as being responsible for ensuring human rights risks management.",
               "There is a specific position and/or area/person expressly designated as being responsible for ensuring human rights risks management, although human rights processes are developed from functional areas other than Sustainability or Corporate Responsibility.",
               "There is a specific position and/or area/person specifically responsible for human rights management integrated in an area different from Sustainability or Corporate Responsibility.",
               "There is a person expressly designated as responsible for ensuring human rights risks management, but the position shares other functions typical of the Sustainability or Corporate Responsibility area.",
               "There is a person that is expressly designated as responsible for ensuring human rights risks management, whose job description defines specific functions to manage human rights risks."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 10
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There is no formal appointment nor an interdisciplinary work on the implementation of the due diligence process.",
               "Limited due diligence efforts have been carried out with other departments, according to specific needs.",
               "There is a person expressly designated as responsible for ensuring human rights risks management, but the position is integrated in an area different from Sustainability or Corporate Responsibility, with a shared, non-specific, budget for due diligence processes.",
               "There is a person responsible for human rights, but the position shares other functions typical of the Sustainability or Corporate Responsibility areas. The position benefits from its own or shared budget.",
               "A position is expressly designated as responsible for ensuring human rights risks management, whose job description defines specific functions regarding the management of human rights. The position benefits from a budget, assigned at the highest level of the company, for the effective development of functions and activities."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 11
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There is no budget allocated to human rights due diligence management.",
               "There is a social investment budget.",
               "Due diligence is sourced indirectly, through budgets allocated to other corporate areas that are related to human rights issues.",
               "The budget allocated to human rights due diligence is requested and approved punctually, according to the priority of the identified needs.",
               "There is a budget assigned at the highest level of the company for the effective development of the functions of the position and the activities related to due diligence implementation."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 12
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "Processes are yet to be implemented, therefore, the company has yet to identify the potential and real adverse impacts resulting from direct and indirect operations with business partners.",
               "The process is yet to be carried out, but certain adverse impacts have been identified through direct observation and benchmarking of the agricultural sector in direct and indirect operations with commercial partners.",
               "The process is yet to be carried out, but potential and real adverse impacts have been partially identified in certain direct and/or indirect operational processes with business partners, according to the company’s own risk management methodologies.",
               "Potential and real adverse impacts have been identified by partially applying a due diligence process according to the UNGPs to certain stakeholders.",
               "Potential and actual adverse impacts have been identified on own operations and direct and indirect relationships with business partners, through the implementation of due diligence process according to the UNGPs."
             ), stringsAsFactors=FALSE),
  
  
  # Pregunta 13
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "Assessments have yet to be carried out, therefore, the prioritization of adverse impacts resulting from direct and indirect operations with commercial partners is yet to be done.",
               "Assessments have yet to be carried out, but an initial mapping of the existing relationships has been prepared according to the context of the area of operation.",
               "Assessments have yet to be carried out according to the UNGPs, but potential and real adverse impacts have been partially prioritized, applying own risk assessment methodologies in direct and/or indirect operational processes with business partners.",
               "Potential and real adverse impacts have been prioritized, including a partial analysis of the relevance or type of connection, in direct and/or indirect operational processes with business partners.",
               "Potential and actual adverse impacts on direct and indirect operations with business partners have been assessed and prioritized through analysis of relevance and type of connection in accordance with the UNGPs."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 14
  data.frame(etiqueta=c("a.","b.","c.","d."),
             valor=c(0,33,66,100),
             texto=c(
               "No action plan has been established for the prevention and mitigation of adverse impacts on human rights.",
               "Action plans have been established reactively in response to specific real situations of impact on human rights.",
               "There are some action plans that cover the risks and impacts identified and partially evaluated, which can be developed independently or with a low level of connection to the company's human rights system.",
               "There are specific action plans with an overview for the prevention and mitigation of impacts based on the identification and evaluation processes according to the UNGPs."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 15
  data.frame(etiqueta=c("a.","b.","c.","d."),
             valor=c(0,33,66,100),
             texto=c(
               "No dialogue or approach has been carried out with social and/or union organizations.",
               "No dialogue or approach been carried out with social and/or union organizations, but there is a map of these organizations with a presence in the territory and in the coffee sector.",
               "Approaches and dialogues have been carried out with social and/or union organizations sporadically, due to specific needs or expectations that the company has had to manage.",
               "There is a mapping of social and/or union organizations, both formal and informal, with protocols and relationship plans established to ensure respect for human rights in specific groups with a presence in the territory and coffee sector."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 16
  data.frame(etiqueta=c("a.","b.","c.","d."),
             valor=c(0,33,66,100),
             texto=c(
               "There is no such system to monitor the mitigation and prevention actions.",
               "Sporadic or specific monitoring is carried out, according to the prevention or mitigation circumstances and the specific needs, but there are no concrete performance indicators.",
               "Prevention and mitigation measures are fully or partially monitored at middle management level, with specific indicators. There is, however, no formal or periodic report at the highest corporate level.",
               "There is a committee or a similar body at the highest corporate level that is in charge of monitoring the impact of the prevention and mitigation actions, with an overall vision."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 17
  data.frame(etiqueta=c("a.","b.","c.","d."),
             valor=c(0,33,66,100),
             texto=c(
               "There are no formal processes or specific practices to ensure the respect of human rights.",
               "Certain general practices are implemented to ensure the respect of human rights. These may, or may not, be linked to certain aspects of the due diligence process.",
               "Yes, there are partial formal processes, but they are limited to certain aspects of human rights due diligence.",
               "Yes, there is a formal process that includes the use of manuals, reference guides and/or action protocols, among others."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 18
  data.frame(etiqueta=c("a.","b.","c.","d."),
             valor=c(0,33,66,100),
             texto=c(
               "Targeted or formal reports are yet to be prepared, however, sporadic communication events are held with certain stakeholders in relation to the management of specific adverse impacts.",
               "Reports or communications are prepared as it may be required by the specific needs of some stakeholders, but no reference framework for human rights reporting is followed.",
               "Reports are prepared formally in a proactive manner but no reference framework for human rights reporting is followed. These may be addressed to corporate actors (investors, shareholders and other stakeholders) and/or directly to the affected groups and rights holders.",
               "Yes, reports are prepared formally and periodically, either as an independent report, a sustainability or corporate responsibility report, or integrated into the company's annual report, taking the UNGPs Reporting Framework as a comprehensive guidance to report on how the company addresses human rights risks."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 19
  data.frame(etiqueta=c("a.","b.","c.","d."),
             valor=c(0,33,66,100),
             texto=c(
               "There are no complaint mechanisms concerning human rights in place. Dialogue channels with stakeholders are limited to commercial relations and some labor related issues.",
               "There are set dialogue channels with stakeholders. These identify expectations from the users, which are managed as needed, but the 8 effectiveness criteria and 7 operating processes established by the UNGPs are not considered.",
               "There is one or several human rights grievance mechanisms, with formal or informal processes, which partially consider the 8 effectiveness criteria and the 7 operating processes established by the UNGPs.",
               "Yes, there is one or more human rights grievance mechanisms, duly formalized, that consider the 8 effectiveness criteria and the 7 operating processes established by the UNGPs."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 20
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There is no human rights training plan of any kind.",
               "Only sporadic and partial training on general concepts in human rights has been carried out for direct employees.",
               "There is a specific training plan that involves selected employees and, partially, business partners.",
               "There is a training plan specific to the nature of the company that involves 100% of the management and operational staff, as well as its business partners prioritized according to the impact assessment.",
               "The company provides tools (materials such as posters, booklets, YouTube videos), available in the local languages of the area of operations, to support the training and learning efforts."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 21
  data.frame(etiqueta=c("a.","b.","c.","d."),
             valor=c(0,33,66,100),
             texto=c(
               "There is no training plan on labor abuses and hidden labor exploitation in the coffee sector.",
               "Digital and physical material are made available, such as brochures and posters, showing general concepts about labor abuse and hidden labor exploitation.",
               "In addition, the company has carried out sporadic and partial training on general concepts on labor abuse and hidden labor exploitation.",
               "There is a specific training plan on labor abuse and hidden labor exploitation addressed to the teams that have contact with business partners (farmers) and their employees, so that they can spot this type of situations and behaviors on farms."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 22
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "There is no operational team for the effective implementation and follow-up of the measures derived from the due diligence exercise.",
               "There is an operational team mainly dedicated to developing technical agricultural activities, with minimal or no training in due diligence and human rights, which does not have sufficient capacity in number of professionals to potentially develop field activities with rights holders and stakeholders. Direct coordination is carried out by an agricultural technical area that is not responsible for the human rights system.",
               "There is an operational team dedicated to developing technical agricultural and human rights activities, with minimal or no training in due diligence and human rights, which does not have sufficient professional capacity to develop field activities with rights holders and stakeholders. Direct coordination is carried out by an agricultural technical area in response to recommendations or requests from the person responsible for the human rights system.",
               "There is an operational team to carry out technical agricultural and human rights activities, with basic training in due diligence and human rights, and sufficient professional capacity to carry out field activities with rights holders and stakeholders. Direct coordination is carried out by the agricultural technical area with additional reporting to the person responsible for the due diligence system.",
               "An operational team is in place to carry out activities mainly in the area of human rights, with adequate training in due diligence and human rights, and sufficient professional capacity to carry out field activities with rights holders and stakeholders. Direct coordination is carried out by the person responsible for the due diligence system."
             ), stringsAsFactors=FALSE),
  
  # Pregunta 23
  data.frame(etiqueta=c("a.","b.","c.","d.","e."),
             valor=c(0,25,50,75,100),
             texto=c(
               "The company does not have its own budget to finance the operating team; if required, 100% would be obtained from external sources.",
               "The budget allocated by the company is in the range of 0% to 25% of the total logistical and payroll expenses required by the operating team. The remaining percentage is covered by external financing from third parties, including or not Nespresso under the AAA program.",
               "The budget allocated by the company is in the range of 25% to 50% of the total logistical and payroll expenses required by the operating team. The remaining percentage is covered by external financing from third parties, including or not Nespresso under the AAA program.",
               "The budget allocated by the company is in the range of 50% to 75% of the total logistical and payroll expenses required by the operating team. The remaining percentage is covered by external financing from third parties, including or not Nespresso under the AAA program.",
               "The company allocates a budget of 100% of the total logistical and payroll expenses required by the operational team, therefore, the effective implementation and monitoring of the due diligence measures does not depend on any external funding."
             ), stringsAsFactors=FALSE)
)

# Número total de preguntas cargadas (1 a 23)
total_preguntas <- length(preguntas)
