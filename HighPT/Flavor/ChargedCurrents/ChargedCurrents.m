(* ::Package:: *)

Package["HighPT`"]


(* ::Title:: *)
(*HighPT`ChargedCurrents`*)


(* ::Subtitle:: *)
(*Charged current flavor observables*)


(* ::Chapter:: *)
(*Public:*)


(* ::Section:: *)
(*Scoping*)


(* ::Subsection:: *)
(*Exported*)


(* ::Subsection:: *)
(*Internal*)


PackageScope["SubstituteSM"]
PackageScope["SubstitutePsi"]


PackageScope["90to95CL"]
PackageScope["SEW"]
PackageScope["Phi"]
PackageScope["PhiPPpl\[Nu]Rep"]
PackageScope["PhiPPpl\[Nu]CorrRep"]


(* ::Chapter:: *)
(*Private:*)


ObservableSectors["ChargedCurrents"] := {"b->u","b->c","c->s","c->d",(*"s->u",*)"s,d->u"};
ObservableList["ChargedCurrents"] := ObservableList/@ObservableSectors["ChargedCurrents"]


(* ::Section:: *)
(*Inputs *)


(* ::Subsection:: *)
(*Definitions*)


(* Conversion factor: Limits from 90%CL to 95%CL *)
conv90to95CL = 1.34198;

(* Shortcut for fermion masses *)
me = {Mass["e"],Mass["\[Mu]"],Mass["\[Tau]"]};
mu = {Mass["u"],Mass["c"]};
md = {Mass["d"],Mass["s"],Mass["b"]};


(* ::Subsection:: *)
(*Higher-order corrections -- to do semileptonic*)


(* Radiative corrections for RPe\[Mu] = B(P\[Rule]e\[Nu])/B(P\[Rule]\[Mu]\[Nu]) obtained on the lattice; R=R0(1+\[Delta]rad)  [Boyle et al. 2607.22358] *)

\[Delta]rad["R\[Pi]e\[Mu]"] = Around[-0.037547,0.000078];
\[Delta]rad["RKe\[Mu]"] = Around[-0.03595,0.00012];

(* Radiative corrections for P\[Rule]\[Mu]\[Nu] obtained on the lattice; B=B0(1+\[Delta]rad) [Di Carlo et al. 1904.08731] *)

\[Delta]rad["\[Pi]->\[Mu]\[Nu]"] = Around[0.0153,0.0019];
\[Delta]rad["K->\[Mu]\[Nu]"] = Around[0.0024,0.0010];

(* Radiative corrections RK\[Pi]\[Mu] = B(K\[Rule]\[Mu]\[Nu])/B(\[Pi]\[Rule]\[Mu]\[Nu]) obtained on the lattice; R=R0(1+\[Delta]rad) [Di Carlo et al. 1904.08731]*)

\[Delta]rad["RK\[Pi]\[Mu]"] = Around[-0.0126,0.0014];

(* Radiative corrections for P\[Rule]e\[Nu] extracted from the values above *)

\[Delta]rad["\[Pi]->e\[Nu]"] = Around[-0.0228,0.0018];
\[Delta]rad["K->e\[Nu]"] = Around[-0.0336,0.0010];

(* Radiative corrections for R\[Tau]P\[Mu] = B(\[Tau]\[Rule]P\[Nu])/B(P\[Rule]\[Mu]\[Nu]); R=R0(1+\[Delta]rad) [Arroyo et al. 2112.01859]*) 

\[Delta]rad["R\[Tau]\[Pi]\[Mu]"] = Around[0.18,0.57]10^-2;
\[Delta]rad["R\[Tau]K\[Mu]"] = Around[0.97,0.58]10^-2;

(* Radiative corrections for R\[Tau]K\[Pi] = B(\[Tau]\[Rule]K\[Nu])/B(\[Tau]\[Rule]\[Pi]\[Nu]); R=R0(1+\[Delta]rad) [Arroyo et al. 2112.01859]*) 

\[Delta]rad["R\[Tau]K\[Pi]"] = Around[0.10,0.80]10^-2;


SubstituteSM = {
	\[Delta]EM["K+->\[Pi]0e\[Nu]"] -> Around[0.21,0.05]*10^-2,
	\[Delta]EM["KL->\[Pi]-e\[Nu]"] -> Around[1.16,0.03]*10^-2,
	\[Delta]EM["K+->\[Pi]0\[Mu]\[Nu]"] -> Around[0.21,0.05]*10^-2,
	\[Delta]EM["KL->\[Pi]-\[Mu]\[Nu]"] -> Around[1.16,0.03]*10^-2,
	\[Delta]SU2["K+->\[Pi]0e\[Nu]"] -> Around[4.57,0.20]*10^-2,
	\[Delta]SU2["KL->\[Pi]-e\[Nu]"] -> Around[0,0],
	\[Delta]SU2["K+->\[Pi]0\[Mu]\[Nu]"] -> Around[4.57,0.20]*10^-2,
	\[Delta]SU2["KL->\[Pi]-\[Mu]\[Nu]"] -> Around[0,0],
	SEW -> Around[1.0232,0.0003]
	}


(* ::Subsection::Closed:: *)
(*Importing phase-space integrals*)


(* Importing *)


Get@FileNameJoin[{Global`$DirectoryHighPT,"Flavor","Inputs","PhiPPplnu.wl"}];
Get@FileNameJoin[{Global`$DirectoryHighPT,"Flavor","Inputs","PhiPPplnuCorr.wl"}];


(* Extracting the vectors of Wilson coefficients *)
(* San Diego basis: {cVL,cVLR,cSRR,cSRL,cTRR} *)


(* b\[Rule]c\[ScriptL]\[Nu] *)
VecWC["B0->D+e\[Nu]"] := DeleteDuplicates@Cases[Keys[PhiPPpl\[Nu]Rep["B0->D+e\[Nu]"]],WCL[_,_],Infinity];
VecWC["B0->D+\[Mu]\[Nu]"] := DeleteDuplicates@Cases[Keys[PhiPPpl\[Nu]Rep["B0->D+\[Mu]\[Nu]"]],WCL[_,_],Infinity];
VecWC["B0->D+\[Tau]\[Nu]"] := DeleteDuplicates@Cases[Keys[PhiPPpl\[Nu]Rep["B0->D+\[Tau]\[Nu]"]],WCL[_,_],Infinity];


PhiPPpl\[Nu]Rep["RD(\[Mu]/e)"] = Join[PhiPPpl\[Nu]Rep["B0->D+\[Mu]\[Nu]"],PhiPPpl\[Nu]Rep["B0->D+e\[Nu]"]]


(* b\[Rule]u\[ScriptL]\[Nu] *)

(* c\[Rule]s\[ScriptL]\[Nu] *)

(* c\[Rule]d\[ScriptL]\[Nu] *)

(* s\[Rule]u\[ScriptL]\[Nu] *)


(* ::Subsection::Closed:: *)
(*Reconstructing the semileptonic observables*)


(* Decays width: mean and uncertainty *)


mean\[CapitalGamma]obs[proc_String] := Sum[Re[c1*c2\[Conjugate]]*Phi[proc,c1,c2],{c1,VecWC[proc]},{c2,VecWC[proc]}](*/.PhiPPpl\[Nu]Rep[proc]/._Phi\[Rule]0/.Around[a_,b_]\[RuleDelayed]a*)


\[Sigma]\[CapitalGamma]obs[proc_String] := Sqrt[Sum[
	Re[c1 c2\[Conjugate]]Re[d1 d2\[Conjugate]]Phi[proc,c1,c2]["Uncertainty"]Phi[proc,d1,d2]["Uncertainty"] PhiCorr[Phi[proc,c1,c2],Phi[proc,d1,d2]],
{c1,cChiral["PtoPpl\[Nu]"]},{c2,cChiral["PtoPpl\[Nu]"]},{d1,cChiral["PtoPpl\[Nu]"]},{d2,cChiral["PtoPpl\[Nu]"]}]](*/.PhiPPpl\[Nu]CorrRep[proc,proc]/._PhiCorr\[Rule]0/.PhiPPpl\[Nu]Rep[proc]*)


\[CapitalGamma]obs[proc_String] := Around[(mean\[CapitalGamma]obs[proc]/.PhiPPpl\[Nu]Rep[proc]/._Phi->0/.Around[a_,b_]:>a),(\[Sigma]\[CapitalGamma]obs[proc]/.PhiPPpl\[Nu]CorrRep[proc,proc]/._PhiCorr->0/.PhiPPpl\[Nu]Rep[proc])]


(* Ratio of decay widths: todo *)


(* ::Subsection::Closed:: *)
(*Leptonic decay expressions*)


(* P\[Rule]l\[Nu] from dj\[Rule]ui \[ScriptL]k \[Nu], summing over neutrino flavors *)

BrPtol\[Nu][P_,(*u*)i_,(*d*)j_,(*l*)k_] := Lifetime[P]/(64 \[Pi]) DecayConstant[P]^2 Mass[P] me[[k]]^2 (1-me[[k]]^2/Mass[P]^2)^2 Sum[Abs[WCL["\[Nu]eduVLL",{l,k,j,i}]-WCL["\[Nu]eduVLR",{l,k,j,i}]+Mass[P]^2/(me[[k]](mu[[i]]+md[[j]])) (WCL["\[Nu]eduSRL",{l,k,j,i}]-WCL["\[Nu]eduSRR",{l,k,j,i}])]^2,{l,1,3}]


(* \[Tau]\[Rule]P\[Nu] from \[Tau]->ui dj \[Nu]*)

Br\[Tau]toP\[Nu][P_,(*u*)i_,(*d*)j_] := Lifetime[\[Tau]]/(16 \[Pi])DecayConstant[P]^2 m\[Tau]^3 (1-Mass[P]^2/m\[Tau]^2)^2 Sum[Abs[WCL["\[Nu]eduVLL",{l,3,j,i}]-WCL["\[Nu]eduVLR",{l,3,j,i}]-Mass[P]^2/(me[[k]](mu[[i]]+md[[j]])) (WCL["\[Nu]eduSRL",{l,3,j,i}]-WCL["\[Nu]eduSRR",{l,3,j,i}])]^2,{l,1,3}]


(* ::Section:: *)
(*s,d -> u -- TODO*)


ObservableList["s,d->u"] = {"K->\[Mu]\[Nu]",
							"R\[Pi]e\[Mu]","RKe\[Mu]","R\[Tau]K\[Mu]","R\[Tau]\[Pi]\[Mu]",
                            "RK\[Pi]\[Mu]"(*,
                            "Kl3stuff"*)}


(* ::Subsection:: *)
(*Leptonic*)


(* ::Subsubsection::Closed:: *)
(*\[Pi] -> e\[Nu]  - TO CHECK if experiment makes sense; fix Ref*)


TheoryExpression["\[Pi]->e\[Nu]"] := BrPtol\[Nu]["\[Pi]+",(*u*)1,(*d*)1,(*l*)1]


(* To check if this is consistent with ratio *)
ExpValue$default["\[Pi]->e\[Nu]"] := Around[1.230,0.004]10^-4
ExpInfo["\[Pi]->e\[Nu]"] := Row[{"PDG", Ref["PDGK"]}]


(* To add QED corrections *)
SMPrediction$default["\[Pi]->e\[Nu]"] := (1+\[Delta]rad["\[Pi]->e\[Nu]"])  Lifetime["\[Pi]+"] Param["GF"]^2/(8\[Pi]) DecayConstant["\[Pi]+"]^2 Mass["\[Pi]+"] Mass["e"]^2 (1-Mass["e"]^2/Mass["\[Pi]+"]^2)^2 Abs[Vckm[1,1]]^2 /.SubstituteSM /.GetParameters[Errors->True]
SMInfo["\[Pi]->e\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["\[Pi]->e\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["\[Pi]->e\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*\[Pi] -> \[Mu]\[Nu]  - TO CHECK if experiment makes sense*)


TheoryExpression["\[Pi]->\[Mu]\[Nu]"] := BrPtol\[Nu]["\[Pi]+",(*u*)1,(*d*)1,(*l*)2]


(* To check if this is consistent with ratio *)
ExpValue$default["\[Pi]->\[Mu]\[Nu]"] := Around[99.98770,0.00004]10^-2
ExpInfo["\[Pi]->\[Mu]\[Nu]"] := Row[{"PDG", Ref["PDGK"]}]


(* To add QED corrections *)
SMPrediction$default["\[Pi]->\[Mu]\[Nu]"] := (1+\[Delta]rad["\[Pi]->\[Mu]\[Nu]"]) Lifetime["\[Pi]+"] Param["GF"]^2/(8\[Pi]) DecayConstant["\[Pi]+"]^2 Mass["\[Pi]+"] Mass["\[Mu]"]^2 (1-Mass["\[Mu]"]^2/Mass["\[Pi]+"]^2)^2 Abs[Vckm[1,1]]^2 /.SubstituteSM /.GetParameters[Errors->True]
SMInfo["\[Pi]->\[Mu]\[Nu]"] := Row[{"Di Carlo et. al ", Hyperlink["1310.7922","https://arxiv.org/abs/1904.08731"]}]


NPInfo["\[Pi]->\[Mu]\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["\[Pi]->\[Mu]\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*K -> e\[Nu]  - TO CHECK if experiment makes sense; fix Ref*)


TheoryExpression["K->e\[Nu]"] := BrPtol\[Nu]["K+",(*u*)1,(*d*)2,(*l*)1]


(* To check if this is consistent with ratio *)
ExpValue$default["K->e\[Nu]"] := Around[1.582,0.007]10^-5
ExpInfo["K->e\[Nu]"] := Row[{"PDG", Ref["PDGK"]}]


(* To add QED corrections *)
SMPrediction$default["K->e\[Nu]"] := (1+\[Delta]rad["K->e\[Nu]"]) Lifetime["K+"] Param["GF"]^2/(8\[Pi]) DecayConstant["K+"]^2 Mass["K+"] Mass["e"]^2 (1-Mass["e"]^2/Mass["K+"]^2)^2 Abs[Vckm[1,2]]^2 /.SubstituteSM /.GetParameters[Errors->True]
SMInfo["K->e\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["K->e\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["K->e\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*K -> \[Mu]\[Nu]  *)


TheoryExpression["K->\[Mu]\[Nu]"] := BrPtol\[Nu]["K+",(*u*)1,(*d*)2,(*l*)2]


ExpValue$default["K->\[Mu]\[Nu]"] := Around[63.60,0.16]10^-2
ExpInfo["K->\[Mu]\[Nu]"] := Row[{"PDG", Ref["PDGK"]}]


(* To add QED corrections *)
SMPrediction$default["K->\[Mu]\[Nu]"] := (1+\[Delta]rad["K->\[Mu]\[Nu]"]) Lifetime["K+"] Param["GF"]^2/(8\[Pi]) DecayConstant["K+"]^2 Mass["K+"] Mass["\[Mu]"]^2 (1-Mass["\[Mu]"]^2/Mass["K+"]^2)^2 Abs[Vckm[1,2]]^2 /.SubstituteSM /.GetParameters[Errors->True]
SMInfo["K->\[Mu]\[Nu]"] := Row[{"Di Carlo et. al ", Hyperlink["1310.7922","https://arxiv.org/abs/1904.08731"]}]


NPInfo["K->\[Mu]\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["K->\[Mu]\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*\[Tau] -> \[Pi]\[Nu]*)


TheoryExpression["\[Tau]->\[Pi]\[Nu]"] := Br\[Tau]toP\[Nu]["\[Pi]+",(*u*)1,(*d*)1,(*l*)3]


ExpValue$default["\[Tau]->\[Pi]\[Nu]"] := Around[0.1082,0.0005]10^-2
ExpInfo["\[Tau]->\[Pi]\[Nu]"] := Row[{"HFLAV", Hyperlink["2411.18639","https://arxiv.org/abs/2411.18639"]}]


SMPrediction$default["\[Tau]->\[Pi]\[Nu]"] := SEW Lifetime["\[Tau]"] Param["GF"]^2/(16 \[Pi]) DecayConstant["\[Tau]"]^2 Mass["\[Tau]"]^3 (1-Mass["\[Pi]+"]^2/Mass["\[Tau]"]^2)^2 Abs[Vckm[1,1]]^2 /.SubstituteSM /.GetParameters[Errors->True]
SMInfo["\[Tau]->\[Pi]\[Nu]"] := Row[{"Pich. ", Hyperlink["1310.7922","https://arxiv.org/abs/1310.7922"]}]


NPInfo["\[Tau]->\[Pi]\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["\[Tau]->\[Pi]\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*\[Tau] -> K\[Nu]  *)


TheoryExpression["\[Tau]->K\[Nu]"] := Br\[Tau]toP\[Nu]["K+",(*u*)1,(*d*)2,(*l*)3]


ExpValue$default["\[Tau]->K\[Nu]"] := Around[0.697,0.010]10^-2
ExpInfo["\[Tau]->K\[Nu]"] := Row[{"HFLAV", Hyperlink["2411.18639","https://arxiv.org/abs/2411.18639"]}]


SMPrediction$default["\[Tau]->K\[Nu]"] := SEW Lifetime["\[Tau]"] Param["GF"]^2/(16 \[Pi]) DecayConstant["\[Tau]"]^2 Mass["\[Tau]"]^3 (1-Mass["K+"]^2/Mass["\[Tau]"]^2)^2 Abs[Vckm[1,2]]^2 /.SubstituteSM /.GetParameters[Errors->True]
SMInfo["\[Tau]->K\[Nu]"] := Row[{"Pich. ", Hyperlink["1310.7922","https://arxiv.org/abs/1310.7922"]}]


NPInfo["\[Tau]->K\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["\[Tau]->K\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*RK\[Pi]\[Mu] = K -> \[Mu]\[Nu]/\[Pi]->\[Mu]\[Nu]*)


TheoryExpression["RK\[Pi]\[Mu]"] := BrPtol\[Nu]["K+",(*u*)1,(*d*)2,(*l*)2]/BrPtol\[Nu]["K+",(*u*)1,(*d*)1,(*l*)2]


ExpValue$default["RK\[Pi]\[Mu]"] := ExpValue$default["K->\[Mu]\[Nu]"]/ExpValue$default["\[Pi]->\[Mu]\[Nu]"]
ExpInfo["RK\[Pi]\[Mu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["RK\[Pi]\[Mu]"] := (1+\[Delta]rad["RK\[Pi]\[Mu]"]) DecayConstant["K+/\[Pi]+"]^2 Abs[Vckm[1,2]/Vckm[1,1]]^2 (1-Mass["\[Mu]"]^2/Mass["K+"]^2)^2/(1-Mass["\[Mu]"]^2/Mass["\[Pi]+"]^2)^2  /. GetParameters[Errors->True]
SMInfo["RK\[Pi]\[Mu]"] := Row[{"Di Carlo et. al ", Hyperlink["1310.7922","https://arxiv.org/abs/1904.08731"]}]


NPInfo["RK\[Pi]\[Mu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RK\[Pi]\[Mu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*R\[Pi]\[Mu]e = \[Pi] -> e\[Nu]/\[Pi]->\[Mu]\[Nu] *)


TheoryExpression["R\[Pi]e\[Mu]"] := BrPtol\[Nu]["\[Pi]+",(*u*)1,(*d*)1,(*l*)1]/BrPtol\[Nu]["\[Pi]+",(*u*)1,(*d*)1,(*l*)2]


ExpValue$default["R\[Pi]e\[Mu]"] := Around[1.2327,0.0023]10^-4
ExpInfo["R\[Pi]e\[Mu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["R\[Pi]e\[Mu]"] := (1+\[Delta]rad["R\[Pi]e\[Mu]"])(1-Mass["e"]^2/Mass["\[Pi]+"]^2)^2/(1-Mass["\[Mu]"]^2/Mass["\[Pi]+"]^2)^2  /. GetParameters[Errors->True]
SMInfo["R\[Pi]e\[Mu]"] := Row[{"Boyle et al.",Hyperlink["2607.22358","https://arxiv.org/abs/2607.22358"]}]


NPInfo["R\[Pi]e\[Mu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["R\[Pi]e\[Mu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*RK\[Mu]e =K -> \[Mu]\[Nu]/K->e\[Nu] *)


TheoryExpression["RKe\[Mu]"] := BrPtol\[Nu]["K+",(*u*)1,(*d*)s,(*l*)1]/BrPtol\[Nu]["K+",(*u*)1,(*d*)2,(*l*)2]


ExpValue$default["RKe\[Mu]"] := Around[2.488,0.009]10^-5
ExpInfo["RKe\[Mu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["RKe\[Mu]"] := (1+\[Delta]rad["RKe\[Mu]"])(1-Mass["e"]^2/Mass["K+"]^2)^2/(1-Mass["\[Mu]"]^2/Mass["K+"]^2)^2  /. GetParameters[Errors->True]
SMInfo["RKe\[Mu]"] := Row[{"Boyle et al.",Hyperlink["2607.22358","https://arxiv.org/abs/2607.22358"]}]


NPInfo["RKe\[Mu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RKe\[Mu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*R\[Tau]K\[Pi] = \[Tau] -> K\[Nu] /\[Tau]->\[Pi]\[Nu] *)


TheoryExpression["R\[Tau]K\[Pi]"] := Br\[Tau]toP\[Nu]["K+",(*u*)1,(*d*)2,(*l*)3]/Br\[Tau]toP\[Nu]["\[Pi]+",(*u*)1,(*d*)1,(*l*)3]


ExpValue$default["R\[Tau]K\[Pi]"] := Around[0.0644,0.0009]10^-2
ExpInfo["R\[Tau]K\[Pi]"] := Row[{"HFLAV", Hyperlink["2411.18639","https://arxiv.org/abs/2411.18639"]}]


SMPrediction$default["R\[Tau]K\[Pi]"] := (1+\[Delta]rad["R\[Tau]K\[Pi]"])DecayConstant["K+/\[Pi]+"]^2 Abs[Vckm[1,2]/Vckm[1,1]]^2 (1-Mass["K+"]^2/Mass["\[Tau]+"]^2)^2/(1-Mass["\[Pi]+"]^2/Mass["\[Tau]"]^2)^2  /. GetParameters[Errors->True]
SMInfo["R\[Tau]K\[Pi]"] := Row[{"Arroyo. ", Hyperlink["2112.01859","https://arxiv.org/abs/2112.01859"]}]


NPInfo["R\[Tau]K\[Pi]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["R\[Tau]K\[Pi]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*R\[Tau]K\[Mu] =\[Tau] -> K\[Nu]/K->\[Mu]\[Nu] *)


TheoryExpression["R\[Tau]K\[Mu]"] := Br\[Tau]toP\[Nu]["K+",(*u*)1,(*d*)2,(*l*)3]/BrPtol\[Nu]["K+",(*u*)1,(*d*)2,(*l*)2]


ExpValue$default["R\[Tau]K\[Mu]"] := ExpValue$default["\[Tau]->K\[Nu]"]/ExpValue$default["K->\[Mu]\[Nu]"]
ExpInfo["R\[Tau]K\[Mu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["R\[Tau]K\[Mu]"] :=  (1+\[Delta]rad["R\[Tau]K\[Mu]"]) Mass["\[Tau]"]^3/(2 Mass["\[Mu]"]^2 Mass["K+"]) (1-Mass["K+"]^2/Mass["\[Tau]"]^2)^2/ (1-Mass["\[Mu]"]^2/Mass["K+"]^2)^2/.GetParameters[Errors->True]
SMInfo["R\[Tau]K\[Mu]"] := Row[{"Arroyo et al.",Hyperlink["2112.01859","https://arxiv.org/abs/2112.01859"]}]


NPInfo["R\[Tau]K\[Mu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["R\[Tau]K\[Mu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*R\[Tau]K\[Mu] =\[Tau] -> \[Pi]\[Nu]/\[Pi]->\[Mu]\[Nu] *)


TheoryExpression["R\[Tau]\[Pi]\[Mu]"] := Br\[Tau]toP\[Nu]["\[Pi]+",(*u*)1,(*d*)1,(*l*)3]/BrPtol\[Nu]["\[Pi]+",(*u*)1,(*d*)1,(*l*)2]


ExpValue$default["R\[Tau]\[Pi]\[Mu]"] := ExpValue$default["\[Tau]->\[Pi]\[Nu]"]/ExpValue$default["\[Pi]->\[Mu]\[Nu]"]
ExpInfo["R\[Tau]\[Pi]\[Mu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["R\[Tau]\[Pi]\[Mu]"] :=  (1+\[Delta]rad["R\[Tau]\[Pi]\[Mu]"]) Mass["\[Tau]"]^3/(2 Mass["\[Mu]"]^2 Mass["\[Pi]+"]) (1-Mass["\[Pi]+"]^2/Mass["\[Tau]"]^2)^2/ (1-Mass["\[Mu]"]^2/Mass["\[Pi]+"]^2)^2/.GetParameters[Errors->True]
SMInfo["R\[Tau]\[Pi]\[Mu]"] := Row[{"Arroyo et al.",Hyperlink["2112.01859","https://arxiv.org/abs/2112.01859"]}]


NPInfo["R\[Tau]\[Pi]\[Mu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["R\[Tau]\[Pi]\[Mu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsection:: *)
(*Semileptonic*)


(* ::Subsubsection:: *)
(*K->\[Pi]e\[Nu]*)


(* ::Subsubsection:: *)
(*K->\[Pi]\[Mu]\[Nu]*)


(* ::Subsubsection:: *)
(*K->\[Pi]\[Mu]\[Nu]/K->\[Pi]e\[Nu]*)


(* ::Section:: *)
(*c -> d *)


ObservableList["c->d"] = {"D->e\[Nu]","D->\[Mu]\[Nu]","D->\[Tau]\[Nu]"(*,
						  "RD\[Pi]\[Mu]e"*)}


(* ::Subsection:: *)
(*Leptonic*)


(* ::Subsubsection::Closed:: *)
(*D -> \[Tau]\[Nu]*)


TheoryExpression["D->\[Tau]\[Nu]"] := BrPtol\[Nu]["D+",(*u*)2,(*d*)1,(*l*)3]


ExpValue$default["D->\[Tau]\[Nu]"] := Around[0.99,Sqrt[0.11^2+0.05^2]]10^-3
ExpInfo["D->\[Tau]\[Nu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["D->\[Tau]\[Nu]"] := SEW Lifetime["D+"] Param["GF"]^2/(8\[Pi]) DecayConstant["D+"]^2 Mass["D+"] Mass["\[Tau]"]^2 (1-Mass["\[Tau]"]^2/Mass["D+"]^2)^2 Abs[Vckm[2,1]]^2 /.SubstituteSM /.GetParameters[Errors->True]
SMInfo["D->\[Tau]\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["D->\[Tau]\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["D->\[Tau]\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*D -> \[Mu]\[Nu]*)


TheoryExpression["D->\[Mu]\[Nu]"] := BrPtol\[Nu]["D+",(*u*)2,(*d*)1,(*l*)2]


ExpValue$default["D->\[Mu]\[Nu]"] := Around[4.02,0.09]10^-4
ExpInfo["D->\[Mu]\[Nu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["D->\[Mu]\[Nu]"] := SEW Lifetime["D+"] Param["GF"]^2/(8\[Pi]) DecayConstant["D+"]^2 Mass["D+"] Mass["\[Mu]"]^2 (1-Mass["\[Mu]"]^2/Mass["D+"]^2)^2 Abs[Vckm[2,1]]^2 /.SubstituteSM /.GetParameters[Errors->True]
SMInfo["D->\[Mu]\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["D->\[Mu]\[Nu]"] := Row[{"Becirevic et al.", Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["D->\[Mu]\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*D -> e\[Nu]*)


TheoryExpression["D->e\[Nu]"] := BrPtol\[Nu]["D+",(*u*)2,(*d*)1,(*l*)1]


ExpValue$default["D->e\[Nu]"] := Around[0,9.7]10^-7 conv90to95CL/2
ExpInfo["D->e\[Nu]"] := Row[{"BES-III"}, Hyperlink["Chin.Phys.C (2025)","https://doi.org/10.1088/1674-1137/adc11d"]]


SMPrediction$default["D->e\[Nu]"] := SEW Lifetime["D+"] Param["GF"]^2/(8\[Pi]) DecayConstant["D+"]^2 Mass["D+"] Mass["e"]^2 (1-Mass["e"]^2/Mass["D+"]^2)^2 Abs[Vckm[2,1]]^2 /.SubstituteSM/.GetParameters[Errors->True]
SMInfo["D->e\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["D->e\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["D->e\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*RDe\[Mu] = D -> e\[Nu]/D->\[Mu]\[Nu]*)


TheoryExpression["RDe\[Mu]"] :=BrPtol\[Nu]["D+",(*u*)2,(*d*)1,(*l*)1]/BrPtol\[Nu]["D+",(*u*)2,(*d*)1,(*l*)2]


ExpValue$default["RDe\[Mu]"] := ExpValue$default["D->e\[Nu]"]/ExpValue$default["D->\[Mu]\[Nu]"]


SMPrediction$default["RDe\[Mu]"] := Mass["e"]^2/Mass["\[Mu]"]^2 (1-Mass["e"]^2/Mass["D+"]^2)^2/(1-Mass["\[Mu]"]^2/Mass["D+"]^2)^2 /.GetParameters[Errors->True]
SMInfo["RDe\[Mu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["RDe\[Mu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RDe\[Mu]"] := 2 (*GeV*) 


(* ::Subsubsection::Closed:: *)
(*RD\[Mu]\[Tau] = D-> \[Mu]\[Nu]/D->\[Tau]\[Nu] *)


TheoryExpression["RD\[Mu]\[Tau]"] :=BrPtol\[Nu]["D+",(*u*)2,(*d*)1,(*l*)2]/BrPtol\[Nu]["D+",(*u*)2,(*d*)1,(*l*)3]


ExpValue$default["RD\[Mu]\[Tau]"] := ExpValue$default["D->\[Mu]\[Nu]"]/ExpValue$default["D->\[Tau]\[Nu]"]


SMPrediction$default["RD\[Mu]\[Tau]"] := Mass["\[Mu]"]^2/Mass["\[Tau]"]^2 (1-Mass["\[Mu]"]^2/Mass["D+"]^2)^2/(1-Mass["\[Tau]"]^2/Mass["D+"]^2)^2 /.GetParameters[Errors->True]
SMInfo["RD\[Mu]\[Tau]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["RD\[Mu]\[Tau]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RD\[Mu]\[Tau]"] := 2 (*GeV*) 


(* ::Subsection:: *)
(*Semileptonic - TO DO*)


(* ::Subsubsection:: *)
(*D -> \[Pi]e\[Nu]*)


(* ::Subsubsection:: *)
(*D -> \[Pi]\[Mu]\[Nu]*)


(* ::Subsubsection:: *)
(*D -> \[Pi]\[Mu]\[Nu]/D -> \[Pi]e\[Nu]*)


(* ::Section:: *)
(*c -> s*)


ObservableList["c->s"] = {"Ds->e\[Nu]","Ds->\[Mu]\[Nu]","Ds->\[Tau]\[Nu]"(*,
						  "RDK\[Mu]e"*)}


(* ::Subsection:: *)
(*Leptonic*)


(* ::Subsubsection::Closed:: *)
(*Ds -> \[Tau]\[Nu]*)


TheoryExpression["Ds->\[Tau]\[Nu]"] := BrPtol\[Nu]["Ds",(*u*)2,(*d*)2,(*l*)3]


ExpValue$default["Ds->\[Tau]\[Nu]"] := Around[5.37, Sqrt[0.08^2+0.06^2]]10^-2
ExpInfo["Ds->\[Tau]\[Nu]"] := Row[{"BESIII combination", Hyperlink["2606.11593","https://arxiv.org/abs/2606.11593"]}]


SMPrediction$default["Ds->\[Tau]\[Nu]"] := SEW Lifetime["Ds"] Param["GF"]^2/(8\[Pi]) DecayConstant["Ds"]^2 Mass["Ds"] Mass["\[Tau]"]^2 (1-Mass["\[Tau]"]^2/Mass["Ds"]^2)^2 Abs[Vckm[2,2]]^2 /.SubstituteSM/.GetParameters[Errors->True]
SMInfo["Ds->\[Tau]\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["Ds->\[Tau]\[Nu]"] := Row[{"Becirevic et al.", Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["Ds->\[Tau]\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*Ds -> \[Mu]\[Nu]*)


TheoryExpression["Ds->\[Mu]\[Nu]"] := BrPtol\[Nu]["Ds",(*u*)2,(*d*)2,(*l*)2]


ExpValue$default["Ds->\[Mu]\[Nu]"] := Around[5.37, Sqrt[0.11]]10^-3
ExpInfo["Ds->\[Mu]\[Nu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["Ds->\[Mu]\[Nu]"] := SEW Lifetime["Ds"] Param["GF"]^2/(8\[Pi]) DecayConstant["Ds"]^2 Mass["Ds"] Mass["\[Mu]"]^2 (1-Mass["\[Mu]"]^2/Mass["Ds"]^2)^2 Abs[Vckm[2,2]]^2 /.SubstituteSM/.GetParameters[Errors->True]
SMInfo["Ds->\[Mu]\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["Ds->\[Mu]\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["Ds->\[Mu]\[Nu]"] := 2 (*GeV*) /.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*Ds -> e\[Nu]*)


TheoryExpression["Ds->e\[Nu]"] := BrPtol\[Nu]["Ds",(*u*)2,(*d*)2,(*l*)1]


ExpValue$default["Ds->e\[Nu]"] := Around[0,083 10^-4]*conv90to95CL/2
ExpInfo["Ds->e\[Nu]"] := Row[{"Belle-II", Hyperlink["1307.6240","https://arxiv.org/abs/1307.6240"]}]


SMPrediction$default["Ds->e\[Nu]"] := SEW Lifetime["Ds"] Param["GF"]^2/(8\[Pi]) DecayConstant["Ds"]^2 Mass["Ds"] Mass["e"]^2 (1-Mass["e"]^2/Mass["Ds"]^2)^2 Abs[Vckm[2,2]]^2 /.SubstituteSM/.GetParameters[Errors->True]
SMInfo["Ds->e\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["Ds->e\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["Ds->e\[Nu]"] := 2 (*GeV*) 


(* ::Subsubsection::Closed:: *)
(*RDse\[Mu] = Ds -> e\[Nu]/Ds->\[Mu]\[Nu] *)


TheoryExpression["RDse\[Mu]"] :=BrPtol\[Nu]["Ds",(*u*)2,(*d*)2,(*l*)1]/BrPtol\[Nu]["Ds",(*u*)2,(*d*)2,(*l*)2]


ExpValue$default["RDse\[Mu]"] := ExpValue$default["Ds->e\[Nu]"]/ExpValue$default["Ds->\[Mu]\[Nu]"]
ExpInfo["RDse\[Mu]"] := Row[{"BESIII combination and PDG", Hyperlink["2606.11593","https://arxiv.org/abs/2606.11593"], Ref["PDGK"]}]


SMPrediction$default["RDse\[Mu]"] := Mass["e"]^2/Mass["\[Mu]"]^2 (1-Mass["e"]^2/Mass["Ds"]^2)^2/(1-Mass["\[Mu]"]^2/Mass["Ds"]^2)^2 /.GetParameters[Errors->True]
SMInfo["RDse\[Mu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["RDse\[Mu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RDse\[Mu]"] := 2 (*GeV*) 


(* ::Subsubsection::Closed:: *)
(*RDse\[Tau] = Ds-> e\[Nu]/Ds->\[Tau]\[Nu] *)


TheoryExpression["RDse\[Tau]"] :=BrPtol\[Nu]["Ds",(*u*)2,(*d*)2,(*l*)1]/BrPtol\[Nu]["Ds",(*u*)2,(*d*)2,(*l*)3]


ExpValue$default["RDse\[Tau]"] := ExpValue$default["Ds->e\[Nu]"]/ExpValue$default["Ds->\[Tau]\[Nu]"]
ExpInfo["RDse\[Tau]"] := Row[{"Belle-II and PDG", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"], Ref["PDGK"]}]


SMPrediction$default["RDse\[Tau]"] := Mass["e"]^2/Mass["\[Tau]"]^2 (1-Mass["e"]^2/Mass["Ds"]^2)^2/(1-Mass["\[Tau]"]^2/Mass["Ds"]^2)^2 /.GetParameters[Errors->True]
SMInfo["RDse\[Tau]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["RDse\[Tau]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RDse\[Tau]"] := 2 (*GeV*) 


(* ::Subsubsection:: *)
(*RDs\[Mu]\[Tau] = Ds-> \[Mu]\[Nu]/Ds->\[Tau]\[Nu] *)


TheoryExpression["RDs\[Mu]\[Tau]"] :=BrPtol\[Nu]["Ds",(*u*)2,(*d*)2,(*l*)2]/BrPtol\[Nu]["Ds",(*u*)2,(*d*)2,(*l*)3]


ExpValue$default["RDs\[Mu]\[Tau]"] := ExpValue$default["Ds->\[Mu]\[Nu]"]/ExpValue$default["Ds->\[Tau]\[Nu]"]
ExpInfo["RDs\[Mu]\[Tau]"] := Row[{"Belle-II and PDG", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"], Ref["PDGK"]}]


SMPrediction$default["RDs\[Mu]\[Tau]"] := Mass["\[Mu]"]^2/Mass["\[Tau]"]^2 (1-Mass["\[Mu]"]^2/Mass["Ds"]^2)^2/(1-Mass["\[Tau]"]^2/Mass["Ds"]^2)^2 /.GetParameters[Errors->True]
SMInfo["RDs\[Mu]\[Tau]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["RDs\[Mu]\[Tau]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RDs\[Mu]\[Tau]"] := 2 (*GeV*) 


(* ::Subsection:: *)
(*Semileptonic - TO DO*)


(* ::Subsubsection:: *)
(*D -> Ke\[Nu]*)


(* ::Subsubsection:: *)
(*D -> K\[Mu]\[Nu]*)


(* ::Subsubsection:: *)
(*D -> K\[Mu]\[Nu]/D -> Ke\[Nu]*)


(* ::Section:: *)
(*b -> u*)


ObservableList["b->u"] = {"B->e\[Nu]","B\[Rule]\[Mu]\[Nu]","B->\[Tau]\[Nu]"(*,
						  "RB\[Pi]\[Mu]e","RB\[Pi]\[Tau]l"*)};


(* ::Subsection:: *)
(*Leptonic*)


(* ::Subsubsection::Closed:: *)
(*B -> \[Tau]\[Nu]*)


TheoryExpression["B->\[Tau]\[Nu]"] := BrPtol\[Nu]["B+",(*u*)1,(*d*)3,(*l*)3]


ExpValue$default["B->\[Tau]\[Nu]"] :=Around[1.12,0.19]*10^-4
ExpInfo["B->\[Tau]\[Nu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["B->\[Tau]\[Nu]"] := SEW Lifetime["B+"] Param["GF"]^2/(8\[Pi]) DecayConstant["B+"]^2 Mass["B+"] Mass["\[Tau]"]^2 (1-Mass["\[Tau]"]^2/Mass["Bc"]^2)^2 Abs[Vckm[1,3]]^2 /.SubstituteSM/.GetParameters[Errors->True]
SMInfo["B->\[Tau]\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["B->\[Tau]\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["B->\[Tau]\[Nu]"] := Mass["b"]/.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*B -> \[Mu]\[Nu]*)


TheoryExpression["B->\[Mu]\[Nu]"] := BrPtol\[Nu]["B+",(*u*)1,(*d*)3,(*l*)2]


ExpValue$default["B->\[Mu]\[Nu]"] :=Around[0,0.86*10^-6]*conv90to95CL/2
ExpInfo["B->\[Mu]\[Nu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["B->\[Mu]\[Nu]"] := SEW Lifetime["B+"] Param["GF"]^2/(8\[Pi]) DecayConstant["B+"]^2 Mass["B+"] Mass["\[Mu]"]^2 (1-Mass["\[Mu]"]^2/Mass["Bc"]^2)^2 Abs[Vckm[1,3]]^2 /.SubstituteSM/.GetParameters[Errors->True]
SMInfo["B->\[Mu]\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["B->\[Mu]\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["B->\[Mu]\[Nu]"] := Mass["b"]/.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*B -> e\[Nu]*)


TheoryExpression["B->e\[Nu]"] := BrPtol\[Nu]["B+",(*u*)1,(*d*)3,(*l*)1]


ExpValue$default["B->e\[Nu]"] := Around[0,0.98*10^-6]*conv90to95CL/2
ExpInfo["B->e\[Nu]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["B->e\[Nu]"] := SEW Lifetime["B+"] Param["GF"]^2/(8\[Pi]) DecayConstant["B+"]^2 Mass["B+"] Mass["\[Mu]"]^2 (1-Mass["\[Mu]"]^2/Mass["Bc"]^2)^2 Abs[Vckm[1,3]]^2 /.SubstituteSM/.GetParameters[Errors->True]
SMInfo["B->e\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["B->\[Mu]\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["B->\[Mu]\[Nu]"] := Mass["b"]/.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*RBe\[Tau] = B -> e\[Nu]/B->\[Tau]\[Nu] *)


TheoryExpression["RBe\[Tau]"] := BrPtol\[Nu]["B+",(*u*)1,(*d*)3,(*l*)1]/BrPtol\[Nu]["B+",(*u*)1,(*d*)3,(*l*)3]


ExpValue$default["RBe\[Tau]"] := ExpValue$default["B->e\[Nu]"]/ExpValue$default["B->\[Tau]\[Nu]"]
ExpInfo["RBe\[Tau]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["RBe\[Tau]"] := Mass["e"]^2/Mass["\[Tau]"]^2 (1-Mass["e"]^2/Mass["B+"]^2)^2/(1-Mass["\[Tau]"]^2/Mass["B+"]^2)^2 /.GetParameters[Errors->True]
SMInfo["RBe\[Tau]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["RBe\[Tau]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RBe\[Tau]"] := Mass["b"]/.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*RB\[Mu]\[Tau] = B -> \[Mu]\[Nu]/B->\[Tau]\[Nu] *)


TheoryExpression["RB\[Mu]\[Tau]"] := BrPtol\[Nu]["B+",(*u*)1,(*d*)3,(*l*)2]/BrPtol\[Nu]["B+",(*u*)1,(*d*)3,(*l*)3]


ExpValue$default["RB\[Mu]\[Tau]"] := ExpValue$default["B->\[Mu]\[Nu]"]/ExpValue$default["B->\[Tau]\[Nu]"]
ExpInfo["RB\[Mu]\[Tau]"] := Row[{"PDG", Ref["PDGK"]}]


SMPrediction$default["RB\[Mu]\[Tau]"] := Mass["\[Mu]"]^2/Mass["\[Tau]"]^2 (1-Mass["\[Mu]"]^2/Mass["B+"]^2)^2/(1-Mass["\[Tau]"]^2/Mass["B+"]^2)^2 /.GetParameters[Errors->True]
SMInfo["RB\[Mu]\[Tau]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["RB\[Mu]\[Tau]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RB\[Mu]\[Tau]"] := Mass["b"]/.GetParameters[]


(* ::Subsection:: *)
(*Semileptonic*)


(* ::Subsubsection:: *)
(*B -> \[Pi] e\[Nu] (TO DO- but be careful with conflicts with Luighi!)*)


(* ::Subsubsection:: *)
(*B -> \[Pi] \[Mu]\[Nu] (TO DO- but be careful with conflicts with Luighi!)*)


(* ::Section:: *)
(*b -> c*)


(* TO BE FIXED: need mc at mb *)


ObservableList["b->c"] = {"Bc->e\[Nu]","Bc->\[Mu]\[Nu]","Bc->\[Tau]\[Nu]",
						  "RBD\[Mu]e" ,"RBD\[Tau]l"};


(* ::Subsection:: *)
(*Leptonic*)


(* ::Subsubsection::Closed:: *)
(*Bc -> \[Tau]\[Nu]*)


TheoryExpression["Bc->\[Tau]\[Nu]"] := BrPtol\[Nu]["Bc",(*u*)2,(*d*)3,(*l*)3]


ExpValue$default["Bc->\[Tau]\[Nu]"] := Around[0,0.3]
ExpInfo["Bc->\[Tau]\[Nu]"] := Row[{"Condition that the total width is not saturated ", Ref["PDGK"]}]


SMPrediction$default["Bc->\[Tau]\[Nu]"] := SEW Lifetime["Bc"] Param["GF"]^2/(8\[Pi]) DecayConstant["Bc"]^2 Mass["Bc"] Mass["\[Tau]"]^2 (1-Mass["\[Tau]"]^2/Mass["Bc"]^2)^2 Abs[Vckm[2,3]]^2 /.SubstituteSM/.GetParameters[Errors->True]
SMInfo["Bc->\[Tau]\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/abs/1509.02220"]}]


NPInfo["Bc->\[Tau]\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["Bc->\[Tau]\[Nu]"] := Mass["b"]/.GetParameters[]


(* ::Subsubsection:: *)
(*Bc -> \[Mu]\[Nu] *)


TheoryExpression["Bc->\[Mu]\[Nu]"] := BrPtol\[Nu]["Bc",(*u*)2,(*d*)3,(*l*)2]


ExpValue$default["Bc->\[Mu]\[Nu]"] := Around[0,0.3]
ExpInfo["Bc->\[Mu]\[Nu]"] := Row[{"Condition that the total width is not saturated ", Ref["PDGK"]}]


SMPrediction$default["Bc->\[Mu]\[Nu]"] := SEW Lifetime["Bc"] Param["GF"]^2/(8\[Pi]) DecayConstant["Bc"]^2 Mass["Bc"] Mass["\[Mu]"]^2 (1-Mass["\[Mu]"]^2/Mass["Bc"]^2)^2 Abs[Vckm[2,3]]^2 /.GetParameters[Errors->True] /.SubstituteSM
SMInfo["Bc->\[Mu]\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/pdf/1509.02220"]}]


NPInfo["Bc->\[Mu]\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["Bc->\[Mu]\[Nu]"] := Mass["b"]/.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*Bc -> e\[Nu] *)


TheoryExpression["Bc->e\[Nu]"] := BrPtol\[Nu]["Bc",(*u*)2,(*d*)3,(*l*)1]


ExpValue$default["Bc->e\[Nu]"] := Around[0,0.3]
ExpInfo["Bc->e\[Nu]"] := Row[{"Condition that the total width is not saturated ", Ref["PDGK"]}]


SMPrediction$default["Bc->e\[Nu]"] := SEW Lifetime["Bc"] Param["GF"]^2/(8\[Pi]) DecayConstant["Bc"]^2 Mass["Bc"] Mass["e"]^2 (1-Mass["e"]^2/Mass["Bc"]^2)^2 Abs[Vckm[2,3]]^2 /.SubstituteSM /.GetParameters[Errors->True]
SMInfo["Bc->e\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/pdf/1509.02220"]}]


NPInfo["Bc->e\[Nu]"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["Bc->e\[Nu]"] := Mass["b"]/.GetParameters[]


(* ::Subsection:: *)
(*Semileptonic*)


(* TO CORRECT: I am not summing on neutrino flavors *)


(* ::Subsubsection:: *)
(*B0 -> D+e\[Nu] (TO DO- but be careful with conflicts with Luighi!)*)


(* ::Subsubsection:: *)
(*B0 -> D+\[Mu]\[Nu] (TO DO- but be careful with conflicts with Luighi!)*)


(* ::Subsubsection::Closed:: *)
(*B0 -> D+\[Tau]\[Nu] *)


TheoryExpression["B0->D+\[Tau]\[Nu]"] := Lifetime["B0"]*SEW*mean\[CapitalGamma]obs["B0->D+\[Tau]\[Nu]"]/.Around[a_,b_]->a


SMPrediction$default["B0->D+\[Tau]\[Nu]"] := Lifetime["B0"]*SEW*\[CapitalGamma]obs["B0->D+\[Tau]\[Nu]"]/.PhiPPpl\[Nu]Rep["B0->D+\[Tau]\[Nu]"]/.a_WCL->SMValue[a,TreeOnly->True]/.GetParameters[Errors->False]
SMInfo["B0->D+\[Tau]\[Nu]"] := Row[{"FLAG 2+1 average"},Hyperlink["2411.04268","https://arxiv.org/abs/2411.04268"]]


(* Check if it works! *)


NPInfo["B0->D+\[Tau]\[Nu]"] := Row[{"Becirevic et al."},Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]]


LowScale$default["B0->D+\[Tau]\[Nu]"] := Mass["b"]/.GetParameters[]


(* ::Subsubsection:: *)
(*RBD\[Mu]e = B (B->D\[Mu]\[Nu])/B(B->De\[Nu])*)


TheoryExpression["RBD\[Mu]e"] := mean\[CapitalGamma]obs["B0->D+\[Mu]\[Nu]"]/mean\[CapitalGamma]obs["B0->D+e\[Nu]"]/.Around[a_,b_]->a


SMPrediction$default["RBD\[Mu]e"] := mean\[CapitalGamma]obs["B0->D+\[Mu]\[Nu]"]/mean\[CapitalGamma]obs["B0->D+e\[Nu]"]/.PhiPPpl\[Nu]Rep["RD(\[Mu]/e)"]/.a_WCL->SMValue[a,TreeOnly->True]/.GetParameters[Errors->False]
SMInfo["RBD\[Mu]e"] := Row[{"FLAG24 2+1 average"},Hyperlink["2411.04268","https://arxiv.org/abs/2411.04268"]]


ExpValue$default["RBD\[Mu]e"] := Around[1.00,0.05]
ExpInfo["RBD\[Mu]e"] := Row[{"Belle 2015", Hyperlink["Belle","https://arxiv.org/abs/1510.03657"]}]


NPInfo["RBD\[Mu]e"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RBD\[Mu]e"] := Mass["b"]/.GetParameters[]


(* ::Subsubsection::Closed:: *)
(*RBD\[Tau]l = B (B->D\[Tau]\[Nu])/B(B->Dl\[Nu])*)


TheoryExpression["RBD\[Tau]l"] := (2 mean\[CapitalGamma]obs["B0->D+\[Tau]\[Nu]"])/(mean\[CapitalGamma]obs["B0->D+\[Mu]\[Nu]"]+mean\[CapitalGamma]obs["B0->D+e\[Nu]"])/.Around[a_,b_]->a


SMPrediction$default["RBD\[Tau]l"] := (2 mean\[CapitalGamma]obs["B0->D+\[Tau]\[Nu]"])/(mean\[CapitalGamma]obs["B0->D+\[Mu]\[Nu]"]+mean\[CapitalGamma]obs["B0->D+e\[Nu]"])/.PhiPPpl\[Nu]Rep["RD(\[Tau]/l)"]/.a_WCL->SMValue[a,TreeOnly->True]/.GetParameters[Errors->False]
SMInfo["RBD\[Tau]l"] := Row[{"FLAG 2+1 average"},Hyperlink["2411.04268","https://arxiv.org/abs/2411.04268"]]


ExpValue$default["RBD\[Tau]l"] := Around[0.359,0.024]
ExpInfo["RBD\[Tau]l"] := Row[{"HFLAV average (Aug. 2026)", Hyperlink["HFLAV","https://hflav-eos.web.cern.ch/hflav-eos/semi/ichep26/html/RDsDsstar/RDRDs.html"]}]


NPInfo["RBD\[Tau]l"] := Row[{"Becirevic et al.",Hyperlink["2012.09872","https://arxiv.org/abs/2012.09872"]}]


LowScale$default["RBD\[Tau]l"] := Mass["b"]/.GetParameters[]


(* ::Chapter:: *)
(*OLD -- to be replaced little by little*)


(* ::Section::Closed:: *)
(*Semileptonic inputs (Luighi, to be substituted by Olcyr's numbers eventually)*)


(* ::Code:: *)
(**)


SubstitutePsi = {
	(* VV *)
	Psi["VV"]["K+->\[Pi]0e\[Nu]"] -> Around[9.23,0.05]*10^-8,
	Psi["VV"]["KL->\[Pi]-e\[Nu]"] -> Around[9.34,0.05]*10^-8,
	Psi["VV"]["K+->\[Pi]0\[Mu]\[Nu]"] -> Around[6.052,0.032]*10^-8,
	Psi["VV"]["KL->\[Pi]-\[Mu]\[Nu]"] -> Around[6.119,0.033]*10^-8,
	Psi["VV"]["B0->D+e\[Nu]"] -> Around[0.00545,0.00014],
	Psi["VV"]["B-->D0e\[Nu]"] -> Around[0.00548,0.00014],
	Psi["VV"]["B0->D+\[Mu]\[Nu]"] -> Around[0.00543,0.00014],
	Psi["VV"]["B-->D0\[Mu]\[Nu]"] -> Around[0.00546,0.00014],
	Psi["VV"]["B0->\[Pi]-e\[Nu]"] -> Around[0.00112,0.00011],
	Psi["VV"]["B0->\[Pi]-\[Mu]\[Nu]"] -> Around[0.00112,0.00011],
	(* VS *)
	Psi["VS"]["K+->\[Pi]0e\[Nu]"] -> Around[2.423,0.013]*10^-10,
	Psi["VS"]["KL->\[Pi]-e\[Nu]"] -> Around[2.447,0.014]*10^-10,
	Psi["VS"]["K+->\[Pi]0\[Mu]\[Nu]"] -> Around[2.425,0.016]*10^-8,
	Psi["VS"]["KL->\[Pi]-\[Mu]\[Nu]"] -> Around[2.445,0.016]*10^-8,
	Psi["VS"]["B0->D+e\[Nu]"] -> Around[1.350,0.030]*10^-5,
	Psi["VS"]["B-->D0e\[Nu]"] -> Around[1.357,0.030]*10^-5,
	Psi["VS"]["B0->D+\[Mu]\[Nu]"] -> Around[0.00275,0.00006],
	Psi["VS"]["B-->D0\[Mu]\[Nu]"] -> Around[0.00276,0.00006],
	Psi["VS"]["B0->\[Pi]-e\[Nu]"] -> Around[3.79,0.33]*10^-6,
	Psi["VS"]["B0->\[Pi]-\[Mu]\[Nu]"] -> Around[7.8,0.7]*10^-4,
	(* VT *)
	Psi["VT"]["K+->\[Pi]0e\[Nu]"] -> Around[3.83,0.14]*10^-10,
	Psi["VT"]["KL->\[Pi]-e\[Nu]"] -> Around[3.83,0.14]*10^-10,
	Psi["VT"]["K+->\[Pi]0\[Mu]\[Nu]"] -> Around[2.85,0.10]*10^-8,
	Psi["VT"]["KL->\[Pi]-\[Mu]\[Nu]"] -> Around[2.85,0.10]*10^-8,
	Psi["VT"]["B0->D+e\[Nu]"] -> Around[5.06,0.34]*10^-6,
	Psi["VT"]["B-->D0e\[Nu]"] -> Around[5.09,0.34]*10^-6,
	Psi["VT"]["B0->D+\[Mu]\[Nu]"] -> Around[0.00102,0.00007],
	Psi["VT"]["B-->D0\[Mu]\[Nu]"] -> Around[0.00103,0.00007],
	Psi["VT"]["B0->\[Pi]-e\[Nu]"] -> Around[1.17,0.08]*10^-6,
	Psi["VT"]["B0->\[Pi]-\[Mu]\[Nu]"] -> Around[2.41,0.17]*10^-4,
	(* SS *)
	Psi["SS"]["K+->\[Pi]0e\[Nu]"] -> Around[1.209,0.009]*10^-8,
	Psi["SS"]["KL->\[Pi]-e\[Nu]"] -> Around[1.217,0.009]*10^-8,
	Psi["SS"]["K+->\[Pi]0\[Mu]\[Nu]"] -> Around[7.96,0.06]*10^-9,
	Psi["SS"]["KL->\[Pi]-\[Mu]\[Nu]"] -> Around[8.01,0.06]*10^-9,
	Psi["SS"]["B0->D+e\[Nu]"] -> Around[0.0658,0.0012],
	Psi["SS"]["B-->D0e\[Nu]"] -> Around[0.0663,0.0012],
	Psi["SS"]["B0->D+\[Mu]\[Nu]"] -> Around[0.0655,0.0012],
	Psi["SS"]["B-->D0\[Mu]\[Nu]"] -> Around[0.0661,0.0012],
	Psi["SS"]["B0->\[Pi]-e\[Nu]"] -> Around[0.077,0.007],
	Psi["SS"]["B0->\[Pi]-\[Mu]\[Nu]"] -> Around[0.077,0.007],
	(* TT *)
	Psi["TT"]["K+->\[Pi]0e\[Nu]"] -> Around[1.20,0.09]*10^-8,
	Psi["TT"]["KL->\[Pi]-e\[Nu]"] -> Around[1.18,0.09]*10^-8,
	Psi["TT"]["K+->\[Pi]0\[Mu]\[Nu]"] -> Around[9.4,0.7]*10^-9,
	Psi["TT"]["KL->\[Pi]-\[Mu]\[Nu]"] -> Around[9.3,0.7]*10^-9,
	Psi["TT"]["B0->D+e\[Nu]"] -> Around[0.0037,0.0005],
	Psi["TT"]["B-->D0e\[Nu]"] -> Around[0.0037,0.0005],
	Psi["TT"]["B0->D+\[Mu]\[Nu]"] -> Around[0.0037,0.0005],
	Psi["TT"]["B-->D0\[Mu]\[Nu]"] -> Around[0.0037,0.0005],
	Psi["TT"]["B0->\[Pi]-e\[Nu]"] -> Around[0.0053,0.0005],
	Psi["TT"]["B0->\[Pi]-\[Mu]\[Nu]"] -> Around[0.0053,0.0005],
	(* Corrections for Kaons *)
	\[Delta]EM["K+->\[Pi]0e\[Nu]"] -> Around[0.21,0.05]*10^-2,
	\[Delta]EM["KL->\[Pi]-e\[Nu]"] -> Around[1.16,0.03]*10^-2,
	\[Delta]EM["K+->\[Pi]0\[Mu]\[Nu]"] -> Around[0.21,0.05]*10^-2,
	\[Delta]EM["KL->\[Pi]-\[Mu]\[Nu]"] -> Around[1.16,0.03]*10^-2,
	\[Delta]SU2["K+->\[Pi]0e\[Nu]"] -> Around[4.57,0.20]*10^-2,
	\[Delta]SU2["KL->\[Pi]-e\[Nu]"] -> Around[0,0],
	\[Delta]SU2["K+->\[Pi]0\[Mu]\[Nu]"] -> Around[4.57,0.20]*10^-2,
	\[Delta]SU2["KL->\[Pi]-\[Mu]\[Nu]"] -> Around[0,0],
	SEW -> Around[1.0232,0.0003]
};


(* ::Section::Closed:: *)
(*b -> c (Luighi, to be substituted by Olcyr's implementation)*)


BtoDl\[Nu][proc_String,lep_] := Sum[(Psi["VV"][proc]Abs[WCL["\[Nu]eduVLL",{nu,lep,3,2}] + WCL["\[Nu]eduVLR",{nu,lep,3,2}]]^2+Psi["VS"][proc]/(Mass["b"]-Mass["c"]) Re[(WCL["\[Nu]eduVLL",{nu,lep,3,2}] + WCL["\[Nu]eduVLR",{nu,lep,3,2}])(WCL["\[Nu]eduSRR",{nu,lep,3,2}]+WCL["\[Nu]eduSRL",{nu,lep,3,2}])\[Conjugate]]+Psi["VT"][proc]Re[(WCL["\[Nu]eduVLL",{nu,lep,3,2}] + WCL["\[Nu]eduVLR",{nu,lep,3,2}])WCL["\[Nu]eduTRR",{nu,lep,3,2}]\[Conjugate]]+Psi["SS"][proc]/(Mass["b"]-Mass["c"])^2 Abs[WCL["\[Nu]eduSRR",{nu,lep,3,2}] + WCL["\[Nu]eduSRL",{nu,lep,3,2}]]^2+Psi["TT"][proc]Abs[WCL["\[Nu]eduTRR",{nu,lep,3,2}]]^2),{nu,3}]


(* ::Subsection:: *)
(*B0 -> D+e\[Nu] *)


TheoryExpression["B0->D+e\[Nu]"] := Lifetime["B0"]*BtoDl\[Nu]["B0->D+e\[Nu]",1]


ExpValue$default["B0->D+e\[Nu]"] := 0 


(* ::Subsection:: *)
(*B- -> D0e\[Nu]*)


TheoryExpression["B-->D0e\[Nu]"] := Lifetime["B+"]*BtoDl\[Nu]["B-->D0e\[Nu]",1]


ExpValue$default["B-->D0e\[Nu]"] := 0 


(* ::Subsection:: *)
(*B0 -> D+\[Mu]\[Nu]*)


TheoryExpression["B0->D+\[Mu]\[Nu]"] := Lifetime["B0"]*BtoDl\[Nu]["B0->D+\[Mu]\[Nu]",2]


ExpValue$default["B0->D+\[Mu]\[Nu]"] := Around[2.03,Sqrt[0.04^2+0.08^2]]*(10^-2) (* Just Belle-II, temporary *)


(*SMValue$default["B->D\[Mu]\[Nu]"] := *)


(* ::Subsection:: *)
(*B- -> D0\[Mu]\[Nu]*)


TheoryExpression["B-->D0\[Mu]\[Nu]"] := Lifetime["B+"]*BtoDl\[Nu]["B-->D0\[Mu]\[Nu]",2]


(*TheoryExpression["B-->D0\[InvisibleComma]\[Mu]\[Nu]"] := Lifetime["B+"]*BtoDl\[Nu]["B-->D0\[Mu]\[Nu]",2]*)


ExpValue$default["B-->D0\[Mu]\[Nu]"] := 0 


(* ::Subsection:: *)
(*B0->D+l\[Nu] (e,\[Mu] average)*)


TheoryExpression["B0->D+l\[Nu]"] := 1/2 (TheoryExpression["B0->D+e\[Nu]"]+TheoryExpression["B0->D+\[Mu]\[Nu]"])//Simplify


ExpValue$default["B0->D+l\[Nu]"] := Around[2.12,Sqrt[0.02^2+0.06^2]]*10^-2


(* ::Subsection:: *)
(*B- ->D0l\[Nu] (e,\[Mu] average)*)


TheoryExpression["B-->D0l\[Nu]"] := 1/2 (TheoryExpression["B-->D0e\[Nu]"]+TheoryExpression["B-->D0\[Mu]\[Nu]"])//Simplify


ExpValue$default["B-->D0l\[Nu]"] := Around[2.21 . Sqrt[0.02^2+0.06^2]]*10^-2


(* ::Subsection:: *)
(*Isospin average*)


TheoryExpression["B->Dl\[Nu]_iso"] := 1/2 (TheoryExpression["B0->D+l\[Nu]"]+Lifetime["B0"]/Lifetime["B+"] TheoryExpression["B-->D0l\[Nu]"])//Simplify


ExpValue$default["B->Dl\[Nu]_iso"] := Around[2.11,Sqrt[0.01^2+0.05^2]]*10^-2


SMPrediction$default["B->Dl\[Nu]_iso"] := TheoryExpression["B->Dl\[Nu]_iso"]/.a_WCL->SMValue[a,TreeOnly->True]/.GetParameters[Errors->True]/.SubstitutePsi


ExpInfo["B->Dl\[Nu]_iso"] := "Isospin average of B0->D+ and B-->D0, from HFLAV (insert link)"


(* ::Section::Closed:: *)
(*b -> u (Luighi, to be substituted by Olcyr's implementation)*)


Bto\[Pi]l\[Nu][proc_String,lep_] := Sum[(Psi["VV"][proc]Abs[WCL["\[Nu]eduVLL",{nu,lep,3,1}] + WCL["\[Nu]eduVLR",{nu,lep,3,1}]]^2+Psi["VS"][proc]/(Mass["b"]-Mass["u"]) Re[(WCL["\[Nu]eduVLL",{nu,lep,3,1}] + WCL["\[Nu]eduVLR",{nu,lep,3,1}])(WCL["\[Nu]eduSRR",{nu,lep,3,1}]+WCL["\[Nu]eduSRL",{nu,lep,3,1}])\[Conjugate]]+Psi["VT"][proc]Re[(WCL["\[Nu]eduVLL",{nu,lep,3,1}] + WCL["\[Nu]eduVLR",{nu,lep,3,1}])WCL["\[Nu]eduTRR",{nu,lep,3,1}]\[Conjugate]]+Psi["SS"][proc]/(Mass["b"]-Mass["u"])^2 Abs[WCL["\[Nu]eduSRR",{nu,lep,3,1}] + WCL["\[Nu]eduSRL",{nu,lep,3,1}]]^2+Psi["TT"][proc]Abs[WCL["\[Nu]eduTRR",{nu,lep,3,1}]]^2),{nu,3}]


(* ::Subsection:: *)
(*B0 -> \[Pi]e\[Nu] (>16 GeV^2)*)


TheoryExpression["B0->\[Pi]-e\[Nu]_high"] := Lifetime["B0"]*Bto\[Pi]l\[Nu]["B0->\[Pi]-e\[Nu]",1]


(* ::Subsection:: *)
(*B0 -> \[Pi]\[Mu]\[Nu] (>16 GeV^2)*)


TheoryExpression["B0->\[Pi]-\[Mu]\[Nu]_high"] := Lifetime["B0"]*Bto\[Pi]l\[Nu]["B0->\[Pi]-\[Mu]\[Nu]",2]


(* ::Subsection:: *)
(*B0->\[Pi]l\[Nu] (e,\[Mu] average) (>16 GeV^2)*)


TheoryExpression["B0->\[Pi]-l\[Nu]_high"] := 1/2 (TheoryExpression["B0->\[Pi]-e\[Nu]_high"]+TheoryExpression["B0->\[Pi]-\[Mu]\[Nu]_high"])//Simplify


ExpValue$default["B0->\[Pi]-l\[Nu]_high"] := Around[4.04,0.21]*10^-5


SMPrediction$default["B0->\[Pi]-l\[Nu]_high"] := TheoryExpression["B0->\[Pi]-l\[Nu]_high"]/.a_WCL->SMValue[a,TreeOnly->True]/.GetParameters[Errors->True]/.SubstitutePsi


(* ::Subsection:: *)
(*Correlations*)


(* ::Section:: *)
(*s -> u *)


ObservableList["s->u"] = {(*"K+->\[Pi]0\[Mu]\[Nu]", "KL->\[Pi]-\[Mu]\[Nu]",*) (*"K+->\[Mu]\[Nu]", "K+->e\[Nu]"*)};


(* ::Subsection:: *)
(*Semileptonic (Luighi, to be substituted by Olcyr's implementation)*)


Kto\[Pi]l\[Nu][proc_String,lep_] := (1+\[Delta]EM[proc]+\[Delta]SU2[proc])Sum[(Psi["VV"][proc]Abs[WCL["\[Nu]eduVLL",{nu,lep,2,1}] + WCL["\[Nu]eduVLR",{nu,lep,2,1}]]^2+Psi["VS"][proc]/(Mass["s"]-Mass["u"]) Re[(WCL["\[Nu]eduVLL",{nu,lep,2,1}] + WCL["\[Nu]eduVLR",{nu,lep,2,1}])(WCL["\[Nu]eduSRR",{nu,lep,2,1}]+WCL["\[Nu]eduSRL",{nu,lep,2,1}])\[Conjugate]]+Psi["VT"][proc]Re[(WCL["\[Nu]eduVLL",{nu,lep,2,1}] + WCL["\[Nu]eduVLR",{nu,lep,2,1}])WCL["\[Nu]eduTRR",{nu,lep,2,1}]\[Conjugate]]+Psi["SS"][proc]/(Mass["s"]-Mass["u"])^2 Abs[WCL["\[Nu]eduSRR",{nu,lep,2,1}] + WCL["\[Nu]eduSRL",{nu,lep,2,1}]]^2+Psi["TT"][proc]Abs[WCL["\[Nu]eduTRR",{nu,lep,2,1}]]^2),{nu,3}]


(* ::Subsubsection:: *)
(*K+ -> \[Pi]0e\[Nu]*)


TheoryExpression["K+->\[Pi]0e\[Nu]"] := Lifetime["K+"]/2*SEW*Kto\[Pi]l\[Nu]["K+->\[Pi]0e\[Nu]",1]


ExpValue$default["K+->\[Pi]0e\[Nu]"] := Around[5.088,0.027]*10^-2


SMPrediction$default["K+->\[Pi]0e\[Nu]"] := TheoryExpression["K+->\[Pi]0e\[Nu]"]/.a_WCL->SMValue[a,TreeOnly->True]/.GetParameters[Errors->True]/.SubstitutePsi


(* ::Subsubsection:: *)
(*KL -> \[Pi]-e\[Nu]*)


TheoryExpression["KL->\[Pi]-e\[Nu]"] := Lifetime["KL"]*SEW*Kto\[Pi]l\[Nu]["KL->\[Pi]-e\[Nu]",1]


ExpValue$default["KL->\[Pi]-e\[Nu]"] := Around[4.056,0.009]*10^-1


SMPrediction$default["KL->\[Pi]-e\[Nu]"] := TheoryExpression["KL->\[Pi]-e\[Nu]"]/.a_WCL->SMValue[a,TreeOnly->True]/.GetParameters[Errors->True]/.SubstitutePsi


(* ::Subsubsection:: *)
(*K+ -> \[Pi]0\[Mu]\[Nu]*)


TheoryExpression["K+->\[Pi]0\[Mu]\[Nu]"] := Lifetime["K+"]/2*SEW*Kto\[Pi]l\[Nu]["K+->\[Pi]0\[Mu]\[Nu]",2]


ExpValue$default["K+->\[Pi]0\[Mu]\[Nu]"] := Around[3.366,0.030]*10^-2
ExpInfo["K+->\[Pi]0\[Mu]\[Nu]"] := Row[{"From Moulson ", Hyperlink["1704.04104","https://arxiv.org/pdf/1704.04104"]}]


SMPrediction$default["K+->\[Pi]0\[Mu]\[Nu]"] := TheoryExpression["K+->\[Pi]0\[Mu]\[Nu]"]/.a_WCL->SMValue[a,TreeOnly->True]/.GetParameters[Errors->True]/.SubstitutePsi
SMInfo["K+->\[Pi]0\[Mu]\[Nu]"] := "To be filled in by Luighi"


NPContribution$default["K+->\[Pi]0\[Mu]\[Nu]"] := NPFromTheoryExpression["K+->\[Pi]0\[Mu]\[Nu]"]/.SubstitutePsi/.Around[a_,b_]->a


LowScale$default["K+->\[Pi]0\[Mu]\[Nu]"] := Mass["K+"]/.GetParameters[]


(* ::Subsubsection:: *)
(*KL -> \[Pi]-\[Mu]\[Nu]*)


TheoryExpression["KL->\[Pi]-\[Mu]\[Nu]"] := Lifetime["KL"]*SEW*Kto\[Pi]l\[Nu]["KL->\[Pi]-\[Mu]\[Nu]",2]


ExpValue$default["KL->\[Pi]-\[Mu]\[Nu]"] := Around[2.704,0.010]*10^-1
ExpInfo["KL->\[Pi]-\[Mu]\[Nu]"] := Row[{"From Moulson ", Hyperlink["1704.04104","https://arxiv.org/pdf/1704.04104"]}]


SMPrediction$default["KL->\[Pi]-\[Mu]\[Nu]"] := TheoryExpression["KL->\[Pi]-\[Mu]\[Nu]"]/.a_WCL->SMValue[a,TreeOnly->True]/.GetParameters[Errors->True]/.SubstitutePsi
SMInfo["KL->\[Pi]-\[Mu]\[Nu]"] := "To be filled in by Luighi"


NPContribution$default["KL->\[Pi]-\[Mu]\[Nu]"] := NPFromTheoryExpression["KL->\[Pi]-\[Mu]\[Nu]"]/.SubstitutePsi/.Around[a_,b_]->a


(* TO BE FIXED, 2 GEV *)


LowScale$default["KL->\[Pi]-\[Mu]\[Nu]"] := Mass["K0"]/.GetParameters[]


(* ::Subsection:: *)
(*Leptonic (Poster child)*)


me = {Mass["e"],Mass["\[Mu]"],Mass["\[Tau]"]};


Ktol\[Nu][lep_] := Lifetime["K+"]/(64 \[Pi]) DecayConstant["K"]^2 Mass["K+"]me[[lep]]^2 (1-me[[lep]]^2/Mass["K+"]^2)^2 Sum[Abs[WCL["\[Nu]eduVLL",{j,lep,2,1}]-WCL["\[Nu]eduVLR",{j,lep,2,1}]-Mass["K+"]^2/(Mass["u"]+Mass["s"]) (WCL["\[Nu]eduSRR",{j,lep,2,1}]-WCL["\[Nu]eduSRL",{j,lep,2,1}])]^2,{j,3}]


(* ::Subsubsection:: *)
(*K -> \[Mu]\[Nu]*)


TheoryExpression["K+->\[Mu]\[Nu]"] := Ktol\[Nu][2]


ExpValue$default["K+->\[Mu]\[Nu]"] := Around[63.56,0.11]*10^-2
ExpInfo["K+->\[Mu]\[Nu]"] := Row[{"From PDG: ", Ref["PDGK"]}]


\[Delta]K = Around[0.0107,0.0021];
SMPrediction$default["K+->\[Mu]\[Nu]"] := Lifetime["K+"]Param["GF"]^2/(8\[Pi]) DecayConstant["K"]^2 Mass["\[Mu]"]^2 Mass["K+"](1-Mass["\[Mu]"]^2/Mass["K+"]^2)^2 Abs[Vckm[1,2]]^2 (1+\[Delta]K)/.GetParameters[Errors->True]
SMInfo["K+->\[Mu]\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/pdf/1509.02220"]}]


LowScale$default["K+->\[Mu]\[Nu]"] := Mass["K+"]/.GetParameters[]


(* ::Subsubsection:: *)
(*K -> e\[Nu]*)


TheoryExpression["K+->e\[Nu]"] := Ktol\[Nu][1]


ExpValue$default["K+->e\[Nu]"] := Around[1.582,0.007]*10^-5
ExpInfo["K+->e\[Nu]"] := Row[{"From PDG: ", Ref["PDGK"]}]


SMPrediction$default["K+->e\[Nu]"] := Lifetime["K+"]Param["GF"]^2/(8\[Pi]) DecayConstant["K"]^2 Mass["e"]^2 Mass["K+"](1-Mass["e"]^2/Mass["K+"]^2)^2 Abs[Vckm[1,2]]^2 (1+\[Delta]K)/.GetParameters[Errors->True]
SMInfo["K+->e\[Nu]"] := Row[{"Rosner et al. ", Hyperlink["1509.02220","https://arxiv.org/pdf/1509.02220"]}]


LowScale$default["K+->e\[Nu]"] := Mass["K+"]/.GetParameters[]
