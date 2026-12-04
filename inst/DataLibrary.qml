import QtQuick
import JASP.Module

DataLibrary
{
	DataFile
	{
		name:			qsTr("Dancing Cats and Dogs")
		description:	qsTr("The number of cats and dogs who learned to dance, trained by one of two types of conditioning. <br><br> The example JASP file demonstrates the use of a log-linear analysis.<br><br> <i>Fictional data from Andy Field.</i>")
		path:			"examples/Dancing Cats and Dogs.jasp"
		dataFile:		"examples/Dancing Cats and Dogs.csv"
	}

	DataFile
	{
		name:			qsTr("Dancing Cats")
		description:	qsTr("The number of cats who learned to dance, trained by one of two types of conditioning. <br><br> The example JASP file demonstrates the use of a chi-squared test of independence.<br><br> <i>Fictional data from Andy Field.</i>")
		path:			"examples/Dancing Cats.jasp"
		dataFile:		"examples/Dancing Cats.csv"
	}

	DataFile
	{
		name:			qsTr("Death Penalty")
		description:	qsTr("Court decisions on a death penalty (i.e., yes or no) split by race of a defendant (i.e., White or Black) and the race of the victim (i.e., White or Black). <br><br> The example JASP file demonstrates the use of a Bayesian log-linear analysis.<br><br> <i>Data from Radelet & Pierce (1991).</i>")
		path:			"examples/Death Penalty.jasp"
		dataFile:		"examples/Death Penalty.csv"
	}

	DataFile
	{
		name:			qsTr("Emily Rosa")
		description:	qsTr("Correct and incorrect decisions from therapeutic touch practitioners in Emily Rosa's famous experiment. \"In the initial trial, the subjects stated the correct location of the investigator's hand in 70 (47%) of 150 tries.\" <br><br> The example JASP file demonstrates the use of a Bayesian binomial test.<br><br> <i>Data set reconstructed from the summary information in Rosa et al. (1998).</i>")
		path:			"examples/Emily Rosa.jasp"
		dataFile:		"examples/Emily Rosa.csv"
	}

	DataFile
	{
		name:			qsTr("Health Habits")
		description:	qsTr("Physical activity and consumption of fruits of 1184 students. <br><br> The example JASP file demonstrates the use of a chi-squared test of independence.<br><br> <i>Data from Moore, McCabe, & Craig.</i>")
		path:			"examples/Health Habits.jasp"
		dataFile:		"examples/Health Habits.csv"
	}

	DataFile
	{
		name:			qsTr("Hungry Zombies")
		description:	qsTr("Answers of 12 zombies to the question: \"what is your appetitive state?\" <br><br> The example JASP file demonstrates the use of a Bayesian binomial test.<br><br> <i>Fictional data from E.J. Wagenmakers.</i>")
		path:			"examples/Hungry Zombies.jasp"
		dataFile:		"examples/Hungry Zombies.csv"
	}

	DataFile
	{
		name:			qsTr("Listerism")
		description:	qsTr("Recovery status of patients treated with either Lister's method or ordinary dressings. <br><br> The example JASP file demonstrates the use of Bayesian contingency tables.<br><br> <i>Data set reconstructed from the summary information by MacAlister (1881) and reported in Jamil et al. (2017).</i>")
		path:			"examples/Listerism.jasp"
		dataFile:		"examples/Listerism.csv"
	}

	DataFile
	{
		name:			qsTr("Memory of Life Stresses")
		description:	qsTr("The number of reported life stresses (summed across participants) that occurred in specific months prior to an interview. <br><br> The example JASP file demonstrates the use of a multinomial test.<br><br> <i>Subset of the data reported in Uhleman et al. (1974) provided by Haberman (1978).</i>")
		path:			"examples/Memory of Life Stresses.jasp"
		dataFile:		"examples/Memory of Life Stresses.csv"
	}

	DataFile
	{
		name:			qsTr("MOOC Bias")
		description:	qsTr("Response rate from MOOC lecturers to questions posed by eight constructed identities [i.e., gender (male, female) x race (White, Indian, Black, Chinese)]. <br><br> The example JASP file demonstrates the use of a chi-squared test of independence.<br><br> <i>Data from Baker et al. (2018).</i>")
		path:			"examples/MOOC Bias.jasp"
		dataFile:		"examples/MOOC Bias.csv"
	}

	DataFile
	{
		name:			qsTr("Sun Block Lotions")
		description:	qsTr("Responses of 20 participants to the question: \"Which of these two sun block lotions is better?\" <br><br> The example JASP file demonstrates the use of a binomial test.<br><br> <i>Fictional data from Moore, McCaib, & Craig (2012).</i>")
		path:			"examples/Sun Block Lotions.jasp"
		dataFile:		"examples/Sun Block Lotions.csv"
	}
}
