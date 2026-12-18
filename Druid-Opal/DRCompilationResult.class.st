Class {
	#name : 'DRCompilationResult',
	#superclass : 'Object',
	#instVars : [
		'packageName',
		'classReports',
		'methodFailures'
	],
	#category : 'Druid-Opal-Report',
	#package : 'Druid-Opal',
	#tag : 'Report'
}

{ #category : 'reporting' }
DRCompilationResult >> classReports [

	                ^ classReports ifNil: [ #(  ) ]
]

{ #category : 'reporting' }
DRCompilationResult >> classReports: aCollection [

	                classReports := aCollection
]

{ #category : 'reporting' }
DRCompilationResult >> compiledMethods [

	                ^ self classReports sum: [ :e | e at: #compiled ]
]

{ #category : 'reporting' }
DRCompilationResult >> failedMethods [

	                ^ self classReports sum: [ :e | e at: #failed ]
]

{ #category : 'reporting' }
DRCompilationResult >> methodFailures [

	                ^ methodFailures ifNil: [ #(  ) ]
]

{ #category : 'reporting' }
DRCompilationResult >> methodFailures: aCollection [

	                methodFailures := aCollection
]

{ #category : 'reporting' }
DRCompilationResult >> packageName [

	                ^ packageName
]

{ #category : 'reporting' }
DRCompilationResult >> packageName: aSymbol [

	                packageName := aSymbol
]

{ #category : 'reporting' }
DRCompilationResult >> printOn: aStream [

	                super printOn: aStream.
	                aStream
		                nextPutAll: ' (';
		                nextPutAll: self packageName asString;
		                nextPutAll: ': ';
		                print: self compiledMethods;
		                nextPutAll: '/';
		                print: self totalMethods;
		                nextPutAll: ' compiled, ';
		                print: self failedMethods;
		                nextPutAll: ' failed)'
]

{ #category : 'reporting' }
DRCompilationResult >> totalMethods [

	                ^ self classReports sum: [ :e | e at: #total ]
]
