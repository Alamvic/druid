Class {
	#name : 'DRCollapseTempVectorsTest',
	#superclass : 'DRBytecodeGeneratorTest',
	#category : 'Druid-Opal-Tests',
	#package : 'Druid-Opal-Tests'
}

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testArgumentIsCopied [

	self assertCompilationNoInlineFor: #simpleMethodWithBlockReadingArgVariable: fromClass: DROpalExamples arguments: {0}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testArgumentNotInVector [

	self assertCompilationNoInlineFor: #simpleMethodWith1Arg: fromClass: DROpalExamples arguments: {0}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testConditionalStoreAfterIsVectorWithCondition [

	self assertCompilationNoInlineFor: #methodBlockTempConditionalWritingAfter fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreAfterIsVector [

	self assertCompilationNoInlineFor: #methodBlockTempWritingAfter fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreAfterIsVectorWithCondition [

	self assertCompilationNoInlineFor: #methodBlockConditionTempWritingAfter fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreBeforeIsCopied [

	self assertCompilationNoInlineFor: #methodBlockTempCopied fromClass: DROpalExamples arguments: {}.
]

{ #category : 'tests' }
DRCollapseTempVectorsTest >> testStoreInsideIsVector [

	self assertCompilationNoInlineFor: #methodBlockTempWritingInside fromClass: DROpalExamples arguments: {}.
]
