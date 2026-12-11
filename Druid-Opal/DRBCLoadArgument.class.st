Class {
	#name : 'DRBCLoadArgument',
	#superclass : 'DRBCTemporaryVariableInstruction',
	#instVars : [
		'argNum'
	],
	#category : 'Druid-Opal-IR',
	#package : 'Druid-Opal',
	#tag : 'IR'
}

{ #category : 'visiting' }
DRBCLoadArgument >> acceptVisitor: aVisitor [
	
	^ aVisitor visitLoadArgument: self
]

{ #category : 'accessing' }
DRBCLoadArgument >> argName [

	^ variableName
]

{ #category : 'accessing' }
DRBCLoadArgument >> argName: selector [

	variableName := selector
]

{ #category : 'accessing' }
DRBCLoadArgument >> argNum [

	^ argNum 
]

{ #category : 'accessing' }
DRBCLoadArgument >> argumentName [

	^ 'arg' , self argNum asString
]

{ #category : 'visiting' }
DRBCLoadArgument >> isLoadArgument [

	^ true
]

{ #category : 'visiting' }
DRBCLoadArgument >> isMandatoryInstruction [

	^ true
]

{ #category : 'printing' }
DRBCLoadArgument >> opcode [
	
	^ 'LoadArg'
]

{ #category : 'accessing' }
DRBCLoadArgument >> operands: aCollection [

	argNum := aCollection first.
	super operands: aCollection allButFirst
]

{ #category : 'SCCP' }
DRBCLoadArgument >> sccpLatticeValueFor: sccp [

	^ sccp bottom
]

{ #category : 'accessing' }
DRBCLoadArgument >> typeWithAlreadySeen: aCollection [
	
	^ classType ifNil: [DRUndefinedType new]
]

{ #category : 'accessing' }
DRBCLoadArgument >> variableName [

	^ self argName
]
