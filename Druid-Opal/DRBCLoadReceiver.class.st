Class {
	#name : 'DRBCLoadReceiver',
	#superclass : 'DRInstruction',
	#category : 'Druid-Opal-IR',
	#package : 'Druid-Opal',
	#tag : 'IR'
}

{ #category : 'visiting' }
DRBCLoadReceiver >> acceptVisitor: aVisitor [

	^ aVisitor visitLoadReceiver: self
]

{ #category : 'testing' }
DRBCLoadReceiver >> isLoadReceiver [

	^ true
]

{ #category : 'SCCP' }
DRBCLoadReceiver >> sccpLatticeValueFor: sccp [

	"We know that we know nothing about the frame pointer"
	^ sccp bottom
]

{ #category : 'types' }
DRBCLoadReceiver >> typeWithAlreadySeen: aCollection [
	"self is of the type of the class where it is declared.
	That is, it is an instance of that class or one of its subclasses.
	The type is computed and stored at instruction creation time because
	the scope's init instruction may be removed later by DRCleanScopes."

	^ classType ifNil: [ DRUndefinedType new ]
]
