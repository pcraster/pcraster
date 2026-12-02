import pcraster as pcr
import pcraster.framework as pcrfw


class StaticTemplate(pcrfw.StaticModel):
    def __init__(self, clone):
        pcrfw.StaticModel.__init__(self)
        pcr.setclone(clone)

    def initial(self):
        print("running the initial")


static_model = StaticTemplate("mask.map")
static_framework = pcrfw.StaticFramework(static_model)
static_framework.run()
