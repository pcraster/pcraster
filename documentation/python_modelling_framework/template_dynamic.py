import pcraster as pcr
import pcraster.framework as pcrfw


class DynamicTemplate(pcrfw.DynamicModel):
    def __init__(self, clone):
        pcrfw.DynamicModel.__init__(self)
        pcr.setclone(clone)

    def initial(self):
        print("running the initial")

    def dynamic(self):
        print("running the dynamic")


nr_timesteps = 10
dynamic_model = DynamicTemplate("mask.map")
dynamic_framework = pcrfw.DynamicFramework(dynamic_model, nr_timesteps)
dynamic_framework.run()
