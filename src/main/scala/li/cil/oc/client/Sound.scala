package li.cil.oc.client

import cpw.mods.fml.client.FMLClientHandler
import cpw.mods.fml.common.eventhandler.{EventPriority, SubscribeEvent}
import cpw.mods.fml.common.gameevent.TickEvent.{ClientTickEvent, Phase}
import li.cil.oc.{OpenComputers, Settings}
import net.minecraft.client.Minecraft
import net.minecraft.client.audio.{SoundCategory, SoundManager, SoundPoolEntry}
import net.minecraft.server.MinecraftServer
import net.minecraft.server.integrated.IntegratedServer
import net.minecraft.tileentity.TileEntity
import net.minecraft.util.ResourceLocation
import net.minecraftforge.client.event.sound.SoundLoadEvent
import net.minecraftforge.event.world.WorldEvent
import paulscode.sound.SoundSystemConfig

import java.net.{MalformedURLException, URL, URLConnection, URLStreamHandler}
import java.util.UUID
import scala.collection.mutable
import scala.ref.WeakReference

object Sound {

  private val sources = mutable.WeakHashMap.empty[TileEntity, PseudoLoopingStream]
  private val commandQueue = mutable.PriorityQueue.empty[Command]
  private var lastVolume = FMLClientHandler.instance.getClient.gameSettings.getSoundLevel(SoundCategory.BLOCKS)

  // Set in init event.
  private var manager: SoundManager = _

  private def soundSystem = if (manager != null) manager.sndSystem else null

  private def updateVolume() {
    val volume =
      if (isGamePaused) 0f
      else FMLClientHandler.instance.getClient.gameSettings.getSoundLevel(SoundCategory.BLOCKS)
    if (volume != lastVolume) {
      lastVolume = volume
      sources.synchronized {
        for (sound <- sources.values) {
          sound.updateVolume()
        }
      }
    }
  }

  private def isGamePaused = MinecraftServer.getServer != null && !MinecraftServer.getServer.isDedicatedServer && (MinecraftServer.getServer match {
    case integrated: IntegratedServer => Minecraft.getMinecraft.isGamePaused
    case _ => false
  })

  private def processQueue() {
    if (commandQueue.nonEmpty) {
      commandQueue.synchronized {
        while (commandQueue.nonEmpty && commandQueue.head.when < System.currentTimeMillis()) {
          if (commandQueue.head.tileEntity.get.isEmpty) {
            commandQueue.dequeue()
          } else {
            try commandQueue.dequeue()() catch {
              case t: Throwable => OpenComputers.log.warn("Error processing sound command.", t)
            }
          }
        }
      }
    }
  }

  def startLoop(tileEntity: TileEntity, name: String, volume: Float = 1f, delay: Long = 0) {
    if (Settings.get.soundVolume > 0) {
      commandQueue.synchronized {
        commandQueue += new StartCommand(System.currentTimeMillis() + delay, new WeakReference[TileEntity](tileEntity), name, volume)
      }
    }
  }

  def stopLoop(tileEntity: TileEntity) {
    if (Settings.get.soundVolume > 0) {
      commandQueue.synchronized {
        // Remove all pending commands for this tile entity from the queue, they
        // were issued before this stop and are obsolete. This is inefficient,
        // but we generally don't expect the command queue to be very long, so
        // this should be OK.
        commandQueue ++= commandQueue.dequeueAll.filterNot(_.tileEntity.get.contains(tileEntity))
      }
      // Stop right away instead of queueing it: the tile entity is usually
      // being removed, and if it got garbage collected before a queued stop
      // ran, the stop would be skipped and the sound would loop forever.
      sources.synchronized {
        sources.remove(tileEntity).foreach(_.stop())
      }
    }
  }

  def updatePosition(tileEntity: TileEntity) {
    if (Settings.get.soundVolume > 0) {
      commandQueue.synchronized {
        commandQueue += new UpdatePositionCommand(new WeakReference[TileEntity](tileEntity))
      }
    }
  }

  // ----------------------------------------------------------------------- //
  // Share two priority channels across all racks so bursts of disk sounds
  // can't evict the fan loops when many servers boot together.
  private val runningServers = mutable.WeakHashMap.empty[TileEntity, Int]
  private val serverMix = new ServerNoiseMix
  private val fans = new ServerLoop("server_running")
  private val room = new ServerLoop("server_room")

  def setRunningServers(tileEntity: TileEntity, count: Int) {
    runningServers.synchronized {
      if (count > 0) runningServers(tileEntity) = count
      else runningServers.remove(tileEntity)
    }
  }

  private def updateServerNoise() {
    val listener = Minecraft.getMinecraft.renderViewEntity
    serverMix.clear()
    if (listener != null) runningServers.synchronized {
      runningServers.foreach { case (rack, count) =>
        if (!rack.isInvalid && (rack.getWorldObj eq listener.worldObj)) {
          serverMix.add(rack.xCoord + 0.5 - listener.posX, rack.yCoord + 0.5 - listener.posY, rack.zCoord + 0.5 - listener.posZ, count)
        }
      }
    }

    val power = serverMix.power
    if (power > 0) {
      // Limit the combined gain before splitting it so the balance survives
      // even when a large room reaches the sound system's volume limit.
      val gain = math.min(1.0, lastVolume * Settings.get.soundVolume * 0.25 * math.sqrt(power))
      val direct = serverMix.directPower
      val scale = if (direct > 0) 4 / direct else 0
      fans.update((gain * math.sqrt(direct / power)).toFloat,
        (listener.posX + serverMix.x * scale).toFloat,
        (listener.posY + serverMix.y * scale).toFloat,
        (listener.posZ + serverMix.z * scale).toFloat)
      // OpenAL plays stereo buffers without positional panning.
      room.update((gain * math.sqrt((power - direct) / power)).toFloat, 0, 0, 0)
    }
    else stopServerNoise()
  }

  private class ServerLoop(name: String) {
    private val source = UUID.randomUUID.toString
    var initialized = false
    private var volume = 0f
    private var x, y, z = 0f

    def update(gain: Float, px: Float, py: Float, pz: Float) {
      if (gain < 0.0001f) stop()
      else try {
        if (!initialized) {
          val resource = soundResource(name)
          soundSystem.newSource(true, source, toUrl(resource), resource.toString, true, px, py, pz, SoundSystemConfig.ATTENUATION_NONE, 0)
          soundSystem.setPitch(source, 0.94f)
          soundSystem.setVolume(source, gain)
          soundSystem.activate(source)
          soundSystem.play(source)
          initialized = true
        }
        else {
          if (px != x || py != y || pz != z) soundSystem.setPosition(source, px, py, pz)
          if (gain != volume) soundSystem.setVolume(source, gain)
          if (tickCount % 20 == 0 && !soundSystem.playing(source)) soundSystem.play(source)
        }
        x = px
        y = py
        z = pz
        volume = gain
      }
      catch {
        case t: Throwable => OpenComputers.log.warn("Error updating server noise.", t)
      }
    }

    def stop() {
      if (initialized) {
        initialized = false
        if (soundSystem != null) {
          soundSystem.stop(source)
          soundSystem.removeSource(source)
        }
      }
    }
  }

  private def stopServerNoise() {
    fans.stop()
    room.stop()
  }

  // ----------------------------------------------------------------------- //

  @SubscribeEvent
  def onSoundLoad(event: SoundLoadEvent) {
    manager = event.manager
    // Sources of the previous sound system are gone.
    fans.initialized = false
    room.initialized = false
  }

  private var tickCount = 0;

  @SubscribeEvent
  def onTick(e: ClientTickEvent) {
    if (e.phase == Phase.START) return
    if (soundSystem != null && Minecraft.getMinecraft.theWorld != null && Settings.get.soundVolume > 0) {
      tickCount = tickCount + 1
      if (tickCount % 10 == 0) {
        sources.synchronized {
          updateVolume()
          processQueue()
        }
      }
      updateServerNoise()
    }
    else stopServerNoise()
  }

  @SubscribeEvent(priority = EventPriority.LOWEST)
  def onWorldUnload(event: WorldEvent.Unload) {
    commandQueue.synchronized(commandQueue.clear())
    sources.synchronized(try sources.foreach(_._2.stop()) catch {
      case _: Throwable => // Ignore.
    })
    sources.clear()
    stopServerNoise()
  }

  private abstract class Command(val when: Long, val tileEntity: WeakReference[TileEntity]) extends Ordered[Command] {
    def apply(): Unit

    override def compare(that: Command) = (that.when - when).toInt
  }

  private class StartCommand(when: Long, tileEntity: WeakReference[TileEntity], val name: String, val volume: Float) extends Command(when, tileEntity) {
    override def apply() {
      sources.synchronized {
        sources.getOrElseUpdate(tileEntity.get.get, new PseudoLoopingStream(tileEntity, volume)).play(name)
      }
    }
  }

  private class UpdatePositionCommand(tileEntity: WeakReference[TileEntity]) extends Command(System.currentTimeMillis(), tileEntity) {
    override def apply() {
      sources.synchronized {
        sources.get(tileEntity.get.get) match {
          case Some(sound) => sound.updatePosition()
          case _ =>
        }
      }
    }
  }

  private class PseudoLoopingStream(val tileEntity: WeakReference[TileEntity], val volume: Float, val source: String = UUID.randomUUID.toString) {
    var initialized = false

    def updateVolume() {
      soundSystem.setVolume(source, lastVolume * volume * Settings.get.soundVolume)
    }

    def updatePosition() {
      if (tileEntity.get.isDefined) soundSystem.setPosition(source, tileEntity.get.get.xCoord, tileEntity.get.get.yCoord, tileEntity.get.get.zCoord)
      else soundSystem.setPosition(source, 0, 0, 0)
    }

    def play(name: String) {
      val resource = soundResource(name)
      if (!initialized) {
        initialized = true
        if (tileEntity.get.isDefined) soundSystem.newSource(false, source, toUrl(resource), resource.toString, true, tileEntity.get.get.xCoord, tileEntity.get.get.yCoord, tileEntity.get.get.zCoord, SoundSystemConfig.ATTENUATION_LINEAR, 16)
        else soundSystem.newSource(false, source, toUrl(resource), resource.toString, false, 0, 0, 0, SoundSystemConfig.ATTENUATION_NONE, 0)
        updateVolume()
        soundSystem.activate(source)
      }
      soundSystem.play(source)
    }

    def stop() {
      if (soundSystem != null) try {
        soundSystem.stop(source)
        soundSystem.removeSource(source)
      }
      catch {
        case _: Throwable =>
      }
    }
  }

  private def soundResource(name: String): ResourceLocation = {
    val resourceName = s"${Settings.resourceDomain}:$name"
    val sound = Minecraft.getMinecraft.getSoundHandler.getSound(new ResourceLocation(resourceName))
    (sound.func_148720_g: SoundPoolEntry).getSoundPoolEntryLocation
  }

  // This is copied from SoundManager.getURLForSoundResource, which is private.
  private def toUrl(resource: ResourceLocation): URL = {
    val name = s"mcsounddomain:${resource.getResourceDomain}:${resource.getResourcePath}"
    try {
      new URL(null, name, new URLStreamHandler {
        protected def openConnection(url: URL): URLConnection = new URLConnection(url) {
          def connect() {
          }

          override def getInputStream = Minecraft.getMinecraft.getResourceManager.getResource(resource).getInputStream
        }
      })
    }
    catch {
      case _: MalformedURLException => null
    }
  }
}
